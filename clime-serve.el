;;; clime-serve.el --- HTTP surface for clime  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cosmin Octavian

;; Author: Cosmin Octavian <cosmicz@protonmail.com>

;; SPDX-License-Identifier: MIT
;; This file is not part of GNU Emacs.

;;; Commentary:

;; HTTP serve surface for clime apps.  Same shape as clime-invoke:
;; prepare tree once at startup (pass 1 + setup/config), deep copy per
;; request, walk URL path to resolve command, populate values from
;; request params, finalize, execute.
;;
;; Depends on `web-server' (GNU ELPA) for the network layer.

;;; Code:

(require 'cl-lib)
(require 'eieio)
(require 'json)
(require 'subr-x)
(require 'clime-core)
(require 'clime-contract)
(require 'clime-parse)
(require 'clime-dispatch)
(require 'clime-run)
(require 'clime-output)

;; Vendored web-server lives under lib/web-server/ alongside this file.
;; Add it to the load-path so users don't have to wire it up themselves.
(declare-function ws-start "web-server" (handlers port &optional log-buffer &rest extra))
(declare-function ws-response-header "web-server" (process code &rest headers))
(declare-function ws-stop "web-server" (server))
(declare-function ws-request-raw-query "web-server" (request))
(declare-function ws-request-form-params "web-server" (request))

(defconst clime-serve--directory
  (let ((file (or load-file-name buffer-file-name)))
    (and file (file-name-directory file)))
  "Directory this file was loaded from, captured at load time.
`load-file-name' is dynamic: when a server later starts it holds whatever
the outer loader bound, such as a built clime-make script's own path.")

(defun clime-serve--web-server-directory ()
  "Return the vendored lib/web-server directory, or nil when there is none.
Look beside the loaded clime-serve file, then beside the file
`locate-library' finds.  A missing candidate is skipped, so a
single-file distribution (no lib/ beside it) simply yields nil."
  (cl-some (lambda (dir)
             (when dir
               (let ((ws (expand-file-name "lib/web-server" dir)))
                 (and (file-directory-p ws) ws))))
           (list clime-serve--directory
                 (let ((lib (locate-library "clime-serve")))
                   (and lib (file-name-directory lib))))))

(defconst clime-serve--web-server-accessors
  '(ws-request-raw-query ws-request-form-params)
  "Public web-server request accessors clime-serve requires.
They give the raw request query and the decoded body form params.")

(defun clime-serve--ensure-web-server ()
  "Ensure `web-server' is loaded, adding the vendored copy to `load-path'.
Signal an error naming the remedies when it cannot be found, or when the
web-server loaded, perhaps earlier by someone else, lacks one of
`clime-serve--web-server-accessors'."
  (unless (featurep 'web-server)
    (when-let* ((ws-dir (clime-serve--web-server-directory)))
      (add-to-list 'load-path ws-dir))
    (unless (require 'web-server nil t)
      (error "clime-serve needs the web-server package: run `make submodules' \
in a source checkout, or add its directory with -L")))
  (when-let* ((missing (cl-remove-if #'fboundp clime-serve--web-server-accessors)))
    (error "clime-serve needs a newer web-server: the loaded one lacks %s.  \
Run `make submodules' in a source checkout, or load the web-server that \
ships with this Clime"
           (mapconcat #'symbol-name missing " and "))))

;;; ─── Customization ──────────────────────────────────────────────────────

(defcustom clime-serve-default-port 8080
  "Default port for `clime-serve'."
  :type 'integer
  :group 'clime)

;;; ─── State ──────────────────────────────────────────────────────────────

(defvar clime-serve--servers nil
  "Alist of (PORT . SERVER-PROCESS) for active servers.")

;;; ─── URL Codec ──────────────────────────────────────────────────────────

;; The request-target's path and query are decoded here, exactly once, from
;; the raw text web-server received.  Delimiters are split while still raw,
;; so an encoded "&", "=" or "/" stays inside its component.  Each component
;; must then be UTF-8 for Unicode scalar values; anything else is refused,
;; never repaired.  This is Clime's acceptance policy, not a claim of strict
;; URI syntax: raw non-ASCII octets pass the same validation as their
;; percent-encoded form.  Body form params are web-server's and keep their
;; legacy decoding; this codec makes no claim about them.

(define-error 'clime-serve-malformed-url "Malformed request URL")

(cl-defstruct (clime-serve--url (:constructor clime-serve--make-url)
                                (:copier nil))
  "A request URL decoded once by `clime-serve--decode-url'.
Either ERROR is nil and SEGMENTS and QUERY hold the decoded URL, or ERROR
is the refusal reason and both are nil.  A valid root has no SEGMENTS,
though its QUERY may hold pairs."
  (segments nil :read-only t
            :documentation "Decoded path segments, empty ones dropped.")
  (query nil :read-only t
         :documentation "Decoded query pairs (NAME . VALUE) in wire order.")
  (error nil :read-only t
         :documentation "nil, `malformed-escape' or `invalid-utf8'."))

(defun clime-serve--percent-decode (raw)
  "Return the octets RAW denotes, as a unibyte string.
Each \"%\" must start two hex digits, else signal
`clime-serve-malformed-url' with reason `malformed-escape'.  Other octets,
non-ASCII ones included, stand for themselves."
  (let* ((raw (if (multibyte-string-p raw) (encode-coding-string raw 'utf-8-unix) raw))
         (n (length raw)) (i 0) (octets nil))
    (while (< i n)
      (if (/= (aref raw i) ?%)
          (progn (push (aref raw i) octets) (setq i (1+ i)))
        (unless (and (<= (+ i 3) n)
                     (string-match-p "\\`[[:xdigit:]][[:xdigit:]]"
                                     (substring raw (1+ i) (+ i 3))))
          (signal 'clime-serve-malformed-url '(malformed-escape)))
        (push (string-to-number (substring raw (1+ i) (+ i 3)) 16) octets)
        (setq i (+ i 3))))
    (apply #'unibyte-string (nreverse octets))))

(defun clime-serve--utf8-text (octets)
  "Return OCTETS decoded as UTF-8 text, or signal `clime-serve-malformed-url'.
The reason is `invalid-utf8' unless every character is a Unicode scalar
value.  Line ends are kept as they are, and nothing is replaced or
normalized, so a valid U+FFFD or U+FEFF is ordinary text."
  ;; `decode-coding-string' never signals: invalid octets become eight-bit
  ;; raw characters above #x10FFFF.  Plain `utf-8' would also rewrite CR LF.
  (let ((text (decode-coding-string octets 'utf-8-unix)))
    (dotimes (i (length text))
      (let ((char (aref text i)))
        (when (or (> char #x10FFFF) (<= #xD800 char #xDFFF))
          (signal 'clime-serve-malformed-url '(invalid-utf8)))))
    text))

(defun clime-serve--decode-component (raw &optional plus)
  "Decode one raw URL component RAW once into text.
With PLUS, as in a query, a literal \"+\" is a space; %2B stays \"+\"."
  (clime-serve--utf8-text
   (clime-serve--percent-decode (if plus (string-replace "+" " " raw) raw))))

(defun clime-serve--parse-query-string (qs)
  "Decode raw query string QS into (NAME . VALUE) pairs in wire order.
Fields split on raw \"&\", empty ones skipped, then at the first raw \"=\".
A field without \"=\" has VALUE t, a flag; \"a=\" has VALUE \"\".  The
empty name is kept.  Returns nil for an empty or nil QS.  Signals
`clime-serve-malformed-url' when a component does not decode."
  (when (and qs (not (string-empty-p qs)))
    (mapcar (lambda (field)
              (let ((equals (string-search "=" field)))
                (if equals
                    (cons (clime-serve--decode-component (substring field 0 equals) t)
                          (clime-serve--decode-component (substring field (1+ equals)) t))
                  (cons (clime-serve--decode-component field t) t))))
            (split-string qs "&" t))))

(defun clime-serve--decode-url (path raw-query)
  "Decode raw request PATH and RAW-QUERY once; return a `clime-serve--url'.
PATH splits on raw \"/\" before decoding, so %2F stays in its segment, and
\"+\" stays literal in a path.  A refusal of either part refuses both."
  (condition-case err
      (clime-serve--make-url
       :segments (mapcar #'clime-serve--decode-component (split-string path "/" t))
       :query (clime-serve--parse-query-string raw-query))
    (clime-serve-malformed-url
     (clime-serve--make-url :error (cadr err)))))

(defun clime-serve--malformed-url-response (reason fmt)
  "Return the 400 refusal for a URL refused with REASON, rendered in FMT.
The message names the reason only; no request text is echoed."
  (clime-serve--policy-response
   400 (format "Malformed request URL: %s" reason) fmt nil
   'clime-serve-malformed-url))

;;; ─── JSON Body Parsing ─────────────────────────────────────────────────

(defun clime-serve--parse-json-body (body)
  "Parse JSON BODY string into an alist of (KEY . VALUE) pairs.
Returns nil for empty/nil BODY."
  (when (and body (not (string-empty-p body)))
    (let* ((json-object-type 'alist)
           (json-key-type 'string)
           (parsed (json-read-from-string body)))
      (when (listp parsed)
        parsed))))

;;; ─── Path Walking ───────────────────────────────────────────────────────

(defun clime-serve--walk-path (tree segments)
  "Compatibility wrapper for `clime-dispatch-walk-path'."
  (condition-case err
      (clime-dispatch-walk-path tree segments)
    (clime-dispatch-not-found
     (signal 'clime-serve-not-found (cdr err)))))

(define-error 'clime-serve-not-found "Route not found" 'clime-dispatch-not-found)

;;; ─── Values Seeding ─────────────────────────────────────────────────────

(defalias 'clime-serve--parameter-index #'clime-dispatch--parameter-index)
(defalias 'clime-serve--resolve-inputs #'clime-dispatch--resolve-inputs)

(defun clime-serve--seed-values (values params &optional node)
  "Seed VALUES with raw PARAMS declared on trusted resolved NODE.
PARAMS is ((KEY . VALUE) ...) with string keys.  Nonempty PARAMS without
NODE, or with unknown names, signal `clime-usage-error' without interning.
Values retain source `user' and the existing bare-flag normalization."
  (if (null params) values
    (unless node (signal 'clime-usage-error '("Unknown request parameter")))
    (clime-serve--seed-dispatch-inputs
     values (clime-serve--resolve-inputs node (clime-serve--alist-inputs params 'query)))))

(defun clime-serve--seed-dispatch-inputs (values inputs)
  "Compatibility wrapper for `clime-dispatch-seed-inputs'."
  (clime-dispatch-seed-inputs values inputs))

(defun clime-serve--alist-inputs (params source)
  "Stage PARAMS as ordered string-name descriptors with SOURCE provenance.
These are adapter-private data, not canonical dispatch input records."
  (mapcar (lambda (pair)
            (list :name (car pair) :value (cdr pair) :source source))
          params))

(defun clime-serve--normalize-media-type (content-type)
  "Return lower-case media type from CONTENT-TYPE, ignoring parameters."
  (when (and content-type (stringp content-type)
             (not (string-empty-p content-type)))
    (downcase (string-trim (car (split-string content-type ";" t))))))

(defun clime-serve--method-string (method)
  "Return upper-case string form of METHOD."
  (upcase (if (symbolp method) (symbol-name method) (format "%s" method))))

(defun clime-serve--method-symbol (method)
  "Return upper-case symbol form of METHOD."
  (intern (clime-serve--method-string method)))

(defun clime-serve--policy-key-present-p (policy key)
  "Return non-nil when POLICY explicitly contains KEY."
  (and (listp policy) (plist-member policy key)))

(defconst clime-serve--http-policy-keys
  '(:methods :param-sources :content-types :max-body-bytes :same-origin
    :dispatch :bound)
  "Known HTTP adapter policy keys.
:dispatch is the symbol inline (the default) or top-level; the nearest node that
sets it wins.  :bound is the queued deadline in finite positive seconds;
the effective value is the minimum over the node and ancestors setting it.
See `clime-serve-run-pending'.")

(defun clime-serve--policy-node-name (node)
  "Return NODE name for validation errors."
  (or (clime-node-name node) "<unnamed>"))

(defun clime-serve--validate-http-policy-keys (node policy)
  "Validate raw local HTTP POLICY keys for NODE."
  (unless (listp policy)
    (error "clime-serve: malformed HTTP adapter policy on `%s'"
           (clime-serve--policy-node-name node)))
  (let ((rest policy))
    (while rest
      (unless (and (consp rest) (consp (cdr rest)))
        (error "clime-serve: malformed HTTP adapter policy on `%s'"
               (clime-serve--policy-node-name node)))
      (let ((key (car rest)))
        (unless (memq key clime-serve--http-policy-keys)
          (error "clime-serve: unknown HTTP adapter policy key %S on `%s'"
                 key (clime-serve--policy-node-name node))))
      (setq rest (cddr rest))))
  (when (and (plist-member policy :dispatch)
             (not (memq (plist-get policy :dispatch) '(inline top-level))))
    (error "clime-serve: HTTP :dispatch must be inline or top-level on `%s'"
           (clime-serve--policy-node-name node)))
  (when (and (plist-member policy :bound)
             (not (clime-serve--valid-bound-p (plist-get policy :bound))))
    (error "clime-serve: HTTP :bound must be finite positive seconds on `%s'"
           (clime-serve--policy-node-name node)))
  (when (and (eq (plist-get policy :dispatch) 'inline)
             (plist-member policy :bound))
    (error "clime-serve: HTTP :bound with local :dispatch inline on `%s'"
           (clime-serve--policy-node-name node))))

(defun clime-serve--valid-bound-p (bound)
  "Return non-nil when BOUND is a finite positive number of seconds."
  ;; NaN fails every comparison, so it is refused too.
  (and (numberp bound) (< 0 bound 1.0e+INF)))

(defun clime-serve--validate-adapter-policies (node)
  "Validate raw local adapter policies for NODE."
  (dolist (entry (clime-node-adapter-policies node))
    (unless (consp entry)
      (error "clime-serve: malformed adapter policy entry on `%s'"
             (clime-serve--policy-node-name node)))
    (let ((adapter (car entry))
          (policy (cdr entry)))
      (unless (memq adapter clime-dispatch-adapters)
        (error "clime-serve: unknown adapter policy `%s' on `%s'"
               adapter (clime-serve--policy-node-name node)))
      (when (eq adapter 'http)
        (clime-serve--validate-http-policy-keys node policy)))))

(defun clime-serve--intersect-symbol-list (left right)
  "Return intersection of LEFT and RIGHT preserving LEFT order."
  (cl-remove-if-not (lambda (item) (memq item right)) left))

(defun clime-serve--intersect-string-list (left right)
  "Return case-insensitive media-type intersection preserving LEFT order."
  (cl-remove-if-not
   (lambda (item)
     (member (clime-serve--normalize-media-type item)
             (mapcar #'clime-serve--normalize-media-type right)))
   left))

(defun clime-serve--merge-http-policy (effective local)
  "Restrictively merge LOCAL HTTP policy into EFFECTIVE."
  (let ((result (copy-sequence effective)))
    (when (clime-serve--policy-key-present-p local :methods)
      (let ((methods (mapcar #'clime-serve--method-symbol
                             (plist-get local :methods))))
        (setq result
              (plist-put result :methods
                         (if (clime-serve--policy-key-present-p result :methods)
                             (clime-serve--intersect-symbol-list
                              (plist-get result :methods) methods)
                           methods)))))
    (when (clime-serve--policy-key-present-p local :param-sources)
      (let ((sources (plist-get local :param-sources)))
        (setq result
              (plist-put result :param-sources
                         (if (clime-serve--policy-key-present-p result :param-sources)
                             (clime-serve--intersect-symbol-list
                              (plist-get result :param-sources) sources)
                           sources)))))
    (when (clime-serve--policy-key-present-p local :content-types)
      (let ((types (plist-get local :content-types)))
        (setq result
              (plist-put result :content-types
                         (if (clime-serve--policy-key-present-p result :content-types)
                             (clime-serve--intersect-string-list
                              (plist-get result :content-types) types)
                           types)))))
    (when (clime-serve--policy-key-present-p local :max-body-bytes)
      (let ((limit (plist-get local :max-body-bytes)))
        (setq result
              (plist-put result :max-body-bytes
                         (if (clime-serve--policy-key-present-p result :max-body-bytes)
                             (min (plist-get result :max-body-bytes) limit)
                           limit)))))
    (when (clime-serve--policy-key-present-p local :same-origin)
      (setq result
            (plist-put result :same-origin
                       (or (plist-get result :same-origin)
                           (plist-get local :same-origin)))))
    ;; Dispatch mode is not a restriction: the nearest setting wins.
    (when (clime-serve--policy-key-present-p local :dispatch)
      (setq result (plist-put result :dispatch (plist-get local :dispatch))))
    (when (clime-serve--policy-key-present-p local :bound)
      (let ((bound (plist-get local :bound)))
        (setq result
              (plist-put result :bound
                         (if (clime-serve--policy-key-present-p result :bound)
                             (min (plist-get result :bound) bound)
                           bound)))))
    result))

(defun clime-serve--effective-http-policy (node)
  "Return effective HTTP adapter policy for NODE."
  (let ((effective nil))
    (dolist (scope (append (clime-node-ancestors node) (list node)))
      (when-let ((policy (cdr (assq 'http (clime-node-adapter-policies scope)))))
        (setq effective (clime-serve--merge-http-policy effective policy))))
    effective))

(defun clime-serve--validate-http-policy (node)
  "Validate NODE's effective HTTP policy, if any."
  (clime-serve--validate-adapter-policies node)
  (let ((policy (clime-serve--effective-http-policy node)))
    (when (and (clime-serve--policy-key-present-p policy :methods)
               (null (plist-get policy :methods)))
      (error "clime-serve: empty effective HTTP :methods on `%s'"
             (clime-node-name node)))
    (when (and (clime-serve--policy-key-present-p policy :param-sources)
               (null (plist-get policy :param-sources)))
      (error "clime-serve: empty effective HTTP :param-sources on `%s'"
             (clime-node-name node)))
    (when (and (clime-serve--policy-key-present-p policy :content-types)
               (null (plist-get policy :content-types)))
      (error "clime-serve: empty effective HTTP :content-types on `%s'"
             (clime-node-name node)))
    (when (and (eq (plist-get policy :dispatch) 'top-level)
               (not (plist-get policy :bound)))
      (error "clime-serve: HTTP :dispatch top-level without :bound on `%s'"
             (clime-node-name node)))))

(defun clime-serve--dispatch-mode (node)
  "Return NODE's effective HTTP dispatch mode, the symbol inline or top-level."
  (or (plist-get (clime-serve--effective-http-policy node) :dispatch) 'inline))

(defun clime-serve--validate-http-policies (node)
  "Validate effective HTTP policies across NODE's tree."
  (clime-serve--validate-http-policy node)
  (when (clime-group-p node)
    (dolist (entry (clime-group-children node))
      (clime-serve--validate-http-policies (cdr entry)))))

(cl-defstruct (clime-serve--invocation
               (:constructor clime-serve--invocation-create) (:copier nil))
  "Private HTTP staging; never part of dispatch metadata or handler context."
  request raw original-sources)

(defun clime-serve--request-input-sources (request &optional invocation)
  "Return REQUEST sources plus trusted private HTTP INVOCATION evidence."
  (delete-dups
   (append (and invocation (clime-serve--invocation-original-sources invocation))
           (mapcar #'clime-dispatch-input-source (clime-dispatch-request-inputs request))
           (mapcar (lambda (input) (plist-get input :source))
                   (and invocation (clime-serve--invocation-raw invocation))))))

(defun clime-serve--format-error-body (message fmt)
  "Render rejection MESSAGE for output format FMT."
  (if (and fmt (eq (clime-output-format-name fmt) 'json))
      (clime-json-encode `((error . ,message)))
    (concat message "\n")))

(defun clime-serve--policy-response
    (status message fmt &optional headers error-type)
  "Return an HTTP adapter policy rejection dispatch response."
  (clime-make-dispatch-response
   :outcome 'rejected
   :body (clime-serve--format-error-body message fmt)
   :format fmt
   :content-type (clime-serve--content-type-for-format fmt)
   :error-type (or error-type 'clime-serve-policy-rejected)
   :error-message message
   :adapter-data (list :http-status status :headers headers)))

(defun clime-serve--origin-allowed-p (request)
  "Return non-nil when REQUEST satisfies same-origin browser checks."
  (let* ((metadata (clime-dispatch-request-metadata request))
         (origin (plist-get metadata :origin))
         (fetch-site (plist-get metadata :sec-fetch-site))
         (server-origin (plist-get metadata :server-origin)))
    (and (not (equal origin "null"))
         (not (member fetch-site '("cross-site" "same-site")))
         (or (null origin)
             (and server-origin (string= origin server-origin)))
         (or (null fetch-site)
             (member fetch-site '("same-origin" "none"))))))

(defun clime-serve--policy-rejection (policy request fmt &optional invocation)
  "Return rejection if POLICY rejects REQUEST in FMT with private INVOCATION."
  (let* ((metadata (clime-dispatch-request-metadata request))
         (method (clime-serve--method-symbol (plist-get metadata :method)))
         (body-bytes (or (plist-get metadata :body-bytes) 0))
         (content-type (clime-serve--normalize-media-type
                        (plist-get metadata :content-type)))
         (sources (clime-serve--request-input-sources request invocation)))
    (cond
     ((and (clime-serve--policy-key-present-p policy :param-sources)
           (memq 'json-body (plist-get policy :param-sources))
           (plist-get metadata :json-error)
           (not (and (clime-serve--policy-key-present-p policy :max-body-bytes)
                     (> body-bytes (plist-get policy :max-body-bytes)))))
      ;; Oversized bodies fall through to the existing method and size checks.
      ;; In-limit malformed JSON retains its original precedence.
      (clime-serve--policy-response
       400 (plist-get metadata :json-error) fmt nil
       'clime-serve-malformed-json))
     ((and (clime-serve--policy-key-present-p policy :methods)
           (not (memq method (plist-get policy :methods))))
      (let ((allow (mapconcat #'clime-serve--method-string
                              (plist-get policy :methods) ", ")))
        (clime-serve--policy-response
         405 "Method Not Allowed" fmt (list (cons "Allow" allow))
         'clime-serve-method-not-allowed)))
     ((and (clime-serve--policy-key-present-p policy :max-body-bytes)
           (> body-bytes (plist-get policy :max-body-bytes)))
      (clime-serve--policy-response
       413 "Request Entity Too Large" fmt nil
       'clime-serve-request-too-large))
     ((and (clime-serve--policy-key-present-p policy :content-types)
           sources
           (not (member content-type
                        (mapcar #'clime-serve--normalize-media-type
                                (plist-get policy :content-types)))))
      (clime-serve--policy-response
       415 "Unsupported Media Type" fmt nil
       'clime-serve-unsupported-media-type))
     ((and (clime-serve--policy-key-present-p policy :param-sources)
           (or (cl-set-difference sources (plist-get policy :param-sources))
               (> (length sources) 1)))
      (clime-serve--policy-response
       400 "Forbidden request parameter source" fmt nil
       'clime-serve-forbidden-param-source))
     ((and (plist-get policy :same-origin)
           (not (clime-serve--origin-allowed-p request)))
      (clime-serve--policy-response
       403 "Forbidden origin" fmt nil
       'clime-serve-forbidden-origin))
     (t nil))))

;;; ─── Format Helpers ─────────────────────────────────────────────────────

(defvaralias 'clime-serve--default-json-format
  'clime-dispatch--default-json-format
  "Fallback JSON `clime-output-format' for `_api' introspection endpoints.")

(defun clime-serve--content-type-for-format (fmt)
  "Compatibility wrapper for `clime-dispatch-content-type-for-format'."
  (clime-dispatch-content-type-for-format fmt))

(defun clime-serve--extract-suffix (segments app)
  "Compatibility wrapper for `clime-dispatch-extract-suffix'."
  (clime-dispatch-extract-suffix segments app))

;;; ─── Dispatch ───────────────────────────────────────────────────────────

(defun clime-serve--legacy-request (segments params)
  "Build private HTTP staging from legacy SEGMENTS and PARAMS."
  (clime-serve--invocation-create
   :request (clime-make-dispatch-request
             :surface 'serve :adapter 'http :path segments
             :metadata (list :method 'GET :body-bytes 0))
   :raw (clime-serve--alist-inputs params 'query)))

(defun clime-serve--dispatch (app segments params &optional default-format)
  "Dispatch a legacy request to APP.
SEGMENTS is a list of URL path segments (strings).  PARAMS is an alist
of (KEY . VALUE) from query string or body.  New HTTP adapter code should
prefer `clime-serve--dispatch-request'."
  (clime-serve--dispatch-request
   app (clime-serve--legacy-request segments params) default-format))

(defun clime-serve--http-policy-rejection (node request fmt _start-time &optional invocation)
  "Check NODE and REQUEST HTTP policy in FMT using private INVOCATION."
  (clime-serve--policy-rejection
   (clime-serve--effective-http-policy node) request fmt invocation))

(defun clime-serve--input-plan (request fmt invocation)
  "Stage REQUEST from trusted INVOCATION, preserving HTTP refusal FMT."
  (clime-dispatch--input-plan-create
   :target request :raw (and invocation (clime-serve--invocation-raw invocation))
   :rejection
   (clime-make-dispatch-response
    :outcome 'rejected :body (clime-serve--format-error-body "Unknown request parameter" fmt)
    :format fmt :content-type (clime-serve--content-type-for-format fmt)
    :error '(:type clime-serve-unknown-parameter :reason unknown-parameter
                   :message "Unknown request parameter")
    :adapter-data '(:http-status 400 :headers nil))))

(defun clime-serve--dispatch-response-plist (response)
  "Convert dispatch RESPONSE to the legacy serve response plist."
  (let ((adapter-data (clime-dispatch-response-adapter-data response)))
    (list :status (clime-dispatch-response-status response)
          :body (or (clime-dispatch-response-body response) "")
          :content-type (or (clime-dispatch-response-content-type response)
                            "text/plain; charset=utf-8")
          :headers (plist-get adapter-data :headers))))

(defun clime-serve--dispatch-request (app request &optional default-format)
  "Dispatch normalized REQUEST to APP.
DEFAULT-FORMAT, when non-nil, is a `clime-output-format' to use when
no path suffix overrides the format.
Returns plist (:status N :body STRING :content-type STRING :headers ALIST).
After route and HTTP policy checks, undeclared query/form/JSON parameter
names yield HTTP 400 with a constant message, without interning input.
Only explicit server consumption removes query/form fields before this gate;
it never exempts original-source or other HTTP policy."
  (let* ((invocation (and (clime-serve--invocation-p request) request))
         (request (if invocation (clime-serve--invocation-request invocation) request)))
    (clime-serve--dispatch-response-plist
     (clime-dispatch-run-request
      app request default-format
      :policy-rejector (lambda (node target fmt start-time)
                         (clime-serve--http-policy-rejection
                          node target fmt start-time invocation))
      :input-preparer (lambda (target fmt) (clime-serve--input-plan target fmt invocation))
      :default-json-format clime-serve--default-json-format))))

;;; ─── JSON Serialization ─────────────────────────────────────────────────

(defconst clime-serve--contract-policy
  '(:surface serve :tree-mode prepared :visibility visible :value-mode declared)
  "Explicit declaration policy for HTTP introspection.")

(defconst clime-serve--detail-contract-policy
  '(:surface serve :tree-mode prepared :visibility all :value-mode declared)
  "Explicit lookup policy for HTTP command detail.

The command listing omits hidden nodes, while the established detail endpoint
allows a hidden command that remains serve-eligible to be inspected directly.")

(defun clime-serve--contract-type-name (type policy)
  "Return HTTP's legacy type name for declaration TYPE under POLICY."
  (or (apply #'clime-contract-describe-type type policy) "function"))

(defun clime-serve--option-to-alist (option policy)
  "Serialize declaration OPTION to an alist for JSON encoding."
  (let ((result `(("name" . ,(symbol-name (clime-option-name option)))
                  ("flags" . ,(vconcat (clime-option-flags option)))
                  ("type" . ,(clime-serve--contract-type-name
                               (clime-option-type option) policy))
                  ("help" . ,(or (clime-option-help option) :json-false))
                  ("required" . ,(if (clime-option-required option)
                                      t :json-false)))))
    (when-let ((default (apply #'clime-contract-safe-default option policy)))
      (push `("default" . ,default) result))
    (let ((choices (apply #'clime-contract-safe-choices option policy)))
      (when (and choices (listp choices))
        (push `("choices" . ,(vconcat choices)) result)))
    (when (clime-option-negatable option)
      (push '("negatable" . t) result))
    (when (clime-option-deprecated option)
      (push `("deprecated" . ,(let ((d (clime-option-deprecated option)))
                                 (if (stringp d) d t)))
            result))
    result))

(defun clime-serve--arg-to-alist (arg policy)
  "Serialize declaration ARG to an alist for JSON encoding."
  (let ((result `(("name" . ,(symbol-name (clime-arg-name arg)))
                  ("type" . ,(clime-serve--contract-type-name
                               (clime-arg-type arg) policy))
                  ("help" . ,(or (clime-arg-help arg) :json-false))
                  ("required" . ,(if (clime-arg-required arg)
                                      t :json-false)))))
    (when-let ((default (apply #'clime-contract-safe-default arg policy)))
      (push `("default" . ,default) result))
    (let ((choices (apply #'clime-contract-safe-choices arg policy)))
      (when (and choices (listp choices))
        (push `("choices" . ,(vconcat choices)) result)))
    result))

(defun clime-serve--node-to-alist (entry policy nodes)
  "Render contract ENTRY from NODES as HTTP command metadata."
  (let* ((node (car entry))
         (is-group (clime-branch-p node))
         (result `(("name" . ,(clime-node-name node))
                   ("type" . ,(if is-group "group" "command"))
                   ("help" . ,(or (clime-node-help node) :json-false)))))
    ;; Aliases
    (when (clime-node-aliases node)
      (push `("aliases" . ,(vconcat (clime-node-aliases node))) result))
    ;; Projection policy has already removed hidden options.
    (let ((opts (apply #'clime-contract-options node policy)))
      (when opts
        (push `("options" . ,(vconcat
                               (mapcar (lambda (option)
                                         (clime-serve--option-to-alist option policy))
                                       opts)))
              result)))
    ;; Args
    (when (clime-node-args node)
      (push `("args" . ,(vconcat
                          (mapcar (lambda (arg)
                                    (clime-serve--arg-to-alist arg policy))
                                  (clime-node-args node))))
            result))
    ;; Surface and node visibility are also contract policy decisions.  The
    ;; hidden guard additionally preserves the legacy detail rendering rule:
    ;; a hidden node may be fetched directly, but its hidden descendants stay
    ;; omitted from that node's rendered children.
    (let ((children (and is-group
                         (delq nil (mapcar (lambda (child)
                                             (and (not (clime-node-hidden (cdr child)))
                                                  (assq (cdr child) nodes)))
                                           (clime-group-children node))))))
      (when children
        (push `("children" . ,(vconcat
                                (mapcar (lambda (child)
                                          (clime-serve--node-to-alist
                                           child policy nodes))
                                        children)))
              result)))
    ;; Deprecated
    (when (clime-node-deprecated node)
      (push `("deprecated" . ,(let ((d (clime-node-deprecated node)))
                                 (if (stringp d) d t)))
            result))
    ;; Examples
    (when (clime-node-examples node)
      (push `("examples" . ,(vconcat
                              (mapcar (lambda (ex)
                                        (if (consp ex)
                                            `(("invocation" . ,(car ex))
                                              ("description" . ,(cdr ex)))
                                          `(("invocation" . ,ex))))
                                      (clime-node-examples node))))
            result))
    result))

(defun clime-serve--command-contract (app)
  "Return APP's prepared, visible HTTP node traversal."
  (apply #'clime-contract-nodes app clime-serve--contract-policy))

;;; ─── API Handlers ──────────────────────────────────────────────────────

(defun clime-serve--routes-handler (ctx)
  "Handle CTX for /_routes as a plain text route listing."
  (let* ((app (clime-context-app ctx))
         (items (clime-serve--command-contract app)))
    (princ (string-join
            (mapcar
             (lambda (entry)
               (let ((command (car entry)))
                 (format "/%s  %s"
                         (string-join (cdr entry) "/")
                         (or (clime-node-help command) ""))))
             (cl-remove-if-not (lambda (entry)
                                 (and (clime-command-p (car entry))
                                      (clime-node-handler (car entry))))
                               items))
            "\n"))
    nil))

(defun clime-serve--api-meta-handler (ctx)
  "Handle CTX for /_api/meta as app metadata."
  (let ((app (clime-context-app ctx)))
    (clime-out `(("name" . ,(clime-node-name app))
                 ("version" . ,(or (clime-app-version app) :json-false))
                 ("help" . ,(or (clime-node-help app) :json-false))))))

(defun clime-serve--api-commands-handler (ctx)
  "Handle CTX for /_api/commands as full tree or single command detail."
  (let* ((app (clime-context-app ctx))
         (path-segs (clime-ctx-get ctx 'path)))
    (if path-segs
        (let ((detail-nodes (apply #'clime-contract-nodes app
                                   clime-serve--detail-contract-policy)))
          (if-let* ((found (apply #'clime-contract-find app path-segs
                                  clime-serve--detail-contract-policy))
                    (entry (cl-find (cdr found) detail-nodes
                                    :key #'cdr :test #'equal)))
              (clime-out (clime-serve--node-to-alist entry
                                                      clime-serve--contract-policy
                                                      detail-nodes))
            (signal 'clime-not-found
                    (list (format "Unknown command path: %s"
                                  (string-join path-segs "/"))))))
      (let* ((nodes (clime-serve--command-contract app))
             (children (delq nil (mapcar (lambda (entry)
                                           (assq (cdr entry) nodes))
                                         (clime-group-children (caar nodes))))))
        (clime-out `(("commands" . ,(vconcat
                                      (mapcar (lambda (entry)
                                                (clime-serve--node-to-alist
                                                 entry clime-serve--contract-policy
                                                 nodes))
                                              children)))))))))

;;; ─── API Command Injection ─────────────────────────────────────────────

(defun clime-serve--inject-api-commands (app)
  "Inject hidden API commands into APP's children for introspection routing.
Idempotent — does nothing if `_api' is already a child."
  (unless (assoc "_api" (clime-group-children app))
    (let* ((routes-cmd
          (clime-make-command
           :name "_routes"
           :help "Plain text route listing"
           :hidden t
           :surfaces '(serve)
           :handler #'clime-serve--routes-handler))
         (meta-cmd
          (clime-make-command
           :name "meta"
           :help "App metadata"
           :hidden t
           :surfaces '(serve)
           :handler #'clime-serve--api-meta-handler))
         (commands-cmd
          (clime-make-command
           :name "commands"
           :help "Command tree"
           :hidden t
           :surfaces '(serve)
           :args (list (clime-arg--create :name 'path :nargs :rest))
           :handler #'clime-serve--api-commands-handler))
         (api-group
          (clime-group--create
           :name "_api"
           :help "API endpoints"
           :hidden t
           :surfaces '(serve)
           ;; Auto-declare json so introspection endpoints default to JSON
           ;; even when the app registers no output formats.
           :output-formats (list clime-serve--default-json-format)
           :children (list (cons "meta" meta-cmd)
                           (cons "commands" commands-cmd)))))
    ;; Set parent refs
    (setf (clime-node-parent routes-cmd) app)
    (setf (clime-node-parent api-group) app)
    (setf (clime-node-parent meta-cmd) api-group)
    (setf (clime-node-parent commands-cmd) api-group)
    ;; Append to app children (after user commands)
    (setf (clime-group-children app)
          (append (clime-group-children app)
                  (list (cons "_routes" routes-cmd)
                        (cons "_api" api-group)))))))

;;; ─── Top-level Dispatch ────────────────────────────────────────────────

;; Handlers run inside web-server's process filter, where quitting is
;; inhibited, so a handler there must not wait on anything that refuses to
;; block under `inhibit-quit' (a Futur, for one).  A route whose effective
;; HTTP policy says `:dispatch top-level' is therefore only admitted in the
;; filter: auth, URL, route policy and the queue cap are decided inline,
;; then the request is deferred with `ws-defer' and queued under a deadline
;; frozen at admission, `:bound' seconds away.  The application's top level
;; calls `clime-serve-run-pending' or `clime-serve-loop', which runs one
;; queued request at a time; its handler may wait, and while it waits other
;; connections keep running their filters, so inline routes stay
;; answerable.  A queued request that expires, disconnects or is stopped
;; ends through `clime-serve--terminate-queued' alone.  Clime never preempts
;; a running handler: the handler reads the frozen deadline
;; (`clime-serve-request-deadline') and bounds its own wait.

(declare-function ws-defer "web-server" (request &rest args))
(declare-function ws-respond "web-server" (responder code headers body))
(declare-function ws-responder-abort "web-server" (responder))
(declare-function ws-responder-state "web-server" (responder))
(declare-function ws-process "web-server" (object))

(defconst clime-serve-pending-limit 8
  "Most top-level requests one server holds queued, besides one running.")

(cl-defstruct (clime-serve--dispatch-state
               (:constructor clime-serve--dispatch-state-create) (:copier nil))
  "Top-level dispatch queue of one server."
  (queue nil :documentation "Queued `clime-serve--entry' records, oldest first.")
  (default-format nil :documentation "The server's default output format."))

(cl-defstruct (clime-serve--entry (:constructor clime-serve--entry-create)
                                  (:copier nil))
  "One deferred top-level request, from admission to its end."
  (app nil :documentation "The app serving it.")
  (invocation nil :documentation "Private HTTP staging handed to the run.")
  (responder nil :documentation "Its `ws-responder'.")
  (deadline nil :documentation "Absolute deadline frozen at admission.")
  (timer nil :documentation "One-shot expiry timer at the deadline.")
  (format nil :documentation "Active output format of its route.")
  (segments nil :documentation "Raw request path, for events and diagnostics.")
  (state 'queued :documentation "`queued', `running' or `terminal'.")
  (closed nil :documentation "Responder close reason, once it ended after dequeue.")
  (closers nil :documentation "Close functions registered by the handler, newest first."))

(defvar clime-serve--dispatch-states nil
  "Alist of (SERVER . `clime-serve--dispatch-state') for active servers.")

(defvar clime-serve--running nil
  "The top-level entry being run, or nil.  One runs at a time, process-wide.")

(defvar clime-serve--request-entries (make-hash-table :test 'eq :weakness 'key)
  "Map from a top-level dispatch request to its entry.
A weak key is kept while the value reaches it, so a terminal entry drops
its invocation, the only path back to the request.")

(defun clime-serve--state-for (server)
  "Return SERVER's top-level dispatch state, or nil once it is stopped."
  (cdr (assq server clime-serve--dispatch-states)))

(defun clime-serve--log (format-string &rest args)
  "Log one clime-serve diagnostic built from FORMAT-STRING and ARGS."
  (apply #'message (concat "clime-serve: " format-string) args))

(defun clime-serve--entry-path (entry)
  "Return ENTRY's request path for diagnostics."
  (concat "/" (string-join (clime-serve--entry-segments entry) "/")))

(defun clime-serve--resolve-route (app request default-format)
  "Resolve normalized REQUEST to APP the way `clime-dispatch-run-request' does.
Return a plist (:node :values :format).  :node is nil when the path does not
resolve to a handler; such a request stays inline and its run produces the
canonical refusal."
  (let ((route (clime-dispatch--route-format
                app request default-format clime-serve--default-json-format))
        (node nil) (values nil))
    (condition-case nil
        (let ((walk (clime-dispatch-walk-path (clime--prepare-tree app) (car route)
                                              (clime-dispatch-request-surface request))))
          (when (clime-node-handler (plist-get walk :node))
            (setq node (plist-get walk :node)
                  values (plist-get walk :values))))
      (error nil))
    (list :node node :values values :format (cdr route))))

(defun clime-serve--queued-rejection (kind fmt &optional reason)
  "Return the rejection for a top-level request ending as KIND in FMT.
KIND is `expired', `overloaded' or `closed'; for `closed', REASON is the
responder's close reason.  The body is rendered later, by
`clime-serve--render-rejection'."
  (pcase-let ((`(,type ,status ,message)
               (pcase kind
                 ('expired '(clime-dispatch-timeout 504 "Request timed out before it ran"))
                 ('overloaded '(clime-serve-overloaded 503 "Too many pending requests"))
                 (_ `(client-closed 499 ,(format "Request ended before it ran: %s"
                                                  reason))))))
    (clime-make-dispatch-response
     :outcome 'rejected :format fmt
     :content-type (clime-serve--content-type-for-format fmt)
     :error (list :type type :reason type :message message)
     :adapter-data (list :http-status status))))

(defun clime-serve--render-rejection (response fmt)
  "Return rejection RESPONSE's body rendered in FMT, without printing it.
A format with a result-aware finalizer renders the typed rejection through
it; any other format gets `clime-serve--format-error-body'.  A rejection
can render from a timer or sentinel while a top-level handler waits, inside
that handler's dynamic extent, so the output accumulators and
`standard-output' are bound afresh: the handler's items, errors and output
are neither read, cleared nor written."
  (let ((finalize (and fmt (clime-output-format-finalize fmt))))
    (if (and finalize (clime-out--finalize-accepts-result-p finalize))
        (let ((clime-out--items nil)
              (clime-out--errors nil)
              (clime-out--active-format fmt))
          (with-output-to-string
            (clime-out--flush finalize nil response)))
      (clime-serve--format-error-body
       (clime-dispatch-response-error-message response) fmt))))

(defun clime-serve--deliver-rejection (app response fmt segments deliver abort)
  "Emit RESPONSE for APP as one rejected invocation, then deliver its reply.
FMT renders the body; SEGMENTS is the raw path.  DELIVER, when non-nil, is
called with the reply plist.  When rendering or delivery signals or exits
nonlocally, call ABORT and log one diagnostic; the rejection is emitted
once either way."
  (let ((outcome nil))
    (unwind-protect
        (condition-case err
            (progn
              (clime-dispatch-reject app response :surface 'serve :adapter 'http
                                     :path segments)
              (when deliver
                (funcall deliver
                         (list :status (clime-dispatch-response-status response)
                               :body (clime-serve--render-rejection response fmt)
                               :content-type (clime-serve--content-type-for-format fmt))))
              (setq outcome 'done))
          (error
           (setq outcome 'failed)
           (clime-serve--log "%s for /%s not delivered: %S"
                             (clime-dispatch-response-error-type response)
                             (string-join segments "/") err)))
      (unless (eq outcome 'done)
        (unless outcome
          (clime-serve--log "%s for /%s not delivered: nonlocal exit"
                            (clime-dispatch-response-error-type response)
                            (string-join segments "/")))
        (funcall abort)))))

(defun clime-serve--respond (responder result)
  "Write RESULT, a serve response plist, as RESPONDER's one reply.
Return non-nil when it was written; see `ws-respond'."
  (let ((body (or (plist-get result :body) "")))
    (ws-respond responder (plist-get result :status)
                (append (plist-get result :headers)
                        (list (cons "Content-Type"
                                    (or (plist-get result :content-type)
                                        "text/plain; charset=utf-8"))
                              (cons "Content-Length"
                                    (number-to-string (string-bytes body)))))
                body)))

(defun clime-serve--terminate-queued (state entry reason)
  "End queued ENTRY of STATE without running it; do nothing unless queued.
REASON is `expired' for its deadline, or the close reason of its responder
\(disconnected, overflow, failed, stopped).  Claim the transition, free its
slot and cancel its timer, then emit one rejection: 504 with a rendered
reply for expiry, 499 recorded only for a closed client.  Any failure to
render or write aborts the responder; nothing is emitted twice."
  (when (eq (clime-serve--entry-state entry) 'queued)
    (setf (clime-serve--entry-state entry) 'terminal
          (clime-serve--entry-invocation entry) nil
          (clime-serve--dispatch-state-queue state)
          (delq entry (clime-serve--dispatch-state-queue state)))
    (cancel-timer (clime-serve--entry-timer entry))
    (let ((responder (clime-serve--entry-responder entry))
          (fmt (clime-serve--entry-format entry)))
      (clime-serve--deliver-rejection
       (clime-serve--entry-app entry)
       (clime-serve--queued-rejection (if (eq reason 'expired) 'expired 'closed)
                                      fmt reason)
       fmt (clime-serve--entry-segments entry)
       (and (eq reason 'expired)
            (lambda (reply) (clime-serve--respond responder reply)))
       (lambda () (ws-responder-abort responder)))
      ;; A client closed while still connected (a stop) gets no reply.
      (ws-responder-abort responder))))

(defun clime-serve--call-closer (entry fun reason)
  "Call close function FUN of ENTRY with REASON, logging its errors."
  (condition-case err
      (funcall fun reason)
    (error (clime-serve--log "close callback for %s failed: %S"
                             (clime-serve--entry-path entry) err))))

(defun clime-serve--on-close (state entry reason)
  "Handle ENTRY's responder ending with REASON; it belongs to STATE.
A queued entry is terminated at once.  Afterwards the reason is recorded,
so a late reply is dropped, and every non-completed close calls the
registered close functions once."
  (if (eq (clime-serve--entry-state entry) 'queued)
      (clime-serve--terminate-queued state entry reason)
    (unless (clime-serve--entry-closed entry)
      (setf (clime-serve--entry-closed entry) reason)
      (unless (eq reason 'completed)
        (let ((closers (reverse (clime-serve--entry-closers entry))))
          (setf (clime-serve--entry-closers entry) nil)
          (dolist (fun closers)
            (clime-serve--call-closer entry fun reason)))))))

(defun clime-serve--admit (state app ws-request invocation node route)
  "Admit top-level INVOCATION for NODE into STATE, or refuse it inline.
WS-REQUEST is web-server's request, ROUTE the plist from
`clime-serve--resolve-route'.
The HTTP policy rejection and the queue cap are decided here, each as one
invocation.  Otherwise the deadline is frozen, the connection deferred and
the entry queued; nothing after `ws-defer' may signal, since web-server
would answer a handler error after deferral with its own 500."
  (let* ((process (with-no-warnings (slot-value ws-request 'process)))
         (request (clime-serve--invocation-request invocation))
         (fmt (plist-get route :format))
         (segments (clime-dispatch-request-path request))
         (rejection (clime-serve--http-policy-rejection node request fmt nil invocation)))
    (cond
     (rejection
      (clime-serve--send-response
       process
       (clime-serve--dispatch-response-plist
        (clime-dispatch-reject app rejection :surface 'serve :adapter 'http
                               :path segments))))
     ((>= (length (clime-serve--dispatch-state-queue state)) clime-serve-pending-limit)
      (clime-serve--deliver-rejection
       app (clime-serve--queued-rejection 'overloaded fmt) fmt segments
       (lambda (reply) (clime-serve--send-response process reply))
       (lambda () (when (process-live-p process) (delete-process process)))))
     (t
      (let* ((deadline (+ (float-time)
                          (plist-get (clime-serve--effective-http-policy node) :bound)))
             (timer (timer-create))
             (entry (clime-serve--entry-create
                     :app app :invocation invocation :deadline deadline
                     :timer timer :format fmt :segments segments)))
        (puthash request entry clime-serve--request-entries)
        (timer-set-time timer (seconds-to-time deadline))
        (timer-set-function timer #'clime-serve--terminate-queued
                            (list state entry 'expired))
        (setf (clime-serve--entry-responder entry)
              (ws-defer ws-request
                        :on-close (lambda (_responder reason)
                                    (clime-serve--on-close state entry reason))))
        (setf (clime-serve--dispatch-state-queue state)
              (append (clime-serve--dispatch-state-queue state) (list entry)))
        (timer-activate timer))))))

(defun clime-serve-run-pending (&optional server)
  "Run at most one queued top-level request of SERVER, or of any server.
Return non-nil when a handler ran.  Call this from the top level only: it
signals when `inhibit-quit' is non-nil (inside a process filter or timer)
or while another top-level request is running.  A request whose deadline
has passed is answered 504 instead and never runs.  The handler runs as an
ordinary dispatch and its result becomes the deferred reply; if its
connection already ended, the reply is dropped and logged.  An error or
quit escaping the run releases the request and aborts its connection."
  (when inhibit-quit
    (error "clime-serve-run-pending: called with inhibit-quit set \
\(from a process filter or timer); call it from the top level"))
  (when clime-serve--running
    (error "clime-serve-run-pending: a top-level request is already running"))
  (let* ((states (if server
                     (delq nil (list (clime-serve--state-for server)))
                   (mapcar #'cdr clime-serve--dispatch-states)))
         (state (cl-find-if #'clime-serve--dispatch-state-queue states))
         (entry (and state (car (clime-serve--dispatch-state-queue state)))))
    (cond
     ((null entry) nil)
     ;; A delayed timer never authorizes an overdue handler.
     ((>= (float-time) (clime-serve--entry-deadline entry))
      (clime-serve--terminate-queued state entry 'expired)
      nil)
     (t
      (clime-serve--run-entry state entry)
      t))))

(defun clime-serve--run-entry (state entry)
  "Dequeue ENTRY of STATE and run it, writing its result as the reply."
  (let ((responder (clime-serve--entry-responder entry))
        (replied nil))
    (cancel-timer (clime-serve--entry-timer entry))
    (setf (clime-serve--dispatch-state-queue state)
          (delq entry (clime-serve--dispatch-state-queue state))
          (clime-serve--entry-state entry) 'running
          clime-serve--running entry)
    (unwind-protect
        (let ((result (clime-serve--dispatch-request
                       (clime-serve--entry-app entry)
                       (clime-serve--entry-invocation entry)
                       (clime-serve--dispatch-state-default-format state))))
          (unless (clime-serve--respond responder result)
            (clime-serve--log "reply for %s dropped: connection %s"
                              (clime-serve--entry-path entry)
                              (ws-responder-state responder)))
          (setq replied t))
      (setf clime-serve--running nil
            (clime-serve--entry-state entry) 'terminal
            (clime-serve--entry-invocation entry) nil)
      (unless replied
        (ws-responder-abort responder)))))

(defun clime-serve-loop (server &optional idle-seconds)
  "Serve SERVER's top-level requests from the top level until it stops.
Run queued requests one at a time; when none is queued, wait up to
IDLE-SECONDS (default 0.5) for input.  Call from the top level, for
instance as a standalone server's main loop."
  (while (process-live-p (ws-process server))
    (or (clime-serve-run-pending server)
        (accept-process-output nil (or idle-seconds 0.5)))))

(defun clime-serve--ctx-entry (ctx)
  "Return the top-level entry of handler context CTX, or nil."
  (let ((request (clime-context-request ctx)))
    (and request (gethash request clime-serve--request-entries))))

(defun clime-serve-request-deadline (ctx)
  "Return the absolute deadline of top-level request CTX, frozen at admission.
The value is a `float-time' number; nil for any other request."
  ;; Only the admission record holds a deadline: request metadata can come
  ;; from a client (pipe and spool frames carry it verbatim).
  (let ((entry (clime-serve--ctx-entry ctx)))
    (and entry (clime-serve--entry-deadline entry))))

(defun clime-serve-request-remaining (ctx)
  "Return the seconds left until CTX's deadline, possibly negative.
Return nil for an inline request."
  (let ((deadline (clime-serve-request-deadline ctx)))
    (and deadline (- deadline (float-time)))))

(defun clime-serve-request-on-close (ctx fun)
  "Call FUN with the reason if top-level request CTX's connection ends early.
FUN takes one argument, the reason: disconnected, overflow, failed,
stopped or aborted.  It is called at most once, from a sentinel or timer,
so it must not wait; its errors are logged.  When the connection has
already ended early, FUN is called now.  Return non-nil when FUN was
registered or called; nil for an inline request or one already answered."
  (let ((entry (clime-serve--ctx-entry ctx)))
    (when entry
      (let ((closed (clime-serve--entry-closed entry)))
        (cond
         ((null closed) (push fun (clime-serve--entry-closers entry)) t)
         ((eq closed 'completed) nil)
         (t (clime-serve--call-closer entry fun closed) t))))))

;;; ─── Server Lifecycle ───────────────────────────────────────────────────

(defun clime-serve--resolve-format (app format)
  "Resolve FORMAT to a `clime-output-format' registered on APP, or nil.
FORMAT is nil (no default — bare routes use the app's text output), a
`clime-output-format' struct (returned as-is), or a format-name symbol
\(resolved against APP's registered output formats).  A symbol naming no
registered format signals an error."
  (cond
   ((null format) nil)
   ((clime-output-format-p format) format)
   ((symbolp format)
    (or (cl-find format (clime-app-output-formats app)
                 :key #'clime-output-format-name)
        (error "clime-serve: no output format `%s' registered on app `%s'"
               format (clime-node-name app))))
   (t (error "clime-serve: invalid :default-format %S" format))))

(defun clime-serve--unauthorized (&optional fmt)
  "Return the 401 Unauthorized response plist, rendered in output format FMT.
FMT is a `clime-output-format' struct or nil.  When FMT is the `json'
format the body is a JSON object equivalent to the error envelope
\((error . \"unauthorized\")) with Content-Type application/json; otherwise
the body is plain text.  This lets a caller obtain a structured 401 purely
through the public `:default-format' argument of `clime-serve'."
  (if (and fmt (eq (clime-output-format-name fmt) 'json))
      (list :status 401
            :body (clime-json-encode '((error . "unauthorized")))
            :content-type (clime-serve--content-type-for-format fmt))
    (list :status 401
          :body "Unauthorized\n"
          :content-type "text/plain; charset=utf-8")))

(defun clime-serve--unauthorized-response (reply fmt)
  "Return the dispatch result for unauthorized REPLY rendered in FMT."
  (clime-make-dispatch-response
   :outcome 'rejected
   :body (plist-get reply :body)
   :format fmt
   :content-type (plist-get reply :content-type)
   :error '(:type clime-serve-unauthorized :message "unauthorized")
   :adapter-data (list :http-status (plist-get reply :status))))

(defun clime-serve--auth-gate (auth request-info &optional fmt)
  "Return a 401 response plist when AUTH rejects REQUEST-INFO, else nil.
AUTH is nil (no auth required) or a predicate of one argument, the
REQUEST-INFO plist (:method :path :headers :body :segments :url-error).
:path is the raw request path, for exact raw allowlists; :segments is the
decoded path, for logical-path policy, and is nil when :url-error names
why the URL was refused.  :segments is shared with routing; read only.
When AUTH is non-nil
and the predicate returns nil the request is rejected with a 401 rendered
in output format FMT (see `clime-serve--unauthorized'); callers MUST skip
dispatch whenever this returns non-nil."
  (when (and auth (not (funcall auth request-info)))
    (clime-serve--unauthorized fmt)))

(defun clime-serve--send-response (process result)
  "Send RESULT to PROCESS as an HTTP response; return t once fully written.
RESULT is a plist (:status N :body STRING :content-type STRING :headers ALIST).

A client may close its connection before reading its reply.  Nothing is
written to a connection that is no longer live.  A transport failure while
writing, which is a `file-error' or any error that leaves PROCESS no longer
live, closes this connection only.  Either way one diagnostic is logged and
the value is nil.  Any other error is signalled again, so a programming
error keeps its existing 500 path."
  (let ((status (plist-get result :status))
        (ct (or (plist-get result :content-type)
                "text/plain; charset=utf-8"))
        (response-body (or (plist-get result :body) ""))
        (headers (plist-get result :headers)))
    (if (not (process-live-p process))
        (progn
          (clime-serve--log "response %s dropped: connection closed" status)
          nil)
      (condition-case err
          (progn
            (apply #'ws-response-header process status
                   (append headers
                           (list (cons "Content-Type" ct)
                                 (cons "Content-Length"
                                       (number-to-string
                                        (string-bytes response-body))))))
            (process-send-string process response-body)
            t)
        (error
         (unless (or (memq 'file-error (get (car err) 'error-conditions))
                     (not (process-live-p process)))
           (signal (car err) (cdr err)))
         (clime-serve--log "response %s dropped: %s"
                           status (error-message-string err))
         (when (process-live-p process)
           (delete-process process))
         nil)))))

(defun clime-serve--copy-consumed-params (names)
  "Validate and own the server's finite string list NAMES before startup."
  (let ((tail names) (seen (make-hash-table :test 'eq)) result)
    (while tail
      (unless (and (consp tail) (not (gethash tail seen)) (stringp (car tail)))
        (error "clime-serve: :consumed-params must be a proper list of strings"))
      (puthash tail t seen)
      (push (substring-no-properties (car tail)) result)
      (setq tail (cdr tail)))
    (nreverse result)))

(defun clime-serve--unconsumed-params (params consumed)
  "Return a fresh spine of PARAMS without any name in trusted CONSUMED.
Names match exactly; borrowed pairs and strings are never mutated."
  (cl-loop for pair in params unless (member (car pair) consumed) collect pair))

(cl-defun clime-serve (app &key (port clime-serve-default-port)
                           (host "127.0.0.1")
                           default-format
                           auth consumed-params)
  "Start an HTTP server for APP on PORT (default 8080) bound to HOST.
HOST defaults to 127.0.0.1 (localhost only).

DEFAULT-FORMAT, when non-nil, selects the output format for bare routes
that carry no `.<ext>' suffix.  It is a registered output-format name (a
symbol, e.g. `json') or a `clime-output-format' struct, resolved against
APP's formats via `clime-serve--resolve-format'.  Without it, bare routes
use the app's default (text) output; a `.<ext>' suffix still overrides.

AUTH, when non-nil, is a predicate called once per request BEFORE
dispatch with a request-info plist (:method :path :headers :body
:segments :url-error).  :path is the raw request path, unchanged, so an
exact raw allowlist keeps working; :segments is the path decoded once as
UTF-8, for logical-path policy.  It is the very list routing then uses,
so AUTH must treat it as read-only.  When the URL does not decode, :segments
is nil and :url-error names the reason (`malformed-escape' or
`invalid-utf8'); a request AUTH accepts then gets 400 Bad Request.
Returning nil rejects the request with 401 Unauthorized — rendered in
DEFAULT-FORMAT, so a json default yields an application/json error
envelope — and the handler is never run; a non-nil return lets the
request proceed.

A route whose effective HTTP policy sets `:dispatch top-level' (with a
`:bound' in seconds) is not run in the network filter: it is queued, and
the caller's top level runs it through `clime-serve-loop' or
`clime-serve-run-pending', so its handler may wait while other routes are
still answered.

CONSUMED-PARAMS is a trusted list of exact decoded query/form names owned
by this server, default nil.  Configure it for existing query/form AUTH
credentials, or prefer credentials in real headers such as Authorization
or X-Token.  After AUTH accepts, every configured occurrence is removed
before command inputs are staged, including names a command declares.
These names are reserved on this server's query/form surface; JSON object
members, nested data, path arguments and real headers are not consumed.
Consumption does not exempt original source or other HTTP policy: a consumed
query on a json-body-only route still gets forbidden-source HTTP 400.
Unconfigured undeclared names get HTTP 400 without interning or echoing them.
Configuration is validated and copied before startup side effects.

Returns the server process object."
  (setq consumed-params (clime-serve--copy-consumed-params consumed-params))
  (clime-serve--ensure-web-server)
  ;; Inject API commands (idempotent — skips if already present)
  (clime-serve--inject-api-commands app)
  ;; Resolve the default output format up front (errors early on a bad name).
  (let ((fmt (clime-serve--resolve-format app default-format)))
    ;; Run setup/config once at startup (mirror clime-run two-pass)
    (let* ((setup (clime-app-setup app))
           (config-factory (clime-app-config app)))
      (when (or setup config-factory)
        (let ((result (clime-parse app '() t)))
          (when setup (funcall setup app result))
          (when config-factory
            (let ((provider (funcall config-factory app result)))
              (when provider
                (setf (clime-parse-result-config-provider result) provider))))
          (clime-parse-finalize result))))
    ;; Build root handler and start server
    (clime-serve--validate-http-policies app)
    (let* ((state (clime-serve--dispatch-state-create :default-format fmt))
           (handler (clime-serve--make-handler app fmt auth host port
                                               consumed-params state))
           (server (ws-start handler port nil :host host)))
      (push (cons port server) clime-serve--servers)
      (push (cons server state) clime-serve--dispatch-states)
      (message "clime-serve: %s listening on %s:%d"
               (clime-node-name app) host port)
      server)))

(defun clime-serve--header-value (headers name)
  "Return the value of HTTP header NAME in HEADERS, or nil.
web-server gives real headers as uppercase keyword keys and query or form
parameters as string keys in the same alist.  NAME matches in any case
through that keyword form, and string keys are never read, so a query
parameter can neither supply nor shadow a header.  The first matching
header wins."
  (cdr (assq (intern (concat ":" (upcase name))) headers)))

(defun clime-serve--method-url (headers)
  "Return (METHOD . URL) extracted from web-server HEADERS."
  (let ((known '(:GET :POST :PUT :PATCH :DELETE :HEAD :OPTIONS)))
    (or (cl-some (lambda (method)
                   (when-let ((url (cdr (assoc method headers))))
                     (cons (intern (substring (symbol-name method) 1)) url)))
                 known)
        (cons nil "/"))))

(defun clime-serve--json-body-inputs (body metadata)
  "Return (INPUTS . METADATA) parsed from BODY with controlled errors.
A unibyte BODY is wire octets and is decoded as UTF-8 first, so literal
and escaped JSON text agree; octets that are not UTF-8 text make a
malformed body.  A multibyte BODY is already text.  BODY is not changed."
  (if (not (and body (not (string-empty-p body))))
      (cons nil metadata)
    (condition-case nil
        (let* ((json-object-type 'alist)
               (json-key-type 'string)
               ;; Most bodies are ASCII, which decodes to itself; skip
               ;; the per-character UTF-8 check for them.
               (text (if (or (multibyte-string-p body)
                             (not (string-match-p "[^\0-\177]" body)))
                         body
                       (clime-serve--utf8-text body)))
               (parsed (json-read-from-string text)))
          (if (listp parsed)
              (cons (clime-serve--alist-inputs parsed 'json-body) metadata)
            (cons nil (plist-put metadata :json-error
                                 "JSON body must be an object"))))
      (error
       (cons nil (plist-put metadata :json-error
                            "Malformed JSON body"))))))

(defun clime-serve--request-from-web-server
    (method segments headers body host port params &optional consumed-params)
  "Build private HTTP invocation staging from web-server request data.
SEGMENTS are the path segments `clime-serve--decode-url' decoded.  PARAMS
are (NAME . VALUE) inputs, tagged `query': the decoded URL query, then
web-server's form params, so a body value wins a collision.
CONSUMED-PARAMS is the server-owned exact-name list; remove these query/form
fields before staging, retaining only safe original source labels."
  (let* ((sources (and params '(query)))
         (params (clime-serve--unconsumed-params params consumed-params))
         (content-type (clime-serve--header-value headers "Content-Type"))
         (origin (clime-serve--header-value headers "Origin"))
         (fetch-site (clime-serve--header-value headers "Sec-Fetch-Site"))
         (metadata (list :method method
                         :content-type content-type
                         :body-bytes (if body (string-bytes body) 0)
                         :server-origin (format "http://%s:%d" host port)
                         :origin origin
                         :sec-fetch-site fetch-site))
         (json-result (clime-serve--json-body-inputs body metadata))
         (json-inputs (car json-result))
         (metadata (cdr json-result)))
    (clime-serve--invocation-create
     :request (clime-make-dispatch-request
               :surface 'serve :adapter 'http :path segments :metadata metadata)
     :raw (append (clime-serve--alist-inputs params 'query) json-inputs)
     :original-sources sources)))

(defun clime-serve--make-handler (app &optional default-format auth host port
                                       consumed-params state)
  "Build the root ws-start handler function for APP.
DEFAULT-FORMAT, when non-nil, is a `clime-output-format' used for bare
routes (no `.<ext>' suffix) and for rendering an AUTH rejection.  AUTH,
when non-nil, is a request-info predicate enforced before dispatch (see
`clime-serve'); a nil return yields a 401 and the handler is never run.
A URL the codec refuses yields a 400 after AUTH accepts, before dispatch.
CONSUMED-PARAMS is the trusted copied server configuration, applied only to
query/form command-input candidates after AUTH accepts the original request.
STATE is the server's `clime-serve--dispatch-state'; a route marked
`:dispatch top-level' is admitted into it instead of run inline.
An error raised while handling a request whose connection is no longer
live is logged and dropped.  On a live connection it propagates as before."
  (unless state
    (setq state (clime-serve--dispatch-state-create :default-format default-format)))
  (lambda (request)
    (let ((process (with-no-warnings (slot-value request 'process))))
      ;; web-server answers a handler error with a 500 written to the same
      ;; connection from its process filter.  When the client has already
      ;; gone, that write fails in the filter and ends a batch server, so
      ;; an error on a closed connection is logged and dropped here.
      (condition-case err
          (let* ((headers (with-no-warnings (slot-value request 'headers)))
                 (body    (with-no-warnings (slot-value request 'body)))
                 (method-url (clime-serve--method-url headers))
                 (method (car method-url))
                 (url (cdr method-url))
                 ;; Decode the URL once, from the raw target; a refusal waits
                 ;; until auth has had its say.
                 (decoded (clime-serve--decode-url url (ws-request-raw-query request)))
                 ;; Web-server-agnostic view handed to the auth predicate.
                 (request-info (list :method method :path url
                                     :headers headers :body body
                                     :segments (clime-serve--url-segments decoded)
                                     :url-error (clime-serve--url-error decoded)))
                 (reject (clime-serve--auth-gate auth request-info default-format)))
            (cond
             (reject
              ;; Auth failed: respond (format-aware) 401 and never dispatch.  The
              ;; decision is made before normalization, body parsing or routing;
              ;; the rejection is still one invocation.
              (clime-dispatch-reject
               app (clime-serve--unauthorized-response reject default-format)
               :surface 'serve :adapter 'http)
              (clime-serve--send-response process reject))
             ((clime-serve--url-error decoded)
              (clime-serve--send-response
               process
               (clime-serve--dispatch-response-plist
                (clime-dispatch-reject
                 app (clime-serve--malformed-url-response
                      (clime-serve--url-error decoded) default-format)
                 :surface 'serve :adapter 'http))))
             (t
              (let* (;; The decoded URL query, then web-server's form params.  The
                     ;; form list is borrowed: `append' copies only the query part.
                     (params (append (clime-serve--url-query decoded)
                                     (ws-request-form-params request)))
                     (dispatch-request
                      (clime-serve--request-from-web-server
                       method (clime-serve--url-segments decoded) headers body
                       (or host "127.0.0.1") (or port clime-serve-default-port)
                       params consumed-params))
                     (route (clime-serve--resolve-route
                             app (clime-serve--invocation-request dispatch-request)
                             default-format))
                     (node (plist-get route :node)))
                (if (and node (eq (clime-serve--dispatch-mode node) 'top-level))
                    (clime-serve--admit state app request dispatch-request node route)
                  (clime-serve--send-response
                   process
                   (clime-serve--dispatch-request app dispatch-request default-format)))))))
        (error
         (when (process-live-p process)
           (signal (car err) (cdr err)))
         (clime-serve--log "request on a closed connection dropped: %s"
                           (error-message-string err))
         nil)))))

(defun clime-serve--stop-server (server)
  "Stop SERVER, first ending its queued top-level requests as stopped.
A running request's connection then ends stopped through `ws-stop'."
  (when-let* ((state (clime-serve--state-for server)))
    (setq clime-serve--dispatch-states
          (assq-delete-all server clime-serve--dispatch-states))
    (dolist (entry (copy-sequence (clime-serve--dispatch-state-queue state)))
      (clime-serve--terminate-queued state entry 'stopped)))
  (ws-stop server))

(defun clime-serve-stop (&optional server)
  "Stop SERVER, or all clime servers if SERVER is nil."
  (if server
      (progn
        (clime-serve--stop-server server)
        (setq clime-serve--servers
              (cl-remove-if (lambda (entry) (eq (cdr entry) server))
                            clime-serve--servers)))
    ;; Stop all
    (dolist (entry clime-serve--servers)
      (clime-serve--stop-server (cdr entry)))
    (setq clime-serve--servers nil)))

(provide 'clime-serve)
;;; clime-serve.el ends here
