;;; clime-install-manifest.el --- Installed resource inventory  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cosmin Octavian

;; Author: Cosmin Octavian <cosmicz@protonmail.com>

;; SPDX-License-Identifier: MIT
;; This file is not part of GNU Emacs.

;;; Commentary:

;; `tools/clime-install' records one SHA-256 digest for every declared
;; resource in the runtime's `.clime-install-manifest'.  The public reader
;; `clime-install-resource-read' re-reads that manifest on every call and
;; returns a resource's bytes only when the digest of exactly those bytes
;; matches its single inventory record.  There is no cache and no fallback to
;; an earlier good read.
;; The optional active-entry header uses the same bounded owned-file access,
;; binds its app identity, and returns literal metadata without following it.
;;
;; The caller always supplies the runtime directory.  Nothing here consults
;; `default-directory', HOME, `load-path' or the environment to find one.
;; The `.clime-install' marker is an ownership consistency check and the
;; digests detect bytes changed after publication.  Neither authenticates the
;; choice of runtime or its publisher.  Both assume the installer's atomic
;; publication: this is not a defence against a concurrently hostile
;; filesystem, nor a filesystem transaction.
;;
;; The same path grammar decides which MODULES and RESOURCES declarations the
;; installer may copy and which relative paths the reader accepts, so the two
;; cannot drift apart.  Loading this library only defines functions; it
;; touches no files and dispatches nothing.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defconst clime-install-manifest-marker "clime-install-v1\n"
  "Exact contents of an owned runtime's `.clime-install' marker.")

(defconst clime-install-manifest-max-bytes 1048576
  "Largest `.clime-install-manifest' the reader accepts, in bytes.")

(defconst clime-install-manifest-digest-format "sha256-v1"
  "The only supported `resource-digest-format' marker value.")

(defconst clime-install-manifest-reasons
  '(invalid-argument invalid-path invalid-runtime missing-manifest
    manifest-too-large unsupported-format malformed-manifest duplicate-record
    missing-resource unlisted-resource unsafe-path resource-too-large
    digest-mismatch io-error)
  "Closed set of `:reason' values carried by `clime-install-resource-error'.")

(define-error 'clime-install-resource-error "Installed resource refused")
(define-error 'clime-install-manifest-error "Installed metadata refused")

(defun clime-install-manifest--metadata-refuse (reason &optional path)
  "Signal a metadata refusal with REASON, optional PATH and no file contents."
  (signal 'clime-install-manifest-error
          (append (list :reason reason) (and path (list :path path)))))

(defun clime-install-manifest--refuse (reason)
  "Signal `clime-install-resource-error' for REASON.
The data never carries resource or manifest bytes."
  (signal 'clime-install-resource-error (list :reason reason)))

;;;; Path grammar

(defun clime-install-manifest-valid-path-p (path)
  "Return non-nil when PATH is a valid v1 declared relative path.
A valid path is nonempty printable ASCII without whitespace or the shell
glob characters *, ?, [ and ], and has no leading slash or empty, `.' or
`..' component.  Installation metadata is whitespace-delimited, so names
containing spaces are not representable.  The runtime and prefix
directories themselves are not subject to this grammar."
  (let ((case-fold-search nil))
    (and (stringp path)
         (string-match-p "\\`[!-~]+\\'" path)
         (not (string-match-p "[][*?]" path))
         (let ((valid t))
           (dolist (part (split-string path "/") valid)
             (when (member part '("" "." ".."))
               (setq valid nil)))))))

;;;; Contained file access

(defun clime-install-manifest--literal (directory relative)
  "Return RELATIVE beneath DIRECTORY, taken literally.
Unlike `expand-file-name', a component starting with a tilde stays a file
name instead of naming a home directory."
  (concat (file-name-as-directory directory) relative))

(defun clime-install-manifest--locate (root relative unsafe missing)
  "Return the regular file RELATIVE beneath canonical directory ROOT.
Every component beneath ROOT must be a non-symlink, every parent a
directory, and the final file regular.  A symlink or a non-regular final
file signals reason UNSAFE; an absent file or parent signals MISSING."
  (let ((path root)
        (parts (split-string relative "/")))
    (while parts
      (setq path (clime-install-manifest--literal path (car parts)))
      (cond ((file-symlink-p path)
             (clime-install-manifest--refuse unsafe))
            ((cdr parts)
             (unless (file-directory-p path)
               (clime-install-manifest--refuse missing)))
            ((not (file-exists-p path))
             (clime-install-manifest--refuse missing))
            ((not (file-regular-p path))
             (clime-install-manifest--refuse unsafe)))
      (setq parts (cdr parts)))
    (unless (file-in-directory-p (file-truename path) root)
      (clime-install-manifest--refuse unsafe))
    path))

(defun clime-install-manifest--read-bytes (file limit)
  "Return at most LIMIT plus one literal bytes of FILE as a unibyte string.
Reading one byte past LIMIT lets the caller detect overflow without ever
reading the whole file.  A file access failure signals reason `io-error'."
  (condition-case nil
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally file nil 0 (1+ limit))
        (buffer-string))
    (file-error (clime-install-manifest--refuse 'io-error))))

;;;; Manifest parsing

(defun clime-install-manifest--check-format (lines)
  "Require exactly one supported digest format marker among LINES."
  (let (markers)
    (dolist (line lines)
      (when (string-prefix-p "resource-digest-format=" line)
        (push line markers)))
    (cond ((null markers) (clime-install-manifest--refuse 'unsupported-format))
          ((cdr markers) (clime-install-manifest--refuse 'duplicate-record))
          ((not (equal (car markers)
                       (concat "resource-digest-format="
                               clime-install-manifest-digest-format)))
           (clime-install-manifest--refuse 'unsupported-format)))))

(defun clime-install-manifest--parse (bytes)
  "Parse manifest BYTES into named `:digests' and `:files' hash tables.
The digest table maps each resource path to its lowercase hexadecimal
SHA-256; the file table holds every `file=' path.  Other metadata lines
remain uninterpreted data.  Every digest must be bound to exactly one
`file=' entry, compared byte for byte."
  (let ((case-fold-search nil)
        (digests (make-hash-table :test #'equal))
        (files (make-hash-table :test #'equal))
        lines)
    (unless (or (zerop (length bytes))
                (eq ?\n (aref bytes (1- (length bytes)))))
      (clime-install-manifest--refuse 'malformed-manifest))
    (setq lines (split-string bytes "\n" t))
    (clime-install-manifest--check-format lines)
    (dolist (line lines)
      (cond
       ((string-prefix-p "file=" line)
        (let ((path (substring line (length "file="))))
          (when (gethash path files)
            (clime-install-manifest--refuse 'duplicate-record))
          (puthash path t files)))
       ((string-prefix-p "resource-digest-format=" line))
       ((string-match "\\`resource-sha256=\\([0-9a-f]\\{64\\}\\) \\(.*\\)\\'" line)
        (let ((hash (match-string 1 line))
              (path (match-string 2 line)))
          (unless (clime-install-manifest-valid-path-p path)
            (clime-install-manifest--refuse 'malformed-manifest))
          (when (gethash path digests)
            (clime-install-manifest--refuse 'duplicate-record))
          (puthash path hash digests)))
       ((string-prefix-p "resource-" line)
        (clime-install-manifest--refuse 'malformed-manifest))))
    (maphash (lambda (path _hash)
               (unless (gethash path files)
                 (clime-install-manifest--refuse 'unlisted-resource)))
             digests)
    (list :digests digests :files files)))

(defun clime-install-manifest--owned-bytes (root)
  "Return bounded manifest bytes of owned canonical runtime ROOT.
The marker and manifest are each read once, within fixed bounds."
  (let* ((marker (clime-install-manifest--locate
                  root ".clime-install" 'invalid-runtime 'invalid-runtime))
         (marker-bytes (clime-install-manifest--read-bytes
                        marker (length clime-install-manifest-marker))))
    (unless (equal marker-bytes clime-install-manifest-marker)
      (clime-install-manifest--refuse 'invalid-runtime))
    (let* ((manifest (clime-install-manifest--locate
                      root ".clime-install-manifest" 'unsafe-path 'missing-manifest))
           (bytes (clime-install-manifest--read-bytes
                   manifest clime-install-manifest-max-bytes)))
      (when (> (length bytes) clime-install-manifest-max-bytes)
        (clime-install-manifest--refuse 'manifest-too-large))
      bytes)))

(defun clime-install-manifest--inventory (root)
  "Return ROOT's resource tables and exact `:manifest-sha256' receipt."
  (let ((bytes (clime-install-manifest--owned-bytes root)))
    (append (clime-install-manifest--parse bytes)
            (list :manifest-sha256 (secure-hash 'sha256 bytes)))))

;;;; Public reader

(defun clime-install-manifest--runtime-root (runtime)
  "Return the canonical directory for caller-supplied RUNTIME.
RUNTIME must be a local absolute directory name; it is never resolved
against `default-directory' or HOME."
  (unless (and (stringp runtime) (not (zerop (length runtime))))
    (clime-install-manifest--refuse 'invalid-argument))
  ;; Ask about remoteness before any other file operation, so a remote name
  ;; cannot reach its handler for anything else.
  (when (file-remote-p runtime)
    (clime-install-manifest--refuse 'invalid-runtime))
  (unless (and (file-name-absolute-p runtime)
               (not (string-prefix-p "~" runtime)))
    (clime-install-manifest--refuse 'invalid-argument))
  ;; A missing directory or a symlink cycle fails this check, before
  ;; `file-truename' could signal a generic error on the cycle.
  (unless (file-directory-p runtime)
    (clime-install-manifest--refuse 'invalid-runtime))
  (file-truename (directory-file-name runtime)))

;;;; Declared active entry

(defun clime-install-manifest--unicode-p (text)
  "Return non-nil if TEXT contains only Unicode scalar values.
Emacs preserves invalid decoded UTF-8 as raw eight-bit characters above
the Unicode range; a decode/encode round trip alone does not reject them."
  (cl-loop for code across text
           always (and (<= code #x10ffff) (not (<= #xd800 code #xdfff)))))

(defun clime-install-manifest--active-control-free-p (text)
  "Return non-nil if TEXT has no Unicode controls or line/paragraph separators."
  (cl-loop for code across text
           never (memq (get-char-code-property code 'general-category) '(Cc Zl Zp))))

(defun clime-install-manifest--active-launcher-value (value)
  "Validate optional active entry VALUE as data; nil/empty means omitted.
Accept at most 4096 UTF-8 bytes of an absolute local path, without control
characters.  This does not find, follow, or execute the declared entry."
  (unless (or (null value) (equal value ""))
    (unless (and (stringp value)
                 (clime-install-manifest--unicode-p value)
                 (clime-install-manifest--active-control-free-p value)
                 (not (file-remote-p value))
                 (file-name-absolute-p value)
                 (not (string-prefix-p "~" value))
                 (<= (length (encode-coding-string value 'utf-8-unix)) 4096))
      (clime-install-manifest--metadata-refuse 'invalid-metadata))
    value))

(defun clime-install-manifest--header-lines (bytes)
  "Decode bounded manifest BYTES strictly as UTF-8 header lines.
Only data is read.  Forms in other metadata are never evaluated."
  (let ((text (decode-coding-string bytes 'utf-8-unix)))
    (unless (and (clime-install-manifest--unicode-p text)
                 (string-suffix-p "\n" text))
      (clime-install-manifest--metadata-refuse 'invalid-metadata))
    (split-string text "\n" t)))

(defun clime-install-manifest--header-field (lines key)
  "Return the single value of KEY in LINES, or nil if absent.
Split at the first equals sign and refuse duplicate fields, even equal ones."
  (let ((prefix (concat key "=")) values)
    (dolist (line lines)
      (when (string-prefix-p prefix line)
        (push (substring line (length prefix)) values)))
    (when (cdr values)
      (clime-install-manifest--metadata-refuse 'invalid-metadata))
    (car values)))

(defun clime-install-manifest-active-launcher (runtime expected-app)
  "Read the declared active launcher from owned RUNTIME for EXPECTED-APP.
Return the literal absolute spelling, without following it or discovering
another runtime.  Resource/provenance format markers are not required for
this bounded header port.  Refuse with `clime-install-manifest-error'."
  (unless (and (stringp expected-app) (not (string-empty-p expected-app)))
    (clime-install-manifest--metadata-refuse 'invalid-argument))
  (condition-case err
      (let* ((root (clime-install-manifest--runtime-root runtime))
             (lines (let ((file-name-handler-alist nil))
                      (clime-install-manifest--header-lines
                       (clime-install-manifest--owned-bytes root))))
             (app (clime-install-manifest--header-field lines "app"))
             (entry (clime-install-manifest--header-field lines "active_launcher")))
        (unless (equal app expected-app)
          (clime-install-manifest--metadata-refuse 'app-mismatch))
        (unless entry
          (clime-install-manifest--metadata-refuse 'missing-active-launcher))
        (or (clime-install-manifest--active-launcher-value entry)
            (clime-install-manifest--metadata-refuse 'invalid-metadata)))
    (clime-install-resource-error
     (signal 'clime-install-manifest-error (cdr err)))
    (file-error (clime-install-manifest--metadata-refuse 'io-error))))

(defun clime-install-resource-read (runtime relative-path max-bytes)
  "Return verified bytes of declared resource RELATIVE-PATH in RUNTIME.
RUNTIME is the absolute directory of an owned Clime installation, supplied
by the caller.  RELATIVE-PATH uses the declaration's spelling.  MAX-BYTES
is a nonnegative integer bound; a larger resource is refused without being
read beyond MAX-BYTES plus one byte.

The value is a plist:

  (:bytes UNIBYTE-STRING :resource-sha256 HEX :manifest-sha256 HEX
   :relative-path PATH :runtime-root CANONICAL-DIRECTORY)

The returned bytes are the ones hashed; the file is not reopened.  Any
refusal signals `clime-install-resource-error' whose data is a plist with
a `:reason' from `clime-install-manifest-reasons' and no file contents."
  (unless (and (integerp max-bytes) (>= max-bytes 0))
    (clime-install-manifest--refuse 'invalid-argument))
  (unless (stringp relative-path)
    (clime-install-manifest--refuse 'invalid-argument))
  (unless (clime-install-manifest-valid-path-p relative-path)
    (clime-install-manifest--refuse 'invalid-path))
  (let* ((root (clime-install-manifest--runtime-root runtime))
         ;; Everything beneath the canonical root is a local file.
         (file-name-handler-alist nil)
         (inventory (clime-install-manifest--inventory root))
         (digest (gethash relative-path (plist-get inventory :digests))))
    (unless (and digest (gethash relative-path (plist-get inventory :files)))
      (clime-install-manifest--refuse 'unlisted-resource))
    (let* ((file (clime-install-manifest--locate
                  root relative-path 'unsafe-path 'missing-resource))
           (bytes (clime-install-manifest--read-bytes file max-bytes)))
      (when (> (length bytes) max-bytes)
        (clime-install-manifest--refuse 'resource-too-large))
      (let ((hash (secure-hash 'sha256 bytes)))
        (unless (equal hash digest)
          (clime-install-manifest--refuse 'digest-mismatch))
        (list :bytes bytes
              :resource-sha256 hash
              :manifest-sha256 (plist-get inventory :manifest-sha256)
              :relative-path relative-path
              :runtime-root root)))))

;;;; Interpreter provenance (install/verify tooling only)

(defmacro clime-install-manifest--configuration-sha256 ()
  "Expand the canonical short configuration digest computation.
Tooling queries and generated same-process guards embed this owned form;
neither a manifest nor an application supplies executable Lisp here."
  '(let ((print-escape-multibyte t) (print-escape-nonascii t)
         (print-level nil) (print-length nil))
     (secure-hash 'sha256
                  (encode-coding-string
                   (prin1-to-string (vector system-configuration system-configuration-options))
                   'utf-8-unix))))

(defun clime-install-manifest--sha256-p (value)
  "Return non-nil if VALUE is a lowercase SHA-256 digest."
  (let ((case-fold-search nil))
    (and (stringp value) (string-match-p "\\`[0-9a-f]\\{64\\}\\'" value))))

(defun clime-install-manifest--file-sha256 (file)
  "Hash all literal bytes of FILE for explicit install/verify tooling."
  (condition-case nil
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally file)
        (secure-hash 'sha256 (current-buffer)))
    (file-error (clime-install-manifest--metadata-refuse 'io-error))))

(defun clime-install-manifest--interpreter-query (program)
  "Query actual identity through PROGRAM, returning a closed data plist.
The child starts with -Q and never loads the application.  Its observation
is read as data, never evaluated.  Binary hashing stays in the parent."
  (let* ((print-length nil) (print-level nil)
         (print-escape-multibyte t) (print-escape-nonascii t)
         (expression
          `(prin1 (list :path (file-truename (expand-file-name invocation-name invocation-directory))
                        :version emacs-version
                        :configuration-sha256
                        ,(macroexpand '(clime-install-manifest--configuration-sha256)))))
         (process-environment
          (cl-remove-if
           (lambda (item) (string-match-p "\\`\\(?:EMACSLOADPATH\\|CLIME_MAIN_APP\\|CLIME_ARGV0\\)=" item))
           process-environment))
         (coding-system-for-read 'utf-8-unix)
         output)
    (with-temp-buffer
      (unless (equal 0 (condition-case nil
                           (call-process program nil '(t nil) nil "--batch" "-Q" "--eval"
                                         (prin1-to-string expression))
                         (file-error
                          (clime-install-manifest--metadata-refuse 'interpreter-missing))))
        (clime-install-manifest--metadata-refuse 'interpreter-query-failed))
      (setq output (buffer-string)))
    (when (> (string-bytes output) 16384)
      (clime-install-manifest--metadata-refuse 'invalid-metadata))
    (let* ((parsed (condition-case nil (read-from-string output)
                     ((end-of-file invalid-read-syntax)
                      (clime-install-manifest--metadata-refuse 'invalid-metadata))))
           (data (car parsed))
           (keys (and (proper-list-p data) (= 6 (length data))
                      (cl-loop for (key _value) on data by #'cddr collect key))))
      (unless (and keys (= 3 (length (delete-dups keys)))
                   (cl-every (lambda (key) (memq key '(:path :version :configuration-sha256))) keys)
                   (cl-loop for (_key value) on data by #'cddr always (stringp value))
                   (string-match-p "\\`[ \t\r\n]*\\'" (substring output (cdr parsed))))
        (clime-install-manifest--metadata-refuse 'invalid-metadata))
      data)))

(defun clime-install-interpreter-identity (command)
  "Return the actual selected Emacs identity obtained by executing COMMAND.
The named result has :path, :version, :configuration-sha256 and
:binary-sha256.  COMMAND may be an explicit path or build-tool name.
Dispatchers are resolved by observing the selected process, never by
pinning the dispatcher file.  Do not call this on ordinary launcher startup."
  (unless (and (stringp command) (not (string-empty-p command))
               (not (file-remote-p command))
               (clime-install-manifest--active-control-free-p command)
               (not (string-prefix-p "~" command)))
    (clime-install-manifest--metadata-refuse 'invalid-argument))
  (let* ((program (or (executable-find command)
                      (clime-install-manifest--metadata-refuse 'interpreter-missing)))
         (observed (clime-install-manifest--interpreter-query program))
         (path (clime-install-manifest--active-launcher-value (plist-get observed :path)))
         (version (plist-get observed :version)))
    (unless (and path (file-regular-p path) (file-executable-p path)
                 (not (string-empty-p version))
                 (clime-install-manifest--active-control-free-p version)
                 (clime-install-manifest--sha256-p (plist-get observed :configuration-sha256)))
      (clime-install-manifest--metadata-refuse 'invalid-metadata))
    (setq path (file-truename path))
    (plist-put observed :path path)
    (append observed (list :binary-sha256 (clime-install-manifest--file-sha256 path)))))

;;;; Complete v2 inventory

(defconst clime-install-manifest--v2-scalars
  '("manifest-format" "app" "entry" "feature" "entry_function" "lib_dirs"
    "pre_eval" "active_launcher" "installed_at" "source_revision" "source_tree"
    "source_status" "emacs_path" "emacs_version" "emacs_configuration_sha256"
    "emacs_binary_sha256" "content-digest-format" "resource-digest-format")
  "Closed scalar key set for the existing v2 manifest.")

(defun clime-install-manifest--source-fields-valid-p (revision tree status)
  "Check the closed source identity shape for REVISION, TREE and STATUS."
  (and (member status '("clean" "dirty" "unknown"))
       (or (and (equal revision "unknown") (equal tree "unknown")
                (equal status "unknown"))
           (and (clime-install-manifest--git-oid-p revision)
                (clime-install-manifest--git-oid-p tree)
                (= (length revision) (length tree))))))

(defun clime-install-manifest--v2-dependency (value)
  "Decode one dependency VALUE into named fields, without consulting Git."
  (let ((parts (split-string value " +" t)))
    (unless (= 5 (length parts))
      (clime-install-manifest--metadata-refuse 'invalid-metadata))
    (pcase-let ((`(,path ,revision ,tree ,status ,gitlink) parts))
      (unless (and (clime-install-manifest-valid-path-p path)
                   (clime-install-manifest--source-fields-valid-p revision tree status)
                   (or (equal gitlink "unknown") (clime-install-manifest--git-oid-p gitlink)))
        (clime-install-manifest--metadata-refuse 'invalid-metadata))
      (list :path path :revision revision :tree tree :status (intern status) :gitlink gitlink))))

(defun clime-install-manifest--v2-digest (value table)
  "Insert literal digest record VALUE into TABLE; refuse malformed/duplicate paths."
  (let ((case-fold-search nil))
    (unless (string-match "\\`\\([0-9a-f]\\{64\\}\\) \\(.*\\)\\'" value)
      (clime-install-manifest--metadata-refuse 'invalid-metadata))
    (let ((digest (match-string 1 value)) (path (match-string 2 value)))
      (unless (and (clime-install-manifest-valid-path-p path)
                   (not (equal path ".clime-install-manifest"))
                   (not (gethash path table)))
        (clime-install-manifest--metadata-refuse 'invalid-metadata))
      (puthash path digest table))))

(defun clime-install-manifest--v2-fields (fields files)
  "Validate closed scalar FIELDS and their bindings in FILES."
  (dolist (key clime-install-manifest--v2-scalars)
    (unless (or (member key '("pre_eval" "active_launcher" "installed_at"))
                (gethash key fields))
      (clime-install-manifest--metadata-refuse 'invalid-metadata)))
  (dolist (key '("app" "feature" "entry_function" "emacs_version"))
    (unless (and (not (string-empty-p (gethash key fields)))
                 (clime-install-manifest--active-control-free-p (gethash key fields)))
      (clime-install-manifest--metadata-refuse 'invalid-metadata)))
  (unless (and (clime-install-manifest-valid-path-p (gethash "entry" fields))
               (gethash (gethash "entry" fields) files)
               (gethash (concat "bin/" (gethash "app" fields)) files)
               (equal "sha256-v1" (gethash "content-digest-format" fields))
               (equal "sha256-v1" (gethash "resource-digest-format" fields))
               (clime-install-manifest--source-fields-valid-p
                (gethash "source_revision" fields) (gethash "source_tree" fields)
                (gethash "source_status" fields))
               (clime-install-manifest--sha256-p (gethash "emacs_configuration_sha256" fields))
               (clime-install-manifest--sha256-p (gethash "emacs_binary_sha256" fields)))
    (clime-install-manifest--metadata-refuse 'invalid-metadata))
  (dolist (dir (split-string (gethash "lib_dirs" fields) "[ \t]+" t))
    (unless (or (equal dir ".") (clime-install-manifest-valid-path-p dir))
      (clime-install-manifest--metadata-refuse 'invalid-metadata)))
  (unless (clime-install-manifest--active-launcher-value (gethash "emacs_path" fields))
    (clime-install-manifest--metadata-refuse 'invalid-metadata))
  (when (gethash "active_launcher" fields)
    (unless (clime-install-manifest--active-launcher-value (gethash "active_launcher" fields))
      (clime-install-manifest--metadata-refuse 'invalid-metadata))))

(defun clime-install-manifest--same-inventory (expected actual)
  "Require equal EXPECTED and ACTUAL paths, naming the first sorted difference.
Sort private copies so caller-owned inventories retain their representation."
  (let ((left (sort (copy-sequence expected) #'string<))
        (right (sort (copy-sequence actual) #'string<)))
    (while (and left right (equal (car left) (car right)))
      (setq left (cdr left) right (cdr right)))
    (when (or left right)
      (clime-install-manifest--metadata-refuse
       'inventory-mismatch
       (if (or (null right) (and left (string< (car left) (car right))))
           (car left) (car right))))))

(defun clime-install-manifest--inventory-file (root path)
  "Locate regular inventory PATH beneath ROOT, preserving its refusal context."
  (condition-case err
      (clime-install-manifest--locate root path 'unsafe-path 'inventory-mismatch)
    (clime-install-resource-error
     (clime-install-manifest--metadata-refuse (plist-get (cdr err) :reason) path))))

(defun clime-install-manifest--v2-parse (bytes)
  "Parse bounded manifest BYTES as a closed v2 record with named tables."
  (let* ((lines (clime-install-manifest--header-lines bytes))
         (format (clime-install-manifest--header-field lines "manifest-format"))
         (fields (make-hash-table :test #'equal))
         (files (make-hash-table :test #'equal))
         (content (make-hash-table :test #'equal))
         (resources (make-hash-table :test #'equal))
         (owners (make-hash-table :test #'equal))
         last-owner dependencies)
    (unless format (clime-install-manifest--metadata-refuse 'missing-provenance))
    (unless (equal format "clime-install-v2")
      (clime-install-manifest--metadata-refuse 'invalid-metadata))
    (dolist (line lines)
      (unless (string-match "\\`\\([^=]+\\)=\\(.*\\)\\'" line)
        (clime-install-manifest--metadata-refuse 'invalid-metadata))
      (let ((key (match-string 1 line)) (value (match-string 2 line)))
        (cond
         ((member key clime-install-manifest--v2-scalars)
          (when (or (gethash key fields)
                    (not (clime-install-manifest--active-control-free-p value)))
            (clime-install-manifest--metadata-refuse 'invalid-metadata))
          (puthash key value fields))
         ((equal key "file")
          (unless (and (clime-install-manifest-valid-path-p value)
                       (not (equal value ".clime-install-manifest"))
                       (not (gethash value files)))
            (clime-install-manifest--metadata-refuse 'invalid-metadata))
          (puthash value t files))
         ((equal key "content-sha256") (clime-install-manifest--v2-digest value content))
         ((equal key "resource-sha256") (clime-install-manifest--v2-digest value resources))
         ((equal key "dependency")
          (let* ((dependency (clime-install-manifest--v2-dependency value))
                 (path (plist-get dependency :path)))
            (when (or (gethash path owners) (and last-owner (not (string< last-owner path))))
              (clime-install-manifest--metadata-refuse 'invalid-metadata))
            (puthash path t owners)
            (setq last-owner path)
            (push dependency dependencies)))
         (t (clime-install-manifest--metadata-refuse 'invalid-metadata)))))
    (clime-install-manifest--v2-fields fields files)
    (clime-install-manifest--same-inventory (hash-table-keys files) (hash-table-keys content))
    (dolist (path (sort (hash-table-keys resources) #'string<))
      (unless (gethash path files)
        (clime-install-manifest--metadata-refuse 'inventory-mismatch path)))
    (list :fields fields :files files :content content :resources resources
          :dependencies (nreverse dependencies))))

(defun clime-install-manifest--physical-files (root)
  "Return every regular file below ROOT except its manifest; never follow symlinks."
  (let ((file-name-handler-alist nil) files)
    (cl-labels ((visit (directory)
                  (dolist (file (directory-files directory t nil t))
                    (unless (member (file-name-nondirectory file) '("." ".."))
                      (cond ((file-symlink-p file)
                             (clime-install-manifest--metadata-refuse 'unsafe-path
                                                                      (file-relative-name file root)))
                            ((file-directory-p file) (visit file))
                            ((not (file-regular-p file))
                             (clime-install-manifest--metadata-refuse 'unsafe-path
                                                                      (file-relative-name file root)))
                            ((not (equal file (expand-file-name ".clime-install-manifest" root)))
                             (push (file-relative-name file root) files)))))))
      (visit root))
    (sort files #'string<)))

(defun clime-install-manifest--verify-interpreter (root fields)
  "Verify FIELDS' pinned interpreter for ROOT; return its actual named identity."
  (let* ((path (gethash "emacs_path" fields))
         (manifest (expand-file-name ".clime-install-manifest" root)))
    (unless (and (file-regular-p path) (file-executable-p path))
      (clime-install-manifest--metadata-refuse 'interpreter-missing path))
    (unless (and (time-equal-p (file-attribute-modification-time (file-attributes path))
                              (file-attribute-modification-time (file-attributes manifest)))
                 (equal (gethash "emacs_binary_sha256" fields)
                        (clime-install-manifest--file-sha256 path)))
      (clime-install-manifest--metadata-refuse 'interpreter-replaced path))
    ;; Hash before querying so an ordinary replaced program is never executed.
    ;; The collector hashes again after its observation, detecting replacement
    ;; during that query under the same trusted publication assumptions.
    (let ((actual (clime-install-interpreter-identity path)))
      (unless (and (equal path (plist-get actual :path))
                   (equal (gethash "emacs_version" fields) (plist-get actual :version))
                   (equal (gethash "emacs_configuration_sha256" fields)
                          (plist-get actual :configuration-sha256)))
        (clime-install-manifest--metadata-refuse 'interpreter-drift path))
      (unless (equal (gethash "emacs_binary_sha256" fields) (plist-get actual :binary-sha256))
        (clime-install-manifest--metadata-refuse 'interpreter-replaced path))
      actual)))

(defun clime-install-manifest-verify (runtime)
  "Verify the complete owned v2 RUNTIME and return a named integrity receipt.
Metadata shape precedes exact file inventory/content and interpreter checks.
Verification never discovers source checkouts or evaluates manifest text.
Hashing and the tooling query are explicit verification work, not startup."
  (condition-case err
      (let* ((root (clime-install-manifest--runtime-root runtime))
             (bytes (let ((file-name-handler-alist nil))
                      (clime-install-manifest--owned-bytes root)))
             (inventory (clime-install-manifest--v2-parse bytes))
             (fields (plist-get inventory :fields))
             (paths (sort (hash-table-keys (plist-get inventory :files)) #'string<)))
        (clime-install-manifest--same-inventory paths (clime-install-manifest--physical-files root))
        (dolist (path paths)
          (let* ((file (clime-install-manifest--inventory-file root path))
                 ;; Ownership already read and compared these exact marker
                 ;; bytes within its fixed bound; do not reopen it unbounded.
                 (actual (if (equal path ".clime-install")
                             (secure-hash 'sha256 clime-install-manifest-marker)
                           (clime-install-manifest--file-sha256 file)))
                 (resource (gethash path (plist-get inventory :resources))))
            (unless (and (equal actual (gethash path (plist-get inventory :content)))
                         (or (null resource) (equal actual resource)))
              (clime-install-manifest--metadata-refuse 'content-mismatch path))))
        (list :runtime-root root :manifest-sha256 (secure-hash 'sha256 bytes)
              :source (list :revision (gethash "source_revision" fields)
                            :tree (gethash "source_tree" fields)
                            :status (intern (gethash "source_status" fields)))
              :interpreter (clime-install-manifest--verify-interpreter root fields)
              :content-count (length paths)))
    (clime-install-resource-error (signal 'clime-install-manifest-error (cdr err)))
    (file-error (clime-install-manifest--metadata-refuse 'io-error))))

;;;; Source provenance (install/verify tooling only)

(defun clime-install-manifest--git (directory &rest arguments)
  "Return successful Git stdout for ARGUMENTS in DIRECTORY, else nil.
Queries cannot inherit Git routing/configuration variables or user hooks.
An empty successful result is distinct from an unavailable query."
  (when-let ((program (executable-find "git")))
    (let ((default-directory (file-name-as-directory directory))
          (process-environment
           '("HOME=/dev/null" "PATH=/usr/bin:/bin:/usr/sbin:/sbin"
             "LANG=en_US.UTF-8" "LC_ALL=en_US.UTF-8"
             "GIT_CONFIG_GLOBAL=/dev/null" "GIT_CONFIG_NOSYSTEM=1" "GIT_OPTIONAL_LOCKS=0"))
          (coding-system-for-read 'utf-8-unix))
      (condition-case nil
          (with-temp-buffer
            (when (equal 0 (apply #'call-process program nil '(t nil) nil
                                 "--literal-pathspecs" "-c" "core.hooksPath=/dev/null"
                                 "-c" "core.fsmonitor=false" "-c" "core.untrackedCache=false"
                                 arguments))
              (string-trim-right (buffer-string) "[\r\n]+")))
        (file-error nil)))))

(defun clime-install-manifest--git-owner (directory source)
  "Verify DIRECTORY's own Git work-tree root, bounded by SOURCE.
The Git directory may legitimately live outside that work-tree, as for
submodules and linked worktrees.  An ancestor outside SOURCE is ignored."
  (let ((marker (expand-file-name ".git" directory)))
    (when (or (file-exists-p marker) (file-symlink-p marker))
      (let ((top (clime-install-manifest--git directory "rev-parse" "--show-toplevel")))
        (when (and top (file-name-absolute-p top) (not (file-remote-p top))
                   (file-directory-p top))
          (let ((owner (file-truename (directory-file-name top))))
            (when (and (or (equal owner source) (file-in-directory-p owner source))
                       (equal owner (directory-file-name directory)))
              owner)))))))

(defun clime-install-manifest--git-oid-p (value)
  "Return non-nil for a lowercase SHA-1 or SHA-256 Git object ID VALUE."
  (let ((case-fold-search nil))
    (and (stringp value)
         (string-match-p "\\`\\(?:[0-9a-f]\\{40\\}\\|[0-9a-f]\\{64\\}\\)\\'" value))))

(defun clime-install-manifest--source-status (owner paths)
  "Return OWNER's clean/dirty/unknown status, scoped to explicit PATHS."
  (if (null paths) 'clean
    ;; Status hides ignored untracked inputs.  Batch the index query per
    ;; owner; NUL names preserve the declaration's literal spelling.
    (let* ((indexed (apply #'clime-install-manifest--git owner "ls-files" "-z" "--" paths))
           (tracked (and indexed (split-string indexed "\0" t)))
           (changes (apply #'clime-install-manifest--git owner "status" "--porcelain=v1"
                           "--untracked-files=all" "--ignore-submodules=all" "--" paths)))
      (cond ((null indexed) 'unknown)
            ((cl-some (lambda (path) (not (member path tracked))) paths) 'dirty)
            ((null changes) 'unknown)
            ((string-empty-p changes) 'clean)
            (t 'dirty)))))

(defun clime-install-manifest--repo-identity (owner paths)
  "Return OWNER's actual HEAD identity and declared PATHS status."
  (let ((revision (clime-install-manifest--git owner "rev-parse" "HEAD"))
        (tree (clime-install-manifest--git owner "rev-parse" "HEAD^{tree}")))
    (if (and (clime-install-manifest--git-oid-p revision)
             (clime-install-manifest--git-oid-p tree))
        (list :revision revision :tree tree
              :status (clime-install-manifest--source-status owner paths))
      (list :revision "unknown" :tree "unknown" :status 'unknown))))

(defun clime-install-manifest--source-owner (directory source)
  "Find DIRECTORY's nearest owner marker by walking only up to SOURCE.
A stale .git file still establishes a boundary: failed Git queries at that
boundary yield unknown metadata, never another repository's identity."
  (let ((owner (directory-file-name directory)) found)
    (while (and (not found) (not (equal owner source)))
      (let ((marker (expand-file-name ".git" owner)))
        (if (or (file-exists-p marker) (file-symlink-p marker))
            (setq found owner)
          (setq owner (directory-file-name (file-name-directory owner))))))
    (or found source)))

(defun clime-install-manifest--source-nodes (source paths)
  "Group declared PATHS by their selected work-tree owners beneath SOURCE.
Include intermediate owner repositories: their gitlinks select transitive
dependencies even when none of their own files are declared."
  (let ((nodes (make-hash-table :test #'equal))
        (owners (make-hash-table :test #'equal)))
    (puthash source (list :owner source :paths nil :parent nil :children nil :git-root-p nil
                          :identity nil :gitlink nil) nodes)
    (dolist (path paths)
      (let* ((file (clime-install-manifest--literal source path))
             (directory (directory-file-name (file-name-directory file)))
             (owner (or (gethash directory owners)
                        (let ((found (clime-install-manifest--source-owner directory source)))
                          (puthash directory found owners) found)))
             (selected owner))
        (while (not (gethash owner nodes))
          (let ((parent (clime-install-manifest--source-owner
                         (file-name-directory owner) source)))
            (puthash owner (list :owner owner :paths nil :parent parent :children nil :git-root-p nil
                                 :identity nil :gitlink nil) nodes)
            (setq owner parent)))
        (let ((node (gethash selected nodes)))
          (plist-put node :paths
                     (cons (file-relative-name file selected) (plist-get node :paths))))))
    (maphash (lambda (_ node)
               (when-let ((parent (gethash (plist-get node :parent) nodes)))
                 (plist-put parent :children (cons node (plist-get parent :children)))))
             nodes)
    nodes))

(defun clime-install-manifest--dependency-relation (parent child)
  "Record CHILD's gitlink from its immediate PARENT node; return relation status."
  (let* ((directory (plist-get parent :owner))
         (path (file-relative-name (plist-get child :owner) directory))
         (record (and (plist-get parent :git-root-p)
                      (clime-install-manifest--git directory "ls-tree" "HEAD" "--" path)))
         (revision (plist-get (plist-get child :identity) :revision))
         (gitlink (and record
                       (string-match "\\`160000 commit \\([0-9a-f]+\\)\t" record)
                       (match-string 1 record))))
    (unless (clime-install-manifest--git-oid-p gitlink) (setq gitlink "unknown"))
    (plist-put child :gitlink gitlink)
    (cond ((null record) 'unknown)
          ((equal gitlink "unknown") 'dirty)
          ((not (clime-install-manifest--git-oid-p revision)) 'unknown)
          ((equal revision gitlink) 'clean)
          (t 'dirty))))

(defun clime-install-manifest--merge-source-status (first second)
  "Combine FIRST and SECOND states without turning uncertainty into clean."
  (cond ((memq 'dirty (list first second)) 'dirty)
        ((memq 'unknown (list first second)) 'unknown)
        (t 'clean)))

(defun clime-install-manifest--source-identity (source paths)
  "Return SOURCE's selected identity and named dependency records for PATHS.
Record actual owner HEADs separately from immediate parent gitlinks.  Dirt
propagates through selected owners only; unrelated files are excluded."
  (condition-case err
      (let* ((root (clime-install-manifest--runtime-root source))
             (_ (clime-install-manifest--check-declarations root paths))
             (nodes (clime-install-manifest--source-nodes root paths))
             (ordered (sort (hash-table-keys nodes)
                            (lambda (a b) (> (length a) (length b))))))
        (dolist (owner ordered)
          (let* ((node (gethash owner nodes))
                 (git-root-p (equal owner (clime-install-manifest--git-owner owner root)))
                 (identity (if git-root-p
                               (clime-install-manifest--repo-identity owner (plist-get node :paths))
                             (list :revision "unknown" :tree "unknown" :status 'unknown)))
                 (status (plist-get identity :status)))
            (plist-put node :git-root-p git-root-p)
            (dolist (child (plist-get node :children))
              (setq status
                    (clime-install-manifest--merge-source-status
                     status (clime-install-manifest--merge-source-status
                             (plist-get (plist-get child :identity) :status)
                             (clime-install-manifest--dependency-relation node child)))))
            (unless (clime-install-manifest--git-oid-p (plist-get identity :revision))
              (setq status 'unknown))
            (plist-put identity :status status)
            (plist-put node :identity identity)))
        (append (plist-get (gethash root nodes) :identity)
                (list :dependencies
                      (mapcar (lambda (owner)
                                (let ((node (gethash owner nodes)))
                                  (append (list :path (file-relative-name owner root)
                                                :gitlink (plist-get node :gitlink))
                                          (plist-get node :identity))))
                              (sort (delete root (hash-table-keys nodes)) #'string<)))))
    (clime-install-resource-error (signal 'clime-install-manifest-error (cdr err)))
    (file-error (clime-install-manifest--metadata-refuse 'io-error))))

;;;; Installer entry points
;;
;; `tools/clime-install' runs these in a batch Emacs loaded from its trusted
;; Clime root.  Path lists arrive newline-separated: the shell has already
;; split the whitespace-delimited declarations, so no name contains one.

(defun clime-install-manifest--check-declarations (directory paths)
  "Refuse any declared PATHS that cannot be copied safely from DIRECTORY.
Each path must satisfy `clime-install-manifest-valid-path-p' and name a
regular file reached without symlinks beneath DIRECTORY."
  (let ((root (file-truename (directory-file-name directory))))
    (dolist (path paths)
      (unless (clime-install-manifest-valid-path-p path)
        (signal 'clime-install-resource-error (list :reason 'invalid-path :path path)))
      (condition-case err
          (clime-install-manifest--locate root path 'unsafe-path 'missing-declared-file)
        (clime-install-resource-error
         (signal 'clime-install-resource-error
                 (list :reason (plist-get (cdr err) :reason) :path path)))))))

(defun clime-install-manifest--scalar-record (key value)
  "Serialize owned KEY and literal scalar VALUE without record separators."
  (unless (and (stringp value) (clime-install-manifest--active-control-free-p value))
    (clime-install-manifest--metadata-refuse 'invalid-metadata))
  (concat key "=" value "\n"))

(defun clime-install-manifest--interpreter-record (identity)
  "Serialize the single observed compiler IDENTITY as literal scalar records."
  (mapconcat (lambda (field)
               (clime-install-manifest--scalar-record (car field) (plist-get identity (cdr field))))
             '(("emacs_path" . :path) ("emacs_version" . :version)
               ("emacs_configuration_sha256" . :configuration-sha256)
               ("emacs_binary_sha256" . :binary-sha256)) ""))

(defun clime-install-manifest--record (stage resources paths interpreter)
  "Write STAGE's complete v2 inventory for RESOURCES and declared source PATHS.
INTERPRETER is the one observed compiler record, passed as data by the helper.
Hash final staged bytes after compilation, never the original source bytes."
  (let* ((root (clime-install-manifest--runtime-root stage))
         ;; Emacs abbreviates this installer-owned cwd under HOME at startup.
         (source (clime-install-manifest--source-identity
                  (expand-file-name default-directory) paths))
         (active (clime-install-manifest--active-launcher-value
                  (getenv "INSTALL_ACTIVE_LAUNCHER")))
         (pre-eval (getenv "INSTALL_PRE_EVAL"))
         (text (concat "manifest-format=clime-install-v2\n" interpreter "\n")))
    (dolist (field '(("app" . "APP") ("entry" . "ENTRY") ("feature" . "FEATURE")
                     ("entry_function" . "ENTRY_FUNCTION") ("lib_dirs" . "LIB_DIRS")))
      (setq text (concat text (clime-install-manifest--scalar-record
                               (car field) (or (getenv (cdr field)) "")))))
    (when (and pre-eval (not (string-empty-p pre-eval)))
      (setq text (concat text (clime-install-manifest--scalar-record "pre_eval" pre-eval))))
    (when active
      (setq text (concat text (clime-install-manifest--scalar-record "active_launcher" active))))
    (dolist (field '(("source_revision" . :revision) ("source_tree" . :tree)))
      (setq text (concat text (clime-install-manifest--scalar-record
                               (car field) (plist-get source (cdr field))))))
    (setq text (concat text "source_status=" (symbol-name (plist-get source :status))
                       "\ncontent-digest-format=sha256-v1\nresource-digest-format=sha256-v1\n"))
    (dolist (dependency (plist-get source :dependencies))
      (setq text (concat text "dependency=" (plist-get dependency :path) " "
                         (plist-get dependency :revision) " " (plist-get dependency :tree) " "
                         (symbol-name (plist-get dependency :status)) " "
                         (plist-get dependency :gitlink) "\n")))
    (dolist (path (clime-install-manifest--physical-files root))
      (let ((digest (clime-install-manifest--file-sha256
                     (clime-install-manifest--inventory-file root path))))
        (setq text (concat text "file=" path "\ncontent-sha256=" digest " " path "\n"))
        (when (member path resources)
          (setq text (concat text "resource-sha256=" digest " " path "\n")))))
    (let ((bytes (encode-coding-string text 'utf-8-unix))
          (coding-system-for-write 'no-conversion))
      (when (> (length bytes) clime-install-manifest-max-bytes)
        (clime-install-manifest--metadata-refuse 'manifest-too-large))
      ;; Validate exactly the wire shape the public verifier will consume.
      (clime-install-manifest--v2-parse bytes)
      (write-region bytes nil (expand-file-name ".clime-install-manifest" root) nil 'silent))))

(defun clime-install-manifest--verify (stage resources)
  "Verify every declared RESOURCES file in STAGE through the public reader.
Each read is bounded by the file's current staged size, so bytes changed
by the smoke command refuse.  The inventory must hold exactly one digest
per declared resource, and its format is checked even when RESOURCES is
empty."
  (let* ((root (file-truename (directory-file-name stage)))
         (inventory (clime-install-manifest--inventory root)))
    (unless (= (hash-table-count (plist-get inventory :digests)) (length resources))
      (clime-install-manifest--refuse 'malformed-manifest))
    (dolist (path resources)
      (condition-case err
          (clime-install-resource-read
           root path
           (or (file-attribute-size
                (file-attributes (clime-install-manifest--literal root path)))
               0))
        (clime-install-resource-error
         (signal 'clime-install-resource-error
                 (list :reason (plist-get (cdr err) :reason) :path path)))))
    (clime-install-manifest-verify root)))

(defun clime-install-manifest--batch (function &rest variables)
  "Call FUNCTION with the values of environment VARIABLES, then exit.
A variable named with suffix _PATHS is passed as a newline-separated
list.  A refusal prints the installer's REFUSE line and exits with status 2."
  (condition-case err
      (progn
        (apply function
               (mapcar (lambda (variable)
                         (let ((value (or (getenv variable) "")))
                           (cond ((string-suffix-p "_PATHS" variable)
                                  (split-string value "\n" t))
                                 ((zerop (length value))
                                  (error "clime install: missing %s" variable))
                                 (t value))))
                       variables))
        (kill-emacs 0))
    ((clime-install-resource-error clime-install-manifest-error)
     (princ (format "clime install: REFUSE reason=%s path=%s\n"
                    (plist-get (cdr err) :reason)
                    (or (plist-get (cdr err) :path) "<inventory>"))
            #'external-debugging-output)
     (kill-emacs 2))))

(defun clime-install-manifest--batch-check ()
  "Check CLIME_INSTALL_DECLARED_PATHS beneath the current directory."
  (clime-install-manifest--batch
   (lambda (paths)
     (clime-install-manifest--active-launcher-value (getenv "INSTALL_ACTIVE_LAUNCHER"))
     (clime-install-manifest--check-declarations default-directory paths))
   "CLIME_INSTALL_DECLARED_PATHS"))

(defun clime-install-manifest--batch-record ()
  "Record the final stage, source inputs and observed compiler in one manifest."
  (clime-install-manifest--batch #'clime-install-manifest--record
                                 "CLIME_INSTALL_STAGE" "CLIME_INSTALL_RESOURCE_PATHS"
                                 "CLIME_INSTALL_DECLARED_PATHS" "CLIME_INSTALL_INTERPRETER"))

(defun clime-install-manifest--batch-select-interpreter ()
  "Emit the actual configured compiler's single identity record as UTF-8 data."
  (clime-install-manifest--batch
   (lambda ()
     (let ((coding-system-for-write 'utf-8-unix))
       (princ (clime-install-manifest--interpreter-record
               (clime-install-interpreter-identity
                (file-truename (expand-file-name invocation-name invocation-directory)))))))))

(defun clime-install-manifest--batch-full-verify ()
  "Verify the installed v2 inventory, using only its recorded interpreter pin."
  (clime-install-manifest--batch #'clime-install-manifest-verify "CLIME_INSTALL_STAGE"))

(defun clime-install-manifest--batch-check-launcher-interpreter ()
  "Check that PATH's launcher command selects the observed compiler binary.
This compatibility observation is discarded; only the compiler tuple is stored."
  (clime-install-manifest--batch
   (lambda (selected)
     (unless (equal selected (plist-get (clime-install-interpreter-identity "emacs") :path))
       (clime-install-manifest--metadata-refuse 'emacs-mismatch selected)))
   "CLIME_INSTALL_SELECTED_EMACS"))

(defun clime-install-manifest--batch-verify ()
  "Verify CLIME_INSTALL_RESOURCE_PATHS in CLIME_INSTALL_STAGE."
  (clime-install-manifest--batch #'clime-install-manifest--verify
                                 "CLIME_INSTALL_STAGE" "CLIME_INSTALL_RESOURCE_PATHS"))

(provide 'clime-install-manifest)
;;; clime-install-manifest.el ends here
