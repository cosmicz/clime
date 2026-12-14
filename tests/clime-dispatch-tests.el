;;; clime-dispatch-tests.el --- Tests for transport-neutral dispatch port  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Tests for the transport-neutral dispatch request/response contract.
;; These are intentionally red until the dispatch port is implemented.

;;; Code:

(require 'ert)
(require 'clime-core)
(require 'clime-dsl)

(condition-case nil
    (require 'clime-dispatch)
  (error nil))

(defun clime-test-dispatch--require-port ()
  "Assert that the dispatch port API is present."
  (should (fboundp 'clime-make-dispatch-input))
  (should (fboundp 'clime-dispatch-input-p))
  (should (fboundp 'clime-make-dispatch-request))
  (should (fboundp 'clime-dispatch-request-p))
  (should (fboundp 'clime-make-dispatch-response))
  (should (fboundp 'clime-dispatch-response-p)))

(ert-deftest clime-test-dispatch/request-preserves-unmerged-input-provenance ()
  "A dispatch request preserves duplicate names from distinct input sources."
  (clime-test-dispatch--require-port)
  (let* ((query-input (clime-make-dispatch-input
                       :name 'id :value "from-query" :source 'query))
         (body-input (clime-make-dispatch-input
                      :name 'id :value "from-body" :source 'json-body))
         (request (clime-make-dispatch-request
                   :surface 'serve
                   :adapter 'http
                   :path '("items" "show")
                   :inputs (list query-input body-input)
                   :metadata '(:method POST :content-type "application/json")
                   :correlation-id "req-1")))
    (should (clime-dispatch-request-p request))
    (should (equal (mapcar #'clime-dispatch-input-source
                           (clime-dispatch-request-inputs request))
                   '(query json-body)))
    (should (equal (mapcar #'clime-dispatch-input-value
                           (clime-dispatch-request-inputs request))
                   '("from-query" "from-body")))))

(ert-deftest clime-test-dispatch/request-rejects-raw-adapter-objects ()
  "Raw adapter objects and raw payloads cannot cross the dispatch port."
  (clime-test-dispatch--require-port)
  (should-error
   (clime-make-dispatch-request
    :surface 'serve
    :adapter 'http
    :path '("items")
    :metadata '(:method GET :raw-request opaque-web-server-request)))
  (should-error
   (clime-make-dispatch-request
    :surface 'serve
    :adapter 'http
    :path '("items")
    :metadata '(:method POST :raw-body "{\"secret\":true}"))))

(ert-deftest clime-test-dispatch/request-rejects-arbitrary-callables ()
  "The request model cannot carry arbitrary Elisp evaluation instructions."
  (clime-test-dispatch--require-port)
  (should-error
   (clime-make-dispatch-request
    :surface 'serve
    :adapter 'pipe
    :path '("items")
    :metadata (list :eval (lambda () "do not cross"))))
  (should-error
   (clime-make-dispatch-input
    :name 'operation
    :value (lambda () "do not cross")
    :source 'envelope)))

;;; ─── Wire data is plain data ──────────────────────────────────────────
;;
;; Everything that crosses the port as :value, metadata, auth context or
;; adapter data must be plain data: conses, plain vectors, hash-tables of
;; plain data, strings without properties, numbers, non-callable symbols
;; and bool-vectors.  `read' can build hash-tables, records, char-tables
;; and propertized strings, and each could carry a callable (or forge an
;; internal struct) past a cons/vector-only walk.

(defvar clime-test-dispatch--hash-test-calls 0
  "Calls made to the custom hash-table test's functions.")

(define-hash-table-test 'clime-test-dispatch-counting
  (lambda (a b) (cl-incf clime-test-dispatch--hash-test-calls) (equal a b))
  (lambda (k) (cl-incf clime-test-dispatch--hash-test-calls) (sxhash-equal k)))

(defun clime-test-dispatch--counting-table ()
  "Return a plain-data table keyed through the counting custom test.
A custom test is a registered callback: `gethash' on it runs code."
  (let ((table (make-hash-table :test 'clime-test-dispatch-counting)))
    (puthash "k" "v" table)
    table))

(defun clime-test-dispatch--wire-cases ()
  "Return (LABEL . VALUE) pairs that must be rejected as wire data."
  (let* ((byte-code (byte-compile (lambda () "nope")))
         (by-value (make-hash-table :test #'equal))
         (by-key (make-hash-table :test #'equal))
         (circular (list 'a 'b))
         (shared (list 1 2)))
    (puthash "k" byte-code by-value)
    (puthash byte-code "v" by-key)
    (setcdr (cdr circular) circular)
    `(("callable hash-table value" . ,by-value)
      ("callable hash-table key" . ,by-key)
      ("custom hash-table test" . ,(clime-test-dispatch--counting-table))
      ("read custom hash-table test"
       . ,(car (read-from-string
                "#s(hash-table test clime-test-dispatch-counting data (\"k\" \"v\"))")))
      ("forged dispatch-input record"
       . ,(car (read-from-string "#s(clime-dispatch-input x 1 spool nil)")))
      ("record carrying callable" . ,(record 'clime-test-data byte-code))
      ("inert record" . ,(record 'clime-test-data "data"))
      ("propertized string" . ,(propertize "x" 'face 'bold))
      ("callable in text property" . ,(propertize "x" 'p byte-code))
      ("char-table" . ,(make-char-table 'clime-test))
      ("buffer" . ,(get-buffer-create " *clime-test-wire*"))
      ("marker" . ,(point-marker))
      ("circular list" . ,circular)
      ("shared container" . ,(list shared shared)))))

(defun clime-test-dispatch--port-fields ()
  "Return (LABEL . FN) pairs submitting a value through each data field."
  `((":value" . ,(lambda (v) (clime-make-dispatch-input
                              :name 'x :value v :source 'spool)))
    (":input metadata" . ,(lambda (v) (clime-make-dispatch-input
                                       :name 'x :source 'spool
                                       :metadata (list :k v))))
    (":metadata" . ,(lambda (v) (clime-make-dispatch-request
                                 :surface 'serve :adapter 'spool :path '("x")
                                 :metadata (list :k v))))
    (":auth-context" . ,(lambda (v) (clime-make-dispatch-request
                                     :surface 'serve :adapter 'spool :path '("x")
                                     :auth-context (list :k v))))
    ("response :metadata" . ,(lambda (v) (clime-make-dispatch-response
                                          :outcome 'completed
                                          :metadata (list :k v))))
    ("response :adapter-data" . ,(lambda (v) (clime-make-dispatch-response
                                              :outcome 'completed
                                              :adapter-data (list :k v))))))

(ert-deftest clime-test-dispatch/port-rejects-non-data-wire-values ()
  "Every data field rejects hash-table-, record-, string- and cycle-borne holes."
  (clime-test-dispatch--require-port)
  (dolist (case (clime-test-dispatch--wire-cases))
    (dolist (field (clime-test-dispatch--port-fields))
      (should (equal (list (car case) (car field)
                           (condition-case nil
                               (progn (funcall (cdr field) (cdr case)) 'accepted)
                             (error 'rejected)))
                     (list (car case) (car field) 'rejected))))))

(ert-deftest clime-test-dispatch/port-accepts-plain-data ()
  "Plain data of any length or depth crosses every data field."
  (clime-test-dispatch--require-port)
  (let* ((table (make-hash-table :test #'equal))
         (deep (let ((v "leaf")) (dotimes (_ 5000) (setq v (list v))) v))
         (json-like `(("name" . "Ada") ("tags" . ["a" "b"])
                      ("flag" . :json-false) ("n" . 1.5)
                      ("nested" . (("x" . nil) ("y" . t)))))
         (values `(("hash-table of plain data" . ,table)
                   ("eq hash-table" . ,(make-hash-table :test #'eq))
                   ("eql hash-table" . ,(make-hash-table :test #'eql))
                   ("bool-vector" . ,(make-bool-vector 3 t))
                   ("json-like alist" . ,json-like)
                   ("plist" . (:a "s" :b 1 :c [1 2 (3)] :d nil))
                   ("5000-element list" . ,(number-sequence 1 5000))
                   ("5000-key alist" . ,(mapcar (lambda (i) (cons (format "k%d" i) i))
                                                (number-sequence 1 5000)))
                   ("5000-deep nesting" . ,deep)
                   ;; Equal but distinct atoms are not shared containers.
                   ("repeated strings" . ("s" "s" "s")))))
    (puthash "k" (list 1 "two" [3]) table)
    (dolist (case values)
      (dolist (field (clime-test-dispatch--port-fields))
        (should (equal (list (car case) (car field)
                             (condition-case err
                                 (progn (funcall (cdr field) (cdr case)) 'accepted)
                               (error (list 'rejected (error-message-string err)))))
                       (list (car case) (car field) 'accepted)))))))

(ert-deftest clime-test-dispatch/port-still-rejects-fbound-symbols ()
  "Existing `functionp' semantics for symbols are unchanged."
  (clime-test-dispatch--require-port)
  (should-error (clime-make-dispatch-input :name 'x :value 'car :source 'spool))
  (should (clime-make-dispatch-input :name 'x :value 'plain-unbound-symbol
                                     :source 'spool)))

(ert-deftest clime-test-dispatch/port-rejects-custom-hash-test-without-calling-it ()
  "Validation rejects a custom-test table before any of its callbacks run."
  (clime-test-dispatch--require-port)
  (let ((table (clime-test-dispatch--counting-table)))
    (setq clime-test-dispatch--hash-test-calls 0)
    (should-error (clime-make-dispatch-input :name 'x :value table :source 'spool))
    (should (= clime-test-dispatch--hash-test-calls 0))))

(ert-deftest clime-test-dispatch/request-revalidates-forged-input-records ()
  "`:inputs' records are revalidated; a forged struct cannot smuggle data."
  (clime-test-dispatch--require-port)
  (let ((byte-code (byte-compile (lambda () "nope"))))
    (dolist (case `(("callable :value"
                     . ,(record 'clime-dispatch-input 'x byte-code 'spool nil))
                    ("callable :metadata"
                     . ,(record 'clime-dispatch-input 'x 1 'spool
                                (list :cb byte-code)))
                    ("non-symbol :name"
                     . ,(record 'clime-dispatch-input "x" 1 'spool nil))
                    ("non-symbol :source"
                     . ,(record 'clime-dispatch-input 'x 1 "spool" nil))
                    ("read-forged record value"
                     . ,(car (read-from-string
                              "#s(clime-dispatch-input x #s(foo 1) spool nil)")))))
      (should (clime-dispatch-input-p (cdr case)))
      (should (equal (list (car case)
                           (condition-case nil
                               (progn (clime-make-dispatch-request
                                       :surface 'serve :adapter 'spool :path '("x")
                                       :inputs (list (cdr case)))
                                      'accepted)
                             (error 'rejected)))
                     (list (car case) 'rejected))))
    ;; Genuine inputs still pass.
    (should (clime-make-dispatch-request
             :surface 'serve :adapter 'spool :path '("x")
             :inputs (list (clime-make-dispatch-input
                            :name 'x :value '(1 "two" [3]) :source 'spool))))))

(ert-deftest clime-test-dispatch/request-validates-surface-and-adapter ()
  "Surface and adapter are separate required symbols."
  (clime-test-dispatch--require-port)
  (let ((request (clime-make-dispatch-request
                  :surface 'serve
                  :adapter 'http
                  :path '("health"))))
    (should (eq (clime-dispatch-request-surface request) 'serve))
    (should (eq (clime-dispatch-request-adapter request) 'http)))
  (should-error
   (clime-make-dispatch-request :surface 'http :adapter 'serve :path '("x")))
  (should-error
   (clime-make-dispatch-request :surface 'serve :path '("x")))
  (should-error
   (clime-make-dispatch-request :adapter 'http :path '("x"))))

(ert-deftest clime-test-dispatch/request-carries-format-and-auth-context ()
  "The request record carries requested format and sanitized auth context."
  (clime-test-dispatch--require-port)
  (let ((request (clime-make-dispatch-request
                  :surface 'serve
                  :adapter 'http
                  :path '("reports" "summary")
                  :format 'json
                  :auth-context '(:principal "alice" :scheme bearer))))
    (should (eq (clime-dispatch-request-format request) 'json))
    (should (equal (clime-dispatch-request-auth-context request)
                   '(:principal "alice" :scheme bearer))))
  (should-error
   (clime-make-dispatch-request
    :surface 'serve
    :adapter 'http
    :path '("reports")
    :auth-context (list :principal "alice"
                        :callback (lambda () "do not cross")))))

(ert-deftest clime-test-dispatch/response-carries-domain-outcome-and-adapter-data ()
  "A dispatch response separates domain outcome from adapter wire metadata."
  (clime-test-dispatch--require-port)
  (let ((response (clime-make-dispatch-response
                   :outcome 'rejected
                   :error-type 'method-not-allowed
                   :error-message "Method not allowed"
                   :format 'json
                   :content-type "application/json"
                   :adapter-data '(:http-status 405
                                   :headers (("Allow" . "GET, POST"))))))
    (should (clime-dispatch-response-p response))
    (should (eq (clime-dispatch-response-outcome response) 'rejected))
    (should (equal (plist-get (clime-dispatch-response-adapter-data response)
                              :headers)
                   '(("Allow" . "GET, POST"))))))

(ert-deftest clime-test-dispatch/response-validates-outcome ()
  "Responses accept known dispatch outcomes and reject unknown ones."
  (clime-test-dispatch--require-port)
  (should (clime-dispatch-response-p
           (clime-make-dispatch-response :outcome 'completed)))
  (dolist (outcome '(not-found usage-error runtime-error rejected))
    (should (clime-dispatch-response-p
             (clime-make-dispatch-response :outcome outcome
                                           :error-message "m")))
    ;; A failure needs a typed error (or an adapter body to carry one).
    (should-error (clime-make-dispatch-response :outcome outcome)))
  (should-error
   (clime-make-dispatch-response :outcome 'http-405)))

(ert-deftest clime-test-dispatch/surface-denied-path-never-falls-through-to-arg ()
  "A known denied path returns not-found before positional route matching."
  (clime-test-dispatch--require-port)
  (let* ((parent-called nil)
         (private-called nil)
         (private (clime-make-command
                   :name "private" :surfaces '(mcp)
                   :handler (lambda (_ctx) (setq private-called t))))
         (app (clime-make-app
               :name "test" :version "1"
               :args (list (clime-make-arg :name 'value :required nil))
               :handler (lambda (_ctx) (setq parent-called t))
               :children `(("private" . ,private))))
         (request (clime-make-dispatch-request
                   :surface 'serve :adapter 'http :path '("private")))
         (response (clime-dispatch-run-request app request nil)))
    (should (eq (clime-dispatch-response-outcome response) 'not-found))
    (should-not parent-called)
    (should-not private-called)))

(eval '(clime-app clime-test--dispatch-core-app
         (clime-command ok
           (clime-arg id :optional :default "default-id" :help "ID")
           (clime-option name ("--name") :default "default" :help "Name")
           (clime-option tag ("--tag") :default "default" :help "Tag")
           (clime-handler (ctx)
             (list :id (clime-ctx-get ctx 'id)
                   :name (clime-ctx-get ctx 'name)
                   :tag (clime-ctx-get ctx 'tag))))
         (clime-command usage
           (clime-option required ("--required") :required t :help "Required")
           (clime-handler (_ctx) "unreachable"))
         (clime-command boom
           (clime-handler (_ctx) (error "dispatch boom"))))
      t)

(defun clime-test-dispatch--run-with-events (path &optional inputs)
  "Dispatch HTTP PATH with INPUTS and return (RESPONSE . EVENTS)."
  (let ((events nil))
    (setf (clime-app-on-invocation clime-test--dispatch-core-app)
          (list (lambda (event) (push event events))))
    (let ((response
           (clime-dispatch-run-request
            clime-test--dispatch-core-app
            (clime-make-dispatch-request
             :surface 'serve :adapter 'http :path path :inputs inputs)
            nil)))
      (cons response events))))

(ert-deftest clime-test-dispatch/lifecycle-correlates-starts-with-all-terminal-paths ()
  "Serve starts pair with completed, rejected, and route-miss terminals."
  (dolist (case '(("ok" nil completed)
                  ("missing" nil not-found)
                  ("ok" rejected rejected)))
    (pcase-let ((`(,path ,reject-p ,terminal-phase) case))
      (let ((events nil)
            (request (clime-make-dispatch-request
                      :surface 'serve :adapter 'http :path (list path))))
        (setf (clime-app-on-lifecycle clime-test--dispatch-core-app)
              (list (lambda (event) (push event events))))
        (clime-dispatch-run-request
         clime-test--dispatch-core-app request nil
         :policy-rejector
         (and reject-p
              (lambda (_node _request _format _start-time)
                (clime-make-dispatch-response
                 :outcome 'rejected :body "blocked"
                 :adapter-data '(:http-status 403)))))
        (setq events (nreverse events))
        (should (= 2 (length events)))
        (should (eq 'started (clime-invocation-event-phase (car events))))
        (should (eq terminal-phase
                    (clime-invocation-event-phase (cadr events))))
        (should (equal (clime-invocation-event-invocation-id (car events))
                       (clime-invocation-event-invocation-id (cadr events)))))))
  (setf (clime-app-on-lifecycle clime-test--dispatch-core-app) nil))

(ert-deftest clime-test-dispatch/lifecycle-aborts-before-worker-visible-errors ()
  "An internal dispatch fault always closes the lifecycle pair.
Normally it becomes a runtime-error result (500) closed by its terminal
event; under `debug-on-error' it escapes after an explicit `aborted' record."
  (let ((request (clime-make-dispatch-request
                  :surface 'serve :adapter 'http :path '("ok")))
        (exploding (lambda (&rest _ignored) (error "policy exploded"))))
    (unwind-protect
        (let ((events nil))
          (setf (clime-app-on-lifecycle clime-test--dispatch-core-app)
                (list (lambda (event) (push event events))))
          (let* ((debug-on-error nil)
                 (response (clime-dispatch-run-request
                            clime-test--dispatch-core-app request nil
                            :policy-rejector exploding)))
            (should (eq 'runtime-error (clime-dispatch-response-outcome response)))
            (should (= 500 (clime-dispatch-response-status response))))
          (setq events (nreverse events))
          (should (equal '(started runtime-error)
                         (mapcar #'clime-invocation-event-phase events)))
          (should (equal (clime-invocation-event-invocation-id (car events))
                         (clime-invocation-event-invocation-id (cadr events))))
          (setq events nil)
          (let ((debug-on-error t))
            (should-error
             (clime-dispatch-run-request
              clime-test--dispatch-core-app request nil
              :policy-rejector exploding)))
          (setq events (nreverse events))
          (should (equal '(started aborted)
                         (mapcar #'clime-invocation-event-phase events)))
          (should (equal (clime-invocation-event-invocation-id (car events))
                         (clime-invocation-event-invocation-id (cadr events)))))
      (setf (clime-app-on-lifecycle clime-test--dispatch-core-app) nil))))

(ert-deftest clime-test-dispatch/completed-response-fires-final-event-once ()
  "A completed dispatch fires once with result, adapter, and final status."
  (unwind-protect
      (let* ((query-input (clime-make-dispatch-input
                           :name 'tag :value "query" :source 'query))
             (body-input (clime-make-dispatch-input
                          :name 'name :value "Ada" :source 'json-body))
             (result (clime-test-dispatch--run-with-events
                      '("ok" "42") (list query-input body-input)))
             (response (car result))
             (events (cdr result)))
        (should (eq 'completed (clime-dispatch-response-outcome response)))
        (should (= 1 (length events)))
        (let ((event (car events)))
          (should (eq 'completed (clime-invocation-event-phase event)))
          (should (eq 'http (clime-invocation-event-adapter event)))
          (should (= 200 (clime-invocation-event-response-status event)))
          (let ((provided (clime-invocation-event-provided-params event)))
            (should (= 6 (length provided)))
            (should (equal "42" (plist-get provided 'id)))
            (should (equal "Ada" (plist-get provided 'name)))
            (should (equal "query" (plist-get provided 'tag))))
          (should (clime-invocation-event-returned-p event))
          (should (equal '(:id "42" :name "Ada" :tag "query")
                         (clime-invocation-event-return-value event)))))
    (setf (clime-app-on-invocation clime-test--dispatch-core-app) nil)))

(ert-deftest clime-test-dispatch/error-responses-carry-final-http-status ()
  "Usage, runtime, and not-found events carry independent final statuses."
  (unwind-protect
      (dolist (case '((("usage") usage-error 400 nil)
                      (("boom") runtime-error 500 t)
                      (("missing") not-found 404 nil)))
        (pcase-let* ((`(,path ,outcome ,status ,invoked-p) case)
                     (result (clime-test-dispatch--run-with-events path))
                     (response (car result))
                     (events (cdr result))
                     (event (car events)))
          (should (eq outcome (clime-dispatch-response-outcome response)))
          (should (= 1 (length events)))
          (should (eq 'http (clime-invocation-event-adapter event)))
          (should (= status (clime-invocation-event-response-status event)))
          (should (eq invoked-p
                      (not (null
                            (clime-invocation-event-handler-invoked-p event)))))))
    (setf (clime-app-on-invocation clime-test--dispatch-core-app) nil)))

(ert-deftest clime-test-dispatch/core-policy-rejection-fires-once ()
  "The shared dispatch core owns rejected event emission exactly once."
  (clime-test-dispatch--require-port)
  (should (fboundp 'clime-dispatch-run-request))
  (let ((events nil)
        (hook-calls 0))
    (unwind-protect
        (progn
          (setf (clime-app-on-invocation clime-test--dispatch-core-app)
                (list (lambda (ev) (push ev events))))
          (let* ((request
                  (clime-make-dispatch-request
                   :surface 'serve
                   :adapter 'http
                   :path '("ok")
                   :metadata '(:method GET)))
                 (rejector
                  (lambda (_node _request _fmt _start-time)
                    (cl-incf hook-calls)
                    (clime-make-dispatch-response
                     :outcome 'rejected
                     :body "blocked\n"
                     :content-type "text/plain; charset=utf-8"
                     :error-type 'test-policy-rejected
                     :error-message "blocked"
                     :adapter-data '(:http-status 405))))
                 (response
                  (clime-dispatch-run-request
                   clime-test--dispatch-core-app request nil
                   :policy-rejector rejector)))
            (should (= 1 hook-calls))
            (should (clime-dispatch-response-p response))
            (should (eq (clime-dispatch-response-outcome response) 'rejected))
            (should (equal (plist-get (clime-dispatch-response-adapter-data response)
                                      :http-status)
                           405))
            (should (= 1 (length events)))
            (let ((event (car events)))
              (should (eq (clime-invocation-event-phase event) 'rejected))
              (should (eq (clime-invocation-event-adapter event) 'http))
              (should (= (clime-invocation-event-response-status event) 405))
              (should (eq (clime-invocation-event-error-type event)
                          'test-policy-rejected))
              (should (equal (clime-invocation-event-error-message event)
                             "blocked")))))
      (setf (clime-app-on-invocation clime-test--dispatch-core-app) nil))))

;;; Shared admission: trusted adapter preparation never bypasses declarations.

(defvar clime-test-dispatch--admission-handled 0)
(defvar clime-test-dispatch--admission-conformed 0)
(defvar clime-test-dispatch--admission-defaulted 0)
(defvar clime-test-dispatch--admission-context nil)
(defvar clime-test-dispatch--admission-events nil)

(declare-function clime-dispatch--input-plan-create "clime-dispatch" (&rest slots))
(declare-function clime-dispatch--resolve-inputs "clime-dispatch" (node raw &optional canonical surface))
(declare-function clime-dispatch--wire-input-plan "clime-dispatch" (request format))

(defun clime-test-dispatch--admission-default ()
  "Count actual lazy default evaluation."
  (cl-incf clime-test-dispatch--admission-defaulted)
  "DEFAULT")

(defun clime-test-dispatch--admission-app (&optional name)
  "Build an app declaring NAME, ancestor, arg, payload and promoted options."
  (clime-make-app
   :name "admission" :version "1"
   :options (list (clime-make-option :name 'ancestor :flags '("--ancestor")))
   :on-invocation (list (lambda (event) (push event clime-test-dispatch--admission-events)))
   :children
   (list
    (cons "run"
          (clime-make-command
           :name "run"
           :args (list (clime-make-arg :name 'arg :required nil))
           :options (list (clime-make-option
                           :name (or name 'name) :flags '("--name")
                           :default #'clime-test-dispatch--admission-default
                           :conform (lambda (value _param)
                                      (cl-incf clime-test-dispatch--admission-conformed) value))
                          (clime-make-option :name 'payload :flags '("--payload")))
           :handler (lambda (ctx)
                      (cl-incf clime-test-dispatch--admission-handled)
                      (setq clime-test-dispatch--admission-context ctx)
                      (prin1-to-string (clime-context-params ctx)))))
    (cons "promoted"
          (clime-make-group :name "promoted" :inline t
                            :options (list (clime-make-option :name 'promoted :flags '("--promoted"))))))))

(defun clime-test-dispatch--admission-send (app adapter pairs &optional metadata path)
  "Send APP ADAPTER PAIRS and METADATA on PATH; return core response and wire."
  (require 'clime-serve)
  (require 'clime-pipe)
  (require 'clime-spool)
  (let ((run (symbol-function 'clime-dispatch-run-request)) response wire)
    (cl-letf (((symbol-function 'clime-dispatch-run-request)
               (lambda (&rest args) (setq response (apply run args)))))
      (setq wire
            (if (eq adapter 'http)
                (clime-serve--dispatch
                 app (or path '("run"))
                 (mapcar (lambda (pair) (cons (if (symbolp (car pair))
                                                  (symbol-name (car pair)) (car pair)) (cdr pair))) pairs))
              (let ((frame (list (if (eq adapter 'pipe) :clime/pipe-request :clime/spool-request) 1
                                 :id "vi05" :path (or path '("run"))
                                 :inputs (mapcar (lambda (pair)
                                                   (list :name (if (symbolp (car pair)) (car pair)
                                                                 (make-symbol (car pair)))
                                                         :value (cdr pair) :source adapter)) pairs)
                                 :metadata metadata)))
                (if (eq adapter 'pipe) (clime-pipe-dispatch-frame app frame)
                  (clime-spool-dispatch-frame app frame))))))
    (list :response response :wire wire)))

(ert-deftest clime-test-dispatch/admission-atomic-unknown ()
  "Known then unknown refuses before seed, conformers, defaults or handler."
  (dolist (adapter '(pipe spool http))
    (dolist (name (list (make-symbol "vi05-private-name") 'car))
      (let ((clime-test-dispatch--admission-handled 0)
            (clime-test-dispatch--admission-conformed 0)
            (clime-test-dispatch--admission-defaulted 0)
            (clime-test-dispatch--admission-events nil)
            (seeds 0) (seed (symbol-function 'clime-dispatch-seed-inputs)))
        (cl-letf (((symbol-function 'clime-dispatch-seed-inputs)
                   (lambda (&rest args) (cl-incf seeds) (apply seed args))))
          (let* ((result (clime-test-dispatch--admission-send
                          (clime-test-dispatch--admission-app) adapter
                          (list '(name . "known") (cons name "VALUE-CANARY"))))
                 (response (plist-get result :response))
                 (wire (plist-get result :wire)))
            (should (= 400 (clime-dispatch-response-status response)))
            (should (eq 'rejected (clime-dispatch-response-outcome response)))
            (should (eq 'unknown-parameter (plist-get (clime-dispatch-response-error response) :reason)))
            (should (eq (if (eq adapter 'http) 'clime-serve-unknown-parameter
                          'clime-dispatch-unknown-parameter)
                        (clime-dispatch-response-error-type response)))
            (should (equal "Unknown request parameter" (clime-dispatch-response-error-message response)))
            (unless (eq adapter 'http)
              (should (= 400 (plist-get (cddr wire) :status)))
              (should (equal "vi05" (plist-get (cddr wire) :id))))
            (should-not (string-match-p "VALUE-CANARY\\|vi05-private-name" (prin1-to-string wire)))))
        (should (= 0 seeds))
        (should (= 0 clime-test-dispatch--admission-handled))
        (should (= 0 clime-test-dispatch--admission-conformed))
        (should (= 0 clime-test-dispatch--admission-defaulted))
        (should (= 1 (length clime-test-dispatch--admission-events)))
        (should (= 400 (clime-invocation-event-response-status
                        (car clime-test-dispatch--admission-events))))))))

(ert-deftest clime-test-dispatch/admission-declarations-and-order ()
  "Node, ancestor, positional and promoted names reach the handler in order."
  (dolist (adapter '(http pipe spool))
    (let ((clime-test-dispatch--admission-context nil))
      (let ((response (plist-get (clime-test-dispatch--admission-send
                                  (clime-test-dispatch--admission-app) adapter
                                  '((name . "first") (ancestor . "outer") (arg . "positional")
                                    (promoted . "inline") (name . "last"))) :response)))
        (should (= 200 (clime-dispatch-response-status response)))
        (dolist (pair '((name . "last") (ancestor . "outer") (arg . "positional") (promoted . "inline")))
          (should (equal (cdr pair) (clime-ctx-get clime-test-dispatch--admission-context (car pair)))))))))

(ert-deftest clime-test-dispatch/admission-owned-wire-and-canonical ()
  "Wire text resolves to owned symbols; canonical look-alikes refuse."
  (let* ((owned (make-symbol "owned")) (lookalike (make-symbol "owned"))
         (app (clime-test-dispatch--admission-app owned)))
    (dolist (adapter '(http pipe spool))
      (let ((clime-test-dispatch--admission-context nil))
        (should (= 200 (clime-dispatch-response-status
                        (plist-get (clime-test-dispatch--admission-send app adapter
                                                                        (list (cons lookalike "changed"))) :response))))
        (should (equal "changed" (clime-ctx-get clime-test-dispatch--admission-context owned)))
        (should-not (clime-ctx-get clime-test-dispatch--admission-context lookalike))))
    (let* ((input (clime-make-dispatch-input :name owned :value "canonical" :source 'query))
           (inputs (list input)) (metadata '(:http-inputs ((:name "poison" :value "secret"))))
           (request (clime-make-dispatch-request :surface 'serve :adapter 'http :path '("run")
                                                 :inputs inputs :metadata metadata)))
      (should (= 200 (clime-dispatch-response-status (clime-dispatch-run-request app request))))
      (should (eq inputs (clime-dispatch-request-inputs request)))
      (should (eq input (car (clime-dispatch-request-inputs request))))
      (should (eq metadata (clime-dispatch-request-metadata request)))
      (let ((bad (clime-make-dispatch-request
                  :surface 'serve :adapter 'http :path '("run")
                  :inputs (list (clime-make-dispatch-input :name lookalike :value "secret")))))
        (should (= 400 (clime-dispatch-response-status (clime-dispatch-run-request app bad))))))))

(ert-deftest clime-test-dispatch/admission-target-authority ()
  "A different target or RAW-less target cannot hide undeclared canonical data."
  (dolist (different '(nil t))
    (let* ((app (clime-test-dispatch--admission-app))
           (request (clime-make-dispatch-request
                     :surface 'serve :adapter 'pipe :path '("run")
                     :inputs (list (clime-make-dispatch-input :name (if different 'name 'unknown)
                                                              :value "original"))))
           (target (copy-sequence request))
           (clime-test-dispatch--admission-handled 0) (seeds 0))
      (when different
        (setf (clime-dispatch-request-inputs target)
              (list (clime-make-dispatch-input :name 'unknown :value "target"))))
      (cl-letf (((symbol-function 'clime-dispatch-seed-inputs)
                 (lambda (&rest _) (cl-incf seeds) nil)))
        (let ((response (clime-dispatch-run-request
                         app request nil :input-preparer
                         (lambda (_request _format)
                           (clime-dispatch--input-plan-create :target target)))))
          (should (= 400 (clime-dispatch-response-status response)))
          (should (eq 'unknown-parameter (plist-get (clime-dispatch-response-error response) :reason)))))
      (should (= 0 seeds))
      (should (= 0 clime-test-dispatch--admission-handled)))))

(ert-deftest clime-test-dispatch/admission-resolved-list-authority ()
  "The seeder consumes the resolver return, never the request's old list."
  (let* ((app (clime-test-dispatch--admission-app))
         (inputs (list (clime-make-dispatch-input :name 'name :value "original")))
         (request (clime-make-dispatch-request :surface 'serve :adapter 'pipe :path '("run") :inputs inputs))
         (resolved (list (clime-make-dispatch-input :name 'name :value "RESOLVED")))
         (clime-test-dispatch--admission-context nil) (calls 0))
    (cl-letf (((symbol-function 'clime-dispatch--resolve-inputs)
               (lambda (_node _raw canonical &optional _surface)
                 (cl-incf calls) (should (eq canonical inputs)) resolved)))
      (should (= 200 (clime-dispatch-response-status (clime-dispatch-run-request app request)))))
    (should (= 1 calls))
    (should (equal "RESOLVED" (clime-ctx-get clime-test-dispatch--admission-context 'name)))
    (should (eq inputs (clime-dispatch-request-inputs request)))))

(ert-deftest clime-test-dispatch/admission-once-and-policy-first ()
  "Each adapter reaches one check; policy and route refusal reach none."
  (require 'clime-serve)
  (dolist (adapter '(http pipe spool))
    (let ((resolver (symbol-function 'clime-dispatch--resolve-inputs)) (calls 0))
      (cl-letf (((symbol-function 'clime-dispatch--resolve-inputs)
                 (lambda (&rest args) (cl-incf calls) (apply resolver args))))
        (should (= 200 (clime-dispatch-response-status
                        (plist-get (clime-test-dispatch--admission-send
                                    (clime-test-dispatch--admission-app) adapter '((name . "changed"))) :response))))
        (should (= 1 calls)))))
  (let* ((app (clime-test-dispatch--admission-app))
         (request (clime-make-dispatch-request
                   :surface 'serve :adapter 'pipe :path '("run")
                   :inputs (list (clime-make-dispatch-input :name 'unknown :value "CANARY"))))
         (calls 0))
    (cl-letf (((symbol-function 'clime-dispatch--resolve-inputs)
               (lambda (&rest _) (cl-incf calls) (ert-fail "Admission preceded refusal"))))
      (let ((response (clime-dispatch-run-request
                       app request nil :policy-rejector
                       (lambda (&rest _) (clime-make-dispatch-response
                                          :outcome 'rejected :body "policy" :adapter-data '(:status 403))))))
        (should (= 403 (clime-dispatch-response-status response))))
      (setf (clime-dispatch-request-path request) '("missing"))
      (should (= 404 (clime-dispatch-response-status (clime-dispatch-run-request app request))))
      (should (= 0 calls)))))

(ert-deftest clime-test-dispatch/admission-metadata-is-not-mode ()
  "Wire metadata cannot inject names, select canonical trust or bypass policy."
  (dolist (adapter '(pipe spool))
    (let ((clime-test-dispatch--admission-context nil)
          (metadata '(:http-inputs ((:name "poison" :value "INJECTED" :source json-body))
                                   :http-input-sources (json-body) :source canonical)))
      (should (= 200 (clime-dispatch-response-status
                      (plist-get (clime-test-dispatch--admission-send
                                  (clime-test-dispatch--admission-app) adapter
                                  '((name . "actual")) metadata) :response))))
      (should (equal "actual" (clime-ctx-get clime-test-dispatch--admission-context 'name)))
      (should-not (clime-ctx-get clime-test-dispatch--admission-context 'poison))
      (should (= 400 (clime-dispatch-response-status
                      (plist-get (clime-test-dispatch--admission-send
                                  (clime-test-dispatch--admission-app) adapter
                                  '((name . "actual") (unknown . "CANARY")) metadata) :response)))))))

(ert-deftest clime-test-dispatch/admission-wire-ownership-and-payload ()
  "Wire preparation owns new records but borrows untouched provenance and data."
  (dolist (adapter '(pipe spool))
    (let* ((payload '(("dynamic" . ["nested"])))
           (input (clime-make-dispatch-input :name 'payload :value payload :source 'user
                                             :metadata '(:tag "borrowed")))
           (inputs (list input)) (metadata '(:session "borrowed"))
           (request (clime-make-dispatch-request :surface 'serve :adapter adapter :path '("run")
                                                 :inputs inputs :metadata metadata))
           (clime-test-dispatch--admission-context nil)
           (response (clime-dispatch-run-request
                      (clime-test-dispatch--admission-app) request nil
                      :input-preparer #'clime-dispatch--wire-input-plan)))
      (should (= 200 (clime-dispatch-response-status response)))
      (should (equal payload (clime-ctx-get clime-test-dispatch--admission-context 'payload)))
      (should (eq inputs (clime-dispatch-request-inputs request)))
      (should (eq metadata (clime-dispatch-request-metadata request)))
      (should (eq input (car (clime-dispatch-request-inputs request))))
      (let* ((owned (clime-context-request clime-test-dispatch--admission-context))
             (actual (car (clime-dispatch-request-inputs owned))))
        (should-not (eq owned request))
        (should-not (eq actual input))
        (should (eq 'user (clime-dispatch-input-source actual)))
        (should (eq (clime-dispatch-input-metadata input) (clime-dispatch-input-metadata actual)))
        (should (eq payload (clime-dispatch-input-value actual)))))))

(ert-deftest clime-test-dispatch/admission-owner-surfaces ()
  "Eligible owners win by scope; hidden owners remain eligible."
  (dolist (adapter '(http pipe spool))
    (dolist (eligible '(nil t))
      (let* ((near (make-symbol "shared")) (far (make-symbol "shared"))
             (app (clime-test-dispatch--admission-app))
             (run (cdr (assoc "run" (clime-group-children app))))
             (inner (clime-make-group
                     :name "inner" :inline t :hidden t
                     :options (list (clime-make-option :name near :flags '("--near"))
                                    (clime-make-option :name 'private :flags '("--private")))))
             (outer (clime-make-group :name "outer" :inline t
                                      :surfaces (if eligible '(serve) '(cli invoke))
                                      :children (list (cons "inner" inner))))
             (clime-test-dispatch--admission-context nil))
        (setf (clime-node-options app) (list (clime-make-option :name far :flags '("--far"))))
        (setf (clime-group-children run) (list (cons "outer" outer)))
        (should (= 200 (clime-dispatch-response-status
                        (plist-get (clime-test-dispatch--admission-send app adapter '((shared . "visible"))) :response))))
        (should (equal "visible" (clime-ctx-get clime-test-dispatch--admission-context (if eligible near far))))
        (should-not (clime-ctx-get clime-test-dispatch--admission-context (if eligible far near)))
        (let ((clime-test-dispatch--admission-handled 0)
              (seeds 0) (seed (symbol-function 'clime-dispatch-seed-inputs)))
          (cl-letf (((symbol-function 'clime-dispatch-seed-inputs)
                     (lambda (&rest args) (cl-incf seeds) (apply seed args))))
            (should (= (if eligible 200 400)
                       (clime-dispatch-response-status
                        (plist-get (clime-test-dispatch--admission-send app adapter '((private . "hidden"))) :response)))))
          (should (= (if eligible 1 0) seeds))
          (should (= (if eligible 1 0) clime-test-dispatch--admission-handled)))))))

(ert-deftest clime-test-dispatch/admission-nearest-and-exact ()
  "Node wins over distinct ancestor symbols; siblings and descendants grant nothing."
  (dolist (adapter '(http pipe spool))
    (let* ((near (make-symbol "name")) (far (make-symbol "name"))
           (app (clime-test-dispatch--admission-app near))
           (run (cdr (assoc "run" (clime-group-children app))))
           (clime-test-dispatch--admission-context nil))
      (setf (clime-node-options app) (list (clime-make-option :name far :flags '("--far")))
            (clime-group-children run)
            (list (cons "child" (clime-make-command
                                 :name "child" :handler #'ignore
                                 :options (list (clime-make-option :name 'descendant :flags '("--descendant"))))))
            (clime-group-children app)
            (append (clime-group-children app)
                    (list (cons "sibling" (clime-make-command
                                           :name "sibling" :handler #'ignore
                                           :options (list (clime-make-option :name 'sibling :flags '("--sibling"))))))))
      (should (= 200 (clime-dispatch-response-status
                      (plist-get (clime-test-dispatch--admission-send app adapter '((name . "near"))) :response))))
      (should (equal "near" (clime-ctx-get clime-test-dispatch--admission-context near)))
      (should-not (clime-ctx-get clime-test-dispatch--admission-context far))
      (dolist (bad '(sibling descendant car --name NAME))
        (should (= 400 (clime-dispatch-response-status
                        (plist-get (clime-test-dispatch--admission-send app adapter (list (cons bad "CANARY"))) :response))))))))

(ert-deftest clime-test-dispatch/admission-alias-current-vals-precedence ()
  "Admission follows prepared aliases and preserves current user-over-vals behavior."
  (dolist (adapter '(http pipe spool))
    (let ((app (clime-test-dispatch--admission-app))
          (clime-test-dispatch--admission-context nil))
      (setf (clime-group-children app)
            (append (clime-group-children app)
                    (list (cons "alias" (clime-alias--create
                                         :name "alias" :target '("run") :vals '((name . "locked")))))))
      (should (= 200 (clime-dispatch-response-status
                      (plist-get (clime-test-dispatch--admission-send app adapter nil nil '("alias")) :response))))
      (should (equal "locked" (clime-ctx-get clime-test-dispatch--admission-context 'name)))
      ;; clime-ufoi owns this policy finding; admission must not silently fix it.
      (should (= 200 (clime-dispatch-response-status
                      (plist-get (clime-test-dispatch--admission-send app adapter '((name . "USER")) nil '("alias")) :response))))
      (should (equal "USER" (clime-ctx-get clime-test-dispatch--admission-context 'name))))))

(ert-deftest clime-test-dispatch/admission-no-intern-and-hook-contract ()
  "Shared resolution refuses fresh names without growing the global obarray."
  (require 'clime-serve)
  (let* ((app (clime--prepare-tree (clime-test-dispatch--admission-app)))
         (node (plist-get (clime-dispatch-walk-path app '("run")) :node))
         (name (format "vi05-untrusted-%s" (make-temp-name "")))
         (before 0) (after 0))
    (mapatoms (lambda (_) (cl-incf before)))
    (should-not (intern-soft name))
    (should-error (clime-dispatch--resolve-inputs
                   node (list (list :name name :value "secret" :source 'user)))
                  :type 'clime-dispatch-unknown-parameter)
    (mapatoms (lambda (_) (cl-incf after)))
    (should (= before after))
    (should-not (intern-soft name)))
  (let ((doc (documentation 'clime-dispatch-run-request)))
    (dolist (phrase '("trusted adapters only" "Admission is unconditional" "not an exemption hook"))
      (should (string-match-p phrase doc))))
  (should (eq (indirect-function 'clime-serve--resolve-inputs)
              (indirect-function 'clime-dispatch--resolve-inputs))))

;;; ─── Source-sensitive seeding ───────────────────────────────────────────

(defun clime-test-dispatch--seeded (source value)
  "Return the values entry for `x' after seeding VALUE from SOURCE."
  (clime-values-get
   (clime-dispatch-seed-inputs
    nil (list (clime-make-dispatch-input :name 'x :value value :source source)))
   'x))

(ert-deftest clime-test-dispatch/seed-bare-flag-shorthand-is-query-only ()
  "Only query/form nil or empty values seed t; other sources keep them."
  (clime-test-dispatch--require-port)
  (dolist (value '(nil ""))
    (should (equal '(:value t :source user)
                   (clime-test-dispatch--seeded 'query value)))
    (dolist (source '(json-body spool pipe user))
      (should (equal (list :value value :source 'user)
                     (clime-test-dispatch--seeded source value)))))
  (dolist (value '(:json-false t 0 [] [1 "two"] "text"))
    (dolist (source '(query json-body))
      (should (equal (list :value value :source 'user)
                     (clime-test-dispatch--seeded source value))))))

(defvar clime-test-dispatch--seeded-params nil
  "Context params captured by the seeding probe handler.")

(defun clime-test-dispatch--seeding-app ()
  "Return an app whose `probe' command captures its context params."
  (clime-make-app
   :name "seeding" :version "1"
   :children
   (list (cons "probe"
               (clime-make-command
                :name "probe"
                :options (mapcar (lambda (name)
                                   (clime-make-option
                                    :name name :flags (list (format "--%s" name))))
                                 '(blank missing hollow off on zero items))
                :handler (lambda (ctx)
                           (setq clime-test-dispatch--seeded-params
                                 (clime-context-params ctx))
                           "ok"))))))

(defun clime-test-dispatch--should-keep-json-values (params)
  "Assert PARAMS kept the decoded JSON body values and their presence."
  (should (equal "" (plist-get params 'blank)))
  (dolist (name '(missing hollow))
    (should (plist-member params name))
    (should (null (plist-get params name))))
  (should (eq :json-false (plist-get params 'off)))
  (should (eq t (plist-get params 'on)))
  (should (eql 0 (plist-get params 'zero)))
  (should (equal [1 "two"] (plist-get params 'items))))

(ert-deftest clime-test-dispatch/run-request-keeps-json-body-null-and-empty ()
  "Direct dispatch keeps present JSON body empty strings and nulls."
  (clime-test-dispatch--require-port)
  (setq clime-test-dispatch--seeded-params 'unset)
  (let* ((inputs (mapcar (lambda (pair)
                           (clime-make-dispatch-input
                            :name (car pair) :value (cdr pair) :source 'json-body))
                         '((blank . "") (missing) (hollow) (off . :json-false)
                           (on . t) (zero . 0) (items . [1 "two"]))))
         (request (clime-make-dispatch-request
                   :surface 'serve :adapter 'http :path '("probe") :inputs inputs))
         (response (clime-dispatch-run-request
                    (clime-test-dispatch--seeding-app) request)))
    (should (eq 'completed (clime-dispatch-response-outcome response)))
    (clime-test-dispatch--should-keep-json-values
     clime-test-dispatch--seeded-params)))

(provide 'clime-dispatch-tests)
;;; clime-dispatch-tests.el ends here
