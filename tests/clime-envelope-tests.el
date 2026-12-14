;;; clime-envelope-tests.el --- Default JSON envelope contract -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; This file is not part of GNU Emacs.

;;; Commentary:
;; clime-8ug7: behavioral controls for the buffered default, its real CLI
;; boundary, and the explicit bypasses.  No app-specific envelope decoder.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'clime)

(defconst clime-test-envelope--root
  (file-name-directory (directory-file-name (file-name-directory load-file-name)))
  "Source checkout for real CLI children.")

(defun clime-test-envelope--object (text)
  "Require TEXT to contain exactly one default envelope; return its object."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let ((object (condition-case err
                      (json-parse-buffer :null-object :null :false-object :json-false)
                    (error (list :invalid-json (error-message-string err))))))
      (should (hash-table-p object))
      (skip-chars-forward " \t\r\n")
      (should (eobp))
      (should (equal (sort (hash-table-keys object) #'string<) '("data" "error" "ok")))
      object)))

(defun clime-test-envelope--success (text)
  "Require a successful default envelope in TEXT; return its data."
  (let ((object (clime-test-envelope--object text)))
    (should (eq t (gethash "ok" object)))
    (should (eq :null (gethash "error" object)))
    (gethash "data" object)))

(defun clime-test-envelope--failure (text reason message)
  "Require a failure in TEXT with REASON and MESSAGE; return its error object."
  (let* ((object (clime-test-envelope--object text))
         (error (gethash "error" object)))
    (should (eq :json-false (gethash "ok" object)))
    (should (eq :null (gethash "data" object)))
    (should (hash-table-p error))
    (should (equal reason (gethash "reason" error)))
    (should (equal message (gethash "message" error)))
    (should-not (gethash "code" error))
    error))

(defun clime-test-envelope--flush (items value &optional result errors)
  "Flush ITEMS, VALUE, RESULT and ERRORS using the real default finalizer."
  (let ((clime-out--active-format (clime-make-output-format :name 'json :flags '("--json")))
        (clime-out--items items) (clime-out--errors errors))
    (with-output-to-string (clime-out--flush nil value result))))

(defun clime-test-envelope--same-data (expected actual)
  "Assert structural equality of decoded JSON EXPECTED and ACTUAL."
  (cond
   ((hash-table-p expected)
    (should (hash-table-p actual))
    (should (equal (sort (hash-table-keys expected) #'string<)
                   (sort (hash-table-keys actual) #'string<)))
    (maphash (lambda (key value)
               (clime-test-envelope--same-data value (gethash key actual))) expected))
   ((vectorp expected)
    (should (vectorp actual))
    (should (= (length expected) (length actual)))
    (dotimes (i (length expected))
      (clime-test-envelope--same-data (aref expected i) (aref actual i))))
   (t (should (equal expected actual)))))

(ert-deftest clime-test-envelope/return-payloads ()
  "Objects, arrays/lists, scalars, false and null retain their data shape."
  (dolist (value (list '((answer . 42)) [1 2] '(1 2) [] "scalar" 42 :json-false nil))
    (ert-info ((format "payload %S" value))
      (let ((expected (json-parse-string (json-encode value)
                                         :null-object :null :false-object :json-false)))
        (clime-test-envelope--same-data
         expected (clime-test-envelope--success (clime-test-envelope--flush nil value)))))))

(ert-deftest clime-test-envelope/empty-and-absent-success ()
  "An absent semantic value emits the same null data as an explicit nil."
  (dolist (result (list (clime-result 'completed) (clime-result 'completed :value nil)))
    (should (eq :null (clime-test-envelope--success
                       (clime-test-envelope--flush nil nil result))))))

(ert-deftest clime-test-envelope/items-always-vector-and-ignore-return ()
  "One and many items keep order and override, rather than merge with, retval."
  (dolist (items '(("first") ("first" "second")))
    (should (equal (vconcat items)
                   (clime-test-envelope--success
                    (clime-test-envelope--flush items "ignored-return"))))))

(ert-deftest clime-test-envelope/no-envelope-passthrough ()
  "A handler's envelope-shaped object remains ordinary nested data."
  (dolist (value '(((ok . t) (data . "inner") (error . nil))
                   (:ok t :data "inner" :error nil)))
    (let ((data (clime-test-envelope--success (clime-test-envelope--flush nil value))))
      (should (hash-table-p data))
      (should (eq t (gethash "ok" data)))
      (should (equal "inner" (gethash "data" data))))))

(ert-deftest clime-test-envelope/typed-failures-use-result ()
  "Every failure outcome preserves its typed authority and discards payload."
  (dolist (outcome '(usage-error runtime-error not-found rejected partial indeterminate))
    (let* ((result (clime-result outcome :reason 'fixture-reason :message "typed message"
                                 :details '((id . "opaque")) :value "discarded"))
           (error (clime-test-envelope--failure
                   (clime-test-envelope--flush '("discarded-item") "discarded" result
                                               '("misleading legacy error"))
                   "fixture-reason" "typed message")))
      (should (= (if (eq outcome 'usage-error) 2 1) (clime-result-exit-code result)))
      (should (equal "opaque" (gethash "id" (gethash "details" error)))))))

(ert-deftest clime-test-envelope/default-reason-vocabulary ()
  "Existing result constructors define the stable default reason vocabulary."
  (dolist (entry '((usage-error . "clime-usage-error") (runtime-error . "error")
                    (not-found . "clime-not-found") (rejected . "clime-rejected")
                    (partial . "clime-partial") (indeterminate . "clime-indeterminate")))
    (let ((result (clime-result (car entry) :message "failure" :value "discarded")))
      (clime-test-envelope--failure (clime-test-envelope--flush nil nil result)
                                    (cdr entry) "failure"))))

(ert-deftest clime-test-envelope/legacy-error-fallback ()
  "A direct legacy flush has a fixed reason and never passes error objects through."
  (clime-test-envelope--failure
   (clime-test-envelope--flush '("discarded") "discarded" nil '("legacy error"))
   "clime-out-error" "legacy error"))

(defun clime-test-envelope--details (details)
  "Return the rendered error for a typed result carrying DETAILS."
  (clime-test-envelope--failure
   (clime-test-envelope--flush
    nil nil (clime-result 'usage-error :reason 'bounded :message "bounded" :details details))
   "bounded" "bounded"))

(ert-deftest clime-test-envelope/nil-details-omitted ()
  "Nil details are omitted exactly like absent details; never details:null."
  (let ((missing (make-symbol "missing")))
    (should (eq missing (gethash "details" (clime-test-envelope--details nil) missing)))
    (should (eq missing
                (gethash "details"
                         (clime-test-envelope--failure
                          (clime-test-envelope--flush nil nil (clime-result 'runtime-error :message "x"))
                          "error" "x") missing)))))

(ert-deftest clime-test-envelope/details-byte-boundary ()
  "Complete details survive both sides of the former byte limit."
  (dolist (size '(4096 4097 16384))
    (let* ((details (make-string (- size 2) ?a))
           (actual (gethash "details" (clime-test-envelope--details details))))
      (should (= size (string-bytes (encode-coding-string (json-encode details) 'utf-8))))
      (should (equal details actual)))))

(ert-deftest clime-test-envelope/details-multibyte ()
  "Multibyte details survive whole beyond the former UTF-8 byte limit."
  (let* ((details (make-string 3000 ?λ))
         (size (string-bytes (encode-coding-string (json-encode details) 'utf-8)))
         (actual (gethash "details" (clime-test-envelope--details details))))
    (should (< (length details) 4096))
    (should (> size 4096))
    (should (equal details actual))))

(ert-deftest clime-test-envelope/large-typed-report-through-run ()
  "A real typed failure retains its nested report and recovery identity."
  (let* ((details `(("id" . "embd-recover")
                    ("report" . (("findings" . [(("message" . ,(make-string 6000 ?λ)))])
                                 ("remaining_steps" . ["publish" "resume"])))))
         (expected (json-parse-string (json-encode details)
                                      :null-object :null :false-object :json-false))
         (app (clime-make-app
               :name "details-fixture" :json-mode t
               :handler (lambda (_ctx)
                          (signal 'clime-rejected
                                  (list "Recover using receipt" :reason 'recover
                                        :details details)))))
         status
         (output (with-output-to-string
                   (let ((debug-on-error nil))
                     (setq status (clime-run app '("--json"))))))
         (error (clime-test-envelope--failure output "recover" "Recover using receipt"))
         (actual (gethash "details" error)))
    (should (= 1 status))
    (should (> (string-bytes (encode-coding-string (json-encode details) 'utf-8)) 4096))
    (clime-test-envelope--same-data expected actual)
    (should (equal "embd-recover" (gethash "id" actual)))
    (should-not (gethash "truncated" actual))))

(ert-deftest clime-test-envelope/unencodable-details ()
  "Unencodable plain data cannot mask the primary error."
  (let ((details '(1 . 2)))
    (should-error (json-encode details))
    (let ((actual (gethash "details" (clime-test-envelope--details details))))
      (should (hash-table-p actual))
      (should (eq t (gethash "unavailable" actual))))))

(defun clime-test-envelope--app (handler &rest keys)
  "Make a buffered JSON fixture with HANDLER and extra app KEYS."
  (apply #'clime-make-app :name "envelope-fixture" :version "1.2.3"
         :json-mode t :handler handler keys))

(defun clime-test-envelope--child-form (case)
  "Return a real CLI fixture construction form for CASE."
  (let ((handler '(lambda (_ctx) "hello")) keys)
    (pcase case
      ('usage (setq keys '(:args (list (clime-make-arg :name 'required)))))
      ('typed (setq handler '(lambda (_ctx) (signal 'clime-usage-error
                                                   '("typed usage" :reason fixture-usage :details ((id . 7)))))))
      ('runtime (setq handler '(lambda (_ctx) (error "fixture runtime"))))
      ('setup (setq keys '(:setup (lambda (_app _parsed) (error "fixture setup")))))
      ('config (setq keys '(:config (lambda (_app _parsed) (error "fixture config")))))
      ('empty (setq handler '(lambda (_ctx) nil)))
      ('no-handler (setq handler nil))
      ('diagnostic (setq handler '(lambda (_ctx) (message "fixture diagnostic") '((answer . 42))))))
    `(clime-make-app :name "envelope-fixture" :version "1.2.3" :help "Fixture help"
                    :json-mode t :handler ,handler ,@keys)))

(defun clime-test-envelope--child (case args)
  "Run real CLI CASE with ARGS, returning separate status/stdout/stderr.
Each child has a15s outer deadline and is refused at host load1>=20."
  (when (>= (car (load-average t)) 20) (ert-skip "Host load1>=20; child not launched"))
  (let* ((stdout (generate-new-buffer " *envelope-child-out*"))
         (stderr (generate-new-buffer " *envelope-child-err*"))
         (process-environment (copy-sequence process-environment))
         (form `(progn (require 'clime) (setq debug-on-error nil)
                       (clime-run-batch ,(clime-test-envelope--child-form case)))) process)
    (setenv "EMACSLOADPATH" nil)
    (setenv "CLIME_MAIN_APP" "")
    (setenv "CLIME_ARGV0" "")
    (unwind-protect
        (progn
          (setq process (make-process
                         :name "clime-envelope-child" :buffer stdout :stderr stderr
                         :connection-type 'pipe :sentinel #'ignore :noquery t
                         :command (append (list (expand-file-name invocation-name invocation-directory)
                                                "--batch" "-Q" "-L" clime-test-envelope--root
                                                "--eval" (prin1-to-string form) "--") args)))
          (when-let* ((error-process (get-buffer-process stderr)))
            (set-process-sentinel error-process #'ignore))
          (process-send-eof process)
          (let ((deadline (+ (float-time) 15)))
            (while (and (process-live-p process) (< (float-time) deadline))
              (accept-process-output process 0.02)))
          (should-not (process-live-p process))
          (accept-process-output nil 0.02)
          (list :status (process-exit-status process)
                :stdout (with-current-buffer stdout (buffer-string))
                :stderr (with-current-buffer stderr (buffer-string))))
      (when (and process (process-live-p process)) (delete-process process))
      (kill-buffer stdout) (kill-buffer stderr))))

(ert-deftest clime-test-envelope/cli-usage-one-object ()
  "A real CLI usage error and hint produce one stdout object and stderr hint."
  (let ((run (clime-test-envelope--child 'usage '("--json"))))
    (should (= 2 (plist-get run :status)))
    (let ((error (gethash "error" (clime-test-envelope--object (plist-get run :stdout)))))
      (should (equal "clime-usage-error" (gethash "reason" error))))
    (should (string-match-p "Try '.*--help'" (plist-get run :stderr)))))

(ert-deftest clime-test-envelope/cli-typed-usage ()
  "A signalled usage error retains its stable reason/details across a real child."
  (let ((run (clime-test-envelope--child 'typed '("--json"))))
    (should (= 2 (plist-get run :status)))
    (should (= 7 (gethash "id" (gethash "details"
                                      (clime-test-envelope--failure (plist-get run :stdout)
                                                                    "fixture-usage" "typed usage")))))))

(defun clime-test-envelope--cli-runtime (case)
  "Check the real CLI runtime failure for CASE."
  (let ((run (clime-test-envelope--child case '("--json"))))
    (should (= 1 (plist-get run :status)))
    (clime-test-envelope--failure (plist-get run :stdout) "error"
                                  (concat "fixture " (symbol-name case)))))

(ert-deftest clime-test-envelope/cli-runtime ()
  "A handler runtime error uses the real CLI envelope."
  (clime-test-envelope--cli-runtime 'runtime))

(ert-deftest clime-test-envelope/cli-setup ()
  "A setup error uses the real CLI envelope."
  (clime-test-envelope--cli-runtime 'setup))

(ert-deftest clime-test-envelope/cli-config ()
  "A config error uses the real CLI envelope."
  (clime-test-envelope--cli-runtime 'config))

(defun clime-test-envelope--cli-control (args pattern)
  "Check successful real CLI control ARGS with data matching PATTERN."
  (let ((run (clime-test-envelope--child 'ok args)))
    (should (= 0 (plist-get run :status)))
    (let ((data (clime-test-envelope--success (plist-get run :stdout))))
      (should (stringp data))
      (should (string-match-p pattern data)))))

(ert-deftest clime-test-envelope/cli-help ()
  "A real --json --help invocation emits help as envelope data."
  (clime-test-envelope--cli-control '("--json" "--help") "Fixture help"))

(ert-deftest clime-test-envelope/cli-help-first ()
  "A real --help --json invocation also emits an envelope."
  (clime-test-envelope--cli-control '("--help" "--json") "Fixture help"))

(ert-deftest clime-test-envelope/cli-version ()
  "A real --json --version invocation emits version as envelope data."
  (clime-test-envelope--cli-control '("--json" "--version") "1.2.3"))

(ert-deftest clime-test-envelope/cli-version-first ()
  "A real --version --json invocation also emits an envelope."
  (clime-test-envelope--cli-control '("--version" "--json") "1.2.3"))

(ert-deftest clime-test-envelope/cli-empty ()
  "A real empty CLI handler emits null data at status0."
  (let ((run (clime-test-envelope--child 'empty '("--json"))))
    (should (= 0 (plist-get run :status)))
    (should (eq :null (clime-test-envelope--success (plist-get run :stdout))))))

(ert-deftest clime-test-envelope/cli-no-handler ()
  "A real CLI no-handler outcome emits null data at status0."
  (let ((run (clime-test-envelope--child 'no-handler '("--json"))))
    (should (= 0 (plist-get run :status)))
    (should (eq :null (clime-test-envelope--success (plist-get run :stdout))))))

(ert-deftest clime-test-envelope/cli-diagnostics-stderr ()
  "A real child's message diagnostic stays separate from its one JSON document."
  (let ((run (clime-test-envelope--child 'diagnostic '("--json"))))
    (should (= 0 (plist-get run :status)))
    (should (= 42 (gethash "answer" (clime-test-envelope--success (plist-get run :stdout)))))
    (should (string-match-p "fixture diagnostic" (plist-get run :stderr)))))

(ert-deftest clime-test-envelope/bypass-prerendered-body ()
  "An explicitly rendered typed body bypasses the default finalizer."
  (let* ((fmt (clime-make-output-format :name 'json :flags '("--json")))
         (body "{\"custom\":true}\n")
         (app (clime-test-envelope--app
               (lambda (_ctx) (clime-make-dispatch-response :outcome 'completed :body body :format fmt)))))
    (should (equal body (with-output-to-string (should (= 0 (clime-run app '("--json")))))))))

(ert-deftest clime-test-envelope/bypass-emit ()
  "Explicit emit writes a bare item immediately rather than an envelope."
  (let ((app (clime-test-envelope--app (lambda (_ctx) (clime-out-emit "emitted") nil))))
    (should (string-prefix-p "\"emitted\"\n"
                             (with-output-to-string (should (= 0 (clime-run app '("--json")))))))))

(ert-deftest clime-test-envelope/bypass-princ ()
  "Direct application princ is an explicit stdout bypass."
  (let ((app (clime-test-envelope--app (lambda (_ctx) (princ "raw stdout") nil))))
    (should (string-prefix-p "raw stdout"
                             (with-output-to-string (should (= 0 (clime-run app '("--json")))))))))

(ert-deftest clime-test-envelope/bypass-custom-error-callback ()
  "Custom usage callbacks keep two calls: message followed by hint."
  (let* (seen
         (fmt (clime-make-output-format :name 'json :flags '("--json")
                                        :error-handler (lambda (message) (push message seen))))
         (app (clime-make-app :name "custom" :output-formats (list fmt)
                              :handler #'ignore :args (list (clime-make-arg :name 'required)))))
    (should (equal "" (with-output-to-string (should (= 2 (clime-run app '("--json")))))))
    (setq seen (nreverse seen))
    (should (= 2 (length seen)))
    (should (string-match-p "required" (car seen)))
    (should (string-prefix-p "Try '" (cadr seen)))))

(ert-deftest clime-test-envelope/custom-finalizer-unwrapped ()
  "An explicit custom envelope remains the sole output authority."
  (let* ((fmt (clime-make-output-format :name 'json :flags '("--json")
                                        :finalize (lambda (_i _r _e) '((custom . t)))))
         (app (clime-make-app :name "custom" :output-formats (list fmt) :handler (lambda (_ctx) "ok"))))
    (should (equal "{\"custom\":true}\n"
                   (with-output-to-string (should (= 0 (clime-run app '("--json")))))))))

(ert-deftest clime-test-envelope/streaming-error-no-default-fallback ()
  "A streaming error never appends a buffered default envelope mid-stream.
`debug-on-error' is bound nil, as in a real CLI run: Emacs 29's ERT binds
it t around every test body, and under it the runner re-signals by design."
  (let* ((debug-on-error nil)
         (fmt (clime-make-output-format :name 'json :flags '("--json") :streaming t))
         (app (clime-make-app :name "stream" :output-formats (list fmt)
                              :handler (lambda (_ctx) (clime-out "first") (error "stream failure"))))
         (text (with-output-to-string (should (= 1 (clime-run app '("--json")))))))
    (should (equal text "\"first\"\n{\"error\":\"stream failure\"}\n"))))

(ert-deftest clime-test-envelope/reason-stability-documented ()
  "The public contract separates stable typed reasons from best-effort conditions."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "README.org" clime-test-envelope--root))
    (let ((text (buffer-string)))
      (should (string-match-p "[Tt]yped reasons.*stable" text))
      (should (string-match-p "[Cc]ondition.symbol reasons.*best-effort" text)))))

(defun clime-test-envelope--transport-app ()
  "Make a fresh JSON application for shared-body projection controls."
  (clime-make-app
   :name "transport-fixture" :version "1" :json-mode t
   :children
   (list (cons "ok" (clime-make-command :name "ok"
                                       :handler (lambda (_ctx) '((answer . 42)))))
         (cons "usage" (clime-make-command
                        :name "usage"
                        :handler (lambda (_ctx)
                                   (signal 'clime-usage-error '("bad input" :reason transport-input))))))))

(ert-deftest clime-test-envelope/http-default-command-body ()
  "A selected HTTP JSON handler body inherits the default envelope."
  (require 'clime-serve)
  (let* ((app (clime-test-envelope--transport-app))
         (reply (clime-serve--dispatch app '("ok") nil (car (clime-group-output-formats app)))))
    (should (= 200 (plist-get reply :status)))
    (should (string-prefix-p "application/json" (plist-get reply :content-type)))
    (should (= 42 (gethash "answer" (clime-test-envelope--success (plist-get reply :body)))))))

(ert-deftest clime-test-envelope/http-default-usage-body ()
  "A run-from-values usage error preserves the typed reason, with HTTP400."
  (require 'clime-serve)
  (let* ((app (clime-test-envelope--transport-app))
         (reply (clime-serve--dispatch app '("usage") nil (car (clime-group-output-formats app)))))
    (should (= 400 (plist-get reply :status)))
    (clime-test-envelope--failure (plist-get reply :body) "transport-input" "bad input")))

(ert-deftest clime-test-envelope/http-introspection ()
  "Injected meta/commands use the default and keep a one-item data vector."
  (require 'clime-serve)
  (let ((app (clime-test-envelope--transport-app)))
    (clime-serve--inject-api-commands app)
    (dolist (kind '("meta" "commands"))
      (let* ((reply (clime-serve--dispatch app (list "_api" kind) nil))
             (data (clime-test-envelope--success (plist-get reply :body))))
        (should (= 200 (plist-get reply :status)))
        (should (vectorp data))
        (should (= 1 (length data)))
        (if (equal kind "meta")
            (should (equal "transport-fixture" (gethash "name" (aref data 0))))
          (let ((commands (gethash "commands" (aref data 0))))
            (should (vectorp commands))
            (should (cl-find "ok" commands :key (lambda (node) (gethash "name" node)) :test #'equal))))))))

(defun clime-test-envelope--rpc-body (adapter)
  "Check explicit JSON body and the independent frame contract for ADAPTER."
  (require 'clime-pipe)
  (require 'clime-spool)
  (let* ((app (clime-test-envelope--transport-app))
         (tag (if (eq adapter 'pipe) :clime/pipe-request :clime/spool-request))
         (frame (list tag 1 :id "correlated" :path '("ok")))
         (reply (funcall (if (eq adapter 'pipe) #'clime-pipe-dispatch-frame
                          #'clime-spool-dispatch-frame)
                         app frame (car (clime-group-output-formats app))))
         (fields (cddr reply)))
    (should (eq (car reply) (if (eq adapter 'pipe) :clime/pipe-response :clime/spool-response)))
    (should (= 1 (cadr reply)))
    (should (equal "correlated" (plist-get fields :id)))
    (should (eq 'completed (plist-get fields :outcome)))
    (should (= 200 (plist-get fields :status)))
    (should (= 42 (gethash "answer" (clime-test-envelope--success (plist-get fields :body)))))))

(ert-deftest clime-test-envelope/pipe-json-body ()
  "Pipe framing stays v1 while an explicit JSON body inherits the envelope."
  (clime-test-envelope--rpc-body 'pipe))

(ert-deftest clime-test-envelope/spool-json-body ()
  "Spool framing stays v1 while an explicit JSON body inherits the envelope."
  (clime-test-envelope--rpc-body 'spool))

(ert-deftest clime-test-envelope/adapter-errors-owned ()
  "Adapter-owned route/auth/policy projections are explicit contract exceptions."
  (require 'clime-serve)
  (let* ((app (clime-test-envelope--transport-app))
         (fmt (car (clime-group-output-formats app)))
         (auth (clime-serve--unauthorized fmt))
         (policy (clime-serve--policy-response 403 "policy denied" fmt))
         (route (clime-serve--dispatch app '("missing") nil fmt)))
    (should (= 401 (plist-get auth :status)))
    (should (equal "{\"error\":\"unauthorized\"}" (plist-get auth :body)))
    (should (= 403 (clime-dispatch-response-status policy)))
    (should (equal "{\"error\":\"policy denied\"}" (clime-dispatch-response-body policy)))
    (should (= 404 (plist-get route :status)))
    (should (string-prefix-p "text/plain" (plist-get route :content-type)))
    (should (string-match-p "No match" (plist-get route :body)))))

(ert-deftest clime-test-envelope/example-greeter-empty-buffers ()
  "Greeter's empty listing is[] in JSON and empty output in text."
  (load (expand-file-name "examples/greeter.el" clime-test-envelope--root) nil t)
  (cl-letf (((symbol-function 'buffer-list) (lambda (&rest _) nil)))
    (let* ((app (symbol-value 'greeter))
           (json (with-output-to-string (should (= 0 (clime-run app '("buffers" "--json"))))))
           (data (clime-test-envelope--success json)))
      (should (vectorp data))
      (should (= 0 (length data)))
      (should (equal "" (with-output-to-string (should (= 0 (clime-run app '("buffers"))))))))))

(defun clime-test-envelope--cloq-empty (command)
  "Check actual cloq COMMAND with an empty external query source."
  (require 'org)
  (let ((real-require (symbol-function 'require))
        (file (make-temp-file "clime-envelope-cloq-" nil ".org"))
        (calls 0))
    (unwind-protect
        (cl-letf (((symbol-function 'require)
                   (lambda (feature &rest args)
                     (if (eq feature 'org-ql) 'org-ql
                       (apply real-require feature args))))
                  ((symbol-function 'org-ql-select)
                   (lambda (&rest _) (setq calls (1+ calls)) nil)))
          ;; org-ql is the external port; the real application, Org tags
          ;; reader, parser, output API and finalizer all run unchanged.
          (load (expand-file-name "examples/cloq.el" clime-test-envelope--root) nil t)
          (let* ((app (symbol-value 'cloq))
                 (args (list command "--file" file))
                 (text (with-output-to-string
                         (should (= 0 (clime-run app (append args '("--json")))))))
                 (data (clime-test-envelope--success text)))
            (should (vectorp data))
            (should (= 0 (length data)))
            (should (equal "" (with-output-to-string (should (= 0 (clime-run app args))))))
            (when (equal command "query") (should (= 2 calls)))))
      (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
      (delete-file file))))

(ert-deftest clime-test-envelope/example-cloq-empty-query ()
  "Cloq's zero query rows are an explicit empty array."
  (clime-test-envelope--cloq-empty "query"))

(ert-deftest clime-test-envelope/example-cloq-empty-tags ()
  "Cloq's zero tags are an explicit empty array."
  (clime-test-envelope--cloq-empty "tags"))

(provide 'clime-envelope-tests)
;;; clime-envelope-tests.el ends here
