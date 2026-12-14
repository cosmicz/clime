;;; clime-result-tests.el --- Canonical command result across surfaces  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This file is not part of GNU Emacs.

;;; Commentary:

;; One semantic command result (outcome, value, typed error), produced
;; once by the runner and projected independently to the CLI exit code,
;; programmatic invocation and the HTTP status and body.
;;
;; Fixture handlers fall back to the older idiom (`error' or a plain
;; value) when the result conditions or `clime-result' are unavailable,
;; so a regression fails on the observable outcome (e.g. 500 instead of
;; 404) rather than on an unbound symbol.  This file does not cover the
;; local-RPC (pipe/spool) frame projection.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'clime-core)
(require 'clime-dsl)
(require 'clime-run)
(require 'clime-test-helpers)

(condition-case nil
    (require 'clime-serve)
  (error nil))

(condition-case nil
    (require 'clime-dispatch)
  (error nil))

(condition-case nil
    (require 'clime-invoke)
  (error nil))

(condition-case nil
    (require 'clime-telemetry)
  (error nil))

;;; ─── Fixture Helpers ─────────────────────────────────────────────────

(defconst clime-test-result--big-id "9007199254740993"
  "An opaque ID above JavaScript's safe integer range (2^53 + 1).")

(defun clime-test-result--condition-p (symbol)
  "Return non-nil when SYMBOL is a defined error condition."
  (and (get symbol 'error-conditions) t))

(defun clime-test-result--signal (condition message &rest plist)
  "Signal CONDITION with MESSAGE and PLIST, or a plain `error' before it exists."
  (if (clime-test-result--condition-p condition)
      (signal condition (cons message plist))
    (error "%s" message)))

(defun clime-test-result--return (outcome &rest keys)
  "Return `clime-result' for OUTCOME and KEYS, or the bare value before it exists."
  (if (fboundp 'clime-result)
      (apply #'clime-result outcome keys)
    (plist-get keys :value)))

(defun clime-test-result--require-api ()
  "Assert that the result seam exists."
  (should (fboundp 'clime-result))
  (should (fboundp 'clime-run-result-from-values))
  (should (fboundp 'clime-result-exit-code))
  (should (fboundp 'clime-dispatch-response-value))
  (should (fboundp 'clime-dispatch-response-value-p))
  (should (fboundp 'clime-dispatch-response-error))
  (should (clime-test-result--condition-p 'clime-not-found))
  (should (clime-test-result--condition-p 'clime-rejected))
  (should (clime-test-result--condition-p 'clime-indeterminate)))

(defun clime-test-result--matrix-value (case)
  "Return the handler result for JSON matrix CASE (a string)."
  (pcase case
    ("null" (clime-test-result--return 'completed :value nil))
    ("absent" (clime-test-result--return 'completed))
    ("false" :json-false)
    ("empty-array" [])
    ("empty-object" (make-hash-table :test #'equal))
    ("big-id" clime-test-result--big-id)
    (_ (error "Unknown matrix case %s" case))))

(defun clime-test-result--projecting-finalizer (_items retval _errors result)
  "4-argument finalizer that exposes value presence from RESULT."
  `((value_present . ,(if (clime-dispatch-response-value-p result) t :json-false))
    (value . ,retval)))

(eval '(clime-app clime-test--result-app
         :version "1.0"
         (clime-output-format json ("--json"))
         (clime-command ok
           :help "Legacy success"
           (clime-handler (_ctx) '((status . "ok"))))
         (clime-command missing
           :help "Handler-level not found"
           (clime-handler (_ctx)
             (clime-test-result--signal
              'clime-not-found "No such note"
              :reason 'note-missing
              :details `((id . ,clime-test-result--big-id)))))
         (clime-command boom
           :help "Runtime failure"
           (clime-handler (_ctx) (error "kaboom")))
         (clime-command refuse
           :help "Handler refusal"
           (clime-handler (_ctx)
             (clime-test-result--signal 'clime-rejected "denied"
                                        :reason 'forbidden)))
         (clime-command limbo
           :help "Indeterminate commit"
           (clime-handler (_ctx)
             (clime-test-result--signal 'clime-indeterminate
                                        "commit outcome unknown")))
         (clime-command partial
           :help "Partial success with payload"
           (clime-handler (_ctx)
             (clime-test-result--return
              'partial
              :value '((ok . ["a"]) (failed . ["b"]))
              :reason 'source-failed
              :message "1 of 2 sources failed")))
         (clime-command gone
           :help "Returned not-found without a value"
           (clime-handler (_ctx)
             (clime-test-result--return 'not-found :message "gone")))
         (clime-command gone-signal
           :help "Signalled not-found, equivalent of gone"
           (clime-handler (_ctx)
             (clime-test-result--signal 'clime-not-found "gone")))
         (clime-command matrix
           :help "JSON value matrix"
           (clime-arg case :help "Matrix case")
           (clime-handler (ctx)
             (clime-test-result--matrix-value (clime-ctx-get ctx 'case))))
         (clime-command echo-id
           :help "Echo an opaque id"
           (clime-option id ("--id") :type 'string)
           (clime-handler (ctx) (clime-ctx-get ctx 'id))))
      t)

(defun clime-test-result--node (name)
  "Return command NAME from the result fixture app."
  (cdr (assoc name (clime-group-children clime-test--result-app))))

(defmacro clime-test-result--with-events (app events-var &rest body)
  "Run BODY with APP's invocation and lifecycle hooks recording into EVENTS-VAR.
EVENTS-VAR is bound to a cons (INVOCATION-EVENTS . LIFECYCLE-EVENTS), each in
delivery order."
  (declare (indent 2))
  (let ((saved-inv (gensym "inv")) (saved-life (gensym "life")))
    `(let* ((,events-var (cons nil nil))
            (,saved-inv (clime-app-on-invocation ,app))
            (,saved-life (clime-app-on-lifecycle ,app)))
       (unwind-protect
           (progn
             (setf (clime-app-on-invocation ,app)
                   (list (lambda (e) (setcar ,events-var
                                             (append (car ,events-var) (list e)))))
                   (clime-app-on-lifecycle ,app)
                   (list (lambda (e) (setcdr ,events-var
                                             (append (cdr ,events-var) (list e))))))
             ,@body)
         (setf (clime-app-on-invocation ,app) ,saved-inv
               (clime-app-on-lifecycle ,app) ,saved-life)))))

(defun clime-test-result--cli (app argv)
  "Run APP with ARGV natively; return (EXIT . STDOUT).
`debug-on-error' is bound nil, as in a real CLI run: under it the runner
deliberately re-signals handler errors for a backtrace, and ERT binds it
during the full suite."
  (let ((code nil)
        (debug-on-error nil))
    (let ((out (with-output-to-string
                 (let ((inhibit-message t))
                   (setq code (clime-run app argv))))))
      (cons code out))))

;;; ─── HTTP Helpers ────────────────────────────────────────────────────

(defun clime-test-result--require-web-server ()
  "Require `web-server' for real HTTP tests."
  (unless (require 'web-server nil t)
    (ert-fail "clime result HTTP tests require web-server; run `make submodules'.")))

(defun clime-test-result--raw-http (port request)
  "Send raw REQUEST text to 127.0.0.1:PORT and return (STATUS HEAD BODY)."
  (let ((proc (open-network-stream "clime-test-result" nil "127.0.0.1" port))
        (out ""))
    (set-process-coding-system proc 'binary 'binary)
    (set-process-filter proc (lambda (_p s) (setq out (concat out s))))
    (process-send-string proc request)
    (while (accept-process-output proc 5))
    (ignore-errors (delete-process proc))
    (let ((sep (string-match "\r\n\r\n" out)))
      (should sep)
      (let ((head (substring out 0 sep)))
        (should (string-match "\\`HTTP/[0-9.]+ \\([0-9]+\\)" head))
        (list (string-to-number (match-string 1 head))
              head
              (substring out (+ sep 4)))))))

(defun clime-test-result--get (port path)
  "GET PATH on PORT; return (STATUS HEAD BODY)."
  (clime-test-result--raw-http
   port (format "GET %s HTTP/1.0\r\nHost: 127.0.0.1:%d\r\n\r\n" path port)))

(defun clime-test-result--post-json (port path body)
  "POST raw JSON BODY to PATH on PORT; return (STATUS HEAD BODY)."
  (clime-test-result--raw-http
   port (format (concat "POST %s HTTP/1.0\r\nHost: 127.0.0.1:%d\r\n"
                        "Content-Type: application/json\r\n"
                        "Content-Length: %d\r\n\r\n%s")
                path port (string-bytes body) body)))

(defmacro clime-test-result--with-server (spec &rest body)
  "Run BODY with a clime server from SPEC = (APP PORT &rest SERVE-ARGS)."
  (declare (indent 1))
  (let ((server (gensym "server")))
    `(progn
       (skip-unless (featurep 'clime-serve))
       (clime-test-result--require-web-server)
       (let ((,server nil)
             ;; Handlers run inside this extent through process filters;
             ;; keep the non-debug error path, as a served process does.
             (debug-on-error nil))
         (unwind-protect
             (progn
               (setq ,server (clime-serve ,(car spec) :port ,(cadr spec)
                                          ,@(cddr spec)))
               ,@body)
           (when ,server (clime-serve-stop ,server)))))))

;;; ─── Constructor compatibility ───────────────────────────────────────

(ert-deftest clime-test-result/legacy-error-keys-normalize-into-error ()
  "Legacy :error-type/:error-message construction yields one typed error."
  (let ((r (clime-make-dispatch-response
            :outcome 'rejected :error-type 'method-not-allowed
            :error-message "Method not allowed")))
    ;; The legacy accessors keep working.
    (should (eq (clime-dispatch-response-error-type r) 'method-not-allowed))
    (should (equal (clime-dispatch-response-error-message r) "Method not allowed"))
    ;; The typed error is the authority.
    (should (fboundp 'clime-dispatch-response-error))
    (should (equal (clime-dispatch-response-error r)
                   '(:type method-not-allowed :reason method-not-allowed
                     :message "Method not allowed")))))

(ert-deftest clime-test-result/conflicting-error-fields-signal ()
  "Old and new error fields that disagree are rejected."
  (let ((err (should-error (clime-make-dispatch-response
                            :outcome 'rejected
                            :error '(:type a :message "x")
                            :error-type 'b))))
    ;; The rejection must be the conflict check, not an unknown keyword.
    (should (string-match-p "conflict" (error-message-string err)))))

(ert-deftest clime-test-result/error-mirrors-are-read-only ()
  "The legacy error mirrors cannot drift from the typed error."
  (let ((r (clime-make-dispatch-response
            :outcome 'rejected :error-type 'a :error-message "x")))
    (ignore r)
    (should-error (eval '(setf (clime-dispatch-response-error-type r) 'b)
                        `((r . ,r))))))

(ert-deftest clime-test-result/exit-code-accessor-is-preserved ()
  "The public exit-code accessor (a reserved CLI exit hint) remains."
  (should (fboundp 'clime-dispatch-response-exit-code)))

(ert-deftest clime-test-result/outcome-error-consistency ()
  "Outcome classes enforce error presence; partial needs a value."
  (clime-test-result--require-api)
  (should-error (clime-result 'completed :value 1 :message "no"))
  (should-error (clime-result 'not-found))
  (should-error (clime-result 'partial :message "no payload"))
  (should (clime-dispatch-response-p
           (clime-result 'partial :value [1] :message "1 failed"))))

(ert-deftest clime-test-result/value-presence-is-distinguished ()
  "An omitted value and a present nil are different results."
  (clime-test-result--require-api)
  (let ((absent (clime-result 'completed))
        (null (clime-result 'completed :value nil)))
    (should-not (clime-dispatch-response-value-p absent))
    (should (clime-dispatch-response-value-p null))
    (should (null (clime-dispatch-response-value null)))))

;;; ─── Classification and CLI projection ───────────────────────────────

(ert-deftest clime-test-result/runner-classifies-typed-not-found ()
  "Transformation: a handler-level not-found is not a runtime error.
Before the seam, the same handler yields runtime-error semantics (exit 1
through `error'); after, the canonical result says not-found with the typed
reason and details preserved."
  (clime-test-result--require-api)
  (let ((r (clime-run-result-from-values
            clime-test--result-app (clime-test-result--node "missing")
            '("result-app" "missing") nil)))
    (should (eq (clime-dispatch-response-outcome r) 'not-found))
    (let ((err (clime-dispatch-response-error r)))
      (should (eq (plist-get err :type) 'clime-not-found))
      (should (eq (plist-get err :reason) 'note-missing))
      (should (equal (plist-get err :message) "No such note"))
      (should (equal (plist-get err :details)
                     `((id . ,clime-test-result--big-id)))))))

(ert-deftest clime-test-result/cli-exit-projection-table ()
  "Native CLI exit is a function of the outcome only."
  (clime-test-result--require-api)
  (dolist (row '((completed . 0) (help . 0) (version . 0) (no-handler . 0)
                 (usage-error . 2) (partial . 1) (not-found . 1)
                 (rejected . 1) (runtime-error . 1) (indeterminate . 1)))
    (let ((r (if (memq (car row) '(completed help version no-handler))
                 (clime-result (car row))
               (clime-result (car row) :value 1 :message "m"))))
      (should (= (cdr row) (clime-result-exit-code r))))))

(ert-deftest clime-test-result/cli-native-not-found-event-phase ()
  "Not-found exits 1 like a runtime error, but the event says not-found."
  (clime-test-result--with-events clime-test--result-app events
    (let ((res (clime-test-result--cli clime-test--result-app '("missing"))))
      (should (= 1 (car res)))
      (should (= 1 (length (car events))))
      (should (eq 'not-found (clime-invocation-event-phase (caar events))))
      (should (= 1 (clime-invocation-event-exit-code (caar events)))))))

(ert-deftest clime-test-result/cli-default-envelope-bytes ()
  "Default success/failure use new envelope bytes and preserve native exits."
  (let ((ok (clime-test-result--cli clime-test--result-app '("ok" "--json")))
        (boom (clime-test-result--cli clime-test--result-app '("boom" "--json"))))
    (should (= 0 (car ok)))
    (should (equal "{\"ok\":true,\"data\":{\"status\":\"ok\"},\"error\":null}\n" (cdr ok)))
    (should (= 1 (car boom)))
    (should (equal "{\"ok\":false,\"data\":null,\"error\":{\"reason\":\"error\",\"message\":\"kaboom\"}}\n" (cdr boom)))))

(ert-deftest clime-test-result/run-from-values-shape-unchanged ()
  "The legacy values runner still returns (EXIT . OUTPUT)."
  (let ((ok (clime-run-from-values clime-test--result-app
                                   (clime-test-result--node "ok")
                                   '("result-app" "ok") nil))
        (boom (clime-run-from-values clime-test--result-app
                                     (clime-test-result--node "boom")
                                     '("result-app" "boom") nil)))
    (should (equal ok '(0 . "((status . ok))\n")))
    (should (= 1 (car boom)))))

;;; ─── Returned results render like their legacy equivalents ───────────

(ert-deftest clime-test-result/returned-no-value-failure-matches-signal ()
  "Returning a no-value failure renders byte-identically to signalling it."
  (dolist (argv '(("gone" "--json") ("gone")))
    (let ((returned (clime-test-result--cli clime-test--result-app argv))
          (signalled (clime-test-result--cli
                      clime-test--result-app
                      (cons "gone-signal" (cdr argv)))))
      (should (equal returned signalled))
      (should (= 1 (car returned)))
      ;; Text mode reports the error on stderr (`message'); JSON on stdout.
      (when (member "--json" argv)
        (should (equal "{\"ok\":false,\"data\":null,\"error\":{\"reason\":\"clime-not-found\",\"message\":\"gone\"}}\n" (cdr returned)))))))

(ert-deftest clime-test-result/partial-default-discards-payload-and-exits-1 ()
  "Partial emits a default failure, discards payload and exits1."
  (let ((res (clime-test-result--cli clime-test--result-app '("partial" "--json"))))
    (should (= 1 (car res)))
    (should (equal (cdr res)
                   "{\"ok\":false,\"data\":null,\"error\":{\"reason\":\"source-failed\",\"message\":\"1 of 2 sources failed\"}}\n"))))

;;; ─── Finalizer arity ─────────────────────────────────────────────────

(defun clime-test-result--finalize-with (finalize)
  "Run the fixture `ok' command with a JSON format using FINALIZE; return output."
  (let* ((fmt (clime-make-output-format :name 'json :flags '("--json")
                                        :finalize finalize))
         (clime-out--active-format fmt))
    (cdr (clime-run-from-values clime-test--result-app
                                (clime-test-result--node "ok")
                                '("result-app" "ok") nil))))

(ert-deftest clime-test-result/finalizer-arity-contract ()
  "RESULT is passed as a 4th argument only to finalizers that accept four."
  (let (seen)
    (clime-test-result--finalize-with
     (lambda (_i _r _e) (push 'exact-3 seen) nil))
    (clime-test-result--finalize-with
     (lambda (&rest args) (push (cons 'variadic (length args)) seen) nil))
    (clime-test-result--finalize-with
     (lambda (_i _r _e &rest more) (push (cons 'rest-3 (length more)) seen) nil))
    (clime-test-result--finalize-with
     (lambda (_i _r _e &optional result)
       (push (cons 'optional-4 (clime-dispatch-response-p result)) seen) nil))
    (clime-test-result--finalize-with
     (lambda (_i _r _e result)
       (push (cons 'exact-4 (and (clime-dispatch-response-p result)
                                 ;; pre-render: no body yet
                                 (null (clime-dispatch-response-body result))))
             seen)
       nil))
    (should (equal (nreverse seen)
                   '(exact-3 (variadic . 3) (rest-3 . 0)
                     (optional-4 . t) (exact-4 . t))))))

;;; ─── Programmatic invoke ─────────────────────────────────────────────

(ert-deftest clime-test-result/invoke-returns-canonical-result ()
  "Programmatic invoke returns the canonical result plus derived keys."
  (skip-unless (featurep 'clime-invoke))
  (cl-letf (((symbol-function 'clime-invoke--display-output) #'ignore)
            ((symbol-function 'display-buffer) #'ignore)
            ((symbol-function 'clime-invoke--loop)
             (lambda (&rest _) (list nil nil))))
    (let ((missing (clime-invoke clime-test--result-app '("missing") nil
                                 :immediate 'no-confirm))
          (absent (clime-invoke clime-test--result-app '("matrix")
                                '(case "absent") :immediate 'no-confirm))
          (null (clime-invoke clime-test--result-app '("matrix")
                              '(case "null") :immediate 'no-confirm)))
      ;; Legacy keys
      (should (= 1 (plist-get missing :exit)))
      (should (stringp (plist-get missing :output)))
      ;; Canonical result keys
      (should (clime-dispatch-response-p (plist-get missing :result)))
      (should (eq 'not-found (plist-get missing :outcome)))
      (should (eq 'note-missing (plist-get (plist-get missing :error) :reason)))
      (should (plist-member absent :value-p))
      (should-not (plist-get absent :value-p))
      (should (plist-get null :value-p))
      (should (null (plist-get null :value))))))

;;; ─── Telemetry ───────────────────────────────────────────────────────

(ert-deftest clime-test-result/event-carries-result-and-semantic-value ()
  "Event `result' is canonical; `return-value' is the value, never a record."
  (clime-test-result--require-api)
  (should (fboundp 'clime-invocation-event-result))
  (clime-test-result--with-events clime-test--result-app events
    (clime-test-result--cli clime-test--result-app '("partial" "--json"))
    (let ((e (caar events)))
      (should (eq 'partial (clime-invocation-event-phase e)))
      (should (clime-dispatch-response-p (clime-invocation-event-result e)))
      (should (equal (clime-invocation-event-return-value e)
                     '((ok . ["a"]) (failed . ["b"]))))
      (should-not (clime-dispatch-response-p
                   (clime-invocation-event-return-value e))))))

;;; ─── HTTP: discriminating pair and outcome table ─────────────────────

(ert-deftest clime-test-result/http-status-is-not-exit-inference ()
  "Same CLI exit, different HTTP status."
  (clime-test-result--with-server (clime-test--result-app 9894 :default-format 'json)
    (should (= 404 (car (clime-test-result--get 9894 "/missing"))))
    (should (= 500 (car (clime-test-result--get 9894 "/boom"))))
    (should (= 403 (car (clime-test-result--get 9894 "/refuse"))))
    (should (= 500 (car (clime-test-result--get 9894 "/limbo"))))
    (let ((partial (clime-test-result--get 9894 "/partial")))
      (should (= 200 (car partial)))
      (let ((error (clime-test-json-error (nth 2 partial))))
        (should (equal "source-failed" (clime-test-json-member 'reason error)))
        (should (equal "1 of 2 sources failed" (clime-test-json-member 'message error)))))
    ;; The native exits for the same commands are equal (both 1).
    (should (= (car (clime-test-result--cli clime-test--result-app '("missing")))
               (car (clime-test-result--cli clime-test--result-app '("boom")))))))

(ert-deftest clime-test-result/http-exactly-once-event-per-request ()
  "One terminal event per HTTP request; phase = outcome; status = HTTP status."
  (clime-test-result--with-events clime-test--result-app events
    (clime-test-result--with-server (clime-test--result-app 9895 :default-format 'json)
      (clime-test-result--get 9895 "/missing")
      (clime-test-result--get 9895 "/limbo")
      (let ((inv (car events)))
        (should (= 2 (length inv)))
        (should (equal (mapcar #'clime-invocation-event-phase inv)
                       '(not-found indeterminate)))
        (should (equal (mapcar #'clime-invocation-event-response-status inv)
                       '(404 500))))
      ;; Lifecycle: started/terminal pairs share one id per request.
      (let* ((life (cdr events))
             (ids (mapcar #'clime-invocation-event-invocation-id life)))
        (should (= 4 (length life)))
        (should (equal (nth 0 ids) (nth 1 ids)))
        (should (equal (nth 2 ids) (nth 3 ids)))
        (should-not (equal (nth 0 ids) (nth 2 ids)))))))

(ert-deftest clime-test-result/http-served-help-phase ()
  "A handler-signalled help over HTTP stays 200; the event says help."
  (clime-test-result--with-events clime-test--result-app events
    (let ((help-node (clime-test-result--node "ok"))
          (saved nil))
      (setq saved (clime-node-handler help-node))
      (unwind-protect
          (progn
            (setf (clime-node-handler help-node)
                  (lambda (_ctx)
                    (signal 'clime-help-requested
                            (list :node help-node :path '("result-app" "ok")))))
            (clime-test-result--with-server (clime-test--result-app 9896)
              (should (= 200 (car (clime-test-result--get 9896 "/ok"))))))
        (setf (clime-node-handler help-node) saved))
      (should (= 1 (length (car events))))
      (should (eq 'help (clime-invocation-event-phase (caar events)))))))

;;; ─── HTTP: JSON value matrix ─────────────────────────────────────────

(ert-deftest clime-test-result/http-json-matrix-with-result-finalizer ()
  "Null/absent/false/[]/{}/big-id at the real HTTP boundary via a 4-arg finalizer."
  (let ((fmt (clime-make-output-format
              :name 'json :flags '("--json")
              :finalize #'clime-test-result--projecting-finalizer)))
    (clime-test-result--with-server (clime-test--result-app 9897 :default-format fmt)
      (dolist (row `(("null" "{\"value_present\":true,\"value\":null}")
                     ("absent" "{\"value_present\":false,\"value\":null}")
                     ("false" "{\"value_present\":true,\"value\":false}")
                     ("empty-array" "{\"value_present\":true,\"value\":[]}")
                     ("empty-object" "{\"value_present\":true,\"value\":{}}")
                     ("big-id" ,(format "{\"value_present\":true,\"value\":\"%s\"}"
                                        clime-test-result--big-id))))
        (let ((res (clime-test-result--get 9897 (concat "/matrix/" (car row)))))
          (should (equal (list (car row) 200) (list (car row) (car res))))
          (should (equal (list (car row) (concat (cadr row) "\n"))
                         (list (car row) (nth 2 res)))))))))

(ert-deftest clime-test-result/http-json-matrix-default-finalizer ()
  "Default RESULT-aware envelope preserves null/false/array/object and opaque IDs."
  (clime-test-result--with-server (clime-test--result-app 9898 :default-format 'json)
    (dolist (row `(("null" "{\"ok\":true,\"data\":null,\"error\":null}\n")
                   ("absent" "{\"ok\":true,\"data\":null,\"error\":null}\n")
                   ("false" "{\"ok\":true,\"data\":false,\"error\":null}\n")
                   ("empty-array" "{\"ok\":true,\"data\":[],\"error\":null}\n")
                   ("empty-object" "{\"ok\":true,\"data\":{},\"error\":null}\n")
                   ("big-id" ,(format "{\"ok\":true,\"data\":\"%s\",\"error\":null}\n"
                                      clime-test-result--big-id))))
      (let ((res (clime-test-result--get 9898 (concat "/matrix/" (car row)))))
        (should (equal (list (car row) 200 (cadr row))
                       (list (car row) (car res) (nth 2 res))))))
    ;; An opaque id as a query input to a string option round-trips exactly.
    (let ((res (clime-test-result--get
                9898 (concat "/echo-id?id=" clime-test-result--big-id))))
      (should (= 200 (car res)))
      (should (equal (format "{\"ok\":true,\"data\":\"%s\",\"error\":null}\n"
                             clime-test-result--big-id)
                     (nth 2 res))))))

;;; ─── HTTP: raw auth first ────────────────────────────────────────────

(eval '(clime-app clime-test--result-auth-app
         :version "1.0"
         (clime-output-format json ("--json"))
         (clime-command create
           :adapter-policies '((http . (:methods (POST)
                                        :param-sources (json-body)
                                        :content-types ("application/json"))))
           (clime-option title ("--title") :type 'string)
           (clime-handler (ctx) (clime-ctx-get ctx 'title))))
      t)

(ert-deftest clime-test-result/http-raw-auth-first-no-parse ()
  "Unauthorized requests get 401 before normalization or routing."
  (let ((normalized 0) (walked 0))
    (cl-letf* ((orig-norm (symbol-function 'clime-serve--request-from-web-server))
               (orig-walk (symbol-function 'clime-dispatch-walk-path))
               ((symbol-function 'clime-serve--request-from-web-server)
                (lambda (&rest args) (cl-incf normalized) (apply orig-norm args)))
               ((symbol-function 'clime-dispatch-walk-path)
                (lambda (&rest args) (cl-incf walked) (apply orig-walk args))))
      (clime-test-result--with-server
          (clime-test--result-auth-app 9899 :default-format 'json
                                       :auth (lambda (_req) nil))
        (let ((unknown (clime-test-result--get 9899 "/no-such-route"))
              (malformed (clime-test-result--post-json 9899 "/create" "{\"title\":")))
          (should (= 401 (car unknown)))
          (should (= 401 (car malformed)))
          (should (equal "{\"error\":\"unauthorized\"}" (nth 2 unknown)))
          (should (equal (nth 2 unknown) (nth 2 malformed))))))
    (should (= 0 normalized))
    (should (= 0 walked))
    ;; Positive control: the same counters do observe an authorized request,
    ;; so the zero counts above are not vacuous.
    (cl-letf* ((orig-norm (symbol-function 'clime-serve--request-from-web-server))
               (orig-walk (symbol-function 'clime-dispatch-walk-path))
               ((symbol-function 'clime-serve--request-from-web-server)
                (lambda (&rest args) (cl-incf normalized) (apply orig-norm args)))
               ((symbol-function 'clime-dispatch-walk-path)
                (lambda (&rest args) (cl-incf walked) (apply orig-walk args))))
      (clime-test-result--with-server
          (clime-test--result-auth-app 9900 :default-format 'json
                                       :auth (lambda (_req) t))
        (should (= 404 (car (clime-test-result--get 9900 "/no-such-route"))))))
    (should (= 1 normalized))
    (should (>= walked 1))))

(ert-deftest clime-test-result/http-auth-rejection-emits-one-event ()
  "An auth rejection is one invocation with one rejected event."
  (clime-test-result--with-events clime-test--result-auth-app events
    (clime-test-result--with-server
        (clime-test--result-auth-app 9899 :default-format 'json
                                     :auth (lambda (_req) nil))
      (clime-test-result--get 9899 "/no-such-route"))
    (should (= 1 (length (car events))))
    (let ((e (caar events)))
      (should (eq 'rejected (clime-invocation-event-phase e)))
      (should (eq 'http (clime-invocation-event-adapter e)))
      (should (null (clime-invocation-event-path e)))
      (should (= 401 (clime-invocation-event-response-status e)))
      (should (= 1 (clime-invocation-event-exit-code e))))
    (should (equal (mapcar #'clime-invocation-event-phase (cdr events))
                   '(started rejected)))))

;;; ─── Rendered results, authority, sink schema, invoke pairing ────────

(defun clime-test-result--json-format (app)
  "Return APP's registered json output format."
  (cl-find 'json (clime-app-output-formats app) :key #'clime-output-format-name))

(defun clime-test-result--rendered (format)
  "Return an already-rendered completed response in FORMAT with inner wire hints."
  (clime-make-dispatch-response
   :outcome 'completed
   :body "{\"inner\":1}\n"
   :format format
   :content-type "application/json"
   :metadata '(:inner t)
   :adapter-data '(:http-status 299 :headers (("X-Inner" . "leak")))))

(defun clime-test-result--smuggled (variant)
  "Return a body-less response carrying adapter-owned field VARIANT."
  (pcase variant
    ("adapter-data" (clime-make-dispatch-response
                     :outcome 'completed :adapter-data '(:http-status 299)))
    ("metadata" (clime-make-dispatch-response
                 :outcome 'completed :metadata '(:smuggled t)))
    ("format" (clime-make-dispatch-response
               :outcome 'completed
               :format (clime-test-result--json-format clime-test--result-proxy-app)))
    ("content-type" (clime-make-dispatch-response
                     :outcome 'completed :content-type "text/html"))
    ("exit-code" (clime-make-dispatch-response :outcome 'completed :exit-code 7))
    (_ (error "Unknown smuggle variant %s" variant))))

(eval '(clime-app clime-test--result-proxy-app
         :version "1.0"
         (clime-output-format json ("--json"))
         (clime-command proxy
           :help "Return an already-rendered nested response"
           (clime-handler (ctx)
             (clime-test-result--rendered
              (clime-test-result--json-format (clime-context-app ctx)))))
         (clime-command proxy-acc
           :help "Rendered response after accumulating output (conflict)"
           (clime-handler (ctx)
             (clime-out '((x . 1)))
             (clime-test-result--rendered
              (clime-test-result--json-format (clime-context-app ctx)))))
         (clime-command proxy-text
           :help "Rendered response in a different format (conflict)"
           (clime-handler (_ctx) (clime-test-result--rendered nil)))
         (clime-command smuggle
           :help "Semantic response carrying adapter-owned fields"
           (clime-arg variant :help "Which field")
           (clime-handler (ctx)
             (clime-test-result--smuggled (clime-ctx-get ctx 'variant))))
         (clime-command bad-usage
           :help "Returned usage error with a typed reason and details"
           (clime-handler (_ctx)
             (clime-result 'usage-error :message "bad clock" :reason 'bad-clock
                           :details '((field . "clock")))))
         (clime-command bad-usage-signal
           :help "Signalled equivalent of bad-usage"
           (clime-handler (_ctx)
             (signal 'clime-usage-error
                     (list "bad clock" :reason 'bad-clock
                           :details '((field . "clock"))))))
         (clime-command raw-failure
           :help "Raw failure record with no typed error"
           (clime-handler (_ctx)
             (clime-dispatch-response--create :outcome 'rejected)))
         (clime-command raw-rendered-failure
           :help "Raw rendered failure record: a body but no typed error"
           (clime-handler (ctx)
             (clime-dispatch-response--create
              :outcome 'rejected
              :body "denied\n"
              :format (clime-test-result--json-format (clime-context-app ctx)))))
         (clime-command raw-partial
           :help "Raw partial record with no value"
           (clime-handler (_ctx)
             (clime-dispatch-response--create
              :outcome 'partial
              :error '(:type clime-partial :reason x :message "m"))))
         (clime-command bad-message
           :help "Command error whose message is not a string"
           (clime-handler (_ctx) (clime-test-result--signal 'clime-not-found 42)))
         (clime-command bad-details
           :help "Command error whose details are not wire data"
           (clime-handler (_ctx)
             (clime-test-result--signal 'clime-rejected "denied"
                                        :details (list (current-buffer))))))
      t)

(defun clime-test-result--error-type (app argv)
  "Run APP natively with ARGV; return (EXIT ERROR-TYPE PHASE) of its one event."
  (clime-test-result--with-events app events
    (let ((res (clime-test-result--cli app argv)))
      (should (= 1 (length (car events))))
      (list (car res)
            (clime-invocation-event-error-type (caar events))
            (clime-invocation-event-phase (caar events))))))

;;; Rendered pass-through and conflicts

(ert-deftest clime-test-result/http-rendered-proxy-passes-through ()
  "A returned rendered body is sent unchanged; inner wire hints do not leak."
  (clime-test-result--with-server (clime-test--result-proxy-app 9901
                                   :default-format 'json)
    (let ((res (clime-test-result--get 9901 "/proxy")))
      (should (= 200 (car res)))
      (should (equal "{\"inner\":1}\n" (nth 2 res)))
      (should-not (string-match-p "X-Inner" (nth 1 res))))))

(ert-deftest clime-test-result/dispatch-rendered-proxy-strips-inner-wire-data ()
  "At the dispatch port, a returned rendered body keeps its bytes while the
inner metadata and adapter-data are not propagated; status is recomputed from
the outcome.  "
  (skip-unless (featurep 'clime-dispatch))
  (let* ((app clime-test--result-proxy-app)
         (request (clime-make-dispatch-request
                   :surface 'serve :adapter 'http :path '("proxy")
                   :metadata '(:method GET :body-bytes 0)))
         (response (clime-dispatch-run-request
                    app request (clime-test-result--json-format app))))
    (should (equal "{\"inner\":1}\n" (clime-dispatch-response-body response)))
    (should (eq 'completed (clime-dispatch-response-outcome response)))
    (should (= 200 (clime-dispatch-response-status response)))
    (let ((metadata (clime-dispatch-response-metadata response))
          (adapter-data (clime-dispatch-response-adapter-data response)))
      (should-not (plist-member metadata :inner))
      (should-not (plist-member adapter-data :http-status))
      (should-not (plist-member adapter-data :headers)))))

(ert-deftest clime-test-result/rendered-body-conflicts-fail-closed ()
  "Accumulated output or a format mismatch with a rendered body is invalid."
  (dolist (cmd '("proxy-acc" "proxy-text"))
    (let ((r (clime-test-result--error-type clime-test--result-proxy-app
                                            (list cmd "--json"))))
      (should (equal (list cmd 1 'clime-result-invalid 'runtime-error)
                     (cons cmd r))))))

;;; Fail-closed authority rules

(ert-deftest clime-test-result/semantic-result-cannot-smuggle-projection ()
  "Handler-returned semantic results may not carry adapter-owned fields.
The smuggled exit-code 7 must not become the CLI exit."
  (dolist (variant '("adapter-data" "metadata" "format" "content-type" "exit-code"))
    (let ((r (clime-test-result--error-type clime-test--result-proxy-app
                                            (list "smuggle" variant "--json"))))
      (should (equal (list variant 1 'clime-result-invalid 'runtime-error)
                     (cons variant r))))))

(ert-deftest clime-test-result/malformed-command-error-fails-closed ()
  "A malformed command error is a handler bug (500), never a 404/403."
  (dolist (cmd '("bad-message" "bad-details"))
    (let ((r (clime-test-result--error-type clime-test--result-proxy-app
                                            (list cmd "--json"))))
      (should (equal (list cmd 1 'clime-result-invalid 'runtime-error)
                     (cons cmd r)))))
  (clime-test-result--with-server (clime-test--result-proxy-app 9902
                                   :default-format 'json)
    (should (= 500 (car (clime-test-result--get 9902 "/bad-message"))))
    (should (= 500 (car (clime-test-result--get 9902 "/bad-details"))))))

(ert-deftest clime-test-result/typed-details-must-be-wire-data ()
  "Constructor and `clime-result' reject non-wire :details."
  (let ((err (should-error (clime-make-dispatch-response
                            :outcome 'rejected
                            :error (list :type 'x :message "m"
                                         :details (list (lambda () 1)))))))
    (should (string-match-p "callable" (error-message-string err))))
  (clime-test-result--require-api)
  (should-error (clime-result 'rejected :message "m"
                              :details (list (current-buffer)))))

;;; M3 partial typed error on result and event

(ert-deftest clime-test-result/partial-typed-error-on-result-and-event ()
  "The partial error keeps type, reason and message on the canonical result."
  (clime-test-result--with-events clime-test--result-app events
    (clime-test-result--cli clime-test--result-app '("partial" "--json"))
    (should (= 1 (length (car events))))
    (let ((e (caar events)))
      (should (eq 'partial (clime-invocation-event-phase e)))
      (should (fboundp 'clime-invocation-event-result))
      (let ((err (clime-dispatch-response-error (clime-invocation-event-result e))))
        (should (eq 'clime-partial (plist-get err :type)))
        (should (eq 'source-failed (plist-get err :reason)))
        (should (equal "1 of 2 sources failed" (plist-get err :message))))
      (should (equal "1 of 2 sources failed" (clime-invocation-event-error-message e))))))

;;; Telemetry sink schema in result mode

(defconst clime-test-result--sink-keys
  '(timestamp invocation_id app surface phase observer path exit_code duration
    output_format error_type params returned return_value error http_status)
  "Fixed key order of `clime-telemetry-invocation-record'.")

(defun clime-test-result--fallback-p (tree)
  "Return non-nil when TREE contains a serialization fallback record."
  (cond ((consp tree)
         (or (eq (car tree) 'serialization_fallback)
             (clime-test-result--fallback-p (car tree))
             (clime-test-result--fallback-p (cdr tree))))
        ((vectorp tree) (cl-some #'clime-test-result--fallback-p tree))))

(ert-deftest clime-test-result/telemetry-sink-schema-in-result-mode ()
  "Result mode keeps the sink schema and never degrades to a record fallback."
  (skip-unless (featurep 'clime-telemetry))
  (let (partial proxy)
    (clime-test-result--with-events clime-test--result-app events
      (clime-test-result--cli clime-test--result-app '("partial" "--json"))
      (setq partial (clime-telemetry-invocation-record (caar events))))
    (clime-test-result--with-events clime-test--result-proxy-app events
      (clime-test-result--cli clime-test--result-proxy-app '("proxy" "--json"))
      (setq proxy (clime-telemetry-invocation-record (caar events))))
    (dolist (rec (list partial proxy))
      (should (equal clime-test-result--sink-keys (mapcar #'car rec)))
      (should-not (clime-test-result--fallback-p rec)))
    (should (equal '((ok . ["a"]) (failed . ["b"]))
                   (cdr (assq 'return_value partial))))
    (should (equal "1 of 2 sources failed"
                   (cdr (assq 'message (cdr (assq 'error partial))))))
    (should (equal "partial" (cdr (assq 'phase partial))))))

(ert-deftest clime-test-result/telemetry-safe-record-control ()
  "The privacy-safe record keeps its metadata-only key set."
  (skip-unless (featurep 'clime-telemetry))
  (clime-test-result--with-events clime-test--result-app events
    (clime-test-result--cli clime-test--result-app '("ok" "--json"))
    (let ((rec (clime-telemetry-event-record (caar events))))
      (should (equal '(timestamp invocation_id app surface phase observer path
                       exit_code duration output_format error_type)
                     (mapcar #'car rec)))
      (should-not (assq 'return_value rec))
      (should-not (assq 'params rec)))))

;;; M7 programmatic invoke exactly once

(ert-deftest clime-test-result/invoke-exactly-once-lifecycle-pair ()
  "One immediate invoke = one terminal event and one started/terminal pair."
  (skip-unless (featurep 'clime-invoke))
  (clime-test-result--with-events clime-test--result-app events
    (cl-letf (((symbol-function 'clime-invoke--display-output) #'ignore)
              ((symbol-function 'display-buffer) #'ignore)
              ((symbol-function 'clime-invoke--loop)
               (lambda (&rest _) (list nil nil))))
      (clime-invoke clime-test--result-app '("missing") nil :immediate 'no-confirm))
    (should (= 1 (length (car events))))
    (should (eq 'invoke (clime-invocation-event-surface (caar events))))
    (should (eq 'not-found (clime-invocation-event-phase (caar events))))
    (let ((life (cdr events)))
      (should (equal '(started not-found) (mapcar #'clime-invocation-event-phase life)))
      (should (equal (clime-invocation-event-invocation-id (nth 0 life))
                     (clime-invocation-event-invocation-id (nth 1 life)))))))

;;; ─── Typed usage reasons, dispatch-built events, constructor authority

(ert-deftest clime-test-result/returned-usage-error-keeps-typed-reason ()
  "A returned no-value usage error keeps its reason and details on every surface,
and still renders like the signalled form."
  (let* ((app clime-test--result-proxy-app)
         (expected '(:type clime-usage-error :reason bad-clock :message "bad clock"
                     :details ((field . "clock")))))
    ;; Programmatic
    (let ((r (clime-run-result-from-values
              app (cdr (assoc "bad-usage" (clime-group-children app)))
              '("proxy-app" "bad-usage") nil)))
      (should (eq 'usage-error (clime-dispatch-response-outcome r)))
      (should (equal expected (clime-dispatch-response-error r))))
    ;; Native CLI: same bytes and exit as the signal; event keeps the reason
    (clime-test-result--with-events app events
      (let ((returned (clime-test-result--cli app '("bad-usage" "--json")))
            (signalled (clime-test-result--cli app '("bad-usage-signal" "--json"))))
        (should (equal returned signalled))
        (should (= 2 (car returned))))
      (dolist (e (car events))
        (should (eq 'usage-error (clime-invocation-event-phase e)))
        (should (equal expected (clime-dispatch-response-error
                                 (clime-invocation-event-result e))))))
    ;; HTTP result at the dispatch port
    (let ((response (clime-dispatch-run-request
                     app (clime-make-dispatch-request
                          :surface 'serve :adapter 'http :path '("bad-usage")
                          :metadata '(:method GET :body-bytes 0))
                     (clime-test-result--json-format app))))
      (should (= 400 (clime-dispatch-response-status response)))
      (should (equal expected (clime-dispatch-response-error response))))))

(ert-deftest clime-test-result/dispatch-built-events-carry-exit-projection ()
  "Route-miss, policy-rejection and fault events get the canonical exit code."
  (let ((app clime-test--result-app)
        ;; The fault row relies on the non-debug path; ERT binds
        ;; `debug-on-error' during the full suite.
        (debug-on-error nil))
    (dolist (row `((("no-such") nil not-found)
                   (("ok") ,(lambda (&rest _)
                              (clime-make-dispatch-response
                               :outcome 'rejected :body "blocked\n"
                               :adapter-data '(:http-status 405)))
                    rejected)
                   (("ok") ,(lambda (&rest _) (error "policy exploded"))
                    runtime-error)))
      (clime-test-result--with-events app events
        (let ((response (clime-dispatch-run-request
                         app (clime-make-dispatch-request
                              :surface 'serve :adapter 'http :path (car row)
                              :metadata '(:method GET :body-bytes 0))
                         nil :policy-rejector (cadr row))))
          (should (eq (nth 2 row) (clime-dispatch-response-outcome response)))
          (should (= 1 (length (car events))))
          (let ((e (caar events)))
            (should (eq (nth 2 row) (clime-invocation-event-phase e)))
            (should (eq response (clime-invocation-event-result e)))
            (should (= (clime-result-exit-code response)
                       (clime-invocation-event-exit-code e)))
            (should (= 1 (clime-invocation-event-exit-code e)))))))))

(ert-deftest clime-test-result/constructor-is-the-single-validity-authority ()
  "A failure needs a typed error; only an adapter body normalizes into one."
  (should-error (clime-make-dispatch-response :outcome 'rejected))
  (should-error (clime-make-dispatch-response :outcome 'not-found :value 1))
  (let ((r (clime-make-dispatch-response :outcome 'rejected :body "blocked\n")))
    (should (equal '(:type clime-dispatch-error :reason clime-dispatch-error
                     :message "blocked")
                   (clime-dispatch-response-error r)))
    (should (eq 'clime-dispatch-error (clime-dispatch-response-error-type r)))))

(ert-deftest clime-test-result/raw-handler-records-fail-closed ()
  "Raw records returned by a handler are revalidated: missing error or value fails."
  (dolist (cmd '("raw-failure" "raw-partial"))
    (let ((r (clime-test-result--error-type clime-test--result-proxy-app
                                            (list cmd "--json"))))
      (should (equal (list cmd 1 'clime-result-invalid 'runtime-error)
                     (cons cmd r))))))

(ert-deftest clime-test-result/raw-rendered-failure-without-error-fails-closed ()
  "An unchecked raw failure record does not become legitimate by having a body.
Only the validated constructor may synthesize the documented adapter error;
`clime-run--revalidate' must not apply that legacy normalization to a raw
struct returned by a handler.  The record's format matches the active one, so
the rendered-body format check does not catch it first."
  (let ((r (clime-test-result--error-type clime-test--result-proxy-app
                                          '("raw-rendered-failure" "--json"))))
    (should (equal '(1 clime-result-invalid runtime-error) r)))
  ;; Control: the validated legacy constructor still normalizes a body.
  (should (eq 'clime-dispatch-error
              (clime-dispatch-response-error-type
               (clime-make-dispatch-response :outcome 'rejected :body "denied\n")))))

;;; ─── Invoke quit paths and loop feedback ─────────────────────────────

(defconst clime-test-result--invoke-result-keys
  '(:result :outcome :value :value-p :error)
  "Additive programmatic invoke keys.")

(defun clime-test-result--assert-no-run-keys (plist)
  "Assert PLIST carries every result key, present and nil (no handler ran)."
  (dolist (key clime-test-result--invoke-result-keys)
    (should (equal (list key t nil)
                   (list key (and (plist-member plist key) t)
                         (plist-get plist key))))))

(ert-deftest clime-test-result/invoke-quit-paths-carry-nil-result-keys ()
  "Ask-phase cancel and immediate decline return the result keys, nil."
  (skip-unless (featurep 'clime-invoke))
  (cl-letf (((symbol-function 'display-buffer) #'ignore)
            ((symbol-function 'clime-invoke--display-output) #'ignore)
            ((symbol-function 'clime-invoke--loop)
             (lambda (&rest _) (error "Loop should not be entered")))
            ((symbol-function 'read-string)
             (lambda (&rest _) (signal 'quit nil)))
            ((symbol-function 'y-or-n-p) (lambda (_prompt) nil)))
    (let ((cancelled (clime-invoke clime-test--result-app '("matrix") nil :ask t))
          (declined (clime-invoke clime-test--result-app '("ok") nil :immediate t)))
      (should-not (plist-get cancelled :exit))
      (should-not (plist-get declined :exit))
      (clime-test-result--assert-no-run-keys cancelled)
      (clime-test-result--assert-no-run-keys declined))))

(ert-deftest clime-test-result/invoke-loop-failure-feedback-is-canonical ()
  "Interactive failure feedback is the outcome plus the typed error message."
  (skip-unless (featurep 'clime-invoke))
  (dolist (row '(("missing" . "not-found: No such note")
                 ("boom" . "runtime-error: kaboom")))
    (let ((keys (list ?\r 27))
          (shown nil)
          (clime-invoke--values '())
          (app (clime--prepare-tree clime-test--result-app)))
      (cl-letf (((symbol-function 'read-key) (lambda (&rest _) (pop keys)))
                ((symbol-function 'display-buffer) #'ignore)
                ((symbol-function 'clime-invoke--render)
                 (lambda (_node _key-map error-msg &rest _)
                   (when error-msg (push error-msg shown)))))
        (clime-invoke--loop app (cdr (assoc (car row) (clime-group-children app)))
                            (list "result-app" (car row))))
      (should (equal (list (car row) (list (cdr row)))
                     (list (car row) shown))))))

(ert-deftest clime-test-result/empty-vectors-are-wire-leaves ()
  "Canonical repeated [] remain valid details through the real JSON boundary."
  (let* ((details (json-parse-string "{\"a\":[],\"b\":[],\"nested\":{\"evidence\":[]}}"))
         (app (clime-make-app
               :name "empty-details" :json-mode t
               :handler (lambda (_ctx)
                          (signal 'clime-rejected
                                  (list "Refused" :reason 'fixture-refused :details details)))))
         (result (clime-test-result--cli app '("--json")))
         (object (json-parse-string (cdr result) :false-object :json-false))
         (failure (gethash "error" object))
         (saved (gethash "details" failure)))
    (should-not (clime-dispatch--wire-data-violation details))
    (should (= 1 (car result)))
    (should (eq :json-false (gethash "ok" object)))
    (should (equal "fixture-refused" (gethash "reason" failure)))
    (should (equal [] (gethash "a" saved)))
    (should (equal [] (gethash "b" saved)))
    (should (equal [] (gethash "evidence" (gethash "nested" saved))))))

(ert-deftest clime-test-result/empty-vector-leaf-does-not-hide-forbidden-data ()
  "Empty vectors do not exempt nonempty sharing, cycles or forbidden objects."
  (let* ((shared (vector []))
         (cycle (vector nil))
         (record (record 'fixture))
         (table (make-char-table nil)))
    (aset cycle 0 cycle)
    (dolist (value (list (vector shared shared) cycle
                        (vector [] record) (vector [] table)
                        (vector [] (lambda () nil))))
      (should (clime-dispatch--wire-data-violation value)))
    (let ((shared (vector 1)))
      (should (equal "shared or circular structure"
                     (clime-dispatch--wire-data-violation (vector shared shared)))))
    (should-not (clime-dispatch--wire-data-violation (vector [] [])))))

(provide 'clime-result-tests)
;;; clime-result-tests.el ends here
