;;; clime-run-tests.el --- Tests for clime-run  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Tests for the dispatch/runner layer.

;;; Code:

(require 'ert)
(require 'clime-core)
(require 'clime-dsl)
(require 'clime-run)
(require 'clime-dispatch)
(require 'clime-test-helpers)

;;; ─── Test Fixtures ──────────────────────────────────────────────────────

(defvar clime-test--run-output nil
  "Captures output from clime-run during tests.")

(defmacro clime-test-with-run-output (&rest body)
  "Execute BODY capturing princ output to `clime-test--run-output'."
  (declare (indent 0) (debug t))
  `(let ((clime-test--run-output ""))
     (cl-letf (((symbol-function 'princ)
                (lambda (obj &optional _stream)
                  (setq clime-test--run-output
                        (concat clime-test--run-output
                                (if (stringp obj) obj (format "%s" obj)))))))
       ,@body)))

(eval '(clime-app clime-test--run-app
         :version "1.0"
         (clime-option verbose ("-v" "--verbose") :count t)
         (clime-command echo
           :help "Echo a message"
           (clime-arg msg :help "Message to echo")
           (clime-handler (ctx)
             (clime-ctx-get ctx 'msg)))
         (clime-command fail
           :help "Always fails"
           (clime-handler (ctx)
             (error "Something went wrong")))
         (clime-command quiet
           :help "Returns nil"
           (clime-handler (ctx)
             nil)))
      t)

;;; ─── Success Cases ──────────────────────────────────────────────────────

(ert-deftest clime-test-run/success-returns-0 ()
  "Successful command returns exit code 0."
  (let ((code (clime-run clime-test--run-app '("echo" "hello"))))
    (should (= code 0))))

(ert-deftest clime-test-run/handler-receives-context ()
  "Handler receives a clime-context with parsed params."
  (clime-test-with-run-output
    (clime-run clime-test--run-app '("echo" "hello"))
    (should (equal clime-test--run-output "hello"))))

(ert-deftest clime-test-run/nil-return-no-output ()
  "Handler returning nil produces no output."
  (clime-test-with-run-output
    (let ((code (clime-run clime-test--run-app '("quiet"))))
      (should (= code 0))
      (should (equal clime-test--run-output "")))))

(ert-deftest clime-test-run/root-options-in-context ()
  "Root options are available in handler context."
  (let* ((captured-ctx nil)
         (opt (clime-make-option :name 'verbose :flags '("-v") :count t))
         (cmd (clime-make-command :name "test" :handler
                                  (lambda (ctx) (setq captured-ctx ctx) nil)))
         (app (clime-make-app :name "t" :version "1"
                              :options (list opt)
                              :children (list (cons "test" cmd)))))
    (clime-run app '("-v" "test"))
    (should (= (clime-ctx-get captured-ctx 'verbose) 1))))

;;; ─── Error Handling ─────────────────────────────────────────────────────

(ert-deftest clime-test-run/usage-error-returns-2 ()
  "Usage error returns exit code 2."
  (clime-test-with-run-output
    (let ((code (clime-run clime-test--run-app '("echo"))))  ;; missing arg
      (should (= code 2)))))

(ert-deftest clime-test-run/usage-error-prints-message ()
  "Usage error prints error message to stderr (message)."
  (let ((msgs (clime-test-with-messages
                (clime-run clime-test--run-app '("echo")))))
    (should (cl-some (lambda (m) (string-match-p "Error:" m)) msgs))))

(ert-deftest clime-test-run/unknown-option-returns-2 ()
  "Unknown option returns exit code 2."
  (clime-test-with-run-output
    (let ((code (clime-run clime-test--run-app '("echo" "--bogus" "hi"))))
      (should (= code 2)))))

(ert-deftest clime-test-run/runtime-error-returns-1 ()
  "Runtime error in handler returns exit code 1."
  (let ((debug-on-error nil))
    (clime-test-with-run-output
      (let ((code (clime-run clime-test--run-app '("fail"))))
        (should (= code 1))))))

(ert-deftest clime-test-run/runtime-error-prints-message ()
  "Runtime error prints error message to stderr (message)."
  (let ((debug-on-error nil))
    (let ((msgs (clime-test-with-messages
                  (clime-run clime-test--run-app '("fail")))))
      (should (cl-some (lambda (m) (string-match-p "Error:" m)) msgs)))))

;;; ─── Help / Version ─────────────────────────────────────────────────────

(ert-deftest clime-test-run/help-returns-0 ()
  "--help returns exit code 0."
  (clime-test-with-run-output
    (let ((code (clime-run clime-test--run-app '("--help"))))
      (should (= code 0)))))

(ert-deftest clime-test-run/version-returns-0 ()
  "--version returns exit code 0."
  (clime-test-with-run-output
    (let ((code (clime-run clime-test--run-app '("--version"))))
      (should (= code 0))
      (should (string-match-p "1\\.0" clime-test--run-output)))))

(ert-deftest clime-test-run/help-at-command-returns-0 ()
  "--help at command level returns exit code 0."
  (clime-test-with-run-output
    (let ((code (clime-run clime-test--run-app '("echo" "--help"))))
      (should (= code 0)))))

;;; ─── Debug Mode ────────────────────────────────────────────────────────

(ert-deftest clime-test-run/debug-mode-propagates-error ()
  "When debug-on-error is non-nil, runtime errors re-signal."
  (let ((debug-on-error t))
    (should-error (clime-run clime-test--run-app '("fail"))
                  :type 'error)))

;;; ─── Error Formatter Slot ──────────────────────────────────────────────

(ert-deftest clime-test-run/error-formatter-slot ()
  "Custom error-handler on active format changes error output."
  (let* ((captured '())
         (clime-out--active-format
          (clime-make-output-format
           :name 'text :flags '("--text") :streaming t
           :encoder (lambda (data) (format "%s" data))
           :error-handler (lambda (msg) (push msg captured)))))
    (clime-run clime-test--run-app '("echo"))  ;; missing arg
    (should (cl-some (lambda (m) (string-match-p "Missing" m)) captured))))

;;; ─── Output Protocol ───────────────────────────────────────────────────

(ert-deftest clime-test-run/non-string-return-princ ()
  "Handler returning a non-string value gets princ'd."
  (let* ((cmd (clime-make-command :name "num" :handler (lambda (_ctx) 42)))
         (app (clime-make-app :name "t" :version "1"
                              :children (list (cons "num" cmd)))))
    (clime-test-with-run-output
      (let ((code (clime-run app '("num"))))
        (should (= code 0))
        (should (equal clime-test--run-output "42"))))))

;;; ─── Help Output Content ──────────────────────────────────────────────

(ert-deftest clime-test-run/help-prints-usage ()
  "--help prints Usage line to stdout."
  (clime-test-with-run-output
    (clime-run clime-test--run-app '("--help"))
    (should (string-match-p "Usage:" clime-test--run-output))))

(ert-deftest clime-test-run/version-prints-app-name ()
  "--version output includes app name."
  (clime-test-with-run-output
    (clime-run clime-test--run-app '("--version"))
    (should (string-match-p "clime-test--run-app" clime-test--run-output))))

(ert-deftest clime-test-run/no-args-shows-help ()
  "App with children and no args triggers help (exit 0)."
  (clime-test-with-run-output
    (let ((code (clime-run clime-test--run-app '())))
      (should (= code 0))
      (should (string-match-p "Usage:" clime-test--run-output)))))

;;; ─── Group Dispatch ───────────────────────────────────────────────────

(ert-deftest clime-test-run/group-dispatch ()
  "Dispatch through a group to a leaf command."
  (let* ((cmd (clime-make-command :name "add" :handler
                                  (lambda (ctx) (clime-ctx-get ctx 'id))))
         (grp (clime-make-group :name "dep"
                                :children (list (cons "add" cmd))))
         (app (clime-make-app :name "t" :version "1"
                              :children (list (cons "dep" grp)))))
    (setf (clime-command-args cmd)
          (list (clime-make-arg :name 'id)))
    (clime-test-with-run-output
      (let ((code (clime-run app '("dep" "add" "foo"))))
        (should (= code 0))
        (should (equal clime-test--run-output "foo"))))))

;;; ─── Error Formatter Edge Cases ───────────────────────────────────────

(ert-deftest clime-test-run/error-formatter-runtime ()
  "Custom error-handler on active format handles runtime errors too."
  (let* ((debug-on-error nil)
         (captured nil)
         (clime-out--active-format
          (clime-make-output-format
           :name 'text :flags '("--text") :streaming t
           :encoder (lambda (data) (format "%s" data))
           :error-handler (lambda (msg) (setq captured msg)))))
    (clime-run clime-test--run-app '("fail"))
    (should (stringp captured))
    (should (string-match-p "went wrong" captured))))

(ert-deftest clime-test-run/debug-mode-does-not-affect-usage-error ()
  "debug-on-error does NOT propagate usage errors (they are expected)."
  (let ((debug-on-error t))
    (let ((code (clime-run clime-test--run-app '("echo"))))
      (should (= code 2)))))

;;; ─── Group Invoke Dispatch ───────────────────────────────────────────

(ert-deftest clime-test-run/group-invoke-dispatch ()
  "Group with :handler handler dispatches through clime-run."
  (let* ((cmd (clime-make-command :name "detail" :handler
                                  (lambda (_ctx) "detailed")))
         (grp (clime-make-group :name "status"
                                :handler (lambda (_ctx) "overview")
                                :children (list (cons "detail" cmd))))
         (app (clime-make-app :name "t" :version "1"
                              :children (list (cons "status" grp)))))
    (clime-test-with-run-output
      (let ((code (clime-run app '("status"))))
        (should (= code 0))
        (should (equal clime-test--run-output "overview"))))))

(ert-deftest clime-test-run/group-invoke-subcommand-still-works ()
  "Group with :handler still dispatches to subcommand when given."
  (let* ((cmd (clime-make-command :name "detail" :handler
                                  (lambda (_ctx) "detailed")))
         (grp (clime-make-group :name "status"
                                :handler (lambda (_ctx) "overview")
                                :children (list (cons "detail" cmd))))
         (app (clime-make-app :name "t" :version "1"
                              :children (list (cons "status" grp)))))
    (clime-test-with-run-output
      (let ((code (clime-run app '("status" "detail"))))
        (should (= code 0))
        (should (equal clime-test--run-output "detailed"))))))

;;; ─── Run Batch ──────────────────────────────────────────────────────

(ert-deftest clime-test-run/run-batch-strips-leading-dash-dash ()
  "clime-run-batch strips leading \"--\" from command-line-args-left."
  (let* ((exit-code nil)
         (cmd (clime-make-command :name "echo"
                                  :handler (lambda (ctx) (clime-ctx-get ctx 'msg))
                                  :args (list (clime-make-arg :name 'msg))))
         (app (clime-make-app :name "t" :version "1"
                              :children (list (cons "echo" cmd))))
         (command-line-args-left '("--" "echo" "hi")))
    (cl-letf (((symbol-function 'kill-emacs)
               (lambda (code) (setq exit-code code))))
      (clime-test-with-run-output
        (clime-run-batch app)
        (should (= exit-code 0))
        (should (equal clime-test--run-output "hi"))
        ;; command-line-args-left should be cleared
        (should (null command-line-args-left))))))

;;; ─── Help Before Subcommand ─────────────────────────────────────────

(ert-deftest clime-test-run/help-before-subcommand ()
  "--help install shows install help, same as install --help."
  (clime-test-with-run-output
    (let ((code (clime-run clime-test--run-app '("--help" "echo"))))
      (should (= code 0))
      (should (string-match-p "Echo a message" clime-test--run-output)))))

(ert-deftest clime-test-run/help-before-group-subcommand ()
  "--help group cmd descends into group then command."
  (let* ((cmd (clime-make-command :name "add" :handler #'ignore
                                  :help "Add a dep"))
         (grp (clime-make-group :name "dep"
                                :children (list (cons "add" cmd))))
         (app (clime-make-app :name "t" :version "1"
                              :children (list (cons "dep" grp)))))
    (clime-test-with-run-output
      (let ((code (clime-run app '("--help" "dep" "add"))))
        (should (= code 0))
        (should (string-match-p "Add a dep" clime-test--run-output))
        (should (string-match-p "Usage: t dep add" clime-test--run-output))))))

;;; ─── Missing Subcommand Shows Help ──────────────────────────────────

(ert-deftest clime-test-run/missing-subcommand-shows-help ()
  "Group without handler shows help when no subcommand given."
  (let* ((cmd (clime-make-command :name "add" :handler #'ignore))
         (grp (clime-make-group :name "dep"
                                :children (list (cons "add" cmd))))
         (app (clime-make-app :name "t" :version "1"
                              :children (list (cons "dep" grp)))))
    (clime-test-with-run-output
      (let ((code (clime-run app '("dep"))))
        (should (= code 0))
        (should (string-match-p "Usage: t dep" clime-test--run-output))
        (should (string-match-p "Commands:" clime-test--run-output))))))

;;; ─── Usage Error Hint ──────────────────────────────────────────────

(ert-deftest clime-test-run/usage-error-shows-help-hint ()
  "Usage errors include a 'Try ... --help' hint."
  (let ((msgs (clime-test-with-messages
                (clime-run clime-test--run-app '("echo")))))
    (should (cl-some (lambda (m) (string-match-p "Try.*--help" m)) msgs))))

(ert-deftest clime-test-run/usage-error-hint-includes-path ()
  "Usage error hint includes the correct command path."
  (let* ((cmd (clime-make-command :name "add" :handler #'ignore
                                  :args (list (clime-make-arg :name 'id))))
         (grp (clime-make-group :name "dep"
                                :children (list (cons "add" cmd))))
         (app (clime-make-app :name "t" :version "1"
                              :children (list (cons "dep" grp)))))
    (let ((msgs (clime-test-with-messages
                  (clime-run app '("dep" "add")))))
      (should (cl-some (lambda (m) (string-match-p "t dep add --help" m)) msgs)))))

(ert-deftest clime-test-run/usage-error-non-list-err-path-no-crash ()
  "Usage error with non-list third element (e.g. :params) does not crash.
The parser enriches conformer errors with display-path, but a handler
could signal with non-standard data.  The guard must handle this."
  (let* ((cmd (clime-make-command
               :name "go"
               :handler (lambda (_ctx)
                          (signal 'clime-usage-error
                                  (list "bad input" :params '(a b))))))
         (app (clime-make-app :name "t" :version "1"
                              :children (list (cons "go" cmd)))))
    ;; :params keyword as third element — must not crash string-join
    (let ((code (clime-run app '("go"))))
      (should (= code 2)))))

;;; ─── Setup Hook ────────────────────────────────────────────────────────

(ert-deftest clime-test-run/setup-hook-called ()
  "Setup hook is called with app and parse-result before handler."
  (let* ((setup-called nil)
         (handler-called nil)
         (cmd (clime-make-command :name "go" :handler
                                  (lambda (_ctx) (setq handler-called t) nil)))
         (app (clime-make-app :name "t" :version "1"
                              :setup (lambda (a result)
                                       (should (clime-app-p a))
                                       (should (clime-parse-result-p result))
                                       (should-not handler-called)
                                       (setq setup-called t))
                              :children (list (cons "go" cmd)))))
    (clime-run app '("go"))
    (should setup-called)
    (should handler-called)))

(ert-deftest clime-test-run/setup-hook-receives-parsed-values ()
  "Setup hook receives parse-result with typed param values."
  (let* ((captured-result nil)
         (opt (clime-make-option :name 'verbose :flags '("-v") :count t))
         (cmd (clime-make-command :name "go" :handler (lambda (_ctx) nil)))
         (app (clime-make-app :name "t" :version "1"
                              :options (list opt)
                              :setup (lambda (_app result)
                                       (setq captured-result result))
                              :children (list (cons "go" cmd)))))
    (clime-run app '("-v" "go"))
    (should captured-result)
    (should (equal (plist-get (clime-parse-result-params captured-result)
                              'verbose)
                   1))))

(ert-deftest clime-test-run/setup-hook-influences-dynamic-choices ()
  "Setup hook can set state that dynamic :choices reads in pass 2."
  (let* ((allowed-values nil)
         (opt (clime-make-option :name 'level :flags '("--level")
                                  :choices (lambda () allowed-values)))
         (cmd (clime-make-command :name "go" :handler (lambda (_ctx) nil)
                                  :options (list opt)))
         (app (clime-make-app :name "t" :version "1"
                              :setup (lambda (_app _result)
                                       (setq allowed-values '("low" "high")))
                              :children (list (cons "go" cmd)))))
    ;; Dynamic choices resolved in pass 2 after setup sets allowed-values
    (let ((code (clime-run app '("go" "--level" "high"))))
      (should (= code 0)))))

(ert-deftest clime-test-run/static-choices-validated-in-pass-1 ()
  "Static :choices (literal list) are validated during pass 1."
  (let* ((opt (clime-make-option :name 'level :flags '("--level")
                                  :choices '("low" "high")))
         (cmd (clime-make-command :name "go" :handler (lambda (_ctx) nil)
                                  :options (list opt)))
         (app (clime-make-app :name "t" :version "1"
                              :children (list (cons "go" cmd)))))
    ;; "bogus" is not in static choices — error even without setup
    (let ((code (clime-run app '("go" "--level" "bogus"))))
      (should (= code 2)))))

(ert-deftest clime-test-run/setup-hook-error-returns-1 ()
  "Setup hook error is treated as runtime error (exit code 1)."
  (let* ((debug-on-error nil)
         (cmd (clime-make-command :name "go" :handler (lambda (_ctx) nil)))
         (app (clime-make-app :name "t" :version "1"
                              :setup (lambda (_app _result) (error "Setup failed"))
                              :children (list (cons "go" cmd)))))
    (let ((code (clime-run app '("go"))))
      (should (= code 1)))))

(ert-deftest clime-test-run/no-setup-hook-works ()
  "App without :setup works normally."
  (let* ((cmd (clime-make-command :name "go" :handler (lambda (_ctx) "ok")))
         (app (clime-make-app :name "t" :version "1"
                              :children (list (cons "go" cmd)))))
    (clime-test-with-run-output
      (let ((code (clime-run app '("go"))))
        (should (= code 0))
        (should (equal clime-test--run-output "ok"))))))

;;; ─── clime-run--execute ─────────────────────────────────────────────

(ert-deftest clime-test-run/execute-returns-0-on-success ()
  "Successful handler returns a completed result that projects to exit 0."
  (let ((ctx (clime-context--create :app nil :command nil :path nil :params nil))
        (result nil))
    (with-output-to-string
      (setq result (clime-run--execute (lambda (_) "ok") ctx)))
    (should (eq 'completed (clime-dispatch-response-outcome result)))
    (should (= 0 (clime-result-exit-code result)))))

(ert-deftest clime-test-run/execute-re-signals-usage-error ()
  "Usage error is re-signaled to caller."
  (let ((ctx (clime-context--create :app nil :command nil :path nil :params nil)))
    (should-error
     (clime-run--execute (lambda (_) (signal 'clime-usage-error '("bad"))) ctx)
     :type 'clime-usage-error)))

(ert-deftest clime-test-run/execute-re-signals-help-requested ()
  "Help-requested is re-signaled to caller."
  (let ((ctx (clime-context--create :app nil :command nil :path nil :params nil)))
    (should-error
     (clime-run--execute (lambda (_) (signal 'clime-help-requested '(:node nil))) ctx)
     :type 'clime-help-requested)))

(ert-deftest clime-test-run/execute-generic-error-returns-1 ()
  "Generic error returns a runtime-error result (exit 1) when debug-on-error is nil."
  (let ((debug-on-error nil)
        (ctx (clime-context--create :app nil :command nil :path nil :params nil))
        (result nil))
    (with-output-to-string
      (setq result (clime-run--execute (lambda (_) (error "boom")) ctx)))
    (should (eq 'runtime-error (clime-dispatch-response-outcome result)))
    (should (= 1 (clime-result-exit-code result)))))

;;; ─── removed after-execute hook ─────────────────────────────────────────

(ert-deftest clime-test-run/after-execute-api-is-removed ()
  "The legacy app accessor and runtime firing path no longer exist."
  (should-not (fboundp 'clime-app-after-execute))
  (should-not (fboundp 'clime-run--fire-after-execute)))

(ert-deftest clime-test-run/after-execute-dsl-keyword-is-rejected ()
  "The DSL rejects the removed :after-execute keyword."
  (should-error
   (eval '(clime-app clime-test--removed-after-execute
            :after-execute (lambda (_ctx _code _duration) nil)
            (clime-command go (clime-handler (_ctx) nil)))
         t)))

;;; ─── on-invocation (unified lifecycle hook) ─────────────────────────────

(defvar clime-test--oi-hits 0
  "Number of times `clime-test--oi-counter' has fired.")

(defvar clime-test--lifecycle-bare-phases nil
  "Phases captured by the bare lifecycle DSL fixture.")

(defun clime-test--lifecycle-bare-hook (event)
  "Capture EVENT phase for the bare lifecycle DSL fixture."
  (push (clime-invocation-event-phase event)
        clime-test--lifecycle-bare-phases))

(defun clime-test--oi-counter (_ev)
  "Increment `clime-test--oi-hits' for on-invocation tests."
  (setq clime-test--oi-hits (1+ clime-test--oi-hits)))

(defmacro clime-test--with-oi-app (sym events &rest body)
  "Define a fresh app SYM with an :on-invocation hook collecting into EVENTS.
The app exposes:
  go      — success handler (prints \"done\")
  boom    — runtime error handler
  grp     — group WITHOUT a handler (no-handler path)
BODY runs with the app defined and the hook installed."
  (declare (indent 2))
  `(let ((,events nil))
     (eval '(clime-app ,sym
              :version "9.9"
              (clime-command go
                :help "Go"
                (clime-arg name :optional :default "world" :help "Name")
                (clime-handler (ctx) (princ "done") nil))
              (clime-command boom
                :help "Boom"
                (clime-handler (ctx) (error "kaboom")))
              (clime-group grp
                :help "Group, no handler"
                (clime-command leaf
                  :help "Leaf"
                  (clime-handler (ctx) nil))))
           t)
     (setf (clime-app-on-invocation ,sym)
           (list (lambda (ev) (push ev ,events))))
     ,@body))

(ert-deftest clime-test-run/lifecycle-starts-before-setup-and-keeps-completion-hooks-terminal ()
  "Lifecycle observers see a start before setup; completion hooks do not."
  (let ((debug-on-error nil)
        (lifecycle nil)
        (completed nil))
    (eval '(clime-app clime-test--lifecycle-setup
             :setup (lambda (_app _result) (error "setup exploded"))
             (clime-command go (clime-handler (_ctx) nil)))
          t)
    (setf (clime-app-on-lifecycle clime-test--lifecycle-setup)
          (list (lambda (event) (push event lifecycle)))
          (clime-app-on-invocation clime-test--lifecycle-setup)
          (list (lambda (event) (push event completed))))
    (with-output-to-string
      (should (= 1 (clime-run clime-test--lifecycle-setup '("go")))))
    (setq lifecycle (nreverse lifecycle))
    (should (= 2 (length lifecycle)))
    (should (eq 'started (clime-invocation-event-phase (car lifecycle))))
    (should (eq 'runtime-error
                (clime-invocation-event-phase (cadr lifecycle))))
    (should (equal (clime-invocation-event-invocation-id (car lifecycle))
                   (clime-invocation-event-invocation-id (cadr lifecycle))))
    (should (= 1 (length completed)))
    (should (eq 'runtime-error
                (clime-invocation-event-phase (car completed))))))

(ert-deftest clime-test-run/lifecycle-debug-resignal-uses-abort-finalizer ()
  "A debug re-signal leaves runner cleanup but shutdown emits `aborted'."
  (let ((events nil)
        (debug-on-error t)
        (finalizer nil))
    (eval '(clime-app clime-test--lifecycle-debug
             (clime-command boom (clime-handler (_ctx) (error "boom"))))
          t)
    (setf (clime-app-on-lifecycle clime-test--lifecycle-debug)
          (list (lambda (event) (push event events))))
    (let ((original-add-hook (symbol-function 'add-hook)))
      (cl-letf (((symbol-function 'add-hook)
                 (lambda (hook function &rest args)
                   (when (eq hook 'kill-emacs-hook)
                     (setq finalizer function))
                   (apply original-add-hook hook function args))))
        (should-error (with-output-to-string
                        (clime-run clime-test--lifecycle-debug '("boom"))))))
    (should (= 1 (length events)))
    (should finalizer)
    (should (memq finalizer kill-emacs-hook))
    (funcall finalizer)
    (remove-hook 'kill-emacs-hook finalizer)
    (setq events (nreverse events))
    (should (equal '(started aborted)
                   (mapcar #'clime-invocation-event-phase events)))
    (should-not (clime-invocation-event-returned-p (cadr events)))))

(ert-deftest clime-test-run/lifecycle-nested-dispatches-have-distinct-paired-ids ()
  "Each request inside a CLI worker gets its own lifecycle boundary."
  (let ((events nil)
        (kill-emacs-hook nil))
    (eval '(clime-app clime-test--lifecycle-nested-dispatch
             (clime-command serve
               (clime-handler (_ctx)
                 (dotimes (_ 2)
                   (clime-dispatch-run-request
                    clime-test--lifecycle-nested-dispatch
                    (clime-make-dispatch-request
                     :surface 'serve :adapter 'http :path '("child"))))))
             (clime-command child (clime-handler (_ctx) nil)))
          t)
    (setf (clime-app-on-lifecycle clime-test--lifecycle-nested-dispatch)
          (list (lambda (event) (push event events))))
    (with-output-to-string
      (should (= 0 (clime-run clime-test--lifecycle-nested-dispatch
                              '("serve")))))
    (setq events (nreverse events))
    (should (= 6 (length events)))
    (should-not (memq 'aborted
                      (mapcar #'clime-invocation-event-phase events)))
    (let ((pairs (make-hash-table :test #'equal)))
      (dolist (event events)
        (push (clime-invocation-event-phase event)
              (gethash (clime-invocation-event-invocation-id event) pairs))
        (puthash (clime-invocation-event-invocation-id event)
                 (gethash (clime-invocation-event-invocation-id event) pairs)
                 pairs))
      (should (= 3 (hash-table-count pairs)))
      (maphash (lambda (_id phases)
                 (should (equal '(completed started) phases)))
               pairs))
    ;; A normal terminal unregisters the finalizer at that same boundary.
    (should-not kill-emacs-hook)))

(ert-deftest clime-test-run/lifecycle-nested-values-does-not-close-outer-pair ()
  "Trusted nested execution preserves completion hooks without a lifecycle terminal."
  (let ((lifecycle nil)
        (completed nil))
    (eval '(clime-app clime-test--lifecycle-nested-values
             (clime-command parent
               (clime-handler (_ctx)
                 (clime-run-from-values
                  clime-test--lifecycle-nested-values
                  (cdr (assoc "child"
                              (clime-group-children
                               clime-test--lifecycle-nested-values)))
                  '("clime-test--lifecycle-nested-values" "child") nil)
                 nil))
             (clime-command child (clime-handler (_ctx) nil)))
          t)
    (setf (clime-app-on-lifecycle clime-test--lifecycle-nested-values)
          (list (lambda (event) (push event lifecycle)))
          (clime-app-on-invocation clime-test--lifecycle-nested-values)
          (list (lambda (event) (push event completed))))
    (with-output-to-string
      (should (= 0 (clime-run clime-test--lifecycle-nested-values
                              '("parent")))))
    (setq lifecycle (nreverse lifecycle)
          completed (nreverse completed))
    (should (equal '(started completed)
                   (mapcar #'clime-invocation-event-phase lifecycle)))
    (should (equal (clime-invocation-event-invocation-id (car lifecycle))
                   (clime-invocation-event-invocation-id (cadr lifecycle))))
    ;; This legacy completion behavior predates lifecycle telemetry and remains
    ;; intentionally distinct from lifecycle boundary ownership.
    (should (equal '(run-from-values cli)
                   (mapcar #'clime-invocation-event-surface completed)))))

(ert-deftest clime-test-run/lifecycle-honors-supervisor-invocation-id ()
  "A propagated supervisor ID correlates both local lifecycle events."
  (let ((events nil)
        (clime-run--supervisor-invocation-id-consumed nil)
        (process-environment
         (cons "CLIME_INVOCATION_ID=supervised-invocation-42" process-environment)))
    (eval '(clime-app clime-test--lifecycle-env
             (clime-command go (clime-handler (_ctx) nil)))
          t)
    (setf (clime-app-on-lifecycle clime-test--lifecycle-env)
          (list (lambda (event) (push event events))))
    (with-output-to-string (clime-run clime-test--lifecycle-env '("go")))
    (should (equal '("supervised-invocation-42" "supervised-invocation-42")
                   (mapcar #'clime-invocation-event-invocation-id
                           (nreverse events))))))

(ert-deftest clime-test-run/lifecycle-consumes-supervisor-id-once ()
  "A process-level supervisor ID cannot collapse later invocation boundaries."
  (let ((events nil)
        (clime-run--supervisor-invocation-id-consumed nil)
        (process-environment
         (cons "CLIME_INVOCATION_ID=supervised-invocation-once" process-environment)))
    (eval '(clime-app clime-test--lifecycle-env-once
             (clime-command go (clime-handler (_ctx) nil)))
          t)
    (setf (clime-app-on-lifecycle clime-test--lifecycle-env-once)
          (list (lambda (event) (push event events))))
    (with-output-to-string
      (clime-run clime-test--lifecycle-env-once '("go"))
      (clime-run clime-test--lifecycle-env-once '("go")))
    (let ((ids (mapcar #'clime-invocation-event-invocation-id
                        (nreverse events))))
      (should (equal (nth 0 ids) "supervised-invocation-once"))
      (should (equal (nth 0 ids) (nth 1 ids)))
      (should (equal (nth 2 ids) (nth 3 ids)))
      (should-not (equal (nth 0 ids) (nth 2 ids))))))

(ert-deftest clime-test-run/lifecycle-direct-invoke-surface-starts-its-own-pair ()
  "The interactive trusted runner starts a distinct invoke lifecycle pair."
  (let ((events nil))
    (eval '(clime-app clime-test--lifecycle-invoke
             (clime-command go (clime-handler (_ctx) nil)))
          t)
    (setf (clime-app-on-lifecycle clime-test--lifecycle-invoke)
          (list (lambda (event) (push event events))))
    (let* ((node (cdr (assoc "go"
                             (clime-group-children clime-test--lifecycle-invoke))))
           (clime--invocation-surface 'invoke))
      (clime-run-from-values clime-test--lifecycle-invoke node
                             '("clime-test--lifecycle-invoke" "go") nil))
    (setq events (nreverse events))
    (should (equal '(started completed)
                   (mapcar #'clime-invocation-event-phase events)))
    (should (eq 'invoke (clime-invocation-event-surface (car events))))))

(ert-deftest clime-test-run/lifecycle-dsl-normalizes-a-bare-hook ()
  "The DSL accepts one lifecycle function without requiring a list wrapper."
  (setq clime-test--lifecycle-bare-phases nil)
  (eval '(clime-app clime-test--lifecycle-bare
           :on-lifecycle #'clime-test--lifecycle-bare-hook
           (clime-command go (clime-handler (_ctx) nil)))
        t)
  (with-output-to-string (clime-run clime-test--lifecycle-bare '("go")))
  (should (equal '(completed started) clime-test--lifecycle-bare-phases)))

(ert-deftest clime-test-run/lifecycle-start-hook-does-not-pollute-captured-output ()
  "A lifecycle hook may write to stdout without altering captured command output."
  (let ((events nil))
    (eval '(clime-app clime-test--lifecycle-capture
             (clime-command go (clime-handler (_ctx) (princ "command"))))
          t)
    (setf (clime-app-on-lifecycle clime-test--lifecycle-capture)
          (list (lambda (event) (push event events) (princ "lifecycle"))))
    (let* ((node (cdr (assoc "go"
                             (clime-group-children
                              clime-test--lifecycle-capture))))
           (path '("clime-test--lifecycle-capture" "go"))
           (baseline (progn
                       (setf (clime-app-on-lifecycle
                              clime-test--lifecycle-capture) nil)
                       (clime-run-from-values
                        clime-test--lifecycle-capture node path nil))))
      (setf (clime-app-on-lifecycle clime-test--lifecycle-capture)
            (list (lambda (event) (push event events) (princ "lifecycle"))))
      (with-temp-buffer
        (let ((standard-output (current-buffer)))
          (let ((result (clime-run-from-values
                         clime-test--lifecycle-capture node path nil)))
            (should (equal (cdr baseline) (cdr result))))
          (should (equal "lifecyclelifecycle" (buffer-string)))))
      (should (= 2 (length events))))))

(ert-deftest clime-test-run/on-invocation-success ()
  "Unified hook fires once on success with a fully-populated event."
  (clime-test--with-oi-app clime-test--oi-ok evs
    (should (equal "done"
                   (with-output-to-string
                     (clime-run clime-test--oi-ok '("go" "Ada")))))
    (should (= 1 (length evs)))
    (let ((ev (car evs)))
      (should (clime-invocation-event-p ev))
      (should (eq 'cli (clime-invocation-event-surface ev)))
      (should (eq 'completed (clime-invocation-event-phase ev)))
      (should (= 0 (clime-invocation-event-exit-code ev)))
      (should (equal '("go" "Ada") (clime-invocation-event-argv ev)))
      (should (equal '("clime-test--oi-ok" "go") (clime-invocation-event-path ev)))
      (should (clime-context-p (clime-invocation-event-context ev)))
      (should (equal "Ada" (plist-get (clime-invocation-event-params ev) 'name)))
      (should (equal '(name "Ada")
                     (clime-invocation-event-provided-params ev)))
      (should (clime-invocation-event-handler-invoked-p ev))
      (should (floatp (clime-invocation-event-execution-duration ev)))
      (should (>= (clime-invocation-event-execution-duration ev) 0.0))
      (should (clime-invocation-event-returned-p ev))
      (should (null (clime-invocation-event-return-value ev)))
      (should (null (clime-invocation-event-adapter ev)))
      (should (null (clime-invocation-event-response-status ev)))
      (should (floatp (clime-invocation-event-start-time ev)))
      (should (floatp (clime-invocation-event-duration ev)))
      (should (>= (clime-invocation-event-duration ev) 0.0))
      (should (null (clime-invocation-event-error-type ev)))
      (should (null (clime-invocation-event-error-message ev))))))

(ert-deftest clime-test-run/on-invocation-runtime-error ()
  "Unified hook fires with phase runtime-error, exit 1, and the message."
  (clime-test--with-oi-app clime-test--oi-rt evs
    (let ((debug-on-error nil) (code nil))
      (with-output-to-string
        (setq code (clime-run clime-test--oi-rt '("boom"))))
      (should (= 1 code))
      (should (= 1 (length evs)))
      (let ((ev (car evs)))
        (should (eq 'runtime-error (clime-invocation-event-phase ev)))
        (should (= 1 (clime-invocation-event-exit-code ev)))
        (should (string-match-p "kaboom" (clime-invocation-event-error-message ev)))
        (should (clime-invocation-event-error-type ev))
        (should (clime-invocation-event-handler-invoked-p ev))
        (should (floatp (clime-invocation-event-execution-duration ev)))
        (should-not (clime-invocation-event-returned-p ev))
        (should (null (clime-invocation-event-return-value ev)))
        ;; context exists because the failure was inside the handler
        (should (clime-context-p (clime-invocation-event-context ev)))))))

(ert-deftest clime-test-run/on-invocation-usage-error ()
  "Parse/usage failure fires the hook with phase usage-error, exit 2, no context."
  (clime-test--with-oi-app clime-test--oi-use evs
    (let ((code nil))
      (with-output-to-string
        (setq code (clime-run clime-test--oi-use '("nope-not-a-command"))))
      (should (= 2 code))
      (should (= 1 (length evs)))
      (let ((ev (car evs)))
        (should (eq 'usage-error (clime-invocation-event-phase ev)))
        (should (= 2 (clime-invocation-event-exit-code ev)))
        (should (clime-invocation-event-error-message ev))
        (should-not (clime-invocation-event-handler-invoked-p ev))
        (should (null (clime-invocation-event-execution-duration ev)))
        (should-not (clime-invocation-event-returned-p ev))
        ;; no context was built before the parse failed
        (should (null (clime-invocation-event-context ev)))))))

(ert-deftest clime-test-run/on-invocation-help ()
  "--help fires the hook with phase help and exit 0."
  (clime-test--with-oi-app clime-test--oi-help evs
    (with-output-to-string (clime-run clime-test--oi-help '("--help")))
    (should (= 1 (length evs)))
    (let ((ev (car evs)))
      (should (eq 'help (clime-invocation-event-phase ev)))
      (should (= 0 (clime-invocation-event-exit-code ev))))))

(ert-deftest clime-test-run/on-invocation-version ()
  "--version fires the hook with phase version and exit 0."
  (clime-test--with-oi-app clime-test--oi-ver evs
    (with-output-to-string (clime-run clime-test--oi-ver '("--version")))
    (should (= 1 (length evs)))
    (should (eq 'version (clime-invocation-event-phase (car evs))))))

(ert-deftest clime-test-run/on-invocation-handlerless-group-auto-help ()
  "Invoking a handler-less group auto-shows help, fired as a help event.
The parser pre-empts the defensive no-handler branch with auto-help, so
the observable phase is `help' (exit 0), just like an explicit --help."
  (clime-test--with-oi-app clime-test--oi-nh evs
    (with-output-to-string (clime-run clime-test--oi-nh '("grp")))
    (should (= 1 (length evs)))
    (should (eq 'help (clime-invocation-event-phase (car evs))))
    (should (= 0 (clime-invocation-event-exit-code (car evs))))))

(ert-deftest clime-test-run/on-invocation-hook-error-isolated ()
  "A broken hook does not crash the app, alter exit code, or block other hooks."
  (clime-test--with-oi-app clime-test--oi-iso evs
    (let ((second nil) (code nil))
      (setf (clime-app-on-invocation clime-test--oi-iso)
            (list (lambda (_ev) (error "logger broke"))
                  (lambda (_ev) (setq second t))))
      (with-output-to-string
        (setq code (clime-run clime-test--oi-iso '("go"))))
      (should (= 0 code))
      (should second))))

(ert-deftest clime-test-run/on-invocation-bare-function-normalized ()
  "A bare :on-invocation function in the DSL is normalized to a hook list."
  (setq clime-test--oi-hits 0)
  (eval '(clime-app clime-test--oi-bare
           :version "1"
           :on-invocation #'clime-test--oi-counter
           (clime-command go :help "Go" (clime-handler (ctx) nil)))
        t)
  (let ((hooks (clime-app-on-invocation clime-test--oi-bare)))
    (should (listp hooks))
    (should (= 1 (length hooks)))
    (should (eq #'clime-test--oi-counter (car hooks))))
  (with-output-to-string (clime-run clime-test--oi-bare '("go")))
  (should (= 1 clime-test--oi-hits)))

(ert-deftest clime-test-run/on-invocation-hooks-run-in-order-and-ignore-returns ()
  "Unified hooks run synchronously in registration order; returns are ignored."
  (let ((calls nil))
    (eval '(clime-app clime-test--oi-order
             :version "1"
             (clime-command go :help "Go" (clime-handler (ctx) nil)))
          t)
    (setf (clime-app-on-invocation clime-test--oi-order)
          (list (lambda (_event) (setq calls (append calls '(first))) 'ignored)
                (lambda (_event) (setq calls (append calls '(second))) nil)))
    (let (code)
      (with-output-to-string
        (setq code (clime-run clime-test--oi-order '("go"))))
      (should (= 0 code)))
    (should (equal '(first second) calls))))

(ert-deftest clime-test-run/on-invocation-preserves-non-nil-return-value ()
  "The event captures the raw handler return before text rendering."
  (let ((events nil))
    (eval '(clime-app clime-test--oi-return
             (clime-command go
               (clime-handler (_ctx) '(:answer 42))))
          t)
    (setf (clime-app-on-invocation clime-test--oi-return)
          (list (lambda (event) (push event events))))
    (let ((output (with-output-to-string
                    (should (= 0 (clime-run clime-test--oi-return '("go")))))))
      (should (string-match-p "answer" output)))
    (let ((event (car events)))
      (should (clime-invocation-event-returned-p event))
      (should (equal '(:answer 42)
                     (clime-invocation-event-return-value event))))))

(ert-deftest clime-test-run/on-invocation-run-from-values-surface ()
  "clime-run-from-values produces consistent events; surface honors the dynvar."
  (let ((evs nil))
    (eval '(clime-app clime-test--oi-rfv
             :version "1"
             (clime-command go
               :help "Go"
               (clime-arg name :optional :default "x" :help "Name")
               (clime-option color ("--color") :default "blue" :help "Color")
               (clime-handler (ctx) (princ "ok") nil)))
          t)
    (setf (clime-app-on-invocation clime-test--oi-rfv)
          (list (lambda (ev) (push ev evs))))
    (let* ((node (cdr (assoc "go" (clime-group-children clime-test--oi-rfv))))
           (vals (clime-values-set nil 'name "Bea" 'user)))
      ;; default surface
      (clime-run-from-values clime-test--oi-rfv node '("clime-test--oi-rfv" "go") vals)
      (should (eq 'run-from-values (clime-invocation-event-surface (car evs))))
      (should (eq 'completed (clime-invocation-event-phase (car evs))))
      (should (equal "blue"
                     (plist-get (clime-invocation-event-params (car evs)) 'color)))
      (should (equal '(name "Bea")
                     (clime-invocation-event-provided-params (car evs))))
      ;; invoke surface via dynvar
      (let ((clime--invocation-surface 'invoke))
        (clime-run-from-values clime-test--oi-rfv node '("clime-test--oi-rfv" "go") vals))
      (should (eq 'invoke (clime-invocation-event-surface (car evs)))))))

(ert-deftest clime-test-run/on-invocation-provided-params-filter-all-sources ()
  "Only source=user values survive provenance filtering."
  (let ((events nil))
    (eval '(clime-app clime-test--oi-provenance
             (clime-command go (clime-handler (_ctx) nil)))
          t)
    (setf (clime-app-on-invocation clime-test--oi-provenance)
          (list (lambda (event) (push event events))))
    (let ((values nil))
      (dolist (entry '((direct "u" user)
                       (locked "a" app)
                       (environment "e" env)
                       (configured "c" config)
                       (fallback "d" default)
                       (derived "x" conform)))
        (setq values (clime-values-set values (nth 0 entry)
                                       (nth 1 entry) (nth 2 entry))))
      (let ((node (cdr (assoc "go"
                              (clime-group-children
                               clime-test--oi-provenance)))))
        (clime-run-from-values
         clime-test--oi-provenance node
         '("clime-test--oi-provenance" "go") values)))
    (let ((event (car events)))
      (dolist (name '(direct locked environment configured fallback derived))
        (should (plist-member (clime-invocation-event-params event) name)))
      (should (equal '(direct "u")
                     (clime-invocation-event-provided-params event))))))

(ert-deftest clime-test-run/on-invocation-documented-accessors-exist ()
  "Every event accessor used by the README JSONL recipe is a real function.
Doc-validation guard (child clime-jqv2.4kwn AC): if a struct field is
renamed or dropped, the documented recipe breaks and this test fails."
  (dolist (acc '(clime-invocation-event-app
                 clime-invocation-event-surface
                 clime-invocation-event-phase
                 clime-invocation-event-argv
                 clime-invocation-event-path
                 clime-invocation-event-display-path
                 clime-invocation-event-params
                 clime-invocation-event-provided-params
                 clime-invocation-event-command
                 clime-invocation-event-context
                 clime-invocation-event-handler-invoked-p
                 clime-invocation-event-execution-duration
                 clime-invocation-event-returned-p
                 clime-invocation-event-return-value
                 clime-invocation-event-adapter
                 clime-invocation-event-response-status
                 clime-invocation-event-exit-code
                 clime-invocation-event-error-type
                 clime-invocation-event-error-message
                 clime-invocation-event-start-time
                 clime-invocation-event-duration
                 clime-invocation-event-format))
    (should (fboundp acc)))
  ;; The recipe's redaction shape works on a real params plist.
  (let* ((ev (clime-invocation-event--create
              :params '(password "hunter2" user "alice")))
         (re "\\(pass\\|secret\\|token\\|key\\|auth\\|cred\\)")
         (plist (clime-invocation-event-params ev))
         out)
    (while plist
      (let ((k (pop plist)) (v (pop plist)))
        (push (cons k (if (string-match-p re (symbol-name k)) "<redacted>" v))
              out)))
    (should (equal "<redacted>" (cdr (assq 'password out))))
    (should (equal "alice" (cdr (assq 'user out))))))

;;; ─── clime-run-client ───────────────────────────────────────────────────

(defvar clime-test--client-app nil
  "Test app for clime-run-client tests.")

(eval '(clime-app clime-test--client-app
         :version "1"
         (clime-command greet
           :help "Greet"
           (clime-arg name :optional :default "world" :help "Name")
           (clime-handler (ctx)
             (princ (format "Hello, %s!"
                            (plist-get (clime-context-params ctx) 'name)))
             nil))
         (clime-command fail
           :help "Fail"
           (clime-handler (ctx)
             (error "deliberate error"))))
      t)

(ert-deftest clime-test-run/client-captures-stdout ()
  "clime-run-client writes handler output to DIR/out."
  (clime-test-with-temp-dir
   (let ((dir default-directory))
     ;; Write argv: null-delimited
     (with-temp-file (expand-file-name "argv" dir)
       (insert "greet\0Alice\0"))
     (clime-run-client 'clime-test--client-app dir)
     (should (equal "Hello, Alice!"
                    (with-temp-buffer
                      (insert-file-contents (expand-file-name "out" dir))
                      (buffer-string))))
     (should (equal "0"
                    (with-temp-buffer
                      (insert-file-contents (expand-file-name "exit" dir))
                      (buffer-string)))))))

(ert-deftest clime-test-run/client-captures-exit-code ()
  "clime-run-client writes nonzero exit code on error."
  (clime-test-with-temp-dir
   (let ((dir default-directory))
     (with-temp-file (expand-file-name "argv" dir)
       (insert "fail\0"))
     (clime-run-client 'clime-test--client-app dir)
     (should (equal "1"
                    (with-temp-buffer
                      (insert-file-contents (expand-file-name "exit" dir))
                      (buffer-string)))))))

(ert-deftest clime-test-run/client-captures-stderr ()
  "clime-run-client captures message calls to DIR/err."
  (clime-test-with-temp-dir
   (let ((dir default-directory))
     (with-temp-file (expand-file-name "argv" dir)
       (insert "fail\0"))
     (clime-run-client 'clime-test--client-app dir)
     (let ((err (with-temp-buffer
                  (insert-file-contents (expand-file-name "err" dir))
                  (buffer-string))))
       (should (string-match-p "deliberate error" err))))))

(ert-deftest clime-test-run/client-default-args ()
  "clime-run-client works with no argv file (no args)."
  (clime-test-with-temp-dir
   (let ((dir default-directory))
     ;; No argv file — app should show help or error
     ;; greet with default "world" if we put just the command
     (with-temp-file (expand-file-name "argv" dir)
       (insert "greet\0"))
     (clime-run-client 'clime-test--client-app dir)
     (should (equal "Hello, world!"
                    (with-temp-buffer
                      (insert-file-contents (expand-file-name "out" dir))
                      (buffer-string)))))))

(ert-deftest clime-test-run/client-returns-nil ()
  "clime-run-client returns nil (for emacsclient)."
  (clime-test-with-temp-dir
   (let ((dir default-directory))
     (with-temp-file (expand-file-name "argv" dir)
       (insert "greet\0"))
     (should (null (clime-run-client 'clime-test--client-app dir))))))

(ert-deftest clime-test-run/client-stdin-file ()
  "clime-run-client reads stdin from DIR/in via CLIME_STDIN_FILE."
  (clime-test-with-temp-dir
   (let ((dir default-directory))
     ;; Set up an app that reads stdin via -
     (eval '(clime-app clime-test--stdin-client-app
              :version "1"
              (clime-command echo
                :help "Echo"
                (clime-arg text :help "Text")
                (clime-handler (ctx)
                  (princ (plist-get (clime-context-params ctx) 'text))
                  nil)))
           t)
     (with-temp-file (expand-file-name "argv" dir)
       (insert "echo\0-\0"))
     (with-temp-file (expand-file-name "in" dir)
       (insert "from-stdin"))
     (clime-run-client 'clime-test--stdin-client-app dir)
     (should (equal "from-stdin"
                    (with-temp-buffer
                      (insert-file-contents (expand-file-name "out" dir))
                      (buffer-string)))))))

(ert-deftest clime-test-run/client-lazy-load ()
  "clime-run-client loads :file when app symbol is unbound."
  (clime-test-with-temp-dir
   (let ((dir default-directory)
         (app-file (expand-file-name "lazy-app.el")))
     ;; Write a minimal app file
     (with-temp-file app-file
       (insert "(require 'clime)\n"
               "(clime-app clime-test--lazy-app\n"
               "  :version \"1\"\n"
               "  (clime-command ping\n"
               "    :help \"Ping\"\n"
               "    (clime-handler (ctx) (princ \"pong\") nil)))\n"))
     ;; Ensure unbound
     (when (boundp 'clime-test--lazy-app)
       (makunbound 'clime-test--lazy-app))
     (with-temp-file (expand-file-name "argv" dir)
       (insert "ping\0"))
     (clime-run-client 'clime-test--lazy-app dir :file app-file)
     (should (equal "pong"
                    (with-temp-buffer
                      (insert-file-contents (expand-file-name "out" dir))
                      (buffer-string))))
     ;; Cleanup
     (makunbound 'clime-test--lazy-app))))

;;; ─── Client wrapper generation ──────────────────────────────────────────

(require 'clime-make)

(ert-deftest clime-test-run/client-wrapper-content ()
  "clime-make--make-client-wrapper generates a valid bash wrapper."
  (let ((wrapper (clime-make--make-client-wrapper
                  'my-app
                  '("/home/user/app" "/opt/clime")
                  "/home/user/app/my-app.el")))
    ;; Bash shebang
    (should (string-prefix-p "#!/usr/bin/env bash" wrapper))
    ;; App symbol embedded
    (should (string-match-p "clime-run-client 'my-app" wrapper))
    ;; Load paths embedded
    (should (string-match-p "/home/user/app" wrapper))
    (should (string-match-p "/opt/clime" wrapper))
    ;; App file embedded
    (should (string-match-p "my-app\\.el" wrapper))
    ;; Null-delimited argv
    (should (string-match-p "printf.*\\\\0" wrapper))
    ;; Connection flag parsing
    (should (string-match-p "--socket-name" wrapper))
    (should (string-match-p "--server-file" wrapper))
    ;; Env fallback
    (should (string-match-p "EMACS_SOCKET_NAME" wrapper))
    ;; Error handling
    (should (string-match-p "Cannot connect to Emacs server" wrapper))))

(ert-deftest clime-test-run/client-wrapper-write ()
  "clime-make--write-client-wrapper writes an executable file."
  (clime-test-with-temp-dir
   (let ((target (expand-file-name "my-app")))
     (clime-make--write-client-wrapper
      target 'my-app '("/opt/clime") "/home/user/my-app.el" nil)
     (should (file-exists-p target))
     (should (file-executable-p target))
     (with-temp-buffer
       (insert-file-contents target)
       (should (string-prefix-p "#!/usr/bin/env bash" (buffer-string)))))))

(ert-deftest clime-test-run/client-wrapper-no-overwrite ()
  "clime-make--write-client-wrapper refuses to overwrite without force."
  (clime-test-with-temp-dir
   (let ((target (expand-file-name "my-app")))
     (with-temp-file target (insert "existing"))
     (should-error
      (clime-make--write-client-wrapper
       target 'my-app '("/opt/clime") "/home/user/my-app.el" nil)
      :type 'clime-usage-error))))

(ert-deftest clime-test-run/client-wrapper-force-overwrite ()
  "clime-make--write-client-wrapper overwrites with force."
  (clime-test-with-temp-dir
   (let ((target (expand-file-name "my-app")))
     (with-temp-file target (insert "existing"))
     (clime-make--write-client-wrapper
      target 'my-app '("/opt/clime") "/home/user/my-app.el" t)
     (with-temp-buffer
       (insert-file-contents target)
       (should (string-prefix-p "#!/usr/bin/env bash" (buffer-string)))))))

(ert-deftest clime-test-run/client-wrapper-array-expansions-guarded ()
  "Every \"${NAME[@]}\" expansion in the wrapper is guarded against `set -u'.
Bash before 4.4 treats an empty array as unbound under nounset, and macOS
ships /bin/bash 3.2, so each expansion must read ${NAME[@]+\"${NAME[@]}\"}.
This scan discriminates on any host; the execution control below needs 3.2."
  (let ((wrapper (clime-make--make-client-wrapper
                  'my-app '("/opt/clime") "/home/user/my-app.el"))
        (start 0) names unguarded)
    (while (string-match "\"\\${\\([A-Z_]+\\)\\[@\\]}\"" wrapper start)
      (let ((name (match-string 1 wrapper)))
        (push name names)
        (unless (string-suffix-p (format "${%s[@]+" name)
                                 (substring wrapper 0 (match-beginning 0)))
          (push name unguarded))
        (setq start (match-end 0))))
    ;; Both known sites must be found, so the scan cannot pass vacuously.
    (should (equal '("APP_ARGS" "EC_ARGS") (sort (delete-dups names) #'string<)))
    (should (null unguarded))))

(defun clime-test-run--wrapper-setup (env)
  "Write a client wrapper and an `emacsclient' stub in `default-directory'.
The stub records its non-form arguments, the wrapper's argv file, the
wrapper's in file when present, and whether its own stdin is a terminal;
then it answers through the client protocol files.  Return a plist of
:wrapper :cap-dir and :env, the environment to run the wrapper in: ENV
entries, then PATH with the stub first and TMPDIR inside the temporary
directory, without EMACS_SOCKET_NAME or EMACS_SERVER_FILE."
  (let* ((stub-dir (expand-file-name "stub"))
         (cap-dir (expand-file-name "cap"))
         (tmp-dir (expand-file-name "tmp"))
         (wrapper (expand-file-name "wrapper"))
         (stub (expand-file-name "emacsclient" stub-dir)))
    (make-directory stub-dir)
    (make-directory cap-dir)
    (make-directory tmp-dir)
    (clime-make--write-client-wrapper
     wrapper 'my-app '("/opt/clime") "/home/user/my-app.el" nil)
    (with-temp-file stub
      (insert "#!/bin/sh\n"
              "cap='" cap-dir "'\n"
              ": > \"$cap/ec-args\"\n"
              "for a in \"$@\"; do\n"
              "  case \"$a\" in\n"
              "    '(progn'*) dir=$(printf '%s' \"$a\" | sed -n 's/.*clime-run-client [^ ]* \"\\([^\"]*\\)\".*/\\1/p') ;;\n"
              "    *) printf '%s\\n' \"$a\" >> \"$cap/ec-args\" ;;\n"
              "  esac\n"
              "done\n"
              "cp \"$dir/argv\" \"$cap/argv\"\n"
              "if [ -e \"$dir/in\" ]; then cp \"$dir/in\" \"$cap/in\"; fi\n"
              "if [ -t 0 ]; then echo tty; else echo notty; fi > \"$cap/tty\"\n"
              "printf 'stub-out' > \"$dir/out\"\n"
              "printf '3' > \"$dir/exit\"\n"))
    (set-file-modes stub #o755)
    (list :wrapper wrapper
          :cap-dir cap-dir
          :env (append env
                       (list (concat "PATH=" stub-dir ":/usr/bin:/bin")
                             (concat "TMPDIR=" tmp-dir "/"))
                       (cl-remove-if
                        (lambda (entry)
                          (string-match-p
                           "\\`\\(EMACS_SOCKET_NAME\\|EMACS_SERVER_FILE\\|PATH\\|TMPDIR\\)="
                           entry))
                        process-environment)))))

(defun clime-test-run--read-bytes (file)
  "Return FILE's bytes as a unibyte string, or nil when FILE is absent."
  (when (file-exists-p file)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file)
      (buffer-string))))

(defun clime-test-run--wrapper-capture (cap-dir)
  "Return the stub's records in CAP-DIR as a plist.
:argv is the raw argv bytes, :ec-args one argument per line, :in the
wrapper's buffered stdin (nil when it wrote none) and :tty the stub's
\"tty\" or \"notty\" for its own stdin."
  (list :argv (clime-test-run--read-bytes (expand-file-name "argv" cap-dir))
        :ec-args (clime-test-run--read-bytes (expand-file-name "ec-args" cap-dir))
        :in (clime-test-run--read-bytes (expand-file-name "in" cap-dir))
        :tty (let ((tty (clime-test-run--read-bytes (expand-file-name "tty" cap-dir))))
               (and tty (string-trim tty)))))

(defun clime-test-run--wrapper-exec (bash args &optional env producer)
  "Run a generated client wrapper under BASH with ARGS against a stub.
See `clime-test-run--wrapper-setup' for the stub and ENV.  Stdin is
/dev/null, or, when PRODUCER is a /bin/sh command, a real pipe from
PRODUCER.  Return a plist of :status :stdout :stderr plus the stub's
records (see `clime-test-run--wrapper-capture')."
  (clime-test-with-temp-dir
    (let* ((setup (clime-test-run--wrapper-setup env))
           (err-file (expand-file-name "stderr"))
           (process-environment (plist-get setup :env))
           (command (if producer
                        (append (list "/bin/sh" "-c"
                                      (concat producer " | \"$0\" \"$@\"")
                                      bash (plist-get setup :wrapper))
                                args)
                      (append (list bash (plist-get setup :wrapper)) args)))
           (result (with-temp-buffer
                     (list (apply #'call-process (car command) "/dev/null"
                                  (list t err-file) nil (cdr command))
                           (buffer-string)))))
      (append (list :status (car result)
                    :stdout (cadr result)
                    :stderr (clime-test-run--read-bytes err-file))
              (clime-test-run--wrapper-capture (plist-get setup :cap-dir))))))

(ert-deftest clime-test-run/client-wrapper-runs-under-system-bash ()
  "The generated wrapper runs under /bin/bash, which is 3.2 on macOS.
Empty argument and connection-flag arrays must not abort under `set -u';
argument bytes, connection flags and the exit code pass through intact."
  (skip-unless (file-executable-p "/bin/bash"))
  (ert-info ((car (process-lines "/bin/bash" "-c" "echo \"$BASH_VERSION\""))
             :prefix "bash: ")
    (dolist (spec '((() nil "\0" "--eval\n")
                    (("hello" "two words") nil "hello\0two words\0" "--eval\n")
                    (("--socket-name" "s" "hello") nil "hello\0"
                     "--socket-name\ns\n--eval\n")
                    (("hello") ("EMACS_SERVER_FILE=/srv/emacs-server") "hello\0"
                     "--server-file\n/srv/emacs-server\n--eval\n")))
      (pcase-let* ((`(,args ,env ,argv ,ec-args) spec)
                   (run (clime-test-run--wrapper-exec "/bin/bash" args env)))
        (ert-info ((format "%S %S" args env) :prefix "case: ")
          (should (equal "" (plist-get run :stderr)))
          (should (= 3 (plist-get run :status)))
          (should (equal "stub-out" (plist-get run :stdout)))
          (should (equal argv (plist-get run :argv)))
          (should (equal ec-args (plist-get run :ec-args))))))))

;;; ─── Client Wrapper Stdin ───────────────────────────────────────────
;;
;; The wrapper buffers stdin into DIR/in by a lexical rule: when stdin is
;; not a terminal and an application argument is exactly "-" or is
;; "--NAME=-" (the value after the first "=" is exactly "-"), it reads
;; stdin to EOF.  The rule is a superset of the parser's stdin sentinel:
;; it also fires for sentinel-shaped tokens the parser takes literally.

(defconst clime-test-run--stdin-rows
  '((("echo" "-") t t)
    (("echo" "--text=-") t t)
    (("echo" "--text" "-") t t)
    (("echo" "--" "-") t t)
    (("echo" "--text" "--" "-") t t)
    (("echo" "--text=--" "-") t t)
    (("echo" "--" "--text=-") t nil)
    (("echo" "--bogus=-") t nil)
    (("echo" "--help" "-") t nil)
    (("echo" "-t-") nil nil)
    (("echo" "a=-") nil nil)
    (("echo" "--text=a=-") nil nil)
    (("echo" "hi") nil nil))
  "Rows (ARGV WRAPPER-CAPTURES PARSER-READS-STDIN).
WRAPPER-CAPTURES is the documented wrapper rule; PARSER-READS-STDIN is
what `clime-run' does with the same argv.  The table covers the current
resolver call sites; a parser change that adds a sentinel spelling must
add its rows.")

(defun clime-test-run--wrapper-pty (bash args deadline)
  "Run a generated client wrapper under BASH with ARGS on a pseudo-terminal.
Wait at most DEADLINE seconds.  On expiry, kill the wrapper's own process
group (the pty child leads its own session) and nothing else.  Return a
plist of :status (nil on expiry) :timed-out :leftover (pids still in that
group after cleanup) plus the stub's records."
  (clime-test-with-temp-dir
    (let* ((setup (clime-test-run--wrapper-setup nil))
           (process-environment (plist-get setup :env))
           (proc (make-process :name "clime-wrapper-pty"
                               :buffer (generate-new-buffer " *wrapper-pty*")
                               :command (append (list bash (plist-get setup :wrapper))
                                                args)
                               :connection-type 'pty
                               :noquery t))
           (pgid (process-id proc))
           (end (+ (float-time) deadline))
           timed-out)
      (unwind-protect
          (progn
            (while (and (process-live-p proc) (< (float-time) end))
              (accept-process-output proc 0.05))
            (when (process-live-p proc)
              (setq timed-out t)
              (signal-process (- pgid) 'KILL)
              (let ((end2 (+ (float-time) 5)))
                (while (and (process-live-p proc) (< (float-time) end2))
                  (accept-process-output proc 0.05))))
            (append (list :status (and (not timed-out) (process-exit-status proc))
                          :timed-out timed-out
                          :leftover (ignore-errors
                                      (process-lines-ignore-status
                                       "pgrep" "-g" (number-to-string pgid))))
                    (clime-test-run--wrapper-capture (plist-get setup :cap-dir))))
        (when (process-live-p proc) (delete-process proc))
        (kill-buffer (process-buffer proc))))))

(ert-deftest clime-test-run/client-wrapper-pipes-stdin-under-system-bash ()
  "Piped stdin reaches DIR/in under /bin/bash, which is 3.2 on macOS.
Bash 3.2's `read -t 0' never reports pending pipe data, so an
availability poll drops the input there."
  (skip-unless (file-executable-p "/bin/bash"))
  (ert-info ((car (process-lines "/bin/bash" "-c" "echo \"$BASH_VERSION\""))
             :prefix "bash: ")
    (let ((run (clime-test-run--wrapper-exec
                "/bin/bash" '("echo" "-") nil "printf DATA")))
      (should (equal "DATA" (plist-get run :in)))
      (should (equal "echo\0-\0" (plist-get run :argv)))
      (should (= 3 (plist-get run :status)))
      (should (equal "stub-out" (plist-get run :stdout)))
      (should (equal "" (plist-get run :stderr))))))

(ert-deftest clime-test-run/client-wrapper-waits-for-slow-stdin ()
  "Stdin written after the wrapper starts is still read, to EOF."
  (skip-unless (file-executable-p "/bin/bash"))
  (let ((run (clime-test-run--wrapper-exec
              "/bin/bash" '("echo" "-") nil "{ sleep 0.5; printf DATA; }")))
    (should (equal "DATA" (plist-get run :in)))
    (should (= 3 (plist-get run :status)))))

(ert-deftest clime-test-run/client-wrapper-stdin-rule ()
  "The wrapper buffers stdin exactly for the documented argument rule.
Connection flags are not application arguments: `--socket-name -'
names a socket and does not request stdin."
  (skip-unless (file-executable-p "/bin/bash"))
  (dolist (row clime-test-run--stdin-rows)
    (pcase-let* ((`(,args ,captures ,_) row)
                 (run (clime-test-run--wrapper-exec
                       "/bin/bash" args nil "printf DATA")))
      (ert-info ((format "%S" args) :prefix "argv: ")
        (should (equal (and captures "DATA") (plist-get run :in)))
        (should (equal (concat (mapconcat #'identity args "\0") "\0")
                       (plist-get run :argv)))
        (should (= 3 (plist-get run :status))))))
  (let ((run (clime-test-run--wrapper-exec
              "/bin/bash" '("--socket-name" "-" "echo") nil "printf DATA")))
    (should-not (plist-get run :in))
    (should (equal "echo\0" (plist-get run :argv)))
    (should (equal "--socket-name\n-\n--eval\n" (plist-get run :ec-args)))))

(ert-deftest clime-test-run/client-wrapper-stdin-rule-covers-parser ()
  "Every row where the parser reads stdin is one the wrapper buffers.
Each row's argv is what the wrapper forwarded, run through `clime-run'
with a stdin file.  Rows the wrapper buffers but the parser takes
literally are exactly the documented over-capture cases."
  (skip-unless (file-executable-p "/bin/bash"))
  (eval '(clime-app clime-test--stdin-rule-app
           :version "1"
           (clime-command echo
             :help "Echo"
             (clime-option text ("--text" "-t") :help "Text")
             (clime-arg rest :help "Rest" :nargs :rest :required nil)
             (clime-handler (ctx)
               (princ (format "%S %S" (clime-ctx-get ctx 'text)
                              (clime-ctx-get ctx 'rest)))
               nil)))
        t)
  (clime-test-with-temp-dir
    (let ((stdin-file (expand-file-name "stdin"))
          over-captured)
      (with-temp-file stdin-file (insert "FROM-STDIN"))
      (dolist (row clime-test-run--stdin-rows)
        (pcase-let* ((`(,args ,captures ,reads) row)
                     (forwarded (split-string
                                 (plist-get (clime-test-run--wrapper-exec
                                             "/bin/bash" args nil "printf DATA")
                                            :argv)
                                 "\0" t))
                     (output (let ((process-environment
                                    (cons (concat "CLIME_STDIN_FILE=" stdin-file)
                                          process-environment))
                                   (inhibit-message t))
                               (with-output-to-string
                                 (clime-run clime-test--stdin-rule-app forwarded))))
                     (parser-reads (and (string-search "FROM-STDIN" output) t)))
          (ert-info ((format "%S => %S" args output) :prefix "row: ")
            (should (equal args forwarded))
            (should (eq reads parser-reads))
            (should (or (not parser-reads) captures)))
          (when (and captures (not parser-reads))
            (push args over-captured))))
      (should (equal '(("echo" "--" "--text=-") ("echo" "--bogus=-")
                       ("echo" "--help" "-"))
                     (nreverse over-captured))))))

(ert-deftest clime-test-run/client-wrapper-empty-stdin ()
  "A sentinel with stdin at EOF buffers an empty DIR/in.
Clime then reports its usual no-input usage error."
  (skip-unless (file-executable-p "/bin/bash"))
  (dolist (producer '(nil ":"))
    (ert-info ((format "%S" producer) :prefix "producer: ")
      (should (equal "" (plist-get (clime-test-run--wrapper-exec
                                    "/bin/bash" '("echo" "-") nil producer)
                                   :in)))))
  (eval '(clime-app clime-test--empty-stdin-app
           :version "1"
           (clime-command echo
             :help "Echo"
             (clime-arg text :help "Text")
             (clime-handler (ctx)
               (princ (clime-ctx-get ctx 'text))
               nil)))
        t)
  (clime-test-with-temp-dir
    (let ((dir default-directory))
      (with-temp-file (expand-file-name "argv" dir) (insert "echo\0-\0"))
      (with-temp-file (expand-file-name "in" dir))
      (clime-run-client 'clime-test--empty-stdin-app dir)
      (should (equal "2" (clime-test-run--read-bytes (expand-file-name "exit" dir))))
      (should (string-search "no input available"
                             (clime-test-run--read-bytes (expand-file-name "err" dir)))))))

(ert-deftest clime-test-run/client-wrapper-no-sentinel-ignores-stdin ()
  "Without a sentinel-shaped argument, piped stdin is not buffered."
  (skip-unless (file-executable-p "/bin/bash"))
  (let ((run (clime-test-run--wrapper-exec
              "/bin/bash" '("echo" "hi") nil "printf DATA")))
    (should-not (plist-get run :in))
    (should (equal "echo\0hi\0" (plist-get run :argv)))
    (should (= 3 (plist-get run :status)))))

(ert-deftest clime-test-run/client-wrapper-leaves-terminal-stdin ()
  "With a terminal on stdin, a sentinel does not make the wrapper read it.
The stub proves its stdin, inherited from the wrapper, is a terminal."
  (skip-unless (and (file-executable-p "/bin/bash") (executable-find "pgrep")))
  (let ((run (clime-test-run--wrapper-pty "/bin/bash" '("echo" "-") 10)))
    (should-not (plist-get run :timed-out))
    (should (equal "tty" (plist-get run :tty)))
    (should-not (plist-get run :in))
    (should (equal "echo\0-\0" (plist-get run :argv)))
    (should (eql 3 (plist-get run :status)))
    (should-not (plist-get run :leftover))))

;;; ─── clime-run-from-values ──────────────────────────────────────────────

(ert-deftest clime-test-run/from-values-success ()
  "Handler returning 0 produces (0 . output)."
  (let* ((app (clime-app myapp
               (clime-command greet
                 :handler (lambda (ctx)
                            (princ (format "hi %s" (clime-ctx-get ctx :name))))
                 (clime-option name ("-n") :help "Name"))))
         (cmd (cdr (assoc "greet" (clime-group-children app))))
         (values (list (list :name :value "world" :source :explicit))))
    (let ((result (clime-run-from-values app cmd '("myapp" "greet") values)))
      (should (equal (car result) 0))
      (should (string-match-p "hi world" (cdr result))))))

(ert-deftest clime-test-run/from-values-usage-error ()
  "Usage error (missing required) returns exit code 2."
  (let* ((app (clime-app myapp
               (clime-command greet
                 :handler (lambda (_ctx) (princ "ok"))
                 (clime-option name ("-n") :help "Name" :required t))))
         (cmd (cdr (assoc "greet" (clime-group-children app)))))
    (let ((result (clime-run-from-values app cmd '("myapp" "greet") nil)))
      (should (equal (car result) 2)))))

(ert-deftest clime-test-run/from-values-handler-error ()
  "Runtime error in handler returns exit code 1."
  (let* ((app (clime-app myapp
               (clime-command boom
                 :handler (lambda (_ctx) (error "kaboom")))))
         (cmd (cdr (assoc "boom" (clime-group-children app)))))
    (let ((result (clime-run-from-values app cmd '("myapp" "boom") nil)))
      (should (equal (car result) 1)))))

(ert-deftest clime-test-run/from-values-command-slot ()
  "The :command slot is set for commands, nil for groups."
  (let* ((ctx-command nil)
         (app (clime-app myapp
               (clime-command greet
                 :handler (lambda (ctx)
                            (setq ctx-command (clime-context-command ctx))))))
         (cmd (cdr (assoc "greet" (clime-group-children app)))))
    (clime-run-from-values app cmd '("myapp" "greet") nil)
    (should (clime-command-p ctx-command))
    ;; Now test with a group that has a handler
    (setq ctx-command 'not-set)
    (let* ((app2 (clime-app myapp2
                  :handler (lambda (ctx)
                             (setq ctx-command (clime-context-command ctx))))))
      (clime-run-from-values app2 app2 '("myapp2") nil)
      (should (null ctx-command)))))

;;; ─── Group-Level Output Formats ─────────────────────────────────────────

(ert-deftest clime-test-run/detect-group-output-format ()
  "`clime--detect-output-format' finds a format declared on a group."
  (let ((app (clime-app gfmt
               (clime-group reports
                 (clime-output-format json ("--json") :help "JSON")
                 (clime-command summary
                   :handler (lambda (_ctx) "ok"))))))
    ;; flag present anywhere in argv → group format is detected
    (let ((fmt (clime--detect-output-format app '("reports" "summary" "--json"))))
      (should (clime-output-format-p fmt))
      (should (eq (clime-output-format-name fmt) 'json)))
    ;; absent → nil (text mode)
    (should (null (clime--detect-output-format app '("reports" "summary"))))))

(ert-deftest clime-test-run/group-format-drives-output ()
  "A group-declared format flag activates that format's encoder for a
descendant command at runtime."
  (let ((app (clime-app gfmt2
               (clime-group reports
                 (clime-output-format wrap ("--wrap")
                   :streaming t
                   :encoder (lambda (data) (format "WRAP[%s]" data)))
                 (clime-command summary
                   :handler (lambda (_ctx) "hi"))))))
    (clime-test-with-run-output
      (let ((code (clime-run app '("reports" "summary" "--wrap"))))
        (should (= code 0))
        (should (string-match-p "WRAP\\[hi\\]" clime-test--run-output))))
    ;; Without the flag → plain text, no wrapping
    (clime-test-with-run-output
      (clime-run app '("reports" "summary"))
      (should (string-match-p "hi" clime-test--run-output))
      (should-not (string-match-p "WRAP" clime-test--run-output)))))

;;; ─── :around and the exit-code override (R2) ──────────────────────────

(defvar clime-test--around-log nil
  "Ordered record of around, handler, terminal and unwind events.")

(defvar clime-test--around-binding nil
  "Dynamic variable an `:around' wrapper binds for the whole run.")

(declare-function clime-run-set-exit-code "clime-run" (code))
(defvar clime-run--exit-code-override)

(defun clime-test--around-log (entry)
  "Append ENTRY to `clime-test--around-log'."
  (setq clime-test--around-log (append clime-test--around-log (list entry))))

(defun clime-test--around-app ()
  "Return a fresh app declaring `:around' through the DSL, with terminal logging."
  (eval '(clime-app clime-test--around
           :around (lambda (thunk)
                     (clime-test--around-log 'enter)
                     (let ((clime-test--around-binding 'bound))
                       (unwind-protect (funcall thunk)
                         (clime-test--around-log 'unwind))))
           (clime-command ok
             (clime-handler (_ctx)
               (clime-test--around-log (list 'handler clime-test--around-binding))
               "ok"))
           (clime-command override
             (clime-handler (_ctx)
               (clime-run-set-exit-code 7)
               (princ "OUT\n")
               nil))
           (clime-command override-then-boom
             (clime-handler (_ctx)
               (clime-run-set-exit-code 7)
               (error "boom")))
           (clime-command boom
             (clime-handler (_ctx)
               (clime-test--around-log 'handler)
               (error "boom"))))
        t)
  (setf (clime-app-on-lifecycle clime-test--around)
        (list (lambda (event)
                (unless (eq 'started (clime-invocation-event-phase event))
                  (clime-test--around-log
                   (list 'terminal (clime-invocation-event-exit-code event)
                         clime-test--around-binding))))))
  clime-test--around)

(defun clime-test--around-run (app argv)
  "Run APP with ARGV quietly; return (CODE . LOG)."
  (let ((clime-test--around-log nil)
        (debug-on-error nil)
        (inhibit-message t))
    (let (code)
      (with-output-to-string (setq code (clime-run app argv)))
      (cons code clime-test--around-log))))

(ert-deftest clime-test-run/around-once-unwind-on-normal-return ()
  "A1: `:around' wraps parse, dispatch and the terminal exactly once."
  (let ((result (clime-test--around-run (clime-test--around-app) '("ok"))))
    (should (equal '(0 enter (handler bound) (terminal 0 bound) unwind) result))))

(ert-deftest clime-test-run/around-unwind-on-handler-error ()
  "A2: the wrapper's unwind runs when the handler signals."
  (let ((result (clime-test--around-run (clime-test--around-app) '("boom"))))
    (should (equal '(1 enter handler (terminal 1 bound) unwind) result))))

(ert-deftest clime-test-run/around-unwind-on-usage-error ()
  "A3: the wrapper's unwind runs on a usage error; the parse is inside it."
  (let ((result (clime-test--around-run (clime-test--around-app) '("ok" "--nope"))))
    (should (equal '(2 enter (terminal 2 bound) unwind) result))))

(ert-deftest clime-test-run/around-thunk-single-call-and-failures ()
  "A5: the thunk runs at most once; wrapper failures keep exactly one terminal."
  (let ((app (clime-test--around-app)))
    (dolist (case `((twice ,(lambda (thunk) (funcall thunk) (funcall thunk)))
                    (after ,(lambda (thunk) (funcall thunk) (error "wrapper boom")))
                    (never ,(lambda (_thunk) nil))))
      (ert-info ((format "%s" (car case)))
        (setf (clime-app-around app) (cadr case))
        (let ((clime-test--around-log nil)
              (debug-on-error nil)
              (inhibit-message t))
          (should-error (with-output-to-string (clime-run app '("ok"))))
          (should (equal (if (eq (car case) 'never)
                             nil
                           '((handler nil) (terminal 0 nil)))
                         clime-test--around-log)))))))

(ert-deftest clime-test-run/exit-override-on-normal-return ()
  "E1: an override set by a normally returning handler is the exit, in the
terminal event and in the return value; it does not leak into the next run."
  (let ((app (clime-test--around-app)))
    (should (equal '(7 enter (terminal 7 bound) unwind)
                   (clime-test--around-run app '("override"))))
    ;; E4: a fresh run is not affected.
    (should (equal 0 (car (clime-test--around-run app '("ok")))))))

(ert-deftest clime-test-run/exit-override-never-masks-errors ()
  "E2/E3: a signalled error stays 1 and a usage error stays 2."
  (let ((app (clime-test--around-app)))
    (should (equal '(1 enter (terminal 1 bound) unwind)
                   (clime-test--around-run app '("override-then-boom"))))
    (setf (clime-app-around app)
          (lambda (thunk) (clime-run-set-exit-code 7) (funcall thunk)))
    (should (equal '(2 (terminal 2 nil))
                   (clime-test--around-run app '("ok" "--nope"))))))

(ert-deftest clime-test-run/exit-override-validates-code ()
  "The override accepts only an integer process status 0-255."
  (let ((clime-run--exit-code-override nil))
    (clime-run-set-exit-code 255)
    (should (equal 255 clime-run--exit-code-override))
    (dolist (bad '(-1 256 "3" nil 1.5))
      (should-error (clime-run-set-exit-code bad) :type 'wrong-type-argument))
    (should (equal 255 clime-run--exit-code-override))))

(ert-deftest clime-test-run/lifecycle-terminal-after-output-before-return ()
  "L1: handler stdout, then the terminal with the final code, then the caller."
  (let* ((app (clime-test--around-app))
         (clime-test--around-log nil)
         (inhibit-message t)
         (stream
          (with-output-to-string
            (setf (clime-app-on-lifecycle app)
                  (list (lambda (event)
                          (unless (eq 'started (clime-invocation-event-phase event))
                            (princ (format "TERMINAL %s\n"
                                           (clime-invocation-event-exit-code event)))))))
            (princ (format "RETURN %s\n" (clime-run app '("override")))))))
    (should (equal "OUT\nTERMINAL 7\nRETURN 7\n" stream))))

;;; ─── Batch Argv Text Encoding ───────────────────────────────────────

;; Under LC_ALL=C Emacs hands the launcher unibyte argv octets.  Text
;; parameter values must arrive as characters; path and opaque values
;; keep their octets; routing tokens, stdin and direct `clime-run' are
;; left alone.

(defconst clime-test-run--argv-text "café — 🐕"
  "BMP and non-BMP text sent through launcher argv.")

(defconst clime-test-run--argv-octets
  (encode-coding-string clime-test-run--argv-text 'utf-8-unix)
  "The UTF-8 octets a C-locale Emacs receives for the argv text.")

(defvar clime-test-run--argv-seen nil
  "Context params observed by the argv probe handler, or `unset'.")

(defmacro clime-test-run--with-argv-types (&rest body)
  "Run BODY with the argv probe's custom types registered."
  (declare (indent 0) (debug t))
  `(unwind-protect
       (progn
         (clime-register-type 'clime-test-argv-blob
                              (lambda () (list :parse #'identity :describe "blob"
                                               :argv-encoding 'opaque)))
         (clime-register-type 'clime-test-argv-word
                              (lambda () (list :parse #'identity :describe "word")))
         (clime-register-type 'clime-test-argv-via-file
                              (lambda () (clime-resolve-type 'file)))
         ,@body)
     (dolist (name '(clime-test-argv-blob clime-test-argv-word
                                          clime-test-argv-via-file))
       (remhash name clime-type-registry))))

(defun clime-test-run--argv-app ()
  "Return the argv probe app; every handler captures its params."
  (let ((capture (lambda (ctx)
                   (setq clime-test-run--argv-seen (clime-context-params ctx))
                   nil))
        (option (lambda (name &rest props)
                  (apply #'clime-make-option :name name
                         :flags (list (format "--%s" name)) props))))
    (clime-make-app
     :name "argv" :version "1"
     :children
     (list
      (cons "text" (clime-make-command
                    :name "text" :handler capture
                    :args (list (clime-make-arg :name 'value :required nil))
                    :options (list (funcall option 'note)
                                   (funcall option 'tag :multiple t)
                                   (funcall option 'count :type 'integer)
                                   (funcall option 'word :type 'clime-test-argv-word)
                                   (funcall option 'café))))
      (cons "many" (clime-make-command
                    :name "many" :handler capture
                    :args (list (clime-make-arg :name 'items :nargs :rest))))
      ;; No positional: multiple options consume tokens greedily.
      (cons "tags" (clime-make-command
                    :name "tags" :handler capture
                    :options (list (funcall option 'tag :multiple t)
                                   (funcall option 'part :multiple t
                                            :separator ","))))
      (cons "path" (clime-make-command
                    :name "path" :handler capture
                    :args (list (clime-make-arg :name 'file :type 'file :required nil))
                    :options (list (funcall option 'dir :type 'directory)
                                   (funcall option 'any :type 'path)
                                   (funcall option 'blob :type 'clime-test-argv-blob)
                                   (funcall option 'via :type 'clime-test-argv-via-file))))
      (cons "pick" (clime-make-command
                    :name "pick" :handler capture
                    :options (list (funcall option 'num-or-file
                                            :type '(choice integer file))
                                   (funcall option 'word-or-file
                                            :type '(choice (member "café") file)))))
      (cons "café" (clime-make-command :name "café" :handler capture))))))

(defun clime-test-run--argv-batch (&rest args)
  "Run the argv probe app through `clime-run-batch' with launcher ARGS.
Return the exit code passed to `kill-emacs'."
  (setq clime-test-run--argv-seen 'unset)
  (let ((app (clime-test-run--argv-app))
        (command-line-args-left (cons "--" args))
        (exit-code nil))
    (cl-letf (((symbol-function 'kill-emacs)
               (lambda (&optional code) (setq exit-code code))))
      (with-output-to-string (clime-run-batch app)))
    exit-code))

(defun clime-test-run--argv-type-parse (type raw)
  "Return what TYPE's own parser makes of RAW, without argv decoding."
  (funcall (plist-get (clime-resolve-type type) :parse) raw))

(ert-deftest clime-test-run/batch-argv-decodes-text-values ()
  "Positional, option, --flag=value, multiple and rest text values decode."
  (clime-test-run--with-argv-types
    (let ((octets clime-test-run--argv-octets)
          (text clime-test-run--argv-text))
      (should (= 0 (clime-test-run--argv-batch
                    "text" octets "--note" octets "--tag" "x" "--tag" octets
                    "--count" "3" "--word" octets)))
      (let ((value (plist-get clime-test-run--argv-seen 'value)))
        (should (equal text value))
        (should (multibyte-string-p value))
        (should (= 8 (length value)))
        (should (equal "CAFÉ — 🐕" (upcase value))))
      (should (equal text (plist-get clime-test-run--argv-seen 'note)))
      (should (equal (list "x" text) (plist-get clime-test-run--argv-seen 'tag)))
      (should (eql 3 (plist-get clime-test-run--argv-seen 'count)))
      (should (equal text (plist-get clime-test-run--argv-seen 'word)))
      (should (= 0 (clime-test-run--argv-batch "text" (concat "--note=" octets))))
      (should (equal text (plist-get clime-test-run--argv-seen 'note)))
      (should (= 0 (clime-test-run--argv-batch "many" octets "x" octets)))
      (should (equal (list text "x" text)
                     (plist-get clime-test-run--argv-seen 'items))))))

(ert-deftest clime-test-run/batch-argv-decodes-greedy-multiple-values ()
  "Greedy multiple option values decode, the first token and later ones.
Each row puts the non-ASCII value in one position only, so the first and
the subsequent greedy token are witnessed separately."
  (clime-test-run--with-argv-types
    (let* ((text clime-test-run--argv-text)
           (octets clime-test-run--argv-octets)
           (other "naïve ☃")
           (other-octets (encode-coding-string other 'utf-8-unix))
           (tags (lambda () (plist-get clime-test-run--argv-seen 'tag))))
      (should (= 0 (clime-test-run--argv-batch "tags" "--tag" octets other-octets)))
      (should (equal (list text other) (funcall tags)))
      (should (cl-every #'multibyte-string-p (funcall tags)))
      (should (= 0 (clime-test-run--argv-batch "tags" "--tag" octets "x")))
      (should (equal (list text "x") (funcall tags)))
      (should (= 0 (clime-test-run--argv-batch "tags" "--tag" "x" other-octets)))
      (should (equal (list "x" other) (funcall tags)))
      (should (= 2 (clime-test-run--argv-batch "tags" "--tag" "x" "caf\351")))
      (should (eq 'unset clime-test-run--argv-seen))
      (should (= 0 (clime-test-run--argv-batch
                    "tags" "--part" (concat octets ",x") other-octets)))
      (should (equal (list text "x" other)
                     (plist-get clime-test-run--argv-seen 'part))))))

(ert-deftest clime-test-run/batch-argv-leaves-ascii-and-decoded-text ()
  "ASCII and already decoded (UTF-8 locale) argv values are unchanged."
  (clime-test-run--with-argv-types
    (should (= 0 (clime-test-run--argv-batch "text" "cafe")))
    (should (equal "cafe" (plist-get clime-test-run--argv-seen 'value)))
    (should-not (multibyte-string-p (plist-get clime-test-run--argv-seen 'value)))
    (should (= 0 (clime-test-run--argv-batch "text" clime-test-run--argv-text)))
    (should (equal clime-test-run--argv-text
                   (plist-get clime-test-run--argv-seen 'value)))))

(ert-deftest clime-test-run/batch-argv-keeps-path-and-opaque-octets ()
  "Path types, types delegating to them and opaque types keep argv octets.
The invalid UTF-8 spelling stands for a non-UTF-8 Linux file name."
  (clime-test-run--with-argv-types
    (dolist (raw (list (concat "/tmp/" clime-test-run--argv-octets)
                       "/tmp/caf\351\377"))
      (should (= 0 (clime-test-run--argv-batch
                    "path" raw "--dir" raw "--any" raw "--blob" raw "--via" raw)))
      (let ((seen clime-test-run--argv-seen))
        (should (equal (clime-test-run--argv-type-parse 'file raw)
                       (plist-get seen 'file)))
        (should (equal (clime-test-run--argv-type-parse 'directory raw)
                       (plist-get seen 'dir)))
        (should (equal (clime-test-run--argv-type-parse 'path raw)
                       (plist-get seen 'any)))
        (should (equal (clime-test-run--argv-type-parse 'file raw)
                       (plist-get seen 'via)))
        (should (equal raw (plist-get seen 'blob)))
        (should-not (multibyte-string-p (plist-get seen 'blob)))))))

(ert-deftest clime-test-run/batch-argv-choice-branches-use-own-encoding ()
  "Each choice branch sees the argv value in its own encoding."
  (clime-test-run--with-argv-types
    (let ((cafe (encode-coding-string "café" 'utf-8-unix)))
      (should (= 0 (clime-test-run--argv-batch "pick" "--word-or-file" cafe)))
      (should (equal "café" (plist-get clime-test-run--argv-seen 'word-or-file)))
      (dolist (raw '("caf\351" "\377\376"))
        (should (= 0 (clime-test-run--argv-batch "pick" "--word-or-file" raw
                                                 "--num-or-file" raw)))
        (should (equal (clime-test-run--argv-type-parse 'file raw)
                       (plist-get clime-test-run--argv-seen 'word-or-file)))
        (should (equal (clime-test-run--argv-type-parse 'file raw)
                       (plist-get clime-test-run--argv-seen 'num-or-file))))
      (should (= 0 (clime-test-run--argv-batch "pick" "--num-or-file" "42")))
      (should (eql 42 (plist-get clime-test-run--argv-seen 'num-or-file))))))

(ert-deftest clime-test-run/batch-argv-rejects-malformed-utf8-text ()
  "Malformed UTF-8 in a text slot is a usage error before the handler.
Cases: Latin-1, overlong, surrogate, beyond U+10FFFF, truncated."
  (clime-test-run--with-argv-types
    (dolist (raw '("caf\351" "\300\200" "\355\240\200" "\364\220\200\200"
                   "\360\237\220"))
      (dolist (args (list (list "text" raw) (list "text" "--note" raw)
                          (list "text" "--word" raw) (list "many" "x" raw)))
        (should (= 2 (apply #'clime-test-run--argv-batch args)))
        (should (eq 'unset clime-test-run--argv-seen))))))

(ert-deftest clime-test-run/batch-argv-leaves-stdin-and-routing-tokens ()
  "Stdin content, command names and flag spellings are not decoded."
  (clime-test-run--with-argv-types
    (let ((octets clime-test-run--argv-octets)
          (cafe (encode-coding-string "café" 'utf-8-unix)))
      (cl-letf (((symbol-function 'clime--read-stdin) (lambda () octets)))
        (should (= 0 (clime-test-run--argv-batch "text" "-")))
        (should (equal octets (plist-get clime-test-run--argv-seen 'value)))
        (should-not (multibyte-string-p (plist-get clime-test-run--argv-seen 'value))))
      (should (= 2 (clime-test-run--argv-batch cafe)))
      (should (= 2 (clime-test-run--argv-batch "text" (concat "--" cafe) "x"))))))

(ert-deftest clime-test-run/direct-run-leaves-argv-octets ()
  "Direct `clime-run' callers keep unibyte argv values as given."
  (clime-test-run--with-argv-types
    (setq clime-test-run--argv-seen 'unset)
    (should (= 0 (clime-run (clime-test-run--argv-app)
                            (list "text" clime-test-run--argv-octets))))
    (should (equal clime-test-run--argv-octets
                   (plist-get clime-test-run--argv-seen 'value)))
    (should-not (multibyte-string-p (plist-get clime-test-run--argv-seen 'value)))))

(ert-deftest clime-test-run/batch-argv-nested-direct-runs-keep-octets ()
  "A direct `clime-run' nested in a batch handler keeps argv octets.
The nested run gets a fresh list, then the very list the batch run got:
holding that list does not make the nested run the launcher entry."
  (clime-test-run--with-argv-types
    (let* ((octets clime-test-run--argv-octets)
           (batch-argv (list "text" octets))
           (inner (clime-test-run--argv-app))
           (outer-value nil)
           (nested nil)
           (outer
            (clime-make-app
             :name "outer" :version "1"
             :children
             (list
              (cons "text"
                    (clime-make-command
                     :name "text"
                     :args (list (clime-make-arg :name 'value))
                     :handler
                     (lambda (ctx)
                       (setq outer-value (plist-get (clime-context-params ctx) 'value))
                       (dolist (nested-argv (list (copy-sequence batch-argv)
                                                  batch-argv))
                         (setq clime-test-run--argv-seen 'unset)
                         (push (cons (clime-run inner nested-argv)
                                     (plist-get clime-test-run--argv-seen 'value))
                               nested))
                       nil))))))
           (command-line-args-left (cons "--" batch-argv))
           (exit-code nil))
      (cl-letf (((symbol-function 'kill-emacs)
                 (lambda (&optional code) (setq exit-code code))))
        (with-output-to-string (clime-run-batch outer)))
      (should (eql 0 exit-code))
      (should (equal clime-test-run--argv-text outer-value))
      (should (equal (list (cons 0 octets) (cons 0 octets)) (reverse nested)))
      (dolist (entry nested)
        (should-not (multibyte-string-p (cdr entry)))))))

(provide 'clime-run-tests)
;;; clime-run-tests.el ends here
