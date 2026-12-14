;;; clime-host-log-tests.el --- Tests for the host invocation journal  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This file is not part of GNU Emacs.

;;; Commentary:

;; The host opts in to full invocation records by provisioning the private
;; directory STATE/clime/invocations, where STATE is XDG_STATE_HOME or
;; ~/.local/state.  Every finalized invocation then appends one full record
;; to events.jsonl there, after the app's own hooks, unless a hook set the
;; event's `inhibit-host-log'.  These tests drive the real `clime-run' and
;; dispatch entries against owned state homes; values are synthetic.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'clime-core)
(require 'clime-run)
(require 'clime-dispatch)

(defconst clime-test-host-log--value "synthetic-n52n-value"
  "Recognizable synthetic supplied value.")

(defconst clime-test-host-log--diagnostic "clime: invocation journal refused"
  "Prefix of the one bounded diagnostic for a failing destination.")

(defun clime-test-host-log--directory (state)
  "Return the invocation directory under STATE."
  (expand-file-name "clime/invocations" state))

(defun clime-test-host-log--journal (state)
  "Return the journal file under STATE."
  (expand-file-name "events.jsonl" (clime-test-host-log--directory state)))

(defmacro clime-test-host-log--with-state (spec &rest body)
  "Run BODY with an owned state home; SPEC is (STATE &optional ENABLED).
STATE is bound to a fresh directory used as XDG_STATE_HOME.  When ENABLED
is non-nil, the private invocations directory is provisioned 0700."
  (declare (indent 1))
  (let ((state (car spec)) (enabled (cadr spec)))
    `(let* ((,state (file-truename (make-temp-file "clime-host-log-" t)))
            (process-environment (cons (concat "XDG_STATE_HOME=" ,state)
                                       process-environment)))
       (unwind-protect
           (progn
             (when ,enabled
               (make-directory (clime-test-host-log--directory ,state) t)
               (set-file-modes (clime-test-host-log--directory ,state) #o700))
             ,@body)
         (delete-directory ,state t)))))

(defun clime-test-host-log--records (state)
  "Return the parsed journal records under STATE, oldest first."
  (let ((file (clime-test-host-log--journal state)))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (mapcar (lambda (line)
                  (json-parse-string line :object-type 'alist
                                     :false-object :json-false
                                     :null-object nil))
                (split-string (buffer-string) "\n" t))))))

(defun clime-test-host-log--app (&optional handler hooks)
  "Return an app with a --name option, HANDLER and invocation HOOKS."
  (clime-make-app
   :name "host-log-test"
   :options (list (clime-make-option :name 'name :flags '("--name")))
   :handler (or handler
                (lambda (ctx)
                  (princ "handler-output")
                  (list :greeting (concat "hi " (clime-ctx-get ctx 'name)))))
   :on-invocation hooks))

(defun clime-test-host-log--run (app argv)
  "Run APP on ARGV; return (CODE STDOUT DIAGNOSTICS)."
  (let ((diagnostics nil) code stdout)
    (cl-letf* ((original (symbol-function 'message))
               ((symbol-function 'message)
                (lambda (format-string &rest args)
                  (let ((text (and format-string
                                   (apply #'format-message format-string args))))
                    (when (and text (string-prefix-p "clime: " text))
                      (push text diagnostics))
                    (apply original format-string args)))))
      (setq stdout (with-output-to-string (setq code (clime-run app argv)))))
    (list code stdout (nreverse diagnostics))))

(defun clime-test-host-log--control (app argv)
  "Return (CODE STDOUT) for APP on ARGV under a fresh disabled state home."
  (clime-test-host-log--with-state (_state nil)
    (pcase-let ((`(,code ,stdout ,_) (clime-test-host-log--run app argv)))
      (list code stdout))))

(defun clime-test-host-log--refusals (diagnostics)
  "Return the journal refusal lines in DIAGNOSTICS."
  (cl-remove-if-not (lambda (text)
                      (string-prefix-p clime-test-host-log--diagnostic text))
                    diagnostics))

;;; ─── Isolation ────────────────────────────────────────────────────────

(ert-deftest clime-test-host-log/runner-isolates-state-home ()
  "The test runner owns XDG_STATE_HOME, so no test reaches the live journal."
  (let ((state (getenv "XDG_STATE_HOME")))
    (should (and state (file-name-absolute-p state)))
    (should-not (equal (file-truename state)
                       (file-truename (expand-file-name "~/.local/state"))))
    (should-not (file-exists-p (clime-test-host-log--directory state)))
    ;; Subprocesses started from tests inherit the same owned state home.
    (should (equal state
                   (with-output-to-string
                     (call-process (expand-file-name invocation-name invocation-directory)
                                   nil standard-output nil "--batch" "-Q" "--eval"
                                   "(princ (getenv \"XDG_STATE_HOME\"))"))))))

;;; ─── Records at the real clime-run entry ──────────────────────────────

(ert-deftest clime-test-host-log/success-records-params-and-return ()
  "An enabled host gets one full record with the supplied value and return."
  (clime-test-host-log--with-state (state t)
    (pcase-let ((`(,code ,stdout ,diagnostics)
                 (clime-test-host-log--run
                  (clime-test-host-log--app)
                  (list "--name" clime-test-host-log--value))))
      (should (equal (list code stdout)
                     (clime-test-host-log--control
                      (clime-test-host-log--app)
                      (list "--name" clime-test-host-log--value))))
      (should (= 0 code))
      (should-not diagnostics)
      (let ((records (clime-test-host-log--records state)))
        (should (= 1 (length records)))
        (let ((record (car records)))
          (should (equal clime-test-host-log--value
                         (alist-get 'name (alist-get 'params record))))
          (should (eq t (alist-get 'returned record)))
          (should (string-match-p (regexp-quote clime-test-host-log--value)
                                  (format "%S" (alist-get 'return_value record))))
          (should (null (alist-get 'error record)))
          (should (= 0 (alist-get 'exit_code record)))))
      (should (= #o600 (file-modes (clime-test-host-log--journal state)))))))

(ert-deftest clime-test-host-log/error-records-type-and-message ()
  "A failing handler records its error type, message and exit status."
  ;; Exercise contained errors independently of ambient debugger settings.
  (let ((debug-on-error nil))
    (clime-test-host-log--with-state (state t)
      (pcase-let ((`(,code ,_stdout ,_diagnostics)
                   (clime-test-host-log--run
                    (clime-test-host-log--app
                     (lambda (_ctx) (error "synthetic n52n failure")))
                    (list "--name" clime-test-host-log--value))))
        (should (= 1 code))
        (let ((record (car (clime-test-host-log--records state))))
          (should (= 1 (length (clime-test-host-log--records state))))
          (should (eq :json-false (alist-get 'returned record)))
          (should (equal "error" (alist-get 'type (alist-get 'error record))))
          (should (equal "synthetic n52n failure"
                         (alist-get 'message (alist-get 'error record))))
          (should (= 1 (alist-get 'exit_code record))))))))

(ert-deftest clime-test-host-log/error-record-holds-under-debug-on-error ()
  "The error-record test passes under an ambient non-nil `debug-on-error'."
  (let ((result (let ((debug-on-error t))
                  (ert-run-test
                   (ert-get-test
                    'clime-test-host-log/error-records-type-and-message)))))
    (should-not (and (ert-test-result-with-condition-p result)
                     (ert-test-result-with-condition-condition result)))
    (should (ert-test-passed-p result))))

(ert-deftest clime-test-host-log/unrelated-directories-share-one-journal ()
  "Invocations from unrelated working directories both reach the journal."
  (clime-test-host-log--with-state (state t)
    (let ((one (make-temp-file "clime-host-log-cwd-a-" t))
          (two (make-temp-file "clime-host-log-cwd-b-" t)))
      (unwind-protect
          (progn
            (let ((default-directory (file-name-as-directory one)))
              (clime-test-host-log--run (clime-test-host-log--app) '("--name" "a")))
            (let ((default-directory (file-name-as-directory two)))
              (clime-test-host-log--run (clime-test-host-log--app) '("--name" "b")))
            (should (equal '("a" "b")
                           (mapcar (lambda (r) (alist-get 'name (alist-get 'params r)))
                                   (clime-test-host-log--records state))))
            (should-not (directory-files one nil "\\`[^.]"))
            (should-not (directory-files two nil "\\`[^.]")))
        (delete-directory one t)
        (delete-directory two t)))))

(ert-deftest clime-test-host-log/existing-hook-runs-once-before-one-record ()
  "An app hook still sees the event once; the host adds exactly one record."
  (clime-test-host-log--with-state (state t)
    (let* ((seen nil)
           (app (clime-test-host-log--app
                 nil (list (lambda (event)
                             (push (file-exists-p (clime-test-host-log--journal state))
                                   seen)
                             (should (clime-invocation-event-p event)))))))
      (clime-test-host-log--run app '("--name" "x"))
      (should (equal '(nil) seen))
      (should (= 1 (length (clime-test-host-log--records state)))))))

(ert-deftest clime-test-host-log/disabled-state-has-no-effects ()
  "Without the invocations directory nothing is created and nothing printed."
  (clime-test-host-log--with-state (state nil)
    (pcase-let ((`(,code ,stdout ,diagnostics)
                 (clime-test-host-log--run (clime-test-host-log--app) '("--name" "x"))))
      (should (= 0 code))
      (should (string-prefix-p "handler-output" stdout))
      (should-not diagnostics)
      (should-not (directory-files state nil "\\`[^.]")))))

(ert-deftest clime-test-host-log/veto-suppresses-only-its-event ()
  "A hook's `inhibit-host-log' suppresses its event; the next one records."
  (clime-test-host-log--with-state (state t)
    (let* ((calls 0)
           (veto t)
           (app (clime-test-host-log--app
                 nil (list (lambda (event)
                             (cl-incf calls)
                             (when veto
                               (setf (clime-invocation-event-inhibit-host-log event) t)))))))
      (clime-test-host-log--run app '("--name" "vetoed"))
      (should-not (clime-test-host-log--records state))
      (setq veto nil)
      (clime-test-host-log--run app '("--name" "eligible"))
      (should (= 2 calls))
      (should (equal '("eligible")
                     (mapcar (lambda (r) (alist-get 'name (alist-get 'params r)))
                             (clime-test-host-log--records state)))))))

(ert-deftest clime-test-host-log/multiline-value-is-one-line ()
  "A return value with newlines stays one physical JSONL line."
  (clime-test-host-log--with-state (state t)
    (let ((text "line one\nline two\n\nline four"))
      (clime-test-host-log--run
       (clime-test-host-log--app (lambda (_ctx) text)) '("--name" "x"))
      (with-temp-buffer
        (insert-file-contents (clime-test-host-log--journal state))
        (should (= 1 (length (split-string (buffer-string) "\n" t)))))
      (should (equal text (alist-get 'return_value
                                     (car (clime-test-host-log--records state))))))))

;;; ─── Refused destinations ─────────────────────────────────────────────

(defun clime-test-host-log--assert-refused (state &optional reason)
  "Run under STATE expecting one refusal and unchanged output and exit.
When REASON is non-nil, the refusal must name it."
  (pcase-let ((`(,code ,stdout ,diagnostics)
               (clime-test-host-log--run (clime-test-host-log--app)
                                         (list "--name" clime-test-host-log--value))))
    (should (equal (list code stdout)
                   (clime-test-host-log--control
                    (clime-test-host-log--app)
                    (list "--name" clime-test-host-log--value))))
    (should (= 0 code))
    (let ((refusals (clime-test-host-log--refusals diagnostics)))
      (should (= 1 (length refusals)))
      (when reason
        (should (string-match-p (regexp-quote reason) (car refusals))))
      (should-not (string-match-p (regexp-quote clime-test-host-log--value)
                                  (car refusals))))))

(ert-deftest clime-test-host-log/refuses-symlinked-directory ()
  "A symlinked invocations directory is refused; its target stays empty."
  (clime-test-host-log--with-state (state nil)
    (let ((target (make-temp-file "clime-host-log-target-" t)))
      (unwind-protect
          (progn
            (set-file-modes target #o700)
            (make-directory (expand-file-name "clime" state))
            (make-symbolic-link target (clime-test-host-log--directory state))
            (clime-test-host-log--assert-refused state "directory is a symbolic link")
            (should-not (directory-files target nil "\\`[^.]")))
        (delete-directory target t)))))

(ert-deftest clime-test-host-log/refuses-non-private-directory ()
  "A group- or world-accessible directory is refused and left as it is."
  (clime-test-host-log--with-state (state t)
    (set-file-modes (clime-test-host-log--directory state) #o755)
    (clime-test-host-log--assert-refused state "directory is not private")
    (should (= #o755 (file-modes (clime-test-host-log--directory state))))
    (should-not (file-exists-p (clime-test-host-log--journal state)))))

(ert-deftest clime-test-host-log/refuses-directory-that-is-a-file ()
  "A private regular file at the directory path is refused for its type."
  (clime-test-host-log--with-state (state nil)
    (make-directory (expand-file-name "clime" state))
    (with-temp-file (clime-test-host-log--directory state) (insert "x"))
    (set-file-modes (clime-test-host-log--directory state) #o700)
    (clime-test-host-log--assert-refused state "directory has the wrong file type")))

(ert-deftest clime-test-host-log/refuses-journal-that-is-a-directory ()
  "A private directory at the journal path is refused for its type."
  (clime-test-host-log--with-state (state t)
    (make-directory (clime-test-host-log--journal state))
    (set-file-modes (clime-test-host-log--journal state) #o700)
    (clime-test-host-log--assert-refused state "file has the wrong file type")))

(ert-deftest clime-test-host-log/refuses-wrong-mode-journal-without-chmod ()
  "A pre-existing 0644 journal is refused; its mode and bytes are unchanged."
  (clime-test-host-log--with-state (state t)
    (let ((journal (clime-test-host-log--journal state)))
      (with-temp-file journal (insert "{\"old\":true}\n"))
      (set-file-modes journal #o644)
      (clime-test-host-log--assert-refused state "file is not private")
      (should (= #o644 (file-modes journal)))
      (should (equal "{\"old\":true}\n"
                     (with-temp-buffer (insert-file-contents journal)
                                       (buffer-string)))))))

(ert-deftest clime-test-host-log/refuses-symlinked-journal ()
  "A symlinked journal is refused; its target is not written."
  (clime-test-host-log--with-state (state t)
    (let ((target (make-temp-file "clime-host-log-leaf-")))
      (unwind-protect
          (progn
            (set-file-modes target #o600)
            (make-symbolic-link target (clime-test-host-log--journal state))
            (clime-test-host-log--assert-refused state "file is a symbolic link")
            (should (= 0 (file-attribute-size (file-attributes target)))))
        (delete-file target)))))

(ert-deftest clime-test-host-log/write-failure-in-private-directory-is-reported ()
  "A private but unwritable directory fails the write: one line, same output."
  (clime-test-host-log--with-state (state t)
    (set-file-modes (clime-test-host-log--directory state) #o500)
    (unwind-protect
        (progn
          (clime-test-host-log--assert-refused state)
          (should-not (file-exists-p (clime-test-host-log--journal state))))
      (set-file-modes (clime-test-host-log--directory state) #o700))))

(ert-deftest clime-test-host-log/refuses-fifo-journal-without-writing ()
  "A private FIFO at the journal path is refused and never written."
  (clime-test-host-log--with-state (state t)
    (let* ((journal (clime-test-host-log--journal state))
           (drained (expand-file-name "drained" state))
           reader)
      (should (= 0 (call-process "mkfifo" nil nil nil "-m" "600" journal)))
      ;; A reader keeps a faulty open from blocking; it must receive nothing.
      (setq reader (start-process "clime-host-log-fifo" nil "/bin/sh" "-c"
                                  (format "cat %s > %s"
                                          (shell-quote-argument journal)
                                          (shell-quote-argument drained))))
      (unwind-protect
          (progn
            (clime-test-host-log--assert-refused state "file has the wrong file type")
            ;; Release the reader with an empty writer, then check what it got.
            (with-temp-buffer (write-region "" nil journal t 'silent))
            (let ((deadline (+ (float-time) 10)))
              (while (and (process-live-p reader) (< (float-time) deadline))
                (accept-process-output reader 0.1)))
            (should (= 0 (file-attribute-size (file-attributes drained)))))
        (when (process-live-p reader) (delete-process reader))))))

(ert-deftest clime-test-host-log/initial-lookup-failure-is-contained ()
  "A failure while locating the journal keeps output and exit; one line."
  (clime-test-host-log--with-state (state t)
    (cl-letf (((symbol-function 'clime-run--host-journal-directory)
               (lambda () (signal 'file-error '("Injected" "lookup failure")))))
      (clime-test-host-log--assert-refused state "file-error"))))

(defvar clime-test-host-log--remote-calls nil
  "Operations reaching the fake remote file-name handler.")

(defun clime-test-host-log--remote-handler (operation &rest args)
  "Record OPERATION on a fake remote name and fail; ARGS are ignored."
  (push operation clime-test-host-log--remote-calls)
  (ignore args)
  (signal 'file-error (list "Fake remote" operation)))

(defmacro clime-test-host-log--with-fake-remote (&rest body)
  "Run BODY with a recording handler for /clime-fake-remote: names."
  (declare (indent 0))
  `(let ((clime-test-host-log--remote-calls nil)
         (file-name-handler-alist
          (cons '("\\`/clime-fake-remote:" . clime-test-host-log--remote-handler)
                file-name-handler-alist)))
     ,@body))

(ert-deftest clime-test-host-log/refuses-remote-state-home-before-access ()
  "A remote XDG_STATE_HOME is refused without any file operation on it."
  (clime-test-host-log--with-fake-remote
    (let ((process-environment (cons "XDG_STATE_HOME=/clime-fake-remote:/state"
                                     process-environment)))
      (pcase-let ((`(,code ,_stdout ,diagnostics)
                   (clime-test-host-log--run (clime-test-host-log--app) '("--name" "x"))))
        (should (= 0 code))
        (should (= 1 (length (clime-test-host-log--refusals diagnostics))))
        (should (string-match-p "not local" (car (clime-test-host-log--refusals diagnostics))))
        (should-not clime-test-host-log--remote-calls)))))

(ert-deftest clime-test-host-log/refuses-remote-home-fallback-before-access ()
  "Without an absolute XDG_STATE_HOME, a remote HOME is refused the same way."
  (clime-test-host-log--with-fake-remote
    (let ((process-environment (append '("XDG_STATE_HOME=relative/state"
                                         "HOME=/clime-fake-remote:/home")
                                       process-environment)))
      (pcase-let ((`(,code ,_stdout ,diagnostics)
                   (clime-test-host-log--run (clime-test-host-log--app) '("--name" "x"))))
        (should (= 0 code))
        (should (= 1 (length (clime-test-host-log--refusals diagnostics))))
        (should-not clime-test-host-log--remote-calls)))))

;;; ─── Single delivery across runners ───────────────────────────────────

(ert-deftest clime-test-host-log/dispatch-with-runner-records-once-with-status ()
  "Inner runner plus dispatch over a real handler writes one enriched record."
  (clime-test-host-log--with-state (state t)
    (let* ((app (clime-make-app
                 :name "host-log-dispatch"
                 :children
                 `(("ok" . ,(clime-make-command
                             :name "ok"
                             :options (list (clime-make-option :name 'name :flags '("--name")))
                             :handler (lambda (ctx) (list :name (clime-ctx-get ctx 'name))))))))
           (request (clime-make-dispatch-request
                     :surface 'serve :adapter 'http :path '("ok")
                     :inputs (list (clime-make-dispatch-input
                                    :name 'name :value clime-test-host-log--value
                                    :source 'query))))
           (response (clime-dispatch-run-request app request nil))
           (records (clime-test-host-log--records state)))
      (should (eq 'completed (clime-dispatch-response-outcome response)))
      (should (= 1 (length records)))
      (should (= 200 (alist-get 'http_status (car records))))
      (should (equal clime-test-host-log--value
                     (alist-get 'name (alist-get 'params (car records))))))))

(ert-deftest clime-test-host-log/dispatch-only-rejection-records-once ()
  "A rejection decided before dispatch writes exactly one record."
  (clime-test-host-log--with-state (state t)
    (let ((app (clime-make-app :name "host-log-reject")))
      (clime-dispatch-reject
       app (clime-make-dispatch-response
            :outcome 'rejected
            :error (list :type 'fixture-unauthorized :message "unauthorized")
            :adapter-data (list :http-status 401))
       :surface 'serve :adapter 'http)
      (let ((records (clime-test-host-log--records state)))
        (should (= 1 (length records)))
        (should (= 401 (alist-get 'http_status (car records))))
        (should (eq :json-false (alist-get 'returned (car records))))))))

;;; ─── Concurrent long records ──────────────────────────────────────────

(defconst clime-test-host-log--writer-form
  '(let* ((id (getenv "CLIME_HOST_LOG_WRITER"))
          (app (clime-make-app
                :name "host-log-writer"
                :handler (lambda (_ctx)
                           (concat id ":" (make-string 262144 (aref id 0)))))))
     (dotimes (_ 4) (with-output-to-string (clime-run app nil))))
  "Batch form appending four 256 KiB records as writer CLIME_HOST_LOG_WRITER.")

(ert-deftest clime-test-host-log/concurrent-long-records-stay-framed ()
  "Four concurrent processes appending large records leave parseable lines."
  (clime-test-host-log--with-state (state t)
    (let* ((root (file-name-directory (locate-library "clime")))
           (writers
            (mapcar
             (lambda (id)
               (let ((process-environment
                      (cons (concat "CLIME_HOST_LOG_WRITER=" id) process-environment)))
                 (make-process
                  :name (concat "clime-host-log-writer-" id)
                  :buffer nil :noquery t
                  :command (list (expand-file-name invocation-name invocation-directory)
                                 "--batch" "-Q" "-L" root "-l" "clime"
                                 "--eval" (prin1-to-string
                                           clime-test-host-log--writer-form)))))
             '("a" "b" "c" "d")))
           (deadline (+ (float-time) 60)))
      (while (and (cl-some #'process-live-p writers) (< (float-time) deadline))
        (accept-process-output nil 0.1))
      (should-not (cl-some #'process-live-p writers))
      (should (cl-every (lambda (p) (= 0 (process-exit-status p))) writers))
      (let ((records (clime-test-host-log--records state)))
        (should (= 16 (length records)))
        (dolist (record records)
          (let ((value (alist-get 'return_value record)))
            (should (= (+ 2 262144) (length value)))
            (should (string-match-p (format "\\`%c:%c+\\'" (aref value 0) (aref value 0))
                                    value))))))))

(provide 'clime-host-log-tests)
;;; clime-host-log-tests.el ends here
