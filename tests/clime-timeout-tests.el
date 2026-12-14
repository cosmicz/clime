;;; clime-timeout-tests.el --- Generated launcher timeout controls -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Exercise the generated executable, not a copy of its shell implementation.
;; Every potentially hanging process has an independent harness deadline.
;; Process-group fixtures record their children for unconditional teardown.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'clime-make)
(require 'clime-install-tests)
(require 'clime-integration-tests)

(defun clime-test-timeout--gnu-tool ()
  "Find a GNU coreutils timeout executable, or skip the control."
  (or (cl-loop for name in '("gtimeout" "timeout")
               for path = (executable-find name)
               when (and path
                         (with-temp-buffer
                           (and (zerop (process-file path nil t nil "--version"))
                                (string-search "GNU coreutils" (buffer-string)))))
               return path)
      (ert-skip "GNU coreutils timeout unavailable")))

(defun clime-test-timeout--fixture (&optional tool-name)
  "Make a real launcher fixture with GNU TOOL-NAME on an isolated PATH."
  (let* ((root (make-temp-file "clime-timeout-" t))
         (bin (expand-file-name "bin with spaces" root))
         (app (expand-file-name "app.el" root))
         (source (directory-file-name clime-test-install--source-root)))
    (make-directory bin)
    (make-symbolic-link (expand-file-name invocation-name invocation-directory)
                       (expand-file-name "emacs" bin))
    (when tool-name
      (make-symbolic-link (clime-test-timeout--gnu-tool)
                         (expand-file-name tool-name bin)))
    (clime-test-install--write
     app
     (concat
      "(require 'clime)\n(require 'clime-telemetry)\n"
      "(when (getenv \"TIMEOUT_LOAD\")\n"
      "  (with-temp-file (getenv \"TIMEOUT_LOAD\") (insert \"loaded\")))\n"
      "(when (getenv \"TIMEOUT_STARTUP\") (sleep-for 20))\n"
      "(clime-app timeout-fixture\n"
      " :on-invocation (when (getenv \"TIMEOUT_EVENTS\")\n"
      "  (clime-telemetry-jsonl-sink (getenv \"TIMEOUT_EVENTS\")))\n"
      " :on-lifecycle (when (getenv \"TIMEOUT_LIFECYCLE\")\n"
      "  (clime-telemetry-lifecycle-jsonl-sink (getenv \"TIMEOUT_LIFECYCLE\")))\n"
      " (clime-command run\n"
      "  (clime-arg values :nargs :rest :required nil)\n"
      "  (clime-handler (_ctx)\n"
      "   (when (getenv \"TIMEOUT_EFFECT\")\n"
      "    (let ((coding-system-for-write 'utf-8-unix))\n"
      "     (write-region \"one\\n\" nil (getenv \"TIMEOUT_EFFECT\") t 'silent)))\n"
      "   (when (getenv \"TIMEOUT_PARTIAL\")\n"
      "    (princ \"{\\\"partial\\\":\") (sleep-for 20))\n"
      "   (when (getenv \"TIMEOUT_WAIT\") (sleep-for 20))\n"
      "   (when (getenv \"TIMEOUT_CPU\") (while t))\n"
      "   (princ \"stdout\\n\")\n"
      "   (princ \"stderr\\n\" #'external-debugging-output)\n"
      "   (when (getenv \"TIMEOUT_STDIN\")\n"
      "    (with-temp-file (getenv \"TIMEOUT_STDIN\")\n"
      "     (insert (read-from-minibuffer \"\"))))\n"
      "   (when (getenv \"TIMEOUT_LOCALE\")\n"
      "    (with-temp-file (getenv \"TIMEOUT_LOCALE\")\n"
      "     (prin1 (list (getenv \"LC_ALL\") (getenv \"LC_NUMERIC\")) (current-buffer))))\n"
      "   (kill-emacs (string-to-number (or (getenv \"TIMEOUT_EXIT\") \"0\"))))))\n"
      "(when (getenv \"TIMEOUT_ARGV\")\n"
      " (with-temp-file (getenv \"TIMEOUT_ARGV\")\n"
      "  (prin1 command-line-args-left (current-buffer))))\n"
      "(clime-run-batch timeout-fixture)\n"))
    (clime-make--write-shebang
     app '("CLIME_MAIN_APP=timeout-fixture") (format " -L %S" source) t)
    (list :root root :bin bin :app app)))

(defmacro clime-test-timeout-with-fixture (ctx tool &rest body)
  "Bind CTX to a disposable launcher with TOOL and execute BODY."
  (declare (indent 2) (debug t))
  `(let ((,ctx (clime-test-timeout--fixture ,tool)))
     (unwind-protect (progn ,@body)
       (delete-directory (plist-get ,ctx :root) t))))

(defun clime-test-timeout--run (ctx args &optional extra input)
  "Run CTX launcher with ARGS, EXTRA environment and INPUT bytes.
Return status, separate streams and elapsed time; fail on harness timeout."
  (let* ((stdout (generate-new-buffer " *timeout-stdout*"))
         (stderr (generate-new-buffer " *timeout-stderr*"))
         (process-environment
          (append extra
                  (list (concat "PATH=" (plist-get ctx :bin))
                        "CLIME_MAIN_APP=" "CLIME_ARGV0=")
                  process-environment))
         (default-directory (file-name-as-directory (plist-get ctx :root)))
         (process-connection-type nil)
         (command (append (when (plist-get ctx :shell) (list (plist-get ctx :shell)))
                          (cons (plist-get ctx :app) args)))
         (started (float-time))
         process)
    (unwind-protect
        (progn
          (setq process
                (make-process :name "clime-timeout-fixture"
                              :command (if (plist-get ctx :nonleader)
                                           ;; Noninteractive shells otherwise
                                           ;; give background jobs /dev/null.
                                           (append '("/bin/sh" "-c" "exec 3<&0; \"$@\" <&3 3<&- & wait $!" "launcher")
                                                   command)
                                         command)
                              :buffer stdout :stderr stderr :noquery t
                              :connection-type (or (plist-get ctx :connection) 'pipe)
                              :sentinel #'ignore))
          (when (and (eq (plist-get ctx :connection) 'pty)
                     (not (process-tty-name process)))
            (ert-skip "Host did not allocate a PTY"))
          (when-let* ((error-process (get-buffer-process stderr)))
            (set-process-sentinel error-process #'ignore))
          (when input (process-send-string process input))
          (unless (plist-get ctx :input-open) (process-send-eof process))
          (while (and (process-live-p process) (< (- (float-time) started) 12))
            (accept-process-output process 0.05))
          (when (process-live-p process)
            (ert-fail "launcher exceeded independent 12s harness deadline"))
          (accept-process-output nil 0.05)
          (list :status (process-exit-status process)
                :stdout (with-current-buffer stdout (buffer-string))
                :stderr (with-current-buffer stderr (buffer-string))
                :elapsed (- (float-time) started)))
      (when (and process (process-live-p process)) (delete-process process))
      (kill-buffer stdout)
      (kill-buffer stderr))))

(defun clime-test-timeout--read (file)
  "Read one Lisp value from fixture FILE."
  (with-temp-buffer (insert-file-contents file) (read (current-buffer))))

(ert-deftest clime-test-timeout/normal-streams-status-and-no-tool ()
  "Unbounded launch does not require or probe a timeout utility."
  (clime-test-timeout-with-fixture ctx nil
    (let ((probe (expand-file-name "probe" (plist-get ctx :root))))
      (dolist (name '("gtimeout" "timeout"))
        (clime-test-install--write
         (expand-file-name name (plist-get ctx :bin))
         (format "#!/bin/sh\nprintf probe >> '%s'\nexit 99\n" probe) #o755))
      (dolist (status '(0 7 124 125 126 127 137))
        (let ((result (clime-test-timeout--run
                       ctx '("run") (list (format "TIMEOUT_EXIT=%d" status)))))
          (should (= status (plist-get result :status)))
          (should (equal "stdout\n" (plist-get result :stdout)))
          (should (equal "stderr\n" (plist-get result :stderr)))))
      (should-not (file-exists-p probe)))))

(ert-deftest clime-test-timeout/leading-forms-preserve-argv ()
  "Both leading forms consume only the framework option and value."
  (clime-test-timeout-with-fixture ctx "gtimeout"
    (let ((record (expand-file-name "argv" (plist-get ctx :root))))
      (dolist (prefix '(("--timeout" "10") ("--timeout=10.5")))
        (let* ((args '("run" "" "quoted value" "$literal`" "--" "--timeout" "5"))
               (result (clime-test-timeout--run
                        ctx (append prefix args) (list (concat "TIMEOUT_ARGV=" record)))))
          (ert-info ((plist-get result :stderr))
            (should (= 0 (plist-get result :status))))
          (should (equal (cons "--" args) (clime-test-timeout--read record))))))))

(ert-deftest clime-test-timeout/dash-preserves-conditional-prefix-fields ()
  "Dash preserves fields in both branches, including a spaced tool pathname."
  (let ((dash (or (executable-find "dash") (ert-skip "dash unavailable"))))
    (clime-test-timeout-with-fixture ctx "gtimeout"
      (setq ctx (plist-put ctx :shell dash))
      (let ((record (expand-file-name "argv" (plist-get ctx :root)))
            (args '("run" "" "two words" "$literal`" "--" "--timeout" "5")))
        (dolist (prefix '(nil ("--timeout=10")))
          (let ((result (clime-test-timeout--run
                         ctx (append prefix args) (list (concat "TIMEOUT_ARGV=" record)))))
            (ert-info ((plist-get result :stderr))
              (should (= 0 (plist-get result :status)))
              (should (equal (cons "--" args) (clime-test-timeout--read record)))
              (should (equal "stdout\n" (plist-get result :stdout)))
              (should (equal "stderr\n" (plist-get result :stderr))))))))))

(defvar clime-test-timeout--client-app nil
  "Application used to exercise the actual emacsclient dispatch entry.")

(ert-deftest clime-test-timeout/help-omits-launcher-option-on-other-surfaces ()
  "Library, dispatch and client entry points have no batch-launcher flag."
  (let* ((clime-run--launcher-timeout t)
         (clime-run--batch-launcher-help nil)
         (app (clime-make-app
               :name "library"
               :handler (lambda (ctx)
                          (princ (clime-format-help (clime-context-app ctx) '("library"))))))
         (cli (with-output-to-string (clime-run app '("--help"))))
         (dispatch (let ((clime-run--batch-launcher-help t))
                     (clime-run-result-from-values app app '("library") nil))))
    (should (string-prefix-p "Usage: library" cli))
    (should (= 0 (clime-result-exit-code dispatch)))
    (should (string-prefix-p "Usage: library" (clime-dispatch-response-body dispatch)))
    (should-not (string-search "--timeout SECONDS" cli))
    (should-not (string-search "--timeout SECONDS" (clime-dispatch-response-body dispatch)))
    (let ((directory (make-temp-file "clime-timeout-client-" t))
          (clime-test-timeout--client-app app))
      (unwind-protect
          (progn
            (clime-test-install--write (expand-file-name "argv" directory) "--help\0")
            (let ((clime-run--batch-launcher-help t))
              (clime-run-client 'clime-test-timeout--client-app directory))
            (should (equal "0" (clime-test-install--text (expand-file-name "exit" directory))))
            (should (string-prefix-p
                     "Usage: library" (clime-test-install--text (expand-file-name "out" directory))))
            (should-not (string-search
                         "--timeout SECONDS"
                         (clime-test-install--text (expand-file-name "out" directory)))))
        (delete-directory directory t)))))

(ert-deftest clime-test-timeout/legacy-header-help-has-no-launcher-option ()
  "A pre-v3 header cannot advertise an option it does not recognize."
  (clime-test-timeout-with-fixture ctx nil
    (let* ((app (plist-get ctx :app))
           (body (string-join (nthcdr 2 (split-string (clime-test-install--text app) "\n")) "\n")))
      (clime-test-install--write
       app
       (concat "#!/bin/sh\n\":\"; CLIME_ARGV0=\"$0\" exec emacs --batch -Q -L "
               (shell-quote-argument (directory-file-name clime-test-install--source-root))
               " --eval \"(load \\\"$0\\\" nil t t)\" -- \"$@\" # clime-sh!:v2\n"
               body))
      (let ((result (clime-test-timeout--run ctx '("--help"))))
        (should (= 0 (plist-get result :status)))
        (should-not (string-search "--timeout SECONDS" (plist-get result :stdout)))))))

(ert-deftest clime-test-timeout/piped-stdin-is-preserved ()
  "Both the no-bound path and GNU group mode deliver piped input unchanged."
  (clime-test-timeout-with-fixture ctx "gtimeout"
    (let ((file (expand-file-name "input" (plist-get ctx :root))))
      (dolist (args '(("run") ("--timeout=10" "run")))
        (let ((result (clime-test-timeout--run
                       ctx args (list (concat "TIMEOUT_STDIN=" file)) "one two $literal\n")))
          (should (= 0 (plist-get result :status)))
          (should (equal "one two $literal" (clime-test-install--text file))))))))

(ert-deftest clime-test-timeout/pty-input-and-nonleader-read-remain-bounded ()
  "TTY input works unbounded; a bounded non-leader read cannot hang the caller."
  (clime-test-timeout-with-fixture ctx "gtimeout"
    (let* ((app (plist-get ctx :app))
           (ready (expand-file-name "terminal-ready" (plist-get ctx :root))))
      (clime-test-install--write
       app
       (concat "(with-temp-file (getenv \"TIMEOUT_TTY_READY\")\n"
               " (prin1 (list :pid (emacs-pid) :pgrp (alist-get 'pgrp (process-attributes (emacs-pid)))\n"
               "  :ppid (alist-get 'ppid (process-attributes (emacs-pid)))) (current-buffer)))\n"
               "(princ (concat \"DONE:\" (read-from-minibuffer \"\")))\n"))
      (unwind-protect
          (progn
            (clime-make--write-shebang app nil "" t)
            (setq ctx (plist-put ctx :connection 'pty))
            (setq ctx (plist-put ctx :input-open t))
            (let ((normal (clime-test-timeout--run
                           ctx nil (list (concat "TIMEOUT_TTY_READY=" ready)) "hello\n")))
              (ert-info ((plist-get normal :stderr))
                (should (= 0 (plist-get normal :status)))
                (should (string-search "DONE:hello" (plist-get normal :stdout)))))
            (delete-file ready)
            (setq ctx (plist-put ctx :nonleader t))
            (let ((bounded (clime-test-timeout--run
                            ctx '("--timeout=1") (list (concat "TIMEOUT_TTY_READY=" ready)))))
              (let ((relation (clime-test-timeout--read ready)))
                (should (= (plist-get relation :ppid) (plist-get relation :pgrp)))
                (should-not (= (plist-get relation :pid) (plist-get relation :pgrp)))
                (should-not (clime-test-timeout--live-p (plist-get relation :pid)))
                (message "Non-leader PTY relation: %S" relation))
              (should (= 124 (plist-get bounded :status)))
              (should (equal "" (plist-get bounded :stdout)))
              (should (string-search "TERM" (plist-get bounded :stderr)))
              (should (< (plist-get bounded :elapsed) 8))
              (message "Non-leader PTY read: status=%s elapsed=%.3fs stderr=%S"
                       (plist-get bounded :status) (plist-get bounded :elapsed)
                       (plist-get bounded :stderr))))

        (when (file-exists-p ready)
          (let ((pid (plist-get (clime-test-timeout--read ready) :pid)))
            (when (clime-test-timeout--live-p pid) (signal-process pid 'SIGKILL))
            (let ((deadline (+ (float-time) 1)))
              (while (and (clime-test-timeout--live-p pid) (< (float-time) deadline))
                (accept-process-output nil 0.05)))
            (should-not (clime-test-timeout--live-p pid))))))))

(ert-deftest clime-test-timeout/terminator-and-later-options-untouched ()
  "A literal terminator or later timeout flag never selects a supervisor."
  (clime-test-timeout-with-fixture ctx nil
    (let ((record (expand-file-name "argv" (plist-get ctx :root))))
      (dolist (args '(("--" "--timeout" "5")
                      ("run" "--" "--timeout" "5")))
        (clime-test-timeout--run ctx args (list (concat "TIMEOUT_ARGV=" record)))
        (should (equal (cons "--" args) (clime-test-timeout--read record)))))))

(ert-deftest clime-test-timeout/invalid-and-duplicates-refuse-before-load ()
  "Grammar refusals start neither the app nor configured event sinks."
  (clime-test-timeout-with-fixture ctx "gtimeout"
    (let* ((root (plist-get ctx :root))
           (loaded (expand-file-name "loaded" root))
           (events (expand-file-name "events" root))
           (lifecycle (expand-file-name "lifecycle" root))
           (environment (list (concat "TIMEOUT_LOAD=" loaded)
                              (concat "TIMEOUT_EVENTS=" events)
                              (concat "TIMEOUT_LIFECYCLE=" lifecycle))))
      (dolist (args
               (append '(("--timeout") ("--timeout" "" "run")
                          ("--timeout" "1" "--timeout=2" "run")
                          ("--timeout=1" "--timeout" "2" "run")
                          ("--timeout" "1" "--timeout" "2" "run")
                          ("--timeout=1" "--timeout=2" "run"))
                       (mapcar (lambda (value) (list (concat "--timeout=" value) "run"))
                               '("" "0" "00.00" "-1" "+1" ".5" "1." "1e2" "nan"
                                 "inf" "none" "1s" "1 2" "1;exit" "1=2"))))
        (let ((result (clime-test-timeout--run ctx args environment)))
          (ert-info ((format "%S: %s" args (plist-get result :stderr)))
            (should (= 2 (plist-get result :status)))
            (should (string-search "--timeout" (plist-get result :stderr)))
            (should (string-search "--help" (plist-get result :stderr)))
            (should (equal "" (plist-get result :stdout)))
            (dolist (file (list loaded events lifecycle))
              (should-not (file-exists-p file)))))))))

(ert-deftest clime-test-timeout/missing-or-unsupported-tool-refuses-before-load ()
  "A bound requires GNU timeout; refusal has no application events."
  (clime-test-timeout-with-fixture ctx nil
    (let* ((root (plist-get ctx :root))
           (files (mapcar (lambda (name) (expand-file-name name root))
                           '("loaded" "events" "lifecycle")))
           (environment (cl-mapcar #'concat
                                    '("TIMEOUT_LOAD=" "TIMEOUT_EVENTS=" "TIMEOUT_LIFECYCLE=")
                                    files)))
      (dotimes (impostors 2)
        (when (= impostors 1)
          (dolist (name '("gtimeout" "timeout"))
            (clime-test-install--write
             (expand-file-name name (plist-get ctx :bin))
             "#!/bin/sh\nprintf 'not the GNU utility\\n'\nexit 0\n" #o755)))
        (let ((result (clime-test-timeout--run ctx '("--timeout=1" "run") environment)))
          (should (= 125 (plist-get result :status)))
          (should (string-search "GNU coreutils" (plist-get result :stderr)))
          (dolist (file files) (should-not (file-exists-p file))))))))

(ert-deftest clime-test-timeout/duration-ceiling-refuses-before-tool-or-app ()
  "An oversized decimal must not reach GNU's warning-only timer failure."
  (clime-test-timeout-with-fixture ctx nil
    (let* ((root (plist-get ctx :root))
           (probe (expand-file-name "probe" root))
           (loaded (expand-file-name "loaded" root))
           (tool (expand-file-name "gtimeout" (plist-get ctx :bin)))
           (environment (list (concat "TIMEOUT_PROBE=" probe) (concat "TIMEOUT_LOAD=" loaded))))
      (clime-test-install--write
       tool
       (format "#!/bin/sh\nprintf 'probe\\n' >> \"$TIMEOUT_PROBE\"\nexec %s \"$@\"\n"
               (shell-quote-argument (clime-test-timeout--gnu-tool))) #o755)
      (dolist (bound (list "31536001" "31536000.1" "00031536000.00001"
                           (make-string 400 ?9)))
        (let ((result (clime-test-timeout--run
                       ctx (list (concat "--timeout=" bound) "run") environment)))
          (should (= 2 (plist-get result :status)))
          (should (equal "" (plist-get result :stdout)))
          (should (string-search "31536000" (plist-get result :stderr)))
          (should-not (file-exists-p probe))
          (should-not (file-exists-p loaded)))))))

(ert-deftest clime-test-timeout/duration-ceiling-is-inclusive ()
  "The exact ceiling and leading-zero/zero-fraction spellings remain usable."
  (clime-test-timeout-with-fixture ctx "gtimeout"
    (dolist (bound '("31536000" "00031536000.000" "000000001" "01.25"))
      (let ((result (clime-test-timeout--run
                     ctx (list (concat "--timeout=" bound) "run"))))
        (ert-info ((plist-get result :stderr))
          (should (= 0 (plist-get result :status)))
          (should (equal "stdout\n" (plist-get result :stdout)))
          (should (equal "stderr\n" (plist-get result :stderr))))))))

(ert-deftest clime-test-timeout/baked-policy-seam-has-the-same-ceiling ()
  "The generator data seam cannot bypass CLI timer representability."
  (dolist (policy '((:timeout 31536001) (:timeout "31536000.00000000000001")
                     (:timeout 1 :kill-after 31536001)))
    (should-error (clime-make--make-shebang nil "" nil nil policy)
                  :type 'clime-usage-error))
  (should (string-search "_clime_timeout_bound='31536000'"
                         (clime-make--make-shebang nil "" nil nil '(:timeout 31536000)))))

(ert-deftest clime-test-timeout/gnu-name-fallback-and-child-status ()
  "Either supported GNU executable name preserves normal status and streams."
  (dolist (name '("gtimeout" "timeout"))
    (clime-test-timeout-with-fixture ctx name
      (dolist (status '(0 7 125 126 127 137))
        (let ((result (clime-test-timeout--run
                       ctx '("--timeout=10" "run")
                       (list (format "TIMEOUT_EXIT=%d" status)))))
          (ert-info ((plist-get result :stderr))
            (should (= status (plist-get result :status)))
            (should (equal "stdout\n" (plist-get result :stdout)))
            (should (equal "stderr\n" (plist-get result :stderr)))))))))

(ert-deftest clime-test-timeout/startup-wait-and-cpu-are-bounded ()
  "The external bound includes startup and both sleeping and busy handlers."
  (clime-test-timeout-with-fixture ctx "gtimeout"
    (let ((effect (expand-file-name "effect" (plist-get ctx :root))))
      (dolist (mode '("TIMEOUT_STARTUP=1" "TIMEOUT_WAIT=1" "TIMEOUT_CPU=1"))
        (when (file-exists-p effect) (delete-file effect))
        (let ((result (clime-test-timeout--run
                       ctx '("--timeout=2" "run")
                       (list mode (concat "TIMEOUT_EFFECT=" effect)))))
          (ert-info ((plist-get result :stderr))
            (should (= 124 (plist-get result :status)))
            (should (string-search "TERM" (plist-get result :stderr)))
            (should (< (plist-get result :elapsed) 9))
            (if (equal mode "TIMEOUT_STARTUP=1")
                (should-not (file-exists-p effect))
              (should (equal "one\n" (clime-test-install--text effect))))))))))

(ert-deftest clime-test-timeout/partial-output-and-committed-effect-no-retry ()
  "Expiry leaves partial output and prior side effects without replay."
  (clime-test-timeout-with-fixture ctx "gtimeout"
    (let* ((effect (expand-file-name "effect" (plist-get ctx :root)))
           (result (clime-test-timeout--run
                    ctx '("--timeout=1" "run")
                    (list "TIMEOUT_PARTIAL=1" (concat "TIMEOUT_EFFECT=" effect)))))
      (should (= 124 (plist-get result :status)))
      (should (equal "{\"partial\":" (plist-get result :stdout)))
      (should (equal "one\n" (clime-test-install--text effect))))))

(ert-deftest clime-test-timeout/root-reservation-covers-effective-flags-only ()
  "Root aliases and promoted options refuse; nested timeout remains legal."
  (dolist (flags '(("--timeout") ("-T" "--timeout")))
    (dolist (depth '(0 1 2))
      (let* ((option (clime-make-option :name 'limit :flags flags))
             (group (clime-make-group :name "inline" :inline t :options (list option))))
        (when (= depth 2)
          (setq group (clime-make-group :name "outer" :inline t
                                        :children (list (cons "inline" group)))))
        (let ((error (should-error
                      (if (= depth 0)
                          (clime-make-app :name "root" :options (list option))
                        (clime-make-app :name "root"
                                        :children (list (cons "inline" group)))))))
          (should (string-search "--timeout" (error-message-string error)))
          (should (string-search "launcher" (error-message-string error)))))))
  (let* ((command (clime-make-command
                   :name "sub" :handler #'ignore
                   :options (list (clime-make-option :name 'limit
                                                      :flags '("--timeout" "-T")))))
         (app (clime-make-app :name "root" :children (list (cons "sub" command)))))
    (dolist (flag '("--timeout" "-T"))
      (let ((parsed (clime-parse app (list "sub" flag "5"))))
        (should (equal "5" (plist-get (clime-parse-result-params parsed) 'limit)))))))

(ert-deftest clime-test-timeout/header-readers-update-and-strip ()
  "A timeout header remains single-valued to every existing line-2 reader."
  (clime-test-timeout-with-fixture ctx nil
    (let* ((file (plist-get ctx :app))
           (root (plist-get ctx :root))
           (body (clime-test-install--text file)))
      (clime-test-install--write
       file (replace-regexp-in-string "# clime-sh!:v5" "# clime-sh!:v4" body t t))
      ;; A genuinely older tag, so the rewrite below is an upgrade.
      (should (= 4 (clime-make--shebang-file-version file)))
      (clime-make--write-shebang file '("CLIME_MAIN_APP=timeout-fixture")
                                 (format " -L %S -L %S" root "/tmp/second") t)
      (should (clime-make--clime-shebang-p file))
      (should (= 5 (clime-make--shebang-file-version file)))
      (should (eq 'timeout-fixture (clime-make--parse-shebang-main-app file)))
      (should (equal (list root "/tmp/second") (clime-make--parse-shebang-loadpaths file)))
      (let ((line (clime-make--shebang-line2 file)))
        (should (= 2 (cl-count ?\n (substring (clime-test-install--text file)
                                             0 (+ 1 (length "#!/bin/sh\n") (length line))))))
        (should (= 1 (length (cdr (split-string line "emacs --batch -Q" t)))))
        (should (= 2 (length (cdr (split-string line "-L " t))))))
      (should-not (string-search "-L " (clime-make--timeout-shell nil)))
      ;; Strip through the public handler, retaining the original source body.
      (clime-make--strip-handler (clime-test--run-make (list "strip" file)))
      (should-not (clime-make--clime-shebang-p file))
      (should (equal (string-join (nthcdr 2 (split-string body "\n")) "\n")
                     (clime-test-install--text file))))))

(ert-deftest clime-test-timeout/comma-decimal-locale-does-not-change-child-env ()
  "A comma locale either honors 0.5 or refuses without starting the app."
  (let ((locale
         (with-temp-buffer
           (when (zerop (process-file "locale" nil t nil "-a"))
             (cl-find-if (lambda (name) (string-match-p "\\`\\(de_DE\\|fr_FR\\)" name))
                         (split-string (buffer-string) "\n" t))))))
    (unless locale (ert-skip "No de_DE/fr_FR comma-decimal locale installed"))
    (clime-test-timeout-with-fixture ctx "gtimeout"
      (let* ((loaded (expand-file-name "loaded" (plist-get ctx :root)))
             (environment (list "LC_ALL=" (concat "LC_NUMERIC=" locale)
                                "TIMEOUT_WAIT=1" (concat "TIMEOUT_LOAD=" loaded)))
             (result (clime-test-timeout--run ctx '("--timeout=0.5" "run") environment)))
        (should-not (= 0 (plist-get result :status)))
        (if (= 124 (plist-get result :status))
            (should (< (plist-get result :elapsed) 8))
          (should (memq (plist-get result :status) '(2 125)))
          (should-not (file-exists-p loaded))))
      (let* ((record (expand-file-name "locale-normal" (plist-get ctx :root)))
             (result (clime-test-timeout--run
                      ctx '("--timeout=10" "run")
                      (list "LC_ALL=" (concat "LC_NUMERIC=" locale)
                            (concat "TIMEOUT_LOCALE=" record)))))
        (should (= 0 (plist-get result :status)))
        (should (equal (list "" locale) (clime-test-timeout--read record)))))))

(defun clime-test-timeout--live-attributes (pid)
  "Return PID's process attributes when they show a live, non-zombie process.
One `process-attributes' read decides, and that read is the value, so a
report shows exactly what was judged live."
  (when (and (integerp pid) (> pid 1))
    (let ((attributes (process-attributes pid)))
      (and attributes (not (equal "Z" (cdr (assq 'state attributes)))) attributes))))

(defun clime-test-timeout--live-p (pid)
  "Return non-nil if PID names a live, non-zombie fixture process."
  (and (clime-test-timeout--live-attributes pid) t))

(defun clime-test-timeout--reap (pids seconds)
  "SIGKILL owned PIDS until none reads live, waiting at most SECONDS.
Each pass reads every PID once and signals each one it reads live, so a
single not-live read can neither skip a later signal nor end the wait: the
wait ends only after two consecutive passes, one poll apart, read none
live, or when SECONDS have passed.  The clock is read again after each
pass's reads and signals, so no poll starts after the deadline.  Signal
results and errors are recorded, never raised.  Return a plist:
:survivors ((PID . ATTRIBUTES) ...) from a final read, :elapsed seconds
through that read, :iterations passes and :signals ((PID . RESULT) ...)
in order, where RESULT is `signal-process's value or (error CONDITION)."
  (let* ((start (float-time)) (deadline (+ start seconds))
         (iterations 0) (quiet 0) signals)
    (while (and (< quiet 2) (< (float-time) deadline))
      (setq iterations (1+ iterations))
      (let ((live (cl-remove-if-not #'clime-test-timeout--live-attributes pids)))
        (dolist (pid live)
          (push (cons pid (condition-case err (signal-process pid 'SIGKILL)
                            (error (list 'error err))))
                signals))
        (setq quiet (if live 0 (1+ quiet))))
      (when (and (< quiet 2) (< (float-time) deadline))
        (accept-process-output nil 0.05)))
    (let ((survivors (delq nil (mapcar (lambda (pid)
                                         (let ((attributes (clime-test-timeout--live-attributes pid)))
                                           (and attributes (cons pid attributes))))
                                       pids))))
      (list :elapsed (- (float-time) start) :iterations iterations
            :signals (nreverse signals) :survivors survivors))))

(defun clime-test-timeout--cleanup-verdict (label cleanup body-completed)
  "Log CLEANUP, the `clime-test-timeout--reap' record for leg LABEL.
When it has survivors, fail with the whole record if BODY-COMPLETED;
otherwise return nil, so a body failure already escaping stays the one
ERT reports."
  (message "Cleanup %s: %S" label cleanup)
  (when (plist-get cleanup :survivors)
    (if body-completed
        (ert-fail (list "Owned fixture processes survived cleanup" label cleanup))
      (message "Cleanup %s survivors follow a body failure, which stands" label)
      nil)))

(ert-deftest clime-test-timeout/term-lifecycle-is-self-observed-abort ()
  "Expiry has existing child observations, never an invented parent event."
  (clime-test-timeout-with-fixture ctx "gtimeout"
    (let* ((file (expand-file-name "events" (plist-get ctx :root)))
           (result (clime-test-timeout--run
                    ctx '("--timeout=1" "run")
                    (list "TIMEOUT_WAIT=1" (concat "TIMEOUT_LIFECYCLE=" file))))
           (events (mapcar (lambda (line)
                             (json-parse-string line :object-type 'alist))
                           (split-string (clime-test-install--text file) "\n" t))))
      (should (= 124 (plist-get result :status)))
      (should (equal '("started" "aborted") (mapcar (lambda (event) (alist-get 'phase event)) events)))
      (should (equal '("self" "self") (mapcar (lambda (event) (alist-get 'observer event)) events))))))

(defconst clime-test-timeout--pid-wait
  '(lambda (file seconds)
     "Return the positive PID published in FILE within SECONDS, else nil.
Only a complete record, digits and a final newline, counts as published."
     (let ((end (+ (float-time) seconds)) pid)
       (while (and (not pid) (< (float-time) end))
         (when (file-exists-p file)
           (let ((text (with-temp-buffer
                         (insert-file-contents file)
                         (buffer-string))))
             (when (string-match "\\`\\([1-9][0-9]*\\)\n\\'" text)
               (setq pid (string-to-number (match-string 1 text))))))
         (unless pid (sleep-for 0.01)))
       pid))
  "Bounded reader for a PID file a shell child publishes.
Redirection creates the file before the PID is written, so existence alone
is not publication.")

(defconst clime-test-timeout--topology-source
  (concat
   "(let* ((wait-pid " (prin1-to-string clime-test-timeout--pid-wait) ")\n"
   " (pipe (make-process :name \"owned-pipe\" :noquery t\n"
   " :connection-type 'pipe :command '(\"/bin/sleep\" \"30\")))\n"
   " (cp-file (getenv \"TIMEOUT_CP_PID\")))\n"
   " (call-process \"/bin/sh\" nil 0 nil \"-c\"\n"
   "  \"printf '%s\\n' $$ > \\\"$TIMEOUT_CP_PID.tmp\\\" && /bin/mv \\\"$TIMEOUT_CP_PID.tmp\\\" \\\"$TIMEOUT_CP_PID\\\"; exec /bin/sleep 30\")\n"
   " (let ((cp (funcall wait-pid cp-file 1)))\n"
   "  (with-temp-file (getenv \"TIMEOUT_TOPOLOGY\")\n"
   "   (prin1 (list (emacs-pid) (process-id pipe) cp\n"
   "    (alist-get 'pgrp (process-attributes (emacs-pid)))\n"
   "    (alist-get 'pgrp (process-attributes (process-id pipe)))\n"
   "    (and cp (alist-get 'pgrp (process-attributes cp)))) (current-buffer))))\n"
   " (when (getenv \"TIMEOUT_BLOCK_SHUTDOWN\")\n"
   "  (add-hook 'kill-emacs-hook (lambda () (while t (sleep-for 1)))))\n"
   " (sleep-for 30))\n")
  "Real Emacs fixture with independently grouped pipe and destination-0 children.
An unpublished destination-0 PID is recorded as nil, never as a PID.")

(ert-deftest clime-test-timeout/topology-pid-wait-requires-complete-publication ()
  "The fixture's PID reader never reads a created-but-unwritten file as a PID.
Empty, unterminated and zero records stay unpublished until the bound; a
record completed while waiting is read."
  (clime-test-with-temp-dir
    (let ((file (expand-file-name "cp-pid" default-directory))
          (wait-pid clime-test-timeout--pid-wait))
      (should-not (funcall wait-pid file 0.05))
      (dolist (partial '("" "123" "0\n" "12x\n"))
        (with-temp-file file (insert partial))
        (should-not (funcall wait-pid file 0.05)))
      (with-temp-file file (insert ""))
      (run-at-time 0.05 nil (lambda () (with-temp-file file (insert "4321\n"))))
      (should (equal 4321 (funcall wait-pid file 2))))))

(defmacro clime-test-timeout--with-process-script (reads signals result &rest body)
  "Run BODY with `process-attributes' and `signal-process' scripted.
READS is an alist (PID . ATTRIBUTES-LIST): each read of PID pops the next
attributes, and the last entry repeats; an entry that is a function is
called, so a read can take time, and its value is read.  Only the alist
and each PID's entry list are copied, since popping changes them; entries
stay as given, so a function keeps its identity and shares its state with
the caller.  SIGNALS is a variable bound to the list of (PID . SIGNAL)
calls, in order.  A call returns 0, or, when RESULT evaluates to a
function, that function's value for the PID."
  (declare (indent 3))
  (let ((script (make-symbol "script")) (result-fn (make-symbol "result")))
    `(let ((,script (mapcar #'copy-sequence ,reads)) (,result-fn ,result) (,signals nil))
       (cl-letf (((symbol-function 'process-attributes)
                  (lambda (pid)
                    (let* ((cell (assq pid ,script)) (entry (cadr cell)))
                      (when (cddr cell) (setcdr cell (cddr cell)))
                      (if (functionp entry) (funcall entry) entry))))
                 ((symbol-function 'signal-process)
                  (lambda (pid signal &rest _)
                    (setq ,signals (append ,signals (list (cons pid signal))))
                    (if ,result-fn (funcall ,result-fn pid) 0))))
         ,@body))))

(ert-deftest clime-test-timeout/process-script-calls-function-reads-as-given ()
  "A function read runs as given, sharing the caller's state, not as a copy.
The read is a list-backed function, as interpreted closures were before
Emacs 30; it must change the caller's cell, as a read advancing a virtual
clock does."
  (let* ((clock (list 0.0))
         (live '((state . "S") (comm . "sleep")))
         (read `(lambda () (setcar ',clock 1.01) ',live)))
    (should (functionp read))
    (clime-test-timeout--with-process-script `((4242 ,read)) signals nil
      (should (equal live (process-attributes 4242)))
      (should (= 1.01 (car clock)))
      (should-not signals))))

(defmacro clime-test-timeout--with-virtual-clock (clock waits &rest body)
  "Run BODY with `float-time' reading CLOCK, a variable bound to 0.0.
`accept-process-output' does not wait: it appends its timeout to WAITS, a
variable bound to nil, and advances CLOCK by that timeout."
  (declare (indent 2))
  `(let ((,clock 0.0) (,waits nil))
     (cl-letf (((symbol-function 'float-time) (lambda (&rest _) ,clock))
               ((symbol-function 'accept-process-output)
                (lambda (&optional _process seconds &rest _)
                  (setq ,waits (append ,waits (list seconds))
                        ,clock (+ ,clock (or seconds 0)))
                  nil)))
       ,@body)))

(ert-deftest clime-test-timeout/reap-never-polls-after-the-deadline ()
  "A read or signal that ends past the deadline is followed by no poll.
The clock is read again after each pass's reads and signals, so the wait
cannot outlast its budget by a poll started after expiry."
  (let ((live '((state . "S") (comm . "sleep"))))
    (clime-test-timeout--with-virtual-clock clock waits
      (clime-test-timeout--with-process-script
          `((4242 ,(lambda () (setq clock 1.01) live))) signals nil
        (let ((cleanup (clime-test-timeout--reap '(4242) 1)))
          (should (equal '((4242 . SIGKILL)) signals))
          (should-not waits)
          (should (= 1 (plist-get cleanup :iterations)))
          (should (= 1.01 (plist-get cleanup :elapsed))))))
    (clime-test-timeout--with-virtual-clock clock waits
      (clime-test-timeout--with-process-script
          `((4242 ,live)) signals (lambda (_pid) (setq clock 1.01) 0)
        (let ((cleanup (clime-test-timeout--reap '(4242) 1)))
          (should (equal '((4242 . 0)) (plist-get cleanup :signals)))
          (should-not waits)
          (should (= 1 (plist-get cleanup :iterations))))))))

(ert-deftest clime-test-timeout/reap-elapsed-includes-the-final-survivor-read ()
  "The recorded elapsed time ends after the final read that names survivors."
  (let ((live '((state . "S") (comm . "sleep"))))
    (clime-test-timeout--with-virtual-clock clock waits
      (clime-test-timeout--with-process-script
          `((4242 nil nil ,(lambda () (setq clock (+ clock 0.4)) live))) signals nil
        (let ((cleanup (clime-test-timeout--reap '(4242) 1)))
          (should (equal '(0.05) waits))
          (should (= 2 (plist-get cleanup :iterations)))
          (should (equal `((4242 . ,live)) (plist-get cleanup :survivors)))
          (should (< (abs (- 0.45 (plist-get cleanup :elapsed))) 1e-9)))))))

(ert-deftest clime-test-timeout/reap-rechecks-after-a-false-not-live-read ()
  "One not-live read neither ends the wait nor skips a later signal.
The PID reads live, not live, live again, then gone: it is signalled each
time it reads live, and the wait ends only after two not-live passes."
  (let ((live '((state . "S") (comm . "sleep"))))
    (clime-test-timeout--with-process-script
        `((4242 ,live nil ,live nil)) signals nil
      (let ((cleanup (clime-test-timeout--reap '(4242) 1)))
        (should (equal '((4242 . SIGKILL) (4242 . SIGKILL)) signals))
        (should (equal '((4242 . 0) (4242 . 0)) (plist-get cleanup :signals)))
        (should (= 5 (plist-get cleanup :iterations)))
        (should-not (plist-get cleanup :survivors))
        (should (< (plist-get cleanup :elapsed) 1))))))

(ert-deftest clime-test-timeout/reap-reports-survivors-with-attributes-and-signals ()
  "A PID still live at the bound is reported with its last read and signals.
A failed signal's return value and a signal error are both recorded, and
neither escapes the cleanup."
  (let ((live '((state . "R") (comm . "sleep") (ppid . 1))))
    (clime-test-timeout--with-process-script
        `((4242 ,live) (4343 ,live)) signals
        (lambda (pid) (if (= pid 4343) (error "Injected signal failure") -1))
      (let* ((start (float-time))
             (cleanup (clime-test-timeout--reap '(4242 4343 nil) 0.2))
             (signals-4343 (cl-remove-if-not (lambda (s) (eql 4343 (car s)))
                                             (plist-get cleanup :signals))))
        (should (equal `((4242 . ,live) (4343 . ,live)) (plist-get cleanup :survivors)))
        (should (cl-every (lambda (s) (equal s '(4242 . -1)))
                          (cl-remove-if-not (lambda (s) (eql 4242 (car s)))
                                            (plist-get cleanup :signals))))
        (should signals-4343)
        (should (cl-every (lambda (s) (equal (cdr s) '(error (error "Injected signal failure"))))
                          signals-4343))
        (should (> (plist-get cleanup :iterations) 1))
        (should (<= 0.2 (plist-get cleanup :elapsed)))
        (should (< (- (float-time) start) 1))))))

(ert-deftest clime-test-timeout/reap-leaves-zombies-and-absent-pids-unsignalled ()
  "A zombie or absent PID is not live: never signalled, never a survivor."
  (clime-test-timeout--with-process-script
      '((4242 ((state . "Z") (comm . "sleep"))) (4343 nil)) signals nil
    (let ((cleanup (clime-test-timeout--reap '(4242 4343) 1)))
      (should-not signals)
      (should-not (plist-get cleanup :survivors))
      (should (= 2 (plist-get cleanup :iterations))))))

(ert-deftest clime-test-timeout/cleanup-verdict-keeps-the-primary-failure ()
  "Survivors fail the test after a completed body, with the cleanup record.
After a body that escaped, the record is logged and the verdict returns, so
the body's own failure is the one ERT reports."
  (let ((cleanup (list :elapsed 1.0 :iterations 20 :signals '((4242 . 0))
                       :survivors '((4242 (state . "S"))))))
    (let ((err (should-error (clime-test-timeout--cleanup-verdict "KILL" cleanup t)
                             :type 'ert-test-failed)))
      (should (equal (list "Owned fixture processes survived cleanup" "KILL" cleanup)
                     (cadr err))))
    (should-not (clime-test-timeout--cleanup-verdict "KILL" cleanup nil))
    (should-not (clime-test-timeout--cleanup-verdict
                 "TERM" (plist-put (copy-sequence cleanup) :survivors nil) t))))

(ert-deftest clime-test-timeout/real-emacs-subprocess-topology ()
  "Record pipe and destination-0 children under real TERM and KILL expiry.
The children have separate groups; the harness reaps survivors explicitly.
These observations prevent claiming timeout provides descendant reaping.
An owned process surviving the 1 s cleanup fails the test with its record,
unless the body already failed, whose failure then stands."
  (dolist (kill '(nil t))
    (clime-test-timeout-with-fixture ctx "gtimeout"
      (setq ctx (plist-put ctx :nonleader t))
      (let* ((root (plist-get ctx :root))
             (topology (expand-file-name "topology" root))
             (cp-pid (expand-file-name "cp-pid" root))
             (app (plist-get ctx :app))
             (sentinel (make-process :name "timeout-unrelated" :command '("/bin/sleep" "30")
                                      :noquery t :connection-type 'pipe))
             observed body-completed)
        (unwind-protect
            (progn
              (clime-test-install--write app clime-test-timeout--topology-source)
              (clime-make--write-shebang app nil "" t)
              (let ((result (clime-test-timeout--run
                             ctx '("--timeout=1.5")
                             (append (list (concat "TIMEOUT_CP_PID=" cp-pid)
                                           (concat "TIMEOUT_TOPOLOGY=" topology))
                                     (when kill '("TIMEOUT_BLOCK_SHUTDOWN=1"))))))
                (setq observed (clime-test-timeout--read topology))
                (should (= (if kill 137 124) (plist-get result :status)))
                (should (< (plist-get result :elapsed) 9))
                (should (= 6 (length observed)))
                ;; Every PID and group is a published positive integer; an
                ;; unknown member is a failed witness, not a comparison.
                (should (cl-every (lambda (value) (and (integerp value) (> value 1)))
                                  observed))
                (should-not (clime-test-timeout--live-p (car observed)))
                (should (= (nth 1 observed) (nth 4 observed)))
                (should (= (nth 2 observed) (nth 5 observed)))
                (should-not (= (nth 3 observed) (nth 4 observed)))
                (should-not (= (nth 3 observed) (nth 5 observed)))
                (let ((survival (mapcar #'clime-test-timeout--live-p
                                        (list (nth 1 observed) (nth 2 observed)))))
                  (message "Real Emacs %s status=%s PID/PGID=%S pipe/call0-survival=%S"
                           (if kill "KILL" "TERM") (plist-get result :status)
                           observed (mapcar (lambda (value) (and value t)) survival))
                  (dolist (pid (list (nth 1 observed) (nth 2 observed)))
                    (when (clime-test-timeout--live-p pid)
                      (let ((attributes (process-attributes pid)))
                        (message "Survivor pid=%s ppid=%s comm=%s" pid
                                 (alist-get 'ppid attributes) (alist-get 'comm attributes)))))
                  ;; The destination-0 process is outside both timeout's
                  ;; group and Emacs's async process cleanup on this topology.
                  (should (nth 1 survival))
                  (when kill (should (nth 0 survival)))
                  (should (process-live-p sentinel))))
              (setq body-completed t))
          (unwind-protect
              (when (file-exists-p topology)
                (clime-test-timeout--cleanup-verdict
                 (if kill "KILL" "TERM")
                 (clime-test-timeout--reap (cl-subseq (clime-test-timeout--read topology) 0 3) 1)
                 body-completed))
            (when (process-live-p sentinel) (delete-process sentinel))))))))

(ert-deftest clime-test-timeout/installed-launcher-uses-identical-enforcer ()
  "The real installer emits the same prefix and enforces a startup bound."
  (clime-test-install-with-fixture ctx
    (should (= 0 (plist-get (clime-test-install--make ctx "install") :exit)))
    (let* ((launcher (plist-get ctx :launcher))
           (line (clime-make--shebang-line2 launcher))
           (source-line (cadr (split-string (clime-make--make-shebang nil "" nil) "\n")))
           (bin (plist-get ctx :emacs-bin))
           (run-ctx (list :app launcher :bin bin :root (plist-get ctx :outside)))
           (entry (expand-file-name "fixture.el" (plist-get ctx :runtime))))
      ;; Compare the complete generated shell prefix, including parser and
      ;; supervisor construction, rather than checking for a timeout substring.
      (should (string-prefix-p (concat "\":\"; " (clime-make--timeout-shell nil)) line))
      (should (equal (clime-make--timeout-shell nil)
                     (substring source-line (length "\":\"; ")
                                (string-search "trap '' PIPE; " source-line))))
      (make-symbolic-link (clime-test-timeout--gnu-tool) (expand-file-name "gtimeout" bin))
      ;; Resolve-enabled installed headers need realpath and dirname on PATH.
      (dolist (program '("realpath" "dirname"))
        (make-symbolic-link (executable-find program) (expand-file-name program bin)))
      (let ((normal (clime-test-timeout--run run-ctx '("--timeout=10" "smoke"))))
        (should (= 0 (plist-get normal :status)))
        (should (equal "fixture smoke dependency nested\n" (plist-get normal :stdout))))
      (delete-file (concat entry "c"))
      (clime-test-install--write entry "(sleep-for 20)\n(provide 'fixture)\n")
      (let ((startup (clime-test-timeout--run run-ctx '("--timeout=0.5" "smoke"))))
        (should (= 124 (plist-get startup :status)))
        (should (string-search "TERM" (plist-get startup :stderr)))))))

(ert-deftest clime-test-timeout/pkm-nested-timeout-and-leading-bound ()
  "PKM's actual nested option retains its meaning under a launcher bound."
  (clime-test-timeout-with-fixture ctx "gtimeout"
    (let* ((source (expand-file-name "examples/pkm.el" clime-test-install--source-root))
           (file (plist-get ctx :app))
           (process-environment (cons "CLIME_MAIN_APP=" process-environment)))
      (load source nil t)
      (dolist (flag '("--timeout" "-T"))
        (should (= 12 (clime-parse-result-param
                        (clime-parse pkm (list "install" "foo" flag "12")) 'timeout))))
      (should-error (clime-parse pkm '("--timeout" "10" "install" "foo"))
                    :type 'clime-usage-error)
      (copy-file source file t)
      (let ((coding-system-for-write 'utf-8-unix))
        (write-region "\n(clime-run-batch pkm)\n" nil file t 'silent))
      (clime-make--write-shebang
       file '("CLIME_MAIN_APP=pkm")
       (format " -L %S" (directory-file-name clime-test-install--source-root)) t)
      (let ((result (clime-test-timeout--run
                     ctx '("--timeout=10" "install" "foo" "--timeout" "12"))))
        (ert-info ((plist-get result :stderr))
          (should (= 0 (plist-get result :status)))
          (should (string-search "timeout=12" (plist-get result :stdout))))))))

(ert-deftest clime-test-timeout/help-documents-launcher-option-without-parser-option ()
  "Root help explains the launcher bound without reserving nested flags."
  (clime-test-timeout-with-fixture ctx nil
    (let ((result (clime-test-timeout--run ctx '("--help"))))
      (should (= 0 (plist-get result :status)))
      (should (string-search "--timeout SECONDS" (plist-get result :stdout)))
      (should (string-search "before application arguments" (plist-get result :stdout)))
      (should (string-search
               (format "0 < SECONDS <= %d" clime-cli-timeout-max-seconds)
               (replace-regexp-in-string "[ \n]+" " " (plist-get result :stdout)))))
    (should (string-search
             (format "~0 < SECONDS <= %d~" clime-cli-timeout-max-seconds)
             (clime-test-install--text
              (expand-file-name "README.org" clime-test-install--source-root))))))

(provide 'clime-timeout-tests)
;;; clime-timeout-tests.el ends here
