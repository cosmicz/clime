;;; clime-self-install-tests.el --- Clime's owned-prefix installation -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; This file is not part of GNU Emacs.

;;; Commentary:

;; Exercise the candidate Makefile and shared installer, rather than another
;; fixture implementation of installation.  Inventory is an independent oracle;
;; adding a source library requires an explicit shipping decision here.

;;; Code:

(require 'clime-install-tests)
(require 'clime-make)
(require 'json)

(defconst clime-test-self-install--modules
  '("clime-settings.el" "clime-core.el" "clime-param-type.el" "clime-parse.el"
    "clime-config.el" "clime-dsl.el" "clime-help.el" "clime-output.el"
    "clime-dotenv.el" "clime-run.el" "clime-dispatch.el" "clime-contract.el"
    "clime-invoke.el" "clime-serve.el" "clime-skill.el" "clime-data.el"
    "clime-pipe.el" "clime-spool.el" "clime-mcp.el" "clime-telemetry.el"
    "clime-install-manifest.el"
    "clime.el" "clime-batch-hygiene.el" "clime-make.el" "lib/web-server/web-server.el"
    "lib/web-server/web-server-status-codes.el")
  "Exact shipped source closure, independent of Make's MODULES declaration.")

(defconst clime-test-self-install--app
  "(require 'clime)\n(clime-app owned-demo\n :version \"1.2.3\" :help \"Owned demo\"\n (clime-group db :help \"Database\"\n  (clime-command status :help \"Read status\"\n   (clime-handler (_ctx) \"ready-owned\"))))\n"
  "Small app with nested content for installed generation and adapters.")

(defun clime-test-self-install--fixture ()
  "Copy the actual candidate source into a disposable installer fixture."
  (let* ((ctx (clime-test-install--fixture))
         (build (plist-get ctx :build))
         (source clime-test-install--source-root))
    (delete-directory build t)
    (make-directory build)
    (dolist (file (append (directory-files source nil "\\`clime.*\\.el\\'")
                          '("Makefile" "README.org" "LICENSE"
                            "mk/install.mk" "tools/clime-install"
                            "tools/clime-install-launcher.el"
                            "lib/web-server/web-server.el"
                            "lib/web-server/web-server-status-codes.el"
                            "lib/web-server/COPYING")))
      (let ((target (expand-file-name file build)))
        (make-directory (file-name-directory target) t)
        (copy-file (expand-file-name file source) target t t)))
    (setq ctx (plist-put ctx :runtime
                         (expand-file-name "share/clime" (plist-get ctx :prefix))))
    (plist-put ctx :launcher
               (expand-file-name "bin/clime" (plist-get ctx :prefix)))))

(defmacro clime-test-self-install-with-fixture (ctx &rest body)
  "Run BODY with disposable candidate source CTX."
  (declare (indent 1) (debug t))
  `(let ((,ctx (clime-test-self-install--fixture)))
     (unwind-protect (progn ,@body)
       (delete-directory (plist-get ,ctx :root) t))))

(defun clime-test-self-install--make (ctx goal &optional variables default-prefix)
  "Run candidate GOAL with VARIABLES in CTX, optionally using DEFAULT-PREFIX."
  (clime-test-install--run
   (or clime-test-install--make-program (executable-find "make"))
   (append (list "-C" (plist-get ctx :build))
           (and goal (list goal))
           (unless default-prefix (list (concat "PREFIX=" (plist-get ctx :prefix))))
           (list (concat "EMACS=" (plist-get ctx :emacs))) variables)
   (clime-test-install--environment ctx) (plist-get ctx :outside)))

(defun clime-test-self-install--ok (result)
  "Assert successful RESULT, retaining command output as failure evidence."
  (ert-info ((plist-get result :output))
    (should (equal 0 (plist-get result :exit))))
  (plist-get result :output))

(defun clime-test-self-install--refused (result diagnostic)
  "Assert RESULT refuses with DIAGNOSTIC."
  (ert-info ((plist-get result :output))
    (should-not (equal 0 (plist-get result :exit)))
    (should (string-match-p diagnostic (plist-get result :output)))))

(defun clime-test-self-install--run (ctx &rest args)
  "Run CTX's installed launcher with ARGS from a neutral directory."
  (clime-test-install--run
   (plist-get ctx :launcher) args
   (clime-test-install--environment
    ;; Preserve Emacs's standard paths (the empty component), then ensure the
    ;; trampoline discards the ambient decoy in favor of its owned closure.
    ctx (list (concat "EMACSLOADPATH=" (expand-file-name "decoy" (plist-get ctx :root)) ":")
              "CLIME_MAIN_APP=poison"))
   (plist-get ctx :outside)))

(defun clime-test-self-install--hide-source (ctx)
  "Make CTX source unavailable and plant ambient libraries that must not load."
  (rename-file (plist-get ctx :build)
               (expand-file-name "source unavailable" (plist-get ctx :root)))
  (dolist (feature '(clime clime-make clime-serve clime-skill web-server))
    (clime-test-install--write
     (expand-file-name (format "decoy/%s.el" feature) (plist-get ctx :root))
     "(error \"ambient library admitted\")\n")))

(ert-deftest clime-test-self-install/entry-is-pure-and-dispatches-once ()
  "A fresh require must not dispatch; the named entry calls the actual app once."
  (clime-test-self-install-with-fixture ctx
    (clime-test-self-install--ok
     (clime-test-install--run
      (plist-get ctx :emacs)
      (list "--batch" "-Q" "-L" (plist-get ctx :build) "--eval"
            (prin1-to-string
             '(progn
                (require 'clime-run)
                (let ((calls nil))
                  (cl-letf (((symbol-function 'clime-run-batch)
                             (lambda (app &rest _) (push app calls))))
                    (require 'clime-make)
                    (cl-assert (null calls))
                    (cl-assert (fboundp 'clime-make-main))
                    (clime-make-main)
                    (cl-assert (equal calls (list clime-make)))
                    (setq calls nil)
                    (let ((entry (symbol-function 'clime-make-main)) (entries 0))
                      (cl-letf (((symbol-function 'clime-make-main)
                                 (lambda () (setq entries (1+ entries)) (funcall entry))))
                        (load "clime-make-main.el" nil t))
                      (cl-assert (= entries 1))
                      (cl-assert (equal calls (list clime-make)))))))))
      (clime-test-install--environment ctx) (plist-get ctx :outside)))))

(ert-deftest clime-test-self-install/real-install-exact-closure-and-cli ()
  "Publish and execute the complete isolated Clime runtime, including timeout."
  (clime-test-self-install-with-fixture ctx
    (clime-test-self-install--ok (clime-test-self-install--make ctx "install"))
    (let* ((runtime (plist-get ctx :runtime))
           (expected (append '(".clime-install" "bin/clime" "LICENSE"
                               "lib/web-server/COPYING")
                             clime-test-self-install--modules
                             (mapcar (lambda (f) (concat f "c"))
                                     clime-test-self-install--modules)))
           (manifest (clime-test-install--text
                      (expand-file-name ".clime-install-manifest" runtime))))
      (should (equal (file-truename (expand-file-name "bin/clime" runtime))
                     (file-truename (plist-get ctx :launcher))))
      (should (equal "clime-install-v1\n"
                     (clime-test-install--text (expand-file-name ".clime-install" runtime))))
      (dolist (metadata '("app=clime" "entry=clime-make.el" "feature=clime-make"
                          "entry_function=clime-make-main" "lib_dirs=lib/web-server"))
        (should (member metadata (split-string manifest "\n" t))))
      (should (equal (sort expected #'string<) (clime-test-install--manifest-files ctx)))
      (should (equal (clime-test-install--manifest-files ctx)
                     (clime-test-install--runtime-inventory ctx)))
      (should-not (string-search (plist-get ctx :build)
                                 (clime-test-install--text (plist-get ctx :launcher)))))
    (clime-test-self-install--ok (clime-test-self-install--make ctx "verify-install"))
    (clime-test-self-install--hide-source ctx)
    (let ((help (clime-test-self-install--ok (clime-test-self-install--run ctx "--help"))))
      (should (= 1 (cl-count-if (lambda (line) (string-prefix-p "Usage:" line))
                               (split-string help "\n"))))
      (should (string-search "quickstart" help)))
    (should (string-search clime-version
                           (clime-test-self-install--ok
                            (clime-test-self-install--run ctx "--version"))))
    (let ((tool (or (executable-find "gtimeout") (executable-find "timeout"))))
      (should tool)
      (make-symbolic-link tool (expand-file-name "gtimeout" (plist-get ctx :emacs-bin))))
    (should (string-search "Usage:"
                           (clime-test-self-install--ok
                            (clime-test-self-install--run ctx "--timeout=5" "--help"))))))

(ert-deftest clime-test-self-install/installed-generation-and-skill ()
  "Installed init/quickstart and nested skill export work without the checkout."
  (clime-test-self-install-with-fixture ctx
    (clime-test-self-install--ok (clime-test-self-install--make ctx "install"))
    (clime-test-self-install--hide-source ctx)
    (let* ((app (expand-file-name "demo.el" (plist-get ctx :outside)))
           (skill (expand-file-name "exported-skill" (plist-get ctx :outside))))
      (clime-test-install--write app clime-test-self-install--app)
      (let ((before (clime-test-install--text app)))
        (clime-test-self-install--ok (clime-test-self-install--run ctx "quickstart" app))
        (should-not (equal before (clime-test-install--text app))))
      (should (cl-some (lambda (path) (file-equal-p path (plist-get ctx :runtime)))
                        (clime-make--parse-shebang-loadpaths app)))
      (should (string-search "ready-owned"
                             (clime-test-self-install--ok
                              (clime-test-install--run
                               app '("db" "status") (clime-test-install--environment ctx)
                               (plist-get ctx :home)))))
      ;; init is independently exercised, not just implied by quickstart output.
      (let ((copy (expand-file-name "init-only.el" (plist-get ctx :outside))))
        (clime-test-install--write copy clime-test-self-install--app)
        (clime-test-self-install--ok (clime-test-self-install--run ctx "init" copy))
        (should (cl-some (lambda (path) (file-equal-p path (plist-get ctx :runtime)))
                          (clime-make--parse-shebang-loadpaths copy))))
      (clime-test-self-install--ok
       (clime-test-self-install--run ctx "skill" app "--command" "owned-demo"
                                    "--target" "portable" "--output" skill))
      (let ((text (clime-test-install--text (expand-file-name "SKILL.md" skill))))
        (should (string-prefix-p "---\nname: " text))
        (should (string-match-p "\ndescription: .+\n---\n" text))
        (should (string-search "### `owned-demo db status`" text))
        (should (string-search "Read status" text))))))

(ert-deftest clime-test-self-install/installed-serve-real-http ()
  "Vendored HTTP dependencies answer a real nested command from the prefix."
  (clime-test-self-install-with-fixture ctx
    (clime-test-self-install--ok (clime-test-self-install--make ctx "install"))
    (clime-test-self-install--hide-source ctx)
    (let* ((tool (or (executable-find "gtimeout") (executable-find "timeout")))
           (reservation (make-network-process :name "clime-owned-port" :server t
                                               :host "127.0.0.1" :service t))
           (port (process-contact reservation :service))
           (app (expand-file-name "http-demo.el" (plist-get ctx :outside)))
           (buffer (generate-new-buffer " *clime-owned-http*"))
           (process-environment (clime-test-install--environment ctx))
           (default-directory (plist-get ctx :outside))
           server sentinel response)
      (delete-process reservation)
      (should tool)
      (make-symbolic-link tool (expand-file-name "gtimeout" (plist-get ctx :emacs-bin)))
      (clime-test-install--write app clime-test-self-install--app)
      (unwind-protect
          (progn
            ;; GNU timeout is the independent 10s watchdog.  Its PID/group is
            ;; checked before group teardown; no descendant cleanup claim.
            (setq server (make-process
                          :name "clime-owned-http" :buffer buffer :noquery t
                          :connection-type 'pipe
                          :command (list (plist-get ctx :launcher) "--timeout=10"
                                         "serve" app "--port" (number-to-string port))))
            (setq sentinel (make-process :name "clime-owned-sentinel" :noquery t
                                          :command '("/bin/sleep" "30")))
            (let ((deadline (+ (float-time) 7)))
              (while (and (process-live-p server) (< (float-time) deadline)
                          (not (and response (equal 0 (plist-get response :exit)))))
                (setq response
                      (clime-test-install--run
                       "/usr/bin/curl" (list "--noproxy" "*" "--silent" "--show-error"
                                             "--fail" "--max-time" "1"
                                             (format "http://127.0.0.1:%s/db/status" port))
                       process-environment default-directory))
                (accept-process-output server 0.05)))
            (ert-info ((with-current-buffer buffer (buffer-string)))
              (should (process-live-p server))
              (clime-test-self-install--ok response)
              (should (string-search "ready-owned" (plist-get response :output)))))
        (when (and server (process-live-p server))
          (let* ((pid (process-id server)) (attributes (process-attributes pid)))
            (if (equal pid (alist-get 'pgrp attributes))
                (signal-process (- pid) 'SIGKILL)
              ;; The independent watchdog still owns its child if topology
              ;; differs on a host.  Wait for its finite bound before teardown.
              (let ((deadline (+ (float-time) 12)))
                (while (and (process-live-p server) (< (float-time) deadline))
                  (accept-process-output server 0.1))))))
        (when sentinel
          (should (process-live-p sentinel))
          (delete-process sentinel))
        (kill-buffer buffer)))))

(ert-deftest clime-test-self-install/missing-metadata-refuses-before-emacs ()
  "Each required field refuses on all three actual public Make targets."
  (clime-test-self-install-with-fixture ctx
    (let* ((record (expand-file-name "emacs-called" (plist-get ctx :root)))
           (recorder (expand-file-name "record-emacs" (plist-get ctx :root)))
           (precious (expand-file-name "precious" (plist-get ctx :prefix))))
      (clime-test-install--write recorder (format "#!/bin/sh\nprintf called >> '%s'\nexit 91\n" record) #o755)
      (clime-test-install--write precious "keep\n")
      (dolist (field '("APP" "ENTRY" "FEATURE" "ENTRY_FUNCTION" "MODULES"))
        (dolist (goal '("install" "verify-install" "uninstall"))
          (clime-test-self-install--refused
           (clime-test-self-install--make ctx goal (list (concat field "=")
                                                        (concat "EMACS=" recorder)))
           (concat "REFUSE missing " field))
          (should-not (file-exists-p record))
          (should-not (file-exists-p (plist-get ctx :runtime)))
          (should-not (file-exists-p (plist-get ctx :launcher)))
          (should (equal "keep\n" (clime-test-install--text precious))))))))

(ert-deftest clime-test-self-install/missing-fragment-helper-and-closure-refuse ()
  "Absent build support and declared dependencies refuse without publication."
  (dolist (missing '("mk/install.mk" "tools/clime-install" "clime-spool.el"
                      "lib/web-server/web-server.el" "lib/web-server/web-server-status-codes.el"))
    (clime-test-self-install-with-fixture ctx
      (delete-file (expand-file-name missing (plist-get ctx :build)))
      (clime-test-self-install--refused
       (clime-test-self-install--make ctx "install") "REFUSE")
      (should-not (file-exists-p (plist-get ctx :launcher)))
      (should-not (file-exists-p (plist-get ctx :runtime)))
      (when (equal missing "mk/install.mk")
        (dolist (goal '("verify-install" "uninstall"))
          (clime-test-self-install--refused (clime-test-self-install--make ctx goal) "REFUSE"))
        (should (string-search "compile" (clime-test-self-install--ok
                                          (clime-test-self-install--make ctx "help"))))
        (clime-test-self-install--ok (clime-test-self-install--make ctx "-n"))))))

(ert-deftest clime-test-self-install/ownership-verify-and-uninstall ()
  "Refuse foreign destinations and delete only the owned pair after verification."
  (clime-test-self-install-with-fixture ctx
    (let* ((runtime (plist-get ctx :runtime)) (launcher (plist-get ctx :launcher))
           (precious (expand-file-name "precious" runtime))
           (sibling (expand-file-name "share/other-app/keep" (plist-get ctx :prefix))))
      (clime-test-install--write precious "unowned\n")
      (dolist (goal '("install" "uninstall"))
        (clime-test-self-install--refused (clime-test-self-install--make ctx goal) "unowned-runtime")
        (should (equal "unowned\n" (clime-test-install--text precious))))
      (delete-directory runtime t)
      (clime-test-install--write launcher "foreign\n")
      (clime-test-self-install--refused (clime-test-self-install--make ctx "install") "foreign-launcher")
      (should (equal "foreign\n" (clime-test-install--text launcher)))
      (delete-file launcher)
      (clime-test-self-install--ok (clime-test-self-install--make ctx "install"))
      (clime-test-self-install--ok (clime-test-self-install--make ctx "verify-install"))
      (delete-file launcher)
      (clime-test-install--write launcher "foreign\n")
      (clime-test-self-install--refused (clime-test-self-install--make ctx "uninstall") "foreign-launcher")
      (should (equal "foreign\n" (clime-test-install--text launcher)))
      (delete-file launcher)
      (clime-test-self-install--refused (clime-test-self-install--make ctx "verify-install") "foreign-launcher")
      (make-symbolic-link (expand-file-name "bin/clime" runtime) launcher)
      (dolist (entry '("clime-make.el" "clime-make.elc"))
        (delete-file (expand-file-name entry runtime)))
      (clime-test-self-install--refused (clime-test-self-install--make ctx "verify-install") "clime-make")
      (clime-test-self-install--ok (clime-test-self-install--make ctx "install"))
      (clime-test-install--write precious "managed extra\n")
      (clime-test-install--write sibling "sibling\n")
      (clime-test-self-install--ok (clime-test-self-install--make ctx "uninstall"))
      (should-not (file-exists-p runtime))
      (should-not (file-symlink-p launcher))
      (should (equal "sibling\n" (clime-test-install--text sibling))))))

(ert-deftest clime-test-self-install/default-prefix-overrides-and-default-goal ()
  "Clime defaults to HOME/.local while ordinary Make still selects compile."
  (clime-test-self-install-with-fixture ctx
    (let ((dry-run (clime-test-self-install--ok (clime-test-self-install--make ctx "-n"))))
      (should (string-search "batch-byte-compile" dry-run))
      (should-not (string-search "clime-install' install" dry-run)))
    (should-not (file-exists-p (plist-get ctx :prefix)))
    (clime-test-self-install--ok (clime-test-self-install--make ctx "install" nil t))
    (should (file-symlink-p (expand-file-name ".local/bin/clime" (plist-get ctx :home))))
    (should-not (file-exists-p (expand-file-name "bin/clime" (plist-get ctx :home))))
    (clime-test-self-install--ok (clime-test-self-install--make ctx "uninstall" nil t))
    (let* ((bin (expand-file-name "custom bin" (plist-get ctx :root)))
           (data (expand-file-name "custom data" (plist-get ctx :root)))
           (vars (list (concat "BINDIR=" bin) (concat "DATADIR=" data))))
      (clime-test-self-install--ok (clime-test-self-install--make ctx "install" vars))
      (should (file-symlink-p (expand-file-name "clime" bin)))
      (should (file-exists-p (expand-file-name "clime/.clime-install-manifest" data)))
      (clime-test-self-install--ok (clime-test-self-install--make ctx "verify-install" vars))
      (clime-test-self-install--ok (clime-test-self-install--make ctx "uninstall" vars)))))

(ert-deftest clime-test-self-install/documented-prefix-contract ()
  "Tracked README explains the entry, prefix overrides and generated-app coupling."
  (let ((text (clime-test-install--text
               (expand-file-name "README.org" clime-test-install--source-root))))
    (dolist (needle '("make install PREFIX=\"$HOME/.local\"" "make verify-install"
                       "make uninstall" "clime-make-main" "lib/web-server"
                       "generated apps" "standalone" "An environment or"
                       "command-line =PREFIX=" "managed runtime"))
      (should (string-search needle text)))))

(provide 'clime-self-install-tests)
;;; clime-self-install-tests.el ends here
