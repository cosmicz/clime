;;; clime-integration-tests.el --- Integration tests for clime  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Integration tests that spawn real Emacs subprocesses to verify
;; end-to-end behavior: shebang execution, dist as CLI, dist as
;; library, and the CLIME_MAIN guard.

;;; Code:

(require 'ert)
(require 'clime-test-helpers)
(require 'clime-make)

;;; ─── Helpers ────────────────────────────────────────────────────────────

(defvar clime-test--project-root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Root directory of the clime project.")

(defvar clime-test--clime-make
  (expand-file-name "bin/clime-make" clime-test--project-root)
  "Path to the clime-make executable (built by `make bin/clime-make').")

(defvar clime-test--clime
  (expand-file-name "bin/clime" clime-test--project-root)
  "Path to the bundled clime executable (a copy of `dist/clime.el').")

(defvar clime-test--pkm
  (expand-file-name "bin/pkm" clime-test--project-root)
  "Path to the pkm example executable (built by `make bin/pkm').")

(defvar clime-test--greeter
  (expand-file-name "bin/greeter" clime-test--project-root)
  "Path to the greeter example executable (built by `make bin/greeter').")

(defun clime-test--run-script (script-path args &optional env)
  "Run SCRIPT-PATH with ARGS as a subprocess, returning (EXIT . OUTPUT).
ENV is an optional alist of (NAME . VALUE) pairs to add to the
process environment.  Skips the test if SCRIPT-PATH is not executable
\(run `make init' to set up shebangs)."
  (unless (file-executable-p script-path)
    (signal 'ert-test-skipped
            (list (format "%s not executable (run make bins)" script-path))))
  (let* ((process-environment
          (append (mapcar (lambda (e) (format "%s=%s" (car e) (cdr e)))
                          env)
                  process-environment))
         (buf (generate-new-buffer " *clime-test-subprocess*"))
         (exit-code
          (apply #'call-process script-path nil buf nil args))
         (output (with-current-buffer buf
                   (string-trim (buffer-string)))))
    (kill-buffer buf)
    (cons exit-code output)))

(defun clime-test--write-app-source (file-path)
  "Write a minimal clime app to FILE-PATH (without shebang)."
  (with-temp-file file-path
    (insert ";;; test-app.el --- test  -*- lexical-binding: t; -*-\n"
            ";;; Code:\n"
            "(require 'clime)\n"
            "(clime-app test-app :version \"1.0.0\" :help \"Test app.\"\n"
            "  (clime-command hello :help \"Say hello\"\n"
            "    (clime-arg name :help \"Name\")\n"
            "    (clime-handler (ctx)\n"
            "      (clime-let ctx (name) (format \"Hello, %s!\" name)))))\n"
            "(clime-run-batch test-app)\n"
            "(provide 'test-app)\n"
            ";;; test-app.el ends here\n")))

;;; ─── Dist as CLI ────────────────────────────────────────────────────────

(ert-deftest clime-test-integration/dist-as-cli ()
  "The dist file works as a CLI tool when executed directly."
  (let* ((dist (expand-file-name "dist/clime.el" clime-test--project-root)))
    (skip-unless (file-exists-p dist))
    (let ((result (clime-test--run-script dist '("--help"))))
      (should (= 0 (car result)))
      (should (string-match-p "clime\\.el COMMAND" (cdr result)))
      (should (string-match-p "init" (cdr result)))
      (should (string-match-p "bundle" (cdr result))))))

;;; ─── Dist as Library ────────────────────────────────────────────────────

(ert-deftest clime-test-integration/dist-as-library ()
  "The dist file works as a library without triggering the CLI entry point."
  (skip-unless (file-exists-p (expand-file-name "dist/clime.el" clime-test--project-root)))
  (clime-test-with-temp-dir
   (let* ((dist-dir (expand-file-name "dist/" clime-test--project-root))
          (app-file (expand-file-name "test-app.el")))
     ;; Write app source without shebang
     (clime-test--write-app-source app-file)
     ;; Run it via emacs --batch, loading dist as library
     (let* ((buf (generate-new-buffer " *clime-test-lib*"))
            (exit-code
             (call-process "emacs" nil buf nil
                           "--batch" "-Q"
                           "-L" dist-dir
                           "-l" app-file
                           "--" "hello" "world"))
            (output (with-current-buffer buf
                      (string-trim (buffer-string)))))
       (kill-buffer buf)
       (should (= 0 exit-code))
       (should (equal "Hello, world!" output))))))

;;; ─── Bundled CLI init (clime-8rk2) ──────────────────────────────────────

(ert-deftest clime-test-integration/bundled-init-without-load-path ()
  "Bundled `bin/clime init FILE' produces a runnable app without Clime on
`load-path'.

Regression for clime-8rk2.  Two failure modes this guards against:
1. `clime-make--init-handler' computed
   `(file-name-directory (locate-library \"clime\"))' unconditionally, so
   the bundled executable (Clime not on `load-path') signalled
   `wrong-type-argument stringp nil' and `init' exited 1.
2. The first fix emitted `-L bin/' and left `(require 'clime)' in the app.
   `bin/clime' has no require-able `clime.el' in its directory (only the
   extensionless bundle), so the generated app exited 1 at runtime with
   `file-missing ... \"clime\"'.

The handler must both let `init' exit 0 AND emit an app that actually
runs, by pre-loading the bundle executable by absolute path."
  (skip-unless (file-executable-p clime-test--clime))
  (clime-test-with-temp-dir
   (let ((app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     ;; init succeeds and writes a shebang
     (let ((result (clime-test--run-script clime-test--clime
                                           (list "init" app-file))))
       (should (= 0 (car result)))
       (should (string-match-p "is now executable" (cdr result))))
     (with-temp-buffer
       (insert-file-contents app-file)
       (should (string-prefix-p "#!/bin/sh" (buffer-string))))
     ;; The initialized app must actually run — not just carry a header.
     (let ((result (clime-test--run-script app-file '("hello" "world"))))
       (should (= 0 (car result)))
       (should (equal "Hello, world!" (cdr result)))))))

(ert-deftest clime-test-integration/bundled-init-missing-file ()
  "Bundled `bin/clime init' with no file still exits 2 with usage error.
Guards against the load-path fix regressing missing-argument handling."
  (skip-unless (file-executable-p clime-test--clime))
  (let ((result (clime-test--run-script clime-test--clime '("init"))))
    (should (= 2 (car result)))
    (should (string-match-p "Missing required argument" (cdr result)))))

;;; ─── Init ───────────────────────────────────────────────────────────────

(ert-deftest clime-test-integration/init-adds-shebang ()
  "clime-make.el init adds a working shebang to an .el file."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     ;; Init it
     (let ((result (clime-test--run-script clime-make (list "init" app-file))))
       (should (= 0 (car result)))
       (should (string-match-p "is now executable" (cdr result))))
     ;; Verify shebang was added
     (with-temp-buffer
       (insert-file-contents app-file)
       (should (string-prefix-p "#!/bin/sh" (buffer-string))))
     ;; Verify the file is executable and runs
     (let ((result (clime-test--run-script app-file '("hello" "world"))))
       (should (= 0 (car result)))
       (should (equal "Hello, world!" (cdr result)))))))

(ert-deftest clime-test-integration/init-standalone ()
  "clime-make.el init --standalone skips the automatic clime load path."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     (clime-test--run-script clime-make (list "init" "--standalone" app-file))
     (with-temp-buffer
       (insert-file-contents app-file)
       ;; Should NOT contain any -L path (case-sensitive: -L not -l)
       (let ((case-fold-search nil))
         (should-not (string-match-p " -L " (buffer-string))))))))

(ert-deftest clime-test-integration/init-env ()
  "clime-make.el init --env injects environment variables into shebang."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     (clime-test--run-script clime-make
                             (list "init" "--env" "FOO=bar"
                                   "--env" "BAZ=qux" app-file))
     (with-temp-buffer
       (insert-file-contents app-file)
       (let ((line2 (progn (forward-line 1)
                           (buffer-substring (point) (line-end-position)))))
         (should (string-match-p "FOO=bar" line2))
         (should (string-match-p "BAZ=qux" line2)))))))

(ert-deftest clime-test-integration/init-includes-version-tag ()
  "clime-make.el init embeds a clime:VERSION tag in the shebang."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     (clime-test--run-script clime-make (list "init" app-file))
     (with-temp-buffer
       (insert-file-contents app-file)
       (let ((line2 (progn (forward-line 1)
                           (buffer-substring (point) (line-end-position)))))
         (should (string-match-p "# clime-sh!:v[0-9]+" line2)))))))

(ert-deftest clime-test-integration/init-updates-clime-shebang ()
  "clime-make.el init replaces an existing clime-tagged shebang."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     ;; First init
     (clime-test--run-script clime-make (list "init" app-file))
     ;; Second init should succeed (update)
     (let ((result (clime-test--run-script clime-make (list "init" app-file))))
       (should (= 0 (car result)))
       (should (string-match-p "updated" (cdr result))))
     ;; File should still work
     (let ((result (clime-test--run-script app-file '("hello" "world"))))
       (should (= 0 (car result)))
       (should (equal "Hello, world!" (cdr result)))))))

(ert-deftest clime-test-integration/init-skips-same-version-shebang ()
  "clime-make.el init is idempotent: re-running on same version preserves content."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     ;; First init
     (clime-test--run-script clime-make (list "init" app-file))
     (let ((after-first (with-temp-buffer
                          (insert-file-contents app-file)
                          (buffer-string))))
       ;; Second init
       (clime-test--run-script clime-make (list "init" app-file))
       (let ((after-second (with-temp-buffer
                             (insert-file-contents app-file)
                             (buffer-string))))
         (should (equal after-first after-second)))))))

(ert-deftest clime-test-integration/init-rejects-newer-shebang-version ()
  "clime-make.el init refuses to downgrade a newer shebang version."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     ;; Manually prepend a future-version shebang
     (let ((original (with-temp-buffer
                       (insert-file-contents app-file)
                       (buffer-string))))
       (with-temp-file app-file
         (insert "#!/bin/sh\n\":\"; exec emacs --batch -Q -- \"$@\" # clime-sh!:v999 -*- lexical-binding: t; -*-\n")
         (insert original)))
     ;; Init should refuse (exit non-zero)
     (let ((result (clime-test--run-script clime-make (list "init" app-file))))
       (should (/= 0 (car result)))
       (should (string-match-p "newer" (cdr result))))
     ;; --force should override
     (let ((result (clime-test--run-script clime-make (list "init" "--force" app-file))))
       (should (= 0 (car result)))))))

(ert-deftest clime-test-integration/init-updates-legacy-shebang ()
  "clime-make.el init detects and replaces a legacy clime:X.Y.Z shebang."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     ;; Manually prepend a legacy-format shebang
     (let ((original (with-temp-buffer
                       (insert-file-contents app-file)
                       (buffer-string))))
       (with-temp-file app-file
         (insert "#!/bin/sh\n\":\"; exec emacs --batch -Q -- \"$@\" # clime:0.1.1 -*- mode: emacs-lisp; lexical-binding: t; -*-\n")
         (insert original)))
     ;; Init should detect the old tag and update it
     (let ((result (clime-test--run-script clime-make (list "init" app-file))))
       (should (= 0 (car result)))
       (should (string-match-p "updated" (cdr result))))
     ;; New shebang should have the new tag format
     (with-temp-buffer
       (insert-file-contents app-file)
       (forward-line 1)
       (let ((line2 (buffer-substring (point) (line-end-position))))
         (should (string-match-p "# clime-sh!:v[0-9]+" line2)))))))

(ert-deftest clime-test-integration/init-update-changes-options ()
  "clime-make.el init update replaces shebang with new options."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     ;; First init without env
     (clime-test--run-script clime-make (list "init" app-file))
     (with-temp-buffer
       (insert-file-contents app-file)
       (should-not (string-match-p "MY_VAR=hello" (buffer-string))))
     ;; Update with --env
     (let ((result (clime-test--run-script
                    clime-make (list "init" "--env" "MY_VAR=hello" app-file))))
       (should (= 0 (car result)))
       (should (string-match-p "updated" (cdr result))))
     ;; Verify env var is now in shebang
     (with-temp-buffer
       (insert-file-contents app-file)
       (should (string-match-p "MY_VAR=hello" (buffer-string)))))))

(ert-deftest clime-test-integration/init-rejects-non-clime-shebang ()
  "clime-make.el init errors on a file with a non-clime shebang."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     ;; Manually prepend a non-clime shebang
     (let ((original (with-temp-buffer
                       (insert-file-contents app-file)
                       (buffer-string))))
       (with-temp-file app-file
         (insert "#!/usr/bin/env python\n# not clime\n")
         (insert original)))
     ;; Init should fail
     (let ((result (clime-test--run-script clime-make (list "init" app-file))))
       (should (= 2 (car result)))
       (should (string-match-p "already has a shebang" (cdr result)))))))

(ert-deftest clime-test-integration/init-force-replaces-non-clime-shebang ()
  "clime-make.el init --force replaces a non-clime shebang."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     ;; Manually add a non-clime shebang
     (let ((original (with-temp-buffer
                       (insert-file-contents app-file)
                       (buffer-string))))
       (with-temp-file app-file
         (insert "#!/usr/bin/env python\n# some other header\n")
         (insert original)))
     ;; Init --force should succeed
     (let ((result (clime-test--run-script clime-make
                                           (list "init" "--force" app-file))))
       (should (= 0 (car result))))
     ;; Should have clime shebang now
     (with-temp-buffer
       (insert-file-contents app-file)
       (should (string-prefix-p "#!/bin/sh" (buffer-string)))
       (let ((line2 (progn (forward-line 1)
                           (buffer-substring (point) (line-end-position)))))
         (should (string-match-p "# clime-sh!:v[0-9]+" line2)))))))

(ert-deftest clime-test-integration/init-rejects-missing-file ()
  "clime-make.el init errors on a nonexistent file."
  (let* ((clime-make clime-test--clime-make)
         (result (clime-test--run-script
                  clime-make (list "init" "/tmp/does-not-exist.el"))))
    (should (= 2 (car result)))
    (should (string-match-p "does not exist" (cdr result)))))

(ert-deftest clime-test-integration/init-usage-shows-exe-name ()
  "Usage output shows the executable filename, not the DSL symbol."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          ;; Name the file differently from the DSL symbol (test-app)
          (app-file (expand-file-name "my-tool.el")))
     (clime-test--write-app-source app-file)
     (clime-test--run-script clime-make (list "init" app-file))
     ;; --help should show "my-tool.el" (executable name) not "test-app" (DSL symbol)
     (let ((result (clime-test--run-script app-file '("--help"))))
       (should (= 0 (car result)))
       (should (string-match-p "my-tool\\.el" (cdr result)))
       (should-not (string-match-p "test-app" (cdr result)))))))

(ert-deftest clime-test-integration/init-rejects-unsafe-env ()
  "clime-make.el init rejects env values with shell metacharacters."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     (let ((result (clime-test--run-script
                    clime-make
                    (list "init" "--env" "FOO=$(rm -rf /)" app-file))))
       (should (= 2 (car result)))
       (should (string-match-p "does not match.*--env" (cdr result)))))))

(ert-deftest clime-test-integration/init-lexical-binding ()
  "Scripts generated by clime init run with lexical-binding enabled."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-closure.el")))
     ;; Write an app that uses a closure to prove lexical binding
     (with-temp-file app-file
       (insert ";;; test-closure.el --- test  -*- lexical-binding: t; -*-\n"
               ";;; Code:\n"
               "(require 'clime)\n"
               "(clime-app test-closure :version \"1.0.0\" :help \"Test closures.\"\n"
               "  (clime-command check :help \"Check lexical binding\"\n"
               "    (clime-handler (ctx)\n"
               "      (let ((counter 0))\n"
               "        (let ((inc (lambda () (setq counter (1+ counter)))))\n"
               "          (funcall inc)\n"
               "          (funcall inc)\n"
               "          (format \"%s:%s\" lexical-binding counter))))))\n"
               "(clime-run-batch test-closure)\n"
               ";;; test-closure.el ends here\n"))
     ;; Init it
     (clime-test--run-script clime-make (list "init" app-file))
     ;; Run: should output "t:2" (lexical-binding=t, closure counter=2)
     (let ((result (clime-test--run-script app-file '("check"))))
       (should (= 0 (car result)))
       (should (equal "t:2" (cdr result)))))))

;;; ─── Shebang Error Handling ─────────────────────────────────────────────

(ert-deftest clime-test-integration/shebang-version-is-3 ()
  "Version 3 adds the shared leading timeout option to generated headers."
  (should (equal "3" clime-make--shebang-version)))

(ert-deftest clime-test-integration/shebang-contains-error-handler ()
  "Generated shebang catches errors, not just end-of-file."
  (let ((shebang (clime-make--make-shebang nil '("-L .") nil)))
    (should (string-match-p "condition-case err" shebang))
    (should (string-match-p "end-of-file nil" shebang))
    (should (string-match-p "error.*clime-sh!: load error" shebang))
    (should (string-match-p "kill-emacs 1" shebang))))

(ert-deftest clime-test-integration/shebang-reports-read-errors ()
  "A shebanged script with invalid read syntax exits 1 with a clear message."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-bad-read.el")))
     ;; Write a file with invalid read syntax
     (with-temp-file app-file
       (insert ";;; test-bad-read.el --- test  -*- lexical-binding: t; -*-\n"
               ";;; Code:\n"
               "(message \"before\")\n"
               "#&invalid\n"
               "(message \"after\")\n"))
     ;; Init it
     (clime-test--run-script clime-make (list "init" app-file))
     ;; Run: should fail with error message
     (let ((result (clime-test--run-script app-file '())))
       (should (= 1 (car result)))
       (should (string-match-p "clime-sh!: load error:" (cdr result)))
       (should (string-match-p "invalid-read-syntax" (cdr result)))))))

(ert-deftest clime-test-integration/shebang-reports-eval-errors ()
  "A shebanged script with an eval-time error exits 1 with a clear message."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-bad-eval.el")))
     ;; Write a file that requires a nonexistent package
     (with-temp-file app-file
       (insert ";;; test-bad-eval.el --- test  -*- lexical-binding: t; -*-\n"
               ";;; Code:\n"
               "(require 'clime-nonexistent-package-xyz)\n"))
     ;; Init it
     (clime-test--run-script clime-make (list "init" app-file))
     ;; Run: should fail with error message
     (let ((result (clime-test--run-script app-file '())))
       (should (= 1 (car result)))
       (should (string-match-p "clime-sh!: load error:" (cdr result)))
       (should (string-match-p "clime-nonexistent-package-xyz" (cdr result)))))))

;;; ─── Symlink Resolution ─────────────────────────────────────────────────

(defun clime-test--write-lib-module (file-path feature code)
  "Write an Elisp library to FILE-PATH with FEATURE and CODE."
  (with-temp-file file-path
    (insert (format ";;; %s --- test lib  -*- lexical-binding: t; -*-\n"
                    (file-name-nondirectory file-path))
            ";;; Code:\n"
            code "\n"
            (format "(provide '%s)\n" feature)
            (format ";;; %s ends here\n"
                    (file-name-nondirectory file-path)))))

(ert-deftest clime-test-integration/init-self-dir-resolves-symlinks ()
  "init --self-dir resolves symlinks so sibling files are found."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-dir (expand-file-name "app/"))
          (link-dir (expand-file-name "links/")))
     (make-directory app-dir t)
     (make-directory link-dir t)
     ;; Write a lib module in app/
     (clime-test--write-lib-module
      (expand-file-name "mylib.el" app-dir) 'mylib
      "(defun mylib-greet (name) (format \"Hello, %s!\" name))")
     ;; Write an app that requires mylib in app/
     (with-temp-file (expand-file-name "myapp.el" app-dir)
       (insert ";;; myapp.el --- test  -*- lexical-binding: t; -*-\n"
               ";;; Code:\n"
               "(require 'clime)\n"
               "(require 'mylib)\n"
               "(clime-app myapp :version \"1.0\" :help \"Test.\"\n"
               "  (clime-command greet :help \"Greet\"\n"
               "    (clime-arg name :help \"Name\")\n"
               "    (clime-handler (ctx)\n"
               "      (clime-let ctx (name) (mylib-greet name)))))\n"
               "(clime-run-batch myapp)\n"
               "(provide 'myapp)\n"
               ";;; myapp.el ends here\n"))
     ;; Init with --self-dir so it finds mylib.el
     (clime-test--run-script clime-make
                             (list "init" "--self-dir"
                                   (expand-file-name "myapp.el" app-dir)))
     ;; Symlink from a different directory
     (make-symbolic-link (expand-file-name "myapp.el" app-dir)
                         (expand-file-name "myapp.el" link-dir))
     ;; Run via symlink — should resolve to app/ and find mylib
     (let ((result (clime-test--run-script
                    (expand-file-name "myapp.el" link-dir)
                    '("greet" "world"))))
       (should (= 0 (car result)))
       (should (equal "Hello, world!" (cdr result)))))))

(ert-deftest clime-test-integration/init-rel-load-path-resolves-symlinks ()
  "init -R resolves symlinks so relative paths work through symlinks."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (project-dir (expand-file-name "project/"))
          (lib-dir (expand-file-name "project/lib/"))
          (bin-dir (expand-file-name "project/bin/"))
          (link-dir (expand-file-name "links/")))
     (make-directory lib-dir t)
     (make-directory bin-dir t)
     (make-directory link-dir t)
     ;; Write a lib module in project/lib/
     (clime-test--write-lib-module
      (expand-file-name "mylib.el" lib-dir) 'mylib
      "(defun mylib-greet (name) (format \"Hi, %s!\" name))")
     ;; Write an app in project/bin/ that requires mylib
     (with-temp-file (expand-file-name "myapp.el" bin-dir)
       (insert ";;; myapp.el --- test  -*- lexical-binding: t; -*-\n"
               ";;; Code:\n"
               "(require 'clime)\n"
               "(require 'mylib)\n"
               "(clime-app myapp :version \"1.0\" :help \"Test.\"\n"
               "  (clime-command greet :help \"Greet\"\n"
               "    (clime-arg name :help \"Name\")\n"
               "    (clime-handler (ctx)\n"
               "      (clime-let ctx (name) (mylib-greet name)))))\n"
               "(clime-run-batch myapp)\n"
               "(provide 'myapp)\n"
               ";;; myapp.el ends here\n"))
     ;; Init with -R ../lib so it finds mylib relative to script
     (clime-test--run-script clime-make
                             (list "init" "-R" "../lib"
                                   (expand-file-name "myapp.el" bin-dir)))
     ;; Symlink from a different directory
     (make-symbolic-link (expand-file-name "myapp.el" bin-dir)
                         (expand-file-name "myapp.el" link-dir))
     ;; Run via symlink — should resolve to bin/ and find ../lib/mylib
     (let ((result (clime-test--run-script
                    (expand-file-name "myapp.el" link-dir)
                    '("greet" "world"))))
       (should (= 0 (car result)))
       (should (equal "Hi, world!" (cdr result)))))))

;;; ─── Scaffold Command ──────────────────────────────────────────────
;;; scaffold inserts ;;; Entrypoint: boilerplate by detecting clime-app
;;; and (provide) in the target file.

(defun clime-test--write-app-with-provide (file-path)
  "Write a clime app to FILE-PATH with (provide) and ends-here but no entrypoint.
The app has a `clime-app' form and `provide' but no `;;; Entrypoint:' section."
  (with-temp-file file-path
    (insert ";;; test-app.el --- test  -*- lexical-binding: t; -*-\n"
            ";;; Code:\n"
            "(require 'clime)\n"
            "(clime-app test-app :version \"1.0.0\" :help \"Test app.\"\n"
            "  (clime-command hello :help \"Say hello\"\n"
            "    (clime-arg name :help \"Name\")\n"
            "    (clime-handler (ctx)\n"
            "      (clime-let ctx (name) (format \"Hello, %s!\" name)))))\n"
            "(provide 'test-app)\n"
            ";;; test-app.el ends here\n")))

(ert-deftest clime-test-integration/scaffold-inserts-entrypoint ()
  "scaffold adds ;;; Entrypoint: section with guard and run-batch."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-with-provide app-file)
     (let ((result (clime-test--run-script clime-make
                                           (list "scaffold" app-file))))
       (should (= 0 (car result))))
     (with-temp-buffer
       (insert-file-contents app-file)
       (let ((content (buffer-string)))
         ;; Has entrypoint marker
         (should (string-match-p "^;;; Entrypoint:" content))
         ;; Has guard using provide feature
         (should (string-match-p "clime-main-script-p 'test-app" content))
         ;; Has clime-run-batch call
         (should (string-match-p "clime-run-batch test-app" content))
         ;; Ends-here marker is still last
         (should (string-match-p ";;; test-app\\.el ends here\n\\'" content)))))))

(ert-deftest clime-test-integration/scaffold-uses-provide-over-app-symbol ()
  "scaffold uses (provide 'FEATURE) for the guard, not the clime-app symbol."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "mycli.el")))
     ;; App symbol is 'mycli-app' but provide is 'mycli'
     (with-temp-file app-file
       (insert ";;; mycli.el --- test  -*- lexical-binding: t; -*-\n"
               ";;; Code:\n"
               "(require 'clime)\n"
               "(clime-app mycli-app :version \"1.0.0\" :help \"Test.\"\n"
               "  (clime-command hello :help \"Hi\"\n"
               "    (clime-handler (ctx) \"hello\")))\n"
               "(provide 'mycli)\n"
               ";;; mycli.el ends here\n"))
     (clime-test--run-script clime-make (list "scaffold" app-file))
     (with-temp-buffer
       (insert-file-contents app-file)
       (let ((content (buffer-string)))
         ;; Guard uses provide feature, not app symbol
         (should (string-match-p "clime-main-script-p 'mycli\\b" content))
         ;; But run-batch uses the app symbol
         (should (string-match-p "clime-run-batch mycli-app" content)))))))

(ert-deftest clime-test-integration/scaffold-falls-back-to-app-symbol ()
  "scaffold falls back to clime-app symbol when no (provide) form exists."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el")))
     ;; App with no (provide) form
     (with-temp-file app-file
       (insert ";;; test-app.el --- test  -*- lexical-binding: t; -*-\n"
               ";;; Code:\n"
               "(require 'clime)\n"
               "(clime-app test-app :version \"1.0.0\" :help \"Test.\"\n"
               "  (clime-command hello :help \"Hi\"\n"
               "    (clime-handler (ctx) \"hello\")))\n"
               ";;; test-app.el ends here\n"))
     (clime-test--run-script clime-make (list "scaffold" app-file))
     (with-temp-buffer
       (insert-file-contents app-file)
       (let ((content (buffer-string)))
         ;; Falls back to app symbol for both
         (should (string-match-p "clime-main-script-p 'test-app" content))
         (should (string-match-p "clime-run-batch test-app" content)))))))

(ert-deftest clime-test-integration/scaffold-skips-when-present ()
  "scaffold skips when ;;; Entrypoint: already exists."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el")))
     ;; Write app WITH an existing entrypoint
     (with-temp-file app-file
       (insert ";;; test-app.el --- test  -*- lexical-binding: t; -*-\n"
               ";;; Code:\n"
               "(require 'clime)\n"
               "(clime-app test-app :version \"1.0.0\" :help \"Test app.\"\n"
               "  (clime-command hello :help \"Say hello\"\n"
               "    (clime-arg name :help \"Name\")\n"
               "    (clime-handler (ctx)\n"
               "      (clime-let ctx (name) (format \"Hello, %s!\" name)))))\n"
               "(provide 'test-app)\n"
               ";;; Entrypoint:\n"
               "(when (clime-main-script-p 'test-app)\n"
               "  (clime-run-batch test-app))\n"
               ";;; test-app.el ends here\n"))
     (let ((result (clime-test--run-script clime-make
                                           (list "scaffold" app-file))))
       (should (= 0 (car result))))
     ;; Verify no duplicate entrypoint marker
     (with-temp-buffer
       (insert-file-contents app-file)
       (should (= 1 (how-many ";;; Entrypoint:" (point-min) (point-max))))))))

(ert-deftest clime-test-integration/scaffold-errors-without-clime-app ()
  "scaffold errors when no clime-app form is found."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "plain.el")))
     (with-temp-file app-file
       (insert ";;; plain.el --- test  -*- lexical-binding: t; -*-\n"
               ";;; Code:\n"
               "(message \"hello\")\n"
               "(provide 'plain)\n"
               ";;; plain.el ends here\n"))
     (let ((result (clime-test--run-script clime-make
                                           (list "scaffold" app-file))))
       (should (/= 0 (car result)))
       (should (string-match-p "no.*clime-app" (cdr result)))))))

(ert-deftest clime-test-integration/scaffold-appends-without-ends-here ()
  "scaffold appends entrypoint at end when no ;;; ... ends here marker."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el")))
     ;; App without ends-here marker
     (with-temp-file app-file
       (insert ";;; test-app.el --- test  -*- lexical-binding: t; -*-\n"
               ";;; Code:\n"
               "(require 'clime)\n"
               "(clime-app test-app :version \"1.0.0\" :help \"Test.\"\n"
               "  (clime-command hello :help \"Hi\"\n"
               "    (clime-handler (ctx) \"hello\")))\n"
               "(provide 'test-app)\n"))
     (clime-test--run-script clime-make (list "scaffold" app-file))
     (with-temp-buffer
       (insert-file-contents app-file)
       (let ((content (buffer-string)))
         (should (string-match-p ";;; Entrypoint:" content))
         (should (string-match-p "clime-run-batch test-app" content)))))))

;;; ─── Quickstart Command (scaffold + init) ──────────────────────────
;;; quickstart is the impure composite: detects clime-app, runs scaffold,
;;; then runs init with auto CLIME_MAIN_APP.

(ert-deftest clime-test-integration/quickstart-scaffolds-and-inits ()
  "quickstart composes scaffold + init: adds entrypoint and shebang."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-with-provide app-file)
     (let ((result (clime-test--run-script clime-make
                                           (list "quickstart" app-file))))
       (should (= 0 (car result))))
     (with-temp-buffer
       (insert-file-contents app-file)
       (let ((content (buffer-string)))
         ;; Has shebang (from init)
         (should (string-prefix-p "#!/bin/sh" content))
         ;; Has entrypoint (from scaffold)
         (should (string-match-p ";;; Entrypoint:" content))
         (should (string-match-p "clime-main-script-p 'test-app" content))
         (should (string-match-p "clime-run-batch test-app" content))
         ;; Has auto CLIME_MAIN_APP in shebang (quickstart auto-detects)
         (should (string-match-p "CLIME_MAIN_APP=test-app" content)))))))

(ert-deftest clime-test-integration/quickstart-auto-clime-main-app ()
  "quickstart auto-adds CLIME_MAIN_APP env var to the shebang."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-with-provide app-file)
     (clime-test--run-script clime-make (list "quickstart" app-file))
     (with-temp-buffer
       (insert-file-contents app-file)
       (let ((line2 (progn (forward-line 1)
                           (buffer-substring (point) (line-end-position)))))
         (should (string-match-p "CLIME_MAIN_APP=test-app" line2)))))))

(ert-deftest clime-test-integration/quickstart-explicit-env-overrides-auto ()
  "Explicit -e CLIME_MAIN_APP=custom wins over quickstart's auto-detection."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-with-provide app-file)
     (clime-test--run-script clime-make
                             (list "quickstart" "-e" "CLIME_MAIN_APP=custom" app-file))
     (with-temp-buffer
       (insert-file-contents app-file)
       (let ((line2 (progn (forward-line 1)
                           (buffer-substring (point) (line-end-position)))))
         (should (string-match-p "CLIME_MAIN_APP=custom" line2))
         (should-not (string-match-p "CLIME_MAIN_APP=test-app" line2)))))))

(ert-deftest clime-test-integration/quickstart-forwards-init-flags ()
  "quickstart forwards flags like --self-dir and -e to init."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-with-provide app-file)
     (let ((result (clime-test--run-script
                    clime-make
                    (list "quickstart" "--self-dir" "-e" "MY_VAR=hello" app-file))))
       (should (= 0 (car result))))
     (with-temp-buffer
       (insert-file-contents app-file)
       (let ((content (buffer-string)))
         ;; Has --self-dir flag effect (resolved dir load path)
         (should (string-match-p "-L \"\\$D\"" content))
         ;; Has custom env var
         (should (string-match-p "MY_VAR=hello" content))
         ;; Has entrypoint
         (should (string-match-p ";;; Entrypoint:" content)))))))

(ert-deftest clime-test-integration/quickstart-works-end-to-end ()
  "quickstart produces a file that runs correctly as a script."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-with-provide app-file)
     (let ((result (clime-test--run-script clime-make
                                           (list "quickstart" app-file))))
       (should (= 0 (car result))))
     ;; Run the app
     (let ((result (clime-test--run-script app-file '("hello" "world"))))
       (should (= 0 (car result)))
       (should (equal "Hello, world!" (cdr result)))))))

;;; ─── Init/Quickstart --output ───────────────────────────────────────────

(ert-deftest clime-test-integration/init-output-copies-to-target ()
  "init -o writes shebang to output file, leaving source untouched."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el"))
          (out-file (expand-file-name "out/test-app.el")))
     (clime-test--write-app-source app-file)
     (let ((source-before (with-temp-buffer
                            (insert-file-contents app-file)
                            (buffer-string)))
           (result (clime-test--run-script
                    clime-make (list "init" app-file "-o" out-file))))
       (should (= 0 (car result)))
       (should (string-match-p "is now executable" (cdr result)))
       ;; Source unchanged
       (should (equal source-before
                      (with-temp-buffer
                        (insert-file-contents app-file)
                        (buffer-string))))
       ;; Output has shebang
       (with-temp-buffer
         (insert-file-contents out-file)
         (should (string-prefix-p "#!/bin/sh" (buffer-string))))
       ;; Output is executable
       (should (file-executable-p out-file))))))

(ert-deftest clime-test-integration/init-output-creates-directories ()
  "init -o creates parent directories for the output file."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el"))
          (out-file (expand-file-name "deep/nested/dir/app.el")))
     (clime-test--write-app-source app-file)
     (let ((result (clime-test--run-script
                    clime-make (list "init" app-file "-o" out-file))))
       (should (= 0 (car result)))
       (should (file-exists-p out-file))))))

(ert-deftest clime-test-integration/quickstart-output-copies-to-target ()
  "quickstart -o scaffolds+inits to output file, leaving source untouched."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-app.el"))
          (out-file (expand-file-name "out/test-app.el")))
     (clime-test--write-app-with-provide app-file)
     (let ((source-before (with-temp-buffer
                            (insert-file-contents app-file)
                            (buffer-string)))
           (result (clime-test--run-script
                    clime-make (list "quickstart" app-file "-o" out-file))))
       (should (= 0 (car result)))
       ;; Source unchanged
       (should (equal source-before
                      (with-temp-buffer
                        (insert-file-contents app-file)
                        (buffer-string))))
       ;; Output has both shebang and entrypoint
       (with-temp-buffer
         (insert-file-contents out-file)
         (let ((content (buffer-string)))
           (should (string-prefix-p "#!/bin/sh" content))
           (should (string-match-p ";;; Entrypoint:" content))
           (should (string-match-p "CLIME_MAIN_APP=test-app" content))))
       ;; Output runs
       (let ((result (clime-test--run-script out-file '("hello" "world"))))
         (should (= 0 (car result)))
         (should (equal "Hello, world!" (cdr result))))))))

;;; ─── Bundle Command ─────────────────────────────────────────────────────

(defun clime-test--write-module (file-path feature code)
  "Write a minimal Elisp module to FILE-PATH.
FEATURE is the provide symbol, CODE is the body between markers."
  (with-temp-file file-path
    (insert (format ";;; %s --- test module  -*- lexical-binding: t; -*-\n"
                    (file-name-nondirectory file-path))
            ";;; Code:\n"
            code "\n"
            (format "(provide '%s)\n" feature)
            (format ";;; %s ends here\n"
                    (file-name-nondirectory file-path)))))

(ert-deftest clime-test-integration/bundle-basic ()
  "clime bundle concatenates multiple source files into one."
  (clime-test-with-temp-dir
   (let ((clime-make clime-test--clime-make)
         (out (expand-file-name "bundle.el")))
     ;; Write two source modules
     (clime-test--write-module "core.el" 'mycore
                               "(defun mycore-greet () \"hi\")")
     (clime-test--write-module "main.el" 'mymain
                               "(require 'mycore)\n(defun mymain-run () (mycore-greet))")
     ;; Bundle them
     (let ((result (clime-test--run-script
                    clime-make
                    (list "bundle" "-o" out "--provide" "mybundle"
                          (expand-file-name "core.el")
                          (expand-file-name "main.el")))))
       (should (= 0 (car result))))
     ;; Verify output
     (with-temp-buffer
       (insert-file-contents out)
       (let ((content (buffer-string)))
         ;; Has header with lexical-binding
         (should (string-match-p "lexical-binding: t" content))
         ;; Contains extracted code from both files
         (should (string-match-p "mycore-greet" content))
         (should (string-match-p "mymain-run" content))
         ;; Has bundle-level provide
         (should (string-match-p "(provide 'mybundle)" content))
         ;; Module provides are kept (required for require chains)
         (should (string-match-p "(provide 'mycore)" content))
         ;; No shebang (bundle never adds shebang)
         (should-not (string-prefix-p "#!" content)))))))

(ert-deftest clime-test-integration/bundle-rejects-run-batch-in-library ()
  "clime bundle errors when source has (clime-run-batch ...) in library section.
Users must move it below ;;; Entrypoint: marker."
  (clime-test-with-temp-dir
   (let ((clime-make clime-test--clime-make)
         (out (expand-file-name "bundle.el")))
     (clime-test--write-module "app.el" 'myapp
                               "(defvar myapp nil)\n(clime-run-batch myapp)")
     (let ((result (clime-test--run-script
                    clime-make
                    (list "bundle" "-o" out
                          (expand-file-name "app.el")))))
       (should (= 2 (car result)))
       (should (string-match-p "clime-run-batch.*Entrypoint" (cdr result)))))))

(ert-deftest clime-test-integration/bundle-main-guard ()
  "clime bundle --main FILE adds guarded entry point from file."
  (clime-test-with-temp-dir
   (let ((clime-make clime-test--clime-make)
         (out (expand-file-name "bundle.el")))
     (clime-test--write-module "app.el" 'myapp "(defvar myapp nil)")
     ;; Main file — plain script, no ;;; Entrypoint: marker
     (clime-test--write-module "app-main.el" 'myapp-main
                               "(require 'myapp)\n(clime-run-batch myapp)")
     (let ((result (clime-test--run-script
                    clime-make
                    (list "bundle" "-o" out
                          "--main" (expand-file-name "app-main.el")
                          (expand-file-name "app.el")))))
       (should (= 0 (car result))))
     (with-temp-buffer
       (insert-file-contents out)
       (let ((content (buffer-string)))
         ;; Has guarded entry point using provide feature
         (should (string-match-p "clime-main-script-p 'bundle" content))
         (should (string-match-p "clime-run-batch myapp" content))
         ;; Has ;;; Entrypoint: marker
         (should (string-match-p "^;;; Entrypoint:" content))
         ;; No shebang (that's init's job)
         (should-not (string-prefix-p "#!" content)))))))

(ert-deftest clime-test-integration/bundle-provide-defaults-to-filename ()
  "clime bundle defaults --provide to the output filename sans extension."
  (clime-test-with-temp-dir
   (let ((clime-make clime-test--clime-make)
         (out (expand-file-name "mything.el")))
     (clime-test--write-module "app.el" 'myapp "(defvar myapp nil)")
     (let ((result (clime-test--run-script
                    clime-make
                    (list "bundle" "-o" out
                          (expand-file-name "app.el")))))
       (should (= 0 (car result))))
     (with-temp-buffer
       (insert-file-contents out)
       (should (string-match-p "(provide 'mything)" (buffer-string)))))))

(ert-deftest clime-test-integration/bundle-description ()
  "clime bundle --description sets the file header line."
  (clime-test-with-temp-dir
   (let ((clime-make clime-test--clime-make)
         (out (expand-file-name "bundle.el")))
     (clime-test--write-module "app.el" 'myapp "(defvar myapp nil)")
     (let ((result (clime-test--run-script
                    clime-make
                    (list "bundle" "-o" out
                          "--description" "My awesome tool"
                          (expand-file-name "app.el")))))
       (should (= 0 (car result))))
     (with-temp-buffer
       (insert-file-contents out)
       (should (string-match-p "My awesome tool" (buffer-string)))))))

(ert-deftest clime-test-integration/bundle-rejects-missing-main ()
  "clime bundle --main errors when the main file doesn't exist."
  (clime-test-with-temp-dir
   (let ((clime-make clime-test--clime-make)
         (out (expand-file-name "bundle.el")))
     (clime-test--write-module "app.el" 'myapp "(defvar myapp nil)")
     (let ((result (clime-test--run-script
                    clime-make
                    (list "bundle" "-o" out
                          "--main" (expand-file-name "nonexistent.el")
                          (expand-file-name "app.el")))))
       (should (= 2 (car result)))
       (should (string-match-p "does not exist" (cdr result)))))))

(ert-deftest clime-test-integration/bundle-rejects-main-with-entry-marker ()
  "clime bundle --main rejects files that contain ;;; Entrypoint: marker."
  (clime-test-with-temp-dir
   (let ((clime-make clime-test--clime-make)
         (out (expand-file-name "bundle.el")))
     (clime-test--write-module "app.el" 'myapp "(defvar myapp nil)")
     (clime-test--write-module-with-entry "bad-main.el" 'myapp
                                          "(require 'myapp)"
                                          "(clime-run-batch myapp)")
     (let ((result (clime-test--run-script
                    clime-make
                    (list "bundle" "-o" out
                          "--main" (expand-file-name "bad-main.el")
                          (expand-file-name "app.el")))))
       (should (= 2 (car result)))
       (should (string-match-p "Entrypoint" (cdr result)))))))

(ert-deftest clime-test-integration/bundle-rejects-missing-source ()
  "clime bundle errors when a source file doesn't exist."
  (let* ((clime-make clime-test--clime-make)
         (result (clime-test--run-script
                  clime-make
                  (list "bundle" "-o" "/tmp/out.el"
                        "/tmp/nonexistent.el"))))
    (should (= 2 (car result)))
    (should (string-match-p "does not exist" (cdr result)))))

(ert-deftest clime-test-integration/bundle-rejects-missing-markers ()
  "clime bundle errors when a source file lacks ;;; Code: markers."
  (clime-test-with-temp-dir
   (let ((clime-make clime-test--clime-make)
         (out (expand-file-name "bundle.el"))
         (bad-file (expand-file-name "bad.el")))
     (with-temp-file bad-file
       (insert "(defvar bad nil)\n"))
     (let ((result (clime-test--run-script
                    clime-make
                    (list "bundle" "-o" out bad-file))))
       (should (= 2 (car result)))
       (should (string-match-p "missing.*Code:" (cdr result)))))))

(ert-deftest clime-test-integration/bundle-creates-output-dir ()
  "clime bundle creates the output directory if it doesn't exist."
  (clime-test-with-temp-dir
   (let ((clime-make clime-test--clime-make)
         (out (expand-file-name "sub/dir/bundle.el")))
     (clime-test--write-module "app.el" 'myapp "(defvar myapp nil)")
     (let ((result (clime-test--run-script
                    clime-make
                    (list "bundle" "-o" out
                          (expand-file-name "app.el")))))
       (should (= 0 (car result))))
     (should (file-exists-p out)))))

;;; ─── Entrypoint Section Markers ─────────────────────────────────────────

(defun clime-test--write-module-with-entry (file-path feature lib-code entry-code)
  "Write an Elisp module with an ;;; Entrypoint: section to FILE-PATH.
FEATURE is the provide symbol, LIB-CODE is the library body,
ENTRY-CODE is the entrypoint body after the Entrypoint marker."
  (with-temp-file file-path
    (insert (format ";;; %s --- test module  -*- lexical-binding: t; -*-\n"
                    (file-name-nondirectory file-path))
            ";;; Code:\n"
            lib-code "\n"
            (format "(provide '%s)\n" feature)
            ";;; Entrypoint:\n"
            entry-code "\n"
            (format ";;; %s ends here\n"
                    (file-name-nondirectory file-path)))))

(ert-deftest clime-test-integration/bundle-strips-entry-section ()
  "clime bundle strips ;;; Entrypoint: section from source files."
  (clime-test-with-temp-dir
   (let ((clime-make clime-test--clime-make)
         (out (expand-file-name "bundle.el")))
     (clime-test--write-module-with-entry "app.el" 'myapp
                                          "(defvar myapp nil)"
                                          "(clime-run-batch myapp)")
     (let ((result (clime-test--run-script
                    clime-make
                    (list "bundle" "-o" out
                          (expand-file-name "app.el")))))
       (should (= 0 (car result))))
     (with-temp-buffer
       (insert-file-contents out)
       (let ((content (buffer-string)))
         ;; Library code present
         (should (string-match-p "defvar myapp" content))
         ;; Entrypoint code stripped
         (should-not (string-match-p "clime-run-batch" content)))))))

;;; ─── Example App ────────────────────────────────────────────────────────

(ert-deftest clime-test-integration/pkm-example ()
  "The pkm example app runs end-to-end."
  (let* ((pkm clime-test--pkm)
         (result (clime-test--run-script pkm '("install" "foo" "--tag" "dev"))))
    (should (= 0 (car result)))
    (should (string-match-p "Installing foo" (cdr result)))
    (should (string-match-p "tags=dev" (cdr result)))))

(ert-deftest clime-test-integration/pkm-invalid-sort-choice ()
  "pkm list --sort with invalid choice reports a usage error."
  (let* ((pkm clime-test--pkm)
         (result (clime-test--run-script pkm '("list" "--sort" "invalid"))))
    (should (= 2 (car result)))
    (should (string-match-p "Invalid value" (cdr result)))))

(ert-deftest clime-test-integration/pkm-mutex-table-csv ()
  "pkm list --table --csv reports mutual exclusion error."
  (let* ((pkm clime-test--pkm)
         (result (clime-test--run-script pkm '("list" "--table" "--csv"))))
    (should (= 2 (car result)))
    (should (string-match-p "mutually exclusive\\|cannot be used together\\|only one"
                            (cdr result)))))

(defun clime-test-integration--pkm-env (&rest pairs)
  "Return `process-environment' without PKM_* vars, plus PAIRS (\"K=V\")."
  (append pairs
          (cl-remove-if (lambda (e) (string-prefix-p "PKM_" e))
                        process-environment)))

(ert-deftest clime-test-integration/pkm-runner-env-is-prefixed-suffix ()
  "The pkm example's --runner reads PKM_RUNNER, as its epilog says.
String :env stays a suffix under :env-prefix; the example declares RUNNER."
  (load (expand-file-name "examples/pkm.el" clime-test--project-root) nil t)
  (let ((runner (lambda (env)
                  (let ((process-environment
                         (apply #'clime-test-integration--pkm-env env)))
                    (plist-get (clime-parse-result-params
                                (clime-parse pkm '("run" "build")))
                               'runner)))))
    (should (equal (funcall runner '("PKM_RUNNER=zsh")) "zsh"))
    (should-not (funcall runner '("PKM_PKM_RUNNER=node"))))
  (let* ((process-environment (clime-test-integration--pkm-env))
         (help (with-output-to-string (clime-run pkm '("run" "--help"))))
         (skill (progn (require 'clime-skill)
                       (clime-skill-render
                        (clime-skill-manifest pkm :command "pkm")))))
    (should (string-search "[$PKM_RUNNER]" help))
    (should (string-search "env: $PKM_RUNNER" skill))
    (should-not (string-search "PKM_PKM_RUNNER" help))
    (should-not (string-search "PKM_PKM_RUNNER" skill))))

(ert-deftest clime-test-integration/pkm-missing-required-arg ()
  "pkm install without package name reports a usage error."
  (let* ((pkm clime-test--pkm)
         (result (clime-test--run-script pkm '("install"))))
    (should (= 2 (car result)))
    (should (string-match-p "required\\|missing" (cdr result)))))

(ert-deftest clime-test-integration/pkm-valid-sort-choice ()
  "pkm list --sort date succeeds."
  (let* ((pkm clime-test--pkm)
         (result (clime-test--run-script pkm '("list" "--sort" "date"))))
    (should (= 0 (car result)))
    (should (string-match-p "sort=date" (cdr result)))))

(ert-deftest clime-test-integration/pkm-negatable-color ()
  "pkm list --no-color reports color=off."
  (let* ((pkm clime-test--pkm)
         (result (clime-test--run-script pkm '("list" "--no-color"))))
    (should (= 0 (car result)))
    (should (string-match-p "color=nil" (cdr result)))))

;;; ─── Client Wrapper (init --client) ─────────────────────────────────────

(defun clime-test--write-client-app-source (file-path)
  "Write a minimal clime app to FILE-PATH suitable for emacsclient mode."
  (with-temp-file file-path
    (insert ";;; test-client.el --- test  -*- lexical-binding: t; -*-\n"
            ";;; Code:\n"
            "(require 'clime)\n"
            "(clime-app test-client :version \"1.0.0\" :help \"Test client app.\"\n"
            "  (clime-command hello :help \"Say hello\"\n"
            "    (clime-arg name :help \"Name\")\n"
            "    (clime-handler (ctx)\n"
            "      (clime-let ctx (name)\n"
            "        (clime-out `((greeting . ,(format \"Hello, %s!\" name)))\n"
            "                   :text (format \"Hello, %s!\" name))\n"
            "        nil))))\n"
            "(provide 'test-client)\n"
            ";;; Entrypoint:\n"
            "(when (clime-main-script-p 'test-client)\n"
            "  (clime-run-batch test-client))\n"
            ";;; test-client.el ends here\n")))

(ert-deftest clime-test-integration/init-client-generates-wrapper ()
  "init --client --output generates a bash wrapper, not a shebang."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-client.el"))
          (out-file (expand-file-name "test-client")))
     (clime-test--write-client-app-source app-file)
     (let ((result (clime-test--run-script
                    clime-make
                    (list "init" "--client" "-o" out-file app-file))))
       (should (= 0 (car result)))
       (should (string-match-p "emacsclient wrapper" (cdr result))))
     ;; Output is a bash script, not an elisp file
     (with-temp-buffer
       (insert-file-contents out-file)
       (should (string-prefix-p "#!/usr/bin/env bash" (buffer-string))))
     ;; Output is executable
     (should (file-executable-p out-file)))))

(ert-deftest clime-test-integration/init-client-wrapper-structure ()
  "init --client wrapper has required IPC protocol elements."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-client.el"))
          (out-file (expand-file-name "test-client")))
     (clime-test--write-client-app-source app-file)
     (clime-test--run-script
      clime-make (list "init" "--client" "-o" out-file app-file))
     (with-temp-buffer
       (insert-file-contents out-file)
       (let ((content (buffer-string)))
         ;; Temp dir + cleanup
         (should (string-match-p "mktemp -d" content))
         (should (string-match-p "trap.*rm -rf" content))
         ;; Null-delimited argv
         (should (string-match-p "printf.*\\\\0" content))
         ;; Connection flag parsing
         (should (string-match-p "--socket-name" content))
         (should (string-match-p "--server-file" content))
         ;; Env fallback
         (should (string-match-p "EMACS_SOCKET_NAME" content))
         (should (string-match-p "EMACS_SERVER_FILE" content))
         ;; Bootstrap: adds load-path and requires clime-run
         (should (string-match-p "add-to-list.*load-path" content))
         (should (string-match-p "require.*clime-run" content))
         ;; App symbol in dispatch
         (should (string-match-p "clime-run-client 'test-client" content))
         ;; IPC file reading
         (should (string-match-p "\\$DIR/out" content))
         (should (string-match-p "\\$DIR/err" content))
         (should (string-match-p "\\$DIR/exit" content)))))))

(ert-deftest clime-test-integration/init-client-output-note ()
  "init --client --output reports the target file path."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-client.el"))
          (out-file (expand-file-name "test-client-bin")))
     (clime-test--write-client-app-source app-file)
     (let ((result (clime-test--run-script
                    clime-make
                    (list "init" "--client" "-o" out-file app-file))))
       (should (= 0 (car result)))
       (should (string-match-p "output:" (cdr result)))))))

(ert-deftest clime-test-integration/init-client-requires-output ()
  "init --client without --output is a usage error."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-client.el")))
     (clime-test--write-client-app-source app-file)
     (let ((result (clime-test--run-script
                    clime-make (list "init" "--client" app-file))))
       (should (= 2 (car result)))
       (should (string-match-p "requires\\|output" (cdr result)))))))

(ert-deftest clime-test-integration/init-client-source-loadable ()
  "Source file pointed to by --client wrapper is loadable by Emacs.
Catches paren imbalance and read syntax errors that would surface
at runtime when clime-run-client loads the app."
  (clime-test-with-temp-dir
   (let* ((app-file (expand-file-name "test-client.el")))
     (clime-test--write-client-app-source app-file)
     ;; Emacs can parse the file without errors
     (let* ((buf (generate-new-buffer " *clime-test-load*"))
            (exit-code
             (call-process "emacs" nil buf nil
                           "--batch" "-Q"
                           "-L" clime-test--project-root
                           "--eval" (format "(load %S nil t)" app-file)))
            (output (with-current-buffer buf
                      (string-trim (buffer-string)))))
       (kill-buffer buf)
       (should (= 0 exit-code))
       (should-not (string-match-p "Invalid read syntax" output))))))

(ert-deftest clime-test-integration/init-client-shebanged-source-loadable ()
  "A shebanged source file is loadable via standard (load ...).
The polyglot shebang uses `\":\"' which is valid Elisp (a string no-op),
so (load ...) handles it correctly.  This verifies that clime-run-client
can load app files that also have a batch shebang from `make init'."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-client.el")))
     (clime-test--write-client-app-source app-file)
     ;; Add a batch shebang (simulates `make init` running on the file)
     (clime-test--run-script clime-make (list "init" app-file))
     ;; Verify shebang was added
     (with-temp-buffer
       (insert-file-contents app-file)
       (should (string-prefix-p "#!/bin/sh" (buffer-string))))
     ;; Standard (load ...) should still work
     (let* ((buf (generate-new-buffer " *clime-test-load*"))
            (exit-code
             (call-process "emacs" nil buf nil
                           "--batch" "-Q"
                           "-L" clime-test--project-root
                           "--eval" (format "(load %S nil t)" app-file)))
            (output (with-current-buffer buf
                      (string-trim (buffer-string)))))
       (kill-buffer buf)
       (should (= 0 exit-code))
       (should-not (string-match-p "Invalid read syntax" output))))))

(ert-deftest clime-test-integration/init-client-no-overwrite ()
  "init --client refuses to overwrite an existing wrapper without --force."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "test-client.el"))
          (out-file (expand-file-name "test-client")))
     (clime-test--write-client-app-source app-file)
     ;; First run
     (clime-test--run-script
      clime-make (list "init" "--client" "-o" out-file app-file))
     ;; Second run should fail
     (let ((result (clime-test--run-script
                    clime-make
                    (list "init" "--client" "-o" out-file app-file))))
       (should (= 2 (car result)))
       (should (string-match-p "already exists\\|--force" (cdr result))))
     ;; With --force should succeed
     (let ((result (clime-test--run-script
                    clime-make
                    (list "init" "--client" "--force" "-o" out-file app-file))))
       (should (= 0 (car result)))))))

(ert-deftest clime-test-integration/init-client-detects-app-symbol ()
  "init --client errors when source has no clime-app form."
  (clime-test-with-temp-dir
   (let* ((clime-make clime-test--clime-make)
          (app-file (expand-file-name "plain.el"))
          (out-file (expand-file-name "plain")))
     (with-temp-file app-file
       (insert ";;; plain.el --- test  -*- lexical-binding: t; -*-\n"
               ";;; Code:\n"
               "(message \"hello\")\n"
               "(provide 'plain)\n"
               ";;; plain.el ends here\n"))
     (let ((result (clime-test--run-script
                    clime-make
                    (list "init" "--client" "-o" out-file app-file))))
       (should (/= 0 (car result)))
       (should (string-match-p "clime-app" (cdr result)))))))

;;; ─── Greeter Example ────────────────────────────────────────────────────

(ert-deftest clime-test-integration/greeter-parens-balanced ()
  "examples/greeter.el has balanced parentheses.
Catches the extra-paren bug that caused Invalid read syntax at runtime."
  (let ((greeter clime-test--greeter))
    (with-temp-buffer
      (insert-file-contents greeter)
      (emacs-lisp-mode)
      (should (condition-case nil
                  (progn (check-parens) t)
                (error nil))))))

(ert-deftest clime-test-integration/greeter-loadable ()
  "examples/greeter.el loads without errors in a fresh Emacs."
  (let* ((greeter clime-test--greeter)
         (buf (generate-new-buffer " *clime-test-greeter*"))
         (exit-code
          (call-process "emacs" nil buf nil
                        "--batch" "-Q"
                        "-L" clime-test--project-root
                        "--eval" (format "(load %S nil t)" greeter)))
         (output (with-current-buffer buf
                   (string-trim (buffer-string)))))
    (kill-buffer buf)
    (should (= 0 exit-code))
    (should-not (string-match-p "Invalid read syntax\\|Symbol.* void" output))))

(ert-deftest clime-test-integration/greeter-batch-hello ()
  "examples/greeter.el runs hello command in batch mode."
  (let* ((greeter clime-test--greeter))
    (skip-unless (file-executable-p greeter))
    (let ((result (clime-test--run-script greeter '("hello" "World"))))
      (should (= 0 (car result)))
      (should (equal "Hello, World!" (cdr result))))))

(ert-deftest clime-test-integration/greeter-batch-hello-shout ()
  "examples/greeter.el hello --shout uppercases output."
  (let* ((greeter clime-test--greeter))
    (skip-unless (file-executable-p greeter))
    (let ((result (clime-test--run-script greeter '("hello" "World" "--shout"))))
      (should (= 0 (car result)))
      (should (equal "HELLO, WORLD!" (cdr result))))))

(ert-deftest clime-test-integration/greeter-batch-hello-json ()
  "examples/greeter.el hello --json outputs JSON."
  (let* ((greeter clime-test--greeter))
    (skip-unless (file-executable-p greeter))
    (let ((result (clime-test--run-script greeter '("--json" "hello" "World"))))
      (should (= 0 (car result)))
      (should (string-match-p "\"greeting\"" (cdr result)))
      (should (string-match-p "Hello, World!" (cdr result))))))

(ert-deftest clime-test-integration/greeter-batch-fortune ()
  "examples/greeter.el fortune returns a non-empty string."
  (let* ((greeter clime-test--greeter))
    (skip-unless (file-executable-p greeter))
    (let ((result (clime-test--run-script greeter '("fortune"))))
      (should (= 0 (car result)))
      (should (> (length (cdr result)) 0)))))

(ert-deftest clime-test-integration/greeter-batch-help ()
  "examples/greeter.el --help shows available commands."
  (let* ((greeter clime-test--greeter))
    (skip-unless (file-executable-p greeter))
    (let ((result (clime-test--run-script greeter '("--help"))))
      (should (= 0 (car result)))
      (should (string-match-p "hello" (cdr result)))
      (should (string-match-p "fortune" (cdr result)))
      (should (string-match-p "buffers" (cdr result))))))

;;; ─── Pre-load eval injection (clime-ypv8) ──────────────────────────────

;; A generic pre-load `--eval' injection slot in the shebang, plus the
;; built-in `--no-jit' flag.  Evals are emitted after `-Q' and before the
;; `-L' load paths / lexical-load eval loop, so they run before the app's
;; first source load/compile.  Handler-level tests parse the real flags and
;; inspect the written shebang (no built bin required).

(defun clime-test--make-shebang-line2 (file)
  "Return line 2 (the launcher line) of FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (forward-line 1)
    (buffer-substring (point) (line-end-position))))

(defun clime-test--run-make (argv)
  "Parse ARGV against the clime-make app and return the parsed context."
  (clime--build-context clime-make (clime-parse clime-make argv)))

;; ── make-shebang generator: default / ordering / escaping ──

(ert-deftest clime-test-integration/preeval-default-byte-identical ()
  "With no pre-evals, make-shebang output is byte-identical to today."
  (should (equal (clime-make--make-shebang nil "" nil)
                 (clime-make--make-shebang nil "" nil nil)))
  ;; And carries no injected setq form.
  (should-not (string-search "native-comp-jit-compilation"
                             (clime-make--make-shebang nil "-L /x" nil))))

(ert-deftest clime-test-integration/preeval-injected-after-Q-before-load ()
  "A pre-eval form is emitted after -Q and before -L/load evals."
  (let ((sb (clime-make--make-shebang nil "-L /tmp/x" nil '("(setq aaa 1)"))))
    (should (string-search "--eval \"(setq aaa 1)\"" sb))
    ;; ordering: injected eval < load path < lexical-load loop
    (let ((i-eval (string-search "(setq aaa 1)" sb))
          (i-path (string-search "-L /tmp/x" sb))
          (i-load (string-search "with-temp-buffer" sb)))
      (should (and i-eval i-path i-load))
      (should (< (string-search "-Q" sb) i-eval))
      (should (< i-eval i-path))
      (should (< i-path i-load)))))

(ert-deftest clime-test-integration/preeval-preserves-order ()
  "Multiple pre-eval forms are emitted in the order given."
  (let ((sb (clime-make--make-shebang nil "" nil '("(aaa)" "(bbb)"))))
    (should (< (string-search "(aaa)" sb) (string-search "(bbb)" sb)))))

(ert-deftest clime-test-integration/preeval-shell-escapes ()
  "Pre-eval forms are shell-escaped for the double-quoted --eval context."
  (let ((sb (clime-make--make-shebang
             nil "" nil '("(message \"hi $USER `id` \\\\\")"))))
    ;; inner double-quotes escaped as \"
    (should (string-search "\\\"hi" sb))
    ;; dollar escaped as \$, backtick as \`
    (should (string-search "\\$USER" sb))
    (should (string-search "\\`id\\`" sb))))

(ert-deftest clime-test-integration/no-jit-eval-constant ()
  "The built-in no-jit form disables native-comp JIT."
  (should (equal clime-make--no-jit-eval
                 "(setq native-comp-jit-compilation nil)")))

;; ── init handler: --no-jit / --eval flags ──

(ert-deftest clime-test-integration/init-no-jit-injects-eval ()
  "init --no-jit injects the native-comp disable form, and the file runs."
  (clime-test-with-temp-dir
   (let ((app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     (clime-make--init-handler
      (clime-test--run-make (list "init" "--no-jit" app-file)))
     (let ((line2 (clime-test--make-shebang-line2 app-file)))
       (should (string-search "native-comp-jit-compilation nil" line2))
       ;; injected before the lexical-load loop
       (should (< (string-search "native-comp-jit-compilation" line2)
                  (string-search "with-temp-buffer" line2))))
     ;; the generated script still loads and runs
     (let ((result (clime-test--run-script app-file '("hello" "world"))))
       (should (= 0 (car result)))
       (should (equal "Hello, world!" (cdr result)))))))

(ert-deftest clime-test-integration/init-eval-injects-form ()
  "init --eval injects an arbitrary form, and the file still runs."
  (clime-test-with-temp-dir
   (let ((app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     (clime-make--init-handler
      (clime-test--run-make
       (list "init" "--eval" "(setq clime-marker 99)" app-file)))
     (should (string-search "(setq clime-marker 99)"
                            (clime-test--make-shebang-line2 app-file)))
     (let ((result (clime-test--run-script app-file '("hello" "world"))))
       (should (= 0 (car result)))
       (should (equal "Hello, world!" (cdr result)))))))

(ert-deftest clime-test-integration/init-no-jit-precedes-eval ()
  "When both are given, the no-jit form precedes the --eval form."
  (clime-test-with-temp-dir
   (let ((app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     (clime-make--init-handler
      (clime-test--run-make
       (list "init" "--no-jit" "--eval" "(setq zzz 1)" app-file)))
     (let ((line2 (clime-test--make-shebang-line2 app-file)))
       (should (< (string-search "native-comp-jit-compilation" line2)
                  (string-search "(setq zzz 1)" line2)))))))

(ert-deftest clime-test-integration/init-default-has-no-preeval ()
  "Default init (no flags) injects no pre-eval form."
  (clime-test-with-temp-dir
   (let ((app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     (clime-make--init-handler
      (clime-test--run-make (list "init" app-file)))
     (should-not (string-search "native-comp-jit-compilation"
                                (clime-test--make-shebang-line2 app-file))))))

(ert-deftest clime-test-integration/init-eval-rejects-malformed ()
  "init --eval errors on an unreadable elisp form."
  (clime-test-with-temp-dir
   (let ((app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     (should-error
      (clime-make--init-handler
       (clime-test--run-make (list "init" "--eval" "(setq foo" app-file)))
      :type 'clime-usage-error))))

;; ── update (re-init) and strip round-trip with injected evals ──

(ert-deftest clime-test-integration/update-rebuilds-evals-from-flags ()
  "Re-running init rebuilds evals from passed flags; old evals dropped."
  (clime-test-with-temp-dir
   (let ((app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     ;; first: with --no-jit
     (clime-make--init-handler
      (clime-test--run-make (list "init" "--no-jit" app-file)))
     (should (string-search "native-comp-jit-compilation"
                            (clime-test--make-shebang-line2 app-file)))
     ;; update: without --no-jit → form removed, action is "updated"
     (let ((res (clime-make--init-handler
                 (clime-test--run-make (list "init" app-file)))))
       (should (string-match-p "updated" res)))
     (should-not (string-search "native-comp-jit-compilation"
                                (clime-test--make-shebang-line2 app-file))))))

(ert-deftest clime-test-integration/strip-removes-shebang-with-evals ()
  "strip removes a shebang that carries injected evals, leaving source intact."
  (clime-test-with-temp-dir
   (let ((app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     (clime-make--init-handler
      (clime-test--run-make
       (list "init" "--no-jit" "--eval" "(setq qqq 1)" app-file)))
     (should (clime-make--clime-shebang-p app-file))
     (clime-make--strip-handler
      (clime-test--run-make (list "strip" app-file)))
     (should-not (clime-make--clime-shebang-p app-file))
     ;; source body preserved
     (with-temp-buffer
       (insert-file-contents app-file)
       (should (string-search "(clime-app test-app" (buffer-string)))
       (should-not (string-search "native-comp-jit-compilation"
                                  (buffer-string)))))))

(ert-deftest clime-test-integration/long-eval-still-detected ()
  "A long --eval form pushes the tag past the old 512-byte cap, yet tag
detection and version parsing still succeed (regression guard for the
full-file read in the shebang helpers)."
  (clime-test-with-temp-dir
   (let ((app-file (expand-file-name "test-app.el"))
         ;; A form well over 512 bytes so the trailing clime-sh!:vN tag
         ;; lands far past any fixed prefix.
         (long-form (format "(setq clime-pad '(%s))"
                            (mapconcat #'number-to-string
                                       (number-sequence 1 300) " "))))
     (clime-test--write-app-source app-file)
     (clime-make--init-handler
      (clime-test--run-make (list "init" "--eval" long-form app-file)))
     (should (> (length (clime-test--make-shebang-line2 app-file)) 512))
     (should (clime-make--clime-shebang-p app-file))
     ;; This writer emits the current format (v3 adds launcher timeout),
     ;; rather than a fixed legacy header fixture.
     (should (= (string-to-number clime-make--shebang-version)
                (clime-make--shebang-file-version app-file)))
     ;; round-trips: re-init updates it, strip removes it
     (should (string-match-p
              "updated"
              (clime-make--init-handler
               (clime-test--run-make (list "init" app-file)))))
     (clime-make--strip-handler
      (clime-test--run-make (list "strip" app-file)))
     (should-not (clime-make--clime-shebang-p app-file)))))

(ert-deftest clime-test-integration/eval-rejects-newline ()
  "A multi-line --eval form is rejected: an embedded newline would split
the two-line launcher and orphan the tag.  Rejection happens before the
file is written, leaving any prior shebang intact."
  (clime-test-with-temp-dir
   (let ((app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     ;; LF and CR are both rejected (read() treats them as whitespace, so
     ;; this would otherwise sneak past validation).
     (should-error
      (clime-make--init-handler
       (clime-test--run-make
        (list "init" "--eval" "(progn\n(setq a 1))" app-file)))
      :type 'clime-usage-error)
     (should-error
      (clime-make--init-handler
       (clime-test--run-make
        (list "init" "--eval" "(progn\r(setq a 1))" app-file)))
      :type 'clime-usage-error)
     ;; Rejected before writing: file still has no shebang.
     (should-not (clime-make--clime-shebang-p app-file)))))

(ert-deftest clime-test-integration/eval-newline-reject-preserves-shebang ()
  "Rejecting a newline --eval on re-init leaves the existing shebang (and
its tag) detectable, updatable, and strippable — the launcher is never
left in a split/corrupt state."
  (clime-test-with-temp-dir
   (let ((app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     ;; valid single-line init first
     (clime-make--init-handler
      (clime-test--run-make (list "init" "--no-jit" app-file)))
     (should (clime-make--clime-shebang-p app-file))
     ;; a bad multi-line re-init is rejected and does not touch the file
     (should-error
      (clime-make--init-handler
       (clime-test--run-make
        (list "init" "--eval" "(a)\n(b)" app-file)))
      :type 'clime-usage-error)
     ;; tag still detected at the right version; update + strip still work
     (should (clime-make--clime-shebang-p app-file))
     (should (= (string-to-number clime-make--shebang-version)
                (clime-make--shebang-file-version app-file)))
     (should (string-match-p
              "updated"
              (clime-make--init-handler
               (clime-test--run-make (list "init" app-file)))))
     (clime-make--strip-handler
      (clime-test--run-make (list "strip" app-file)))
     (should-not (clime-make--clime-shebang-p app-file)))))

(ert-deftest clime-test-integration/quickstart-accepts-eval-and-no-jit ()
  "quickstart's own option list accepts --no-jit and --eval and forwards
them to init: both forms land in line 2 (no-jit first, after -Q, before the
lexical-load loop) and the generated script still runs."
  (clime-test-with-temp-dir
   (let ((app-file (expand-file-name "test-app.el")))
     (clime-test--write-app-source app-file)
     (clime-make--quickstart-handler
      (clime-test--run-make
       (list "quickstart" "--no-jit" "--eval" "(setq qs-marker 7)" app-file)))
     (let ((line2 (clime-test--make-shebang-line2 app-file)))
       (should (string-search "native-comp-jit-compilation nil" line2))
       (should (string-search "(setq qs-marker 7)" line2))
       ;; no-jit precedes the user form, both precede the load loop
       (should (< (string-search "native-comp-jit-compilation" line2)
                  (string-search "(setq qs-marker 7)" line2)))
       (should (< (string-search "(setq qs-marker 7)" line2)
                  (string-search "with-temp-buffer" line2))))
     (let ((result (clime-test--run-script app-file '("hello" "world"))))
       (should (= 0 (car result)))
       (should (equal "Hello, world!" (cdr result)))))))

(provide 'clime-integration-tests)
;;; clime-integration-tests.el ends here
