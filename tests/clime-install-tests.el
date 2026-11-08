;;; clime-install-tests.el --- Shared prefix-installer controls -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This file is not part of GNU Emacs.

;;; Commentary:

;; These controls drive the real shared include and helper from a disposable
;; application tree.  They deliberately use the normal Emacs binary and the
;; generated launcher: copying installer logic into a fixture would not test
;; the publication boundary.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)

(defconst clime-test-install--source-root
  (file-name-as-directory
   (expand-file-name ".." (file-name-directory
                            (or load-file-name buffer-file-name))))
  "Clime source root used to copy the shared installer into fixtures.")

(defun clime-test-install--path (root &rest parts)
  "Return ROOT joined with relative PARTS."
  (let ((path root))
    (dolist (part parts path)
      (setq path (expand-file-name part path)))))

(defun clime-test-install--write (file content &optional mode)
  "Write CONTENT to FILE, creating parents and optionally setting MODE."
  (make-directory (file-name-directory file) t)
  (with-temp-file file (insert content))
  (when mode (set-file-modes file mode)))

(defun clime-test-install--emacs ()
  "Return the absolute Emacs executable running this test."
  (expand-file-name invocation-name invocation-directory))

(defun clime-test-install--run (program args environment directory)
  "Run PROGRAM with ARGS under ENVIRONMENT in DIRECTORY.
Return a plist containing :exit and combined :output."
  (let ((process-environment environment)
        (default-directory directory)
        (buffer (generate-new-buffer " *clime-install-test*")))
    (unwind-protect
        (let ((status (apply #'process-file program nil buffer nil args)))
          (list :exit status
                :output (with-current-buffer buffer (buffer-string))))
      (kill-buffer buffer))))

(defun clime-test-install--environment (ctx &optional extra)
  "Return an isolated environment for fixture CTX plus EXTRA assignments."
  (let ((drop '("HOME" "TMPDIR" "PATH" "EMACSLOADPATH" "MAKEFLAGS" "MFLAGS"
                "MAKELEVEL" "MAKEOVERRIDES" "XDG_CONFIG_HOME" "XDG_CACHE_HOME"
                "XDG_DATA_HOME" "XDG_STATE_HOME" "CLIME_MAIN_APP")))
    (append extra
            (list (concat "HOME=" (plist-get ctx :home))
                  (concat "TMPDIR=" (plist-get ctx :tmp))
                  (concat "PATH=" (mapconcat #'identity
                                               (list (plist-get ctx :emacs-bin)
                                                     "/usr/bin" "/bin" "/usr/sbin" "/sbin")
                                               ":")))
            (cl-remove-if
             (lambda (item)
               (cl-some (lambda (name) (string-prefix-p (concat name "=") item)) drop))
             process-environment))))

(defvar clime-test-install--make-program nil
  "Make executable used by the shared installer controls.")

(defun clime-test-install--make (ctx goal &optional extra)
  "Run fixture make GOAL with isolated environment and EXTRA assignments."
  (clime-test-install--run
   (or clime-test-install--make-program
       (getenv "CLIME_TEST_MAKE")
       (executable-find "make")
       (ert-fail "make unavailable"))
   (append (list "-C" (plist-get ctx :build))
           (and goal (list goal))
           (list (concat "PREFIX=" (plist-get ctx :prefix))
                 (concat "EMACS=" (plist-get ctx :emacs))))
   (clime-test-install--environment ctx extra)
   (plist-get ctx :outside)))

(defun clime-test-install--fixture ()
  "Create an owned application fixture and return its context plist."
  (let* ((root (make-temp-file "clime-install-" t))
         (build (clime-test-install--path root "build"))
         (prefix (clime-test-install--path root "prefix with spaces"))
         (emacs (clime-test-install--emacs))
         (emacs-bin (clime-test-install--path root "emacs-bin"))
         (home (clime-test-install--path root "home"))
         (tmp (clime-test-install--path root "tmp"))
         (outside (clime-test-install--path root "outside")))
    (dolist (dir (list build emacs-bin home tmp outside)) (make-directory dir t))
    (make-symbolic-link emacs (clime-test-install--path emacs-bin "emacs"))
     (clime-test-install--write
     (clime-test-install--path build "fixture.el")
     "(require 'fixture-dependency)\n(require 'fixture-nested)\n(defun fixture-entry ()\n  (when (getenv \"CLIME_INSTALL_REQUIRE_AMBIENT\") (require 'ambient))\n  (let ((record (getenv \"CLIME_INSTALL_RECORD\"))\n        (history (getenv \"CLIME_INSTALL_HISTORY\")))\n    (when (and record (file-exists-p record))\n      (error \"fixture entry called twice\"))\n    (when record (with-temp-file record (insert \"one\\n\")))\n    (when history\n      (with-temp-file history\n        (prin1 (mapcar #'car load-history) (current-buffer))))\n    (princ (format \"fixture smoke %s %s\\n\" fixture-dependency fixture-nested))))\n(when (and noninteractive (equal (getenv \"CLIME_MAIN_APP\") \"fixture\"))\n  (fixture-entry))\n(provide 'fixture)\n")
    (clime-test-install--write
     (clime-test-install--path build "lib" "fixture-dependency.el")
     "(defconst fixture-dependency \"dependency\")\n(provide 'fixture-dependency)\n")
    (clime-test-install--write
     (clime-test-install--path build "lib" "nested" "fixture-nested.el")
     "(defconst fixture-nested \"nested\")\n(provide 'fixture-nested)\n")
    ;; These source-tree entries must never enter the runtime closure.
    (clime-test-install--write
     (clime-test-install--path build "lib" ".git") "gitdir: nowhere\n")
    (clime-test-install--write
     (clime-test-install--path build "lib" "tests" "uncompilable.el")
     "(this source must never be compiled\n")
    (clime-test-install--write (clime-test-install--path build "NOTICE") "fixture notice\n")
    (clime-test-install--write
     (clime-test-install--path build "Makefile")
     (format "CLIME_INSTALL_ROOT := %s\nAPP := fixture\nENTRY := fixture.el\nFEATURE := fixture\nENTRY_FUNCTION := fixture-entry\nMODULES := fixture.el lib/fixture-dependency.el lib/nested/fixture-nested.el\nLIB_DIRS := lib lib/nested\nRESOURCES := NOTICE\nINSTALL_SMOKE := smoke\ninclude $(CLIME_INSTALL_ROOT)/mk/install.mk\n\nfixture-default:\n\t@printf 'fixture-default\\n'\n"
             (directory-file-name clime-test-install--source-root)))
    (list :root root :build build :prefix prefix
          :runtime (clime-test-install--path prefix "share" "fixture")
          :launcher (clime-test-install--path prefix "bin" "fixture")
          :emacs emacs :emacs-bin emacs-bin :home home :tmp tmp :outside outside)))

(defmacro clime-test-install-with-fixture (ctx &rest body)
  "Bind CTX to a disposable fixture and execute BODY."
  (declare (indent 1) (debug t))
  `(let ((,ctx (clime-test-install--fixture)))
     (unwind-protect
         (progn ,@body)
       (delete-directory (plist-get ,ctx :root) t))))

(defun clime-test-install--text (file)
  "Return FILE contents as text."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(defun clime-test-install--manifest-files (ctx)
  "Return declared runtime files recorded in CTX's install manifest."
  (let ((manifest (clime-test-install--path (plist-get ctx :runtime)
                                            ".clime-install-manifest")))
    (with-temp-buffer
      (insert-file-contents manifest)
      (sort (cl-loop for line in (split-string (buffer-string) "\n" t)
                     when (string-prefix-p "file=" line)
                     collect (substring line (length "file=")))
            #'string<))))

(defun clime-test-install--runtime-inventory (ctx)
  "Return the published file and link inventory for CTX, relative to runtime."
  (let ((default-directory (plist-get ctx :runtime)))
    (with-temp-buffer
      (should (zerop (process-file "find" nil t nil "." "(" "-type" "f"
                                    "-o" "-type" "l" ")" "-print")))
      (sort (cl-loop for line in (split-string (buffer-string) "\n" t)
                     for relative = (string-remove-prefix "./" line)
                     unless (equal relative ".clime-install-manifest")
                     collect relative)
            #'string<))))

(defun clime-test-install--launcher-lisp-directory (ctx)
  "Return the selected launcher Emacs's canonical lisp directory for CTX."
  (let ((result (clime-test-install--run
                 (plist-get ctx :emacs)
                 '("--batch" "-Q" "--eval" "(princ (file-truename lisp-directory))")
                 (clime-test-install--environment ctx)
                 (plist-get ctx :outside))))
    (should (zerop (plist-get result :exit)))
    (string-trim (plist-get result :output))))

(defun clime-test-install--history-files (file)
  "Read the serialized `load-history' path list from FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (cl-remove-if-not #'stringp (read (current-buffer)))))

(defun clime-test-install--path-within-p (path directory)
  "Return non-nil when PATH is canonically within DIRECTORY."
  (and (file-name-absolute-p path)
       (file-exists-p path)
       (file-in-directory-p (file-truename path)
                            (file-name-as-directory (file-truename directory)))))

(ert-deftest clime-test-install/owned-prefix-isolated-entry-and-closure ()
  "Publish only the declared closure and run the installed entry exactly once."
  (clime-test-install-with-fixture ctx
    (let* ((root (plist-get ctx :root))
           (record (clime-test-install--path root "entry"))
           (history (clime-test-install--path root "history"))
           (result (clime-test-install--make
                    ctx "install" (list (concat "CLIME_INSTALL_RECORD=" record)
                                         "CLIME_MAIN_APP=fixture"))))
      (ert-info ((plist-get result :output))
        (should (zerop (plist-get result :exit))))
      (should (file-symlink-p (plist-get ctx :launcher)))
      (dolist (file '("fixture.elc" "lib/fixture-dependency.elc"
                      "lib/nested/fixture-nested.elc" "NOTICE"))
        (should (file-exists-p (clime-test-install--path (plist-get ctx :runtime) file))))
      (should-not (file-exists-p (clime-test-install--path (plist-get ctx :runtime) "lib/.git")))
      (should-not (file-exists-p (clime-test-install--path
                                  (plist-get ctx :runtime) "lib/tests/uncompilable.el")))
      (should (equal (clime-test-install--runtime-inventory ctx)
                     (clime-test-install--manifest-files ctx)))
      (with-temp-buffer
        (insert-file-contents (plist-get ctx :launcher))
        (should (string-search "CLIME_MAIN_APP=" (buffer-string)))
        (should-not (string-search (plist-get ctx :build) (buffer-string))))
      (should (equal "one\n" (clime-test-install--text record)))
      ;; This is a fresh process whose source checkout no longer exists.
      (delete-file record)
      (rename-file (plist-get ctx :build) (clime-test-install--path root "source unavailable"))
      (let ((smoke (clime-test-install--run
                    (plist-get ctx :launcher) '("smoke")
                    (clime-test-install--environment
                     ctx (list (concat "CLIME_INSTALL_RECORD=" record)
                               (concat "CLIME_INSTALL_HISTORY=" history)))
                    (plist-get ctx :outside))))
        (ert-info ((plist-get smoke :output))
          (should (zerop (plist-get smoke :exit)))
          (should (equal "one\n" (clime-test-install--text record)))
          ;; M1: every loaded path is the owned runtime or this launcher's
          ;; canonical standard library; the fixture source is unavailable.
          (let ((runtime (plist-get ctx :runtime))
                (standard-library (clime-test-install--launcher-lisp-directory ctx))
                (history-files (clime-test-install--history-files history)))
            (let ((fixture-elc (file-truename
                                (clime-test-install--path runtime "fixture.elc"))))
              (should (cl-some (lambda (file)
                                 (equal (file-truename file) fixture-elc))
                               history-files)))
            (dolist (file history-files)
              (should (or (clime-test-install--path-within-p file runtime)
                          (clime-test-install--path-within-p file standard-library))))))))))

(ert-deftest clime-test-install/refuses-ambient-package-load-path ()
  "The launcher must not admit an ambient ELisp package through EMACSLOADPATH."
  (clime-test-install-with-fixture ctx
    (let* ((ambient (clime-test-install--path (plist-get ctx :root) "ambient"))
           (record (clime-test-install--path (plist-get ctx :root) "entry")))
      (make-directory ambient)
      (clime-test-install--write
       (clime-test-install--path ambient "ambient.el") "(provide 'ambient)\n")
      (let ((install (clime-test-install--make
                      ctx "install" (list (concat "CLIME_INSTALL_RECORD=" record)))))
        (should (zerop (plist-get install :exit))))
      ;; The ambient package is available only through the caller.  Requiring
      ;; it must fail, proving the generated launcher drops that load path.
      (delete-file record)
      (let ((result (clime-test-install--run
                     (plist-get ctx :launcher) '("smoke")
                     (clime-test-install--environment
                      ctx (list (concat "EMACSLOADPATH=" ambient)
                                "CLIME_INSTALL_REQUIRE_AMBIENT=1"
                                (concat "CLIME_INSTALL_RECORD=" record)))
                     (plist-get ctx :outside))))
        (ert-info ((plist-get result :output))
          (should-not (zerop (plist-get result :exit)))
          (should-not (file-exists-p record)))))))

(ert-deftest clime-test-install/injected-publish-failure-restores-prior-runtime ()
  "Every publish-phase failure restores earlier runtime bytes and launcher."
  (clime-test-install-with-fixture ctx
    (let ((record (clime-test-install--path (plist-get ctx :root) "entry")))
      (should (zerop (plist-get
                      (clime-test-install--make
                       ctx "install" (list (concat "CLIME_INSTALL_RECORD=" record)))
                      :exit)))
      (let ((runtime-file (clime-test-install--path (plist-get ctx :runtime) "fixture.el"))
            (launcher (plist-get ctx :launcher)))
        (let ((before-runtime (with-temp-buffer (insert-file-contents runtime-file) (buffer-string)))
              (before-link (file-symlink-p launcher)))
          (clime-test-install--write
           (clime-test-install--path (plist-get ctx :build) "fixture.el")
           "(defun fixture-entry () (princ \"new\\n\"))\n(provide 'fixture)\n")
          (dolist (phase '("after-displace" "after-runtime"))
            (let ((result (clime-test-install--make
                           ctx "install"
                           (list (concat "CLIME_INSTALL_FAIL_DURING_PUBLISH=" phase)))))
              (ert-info ((plist-get result :output))
                (should-not (zerop (plist-get result :exit)))
                (should (string-match-p "injected-publish-failure" (plist-get result :output)))
                (should (equal before-runtime
                               (with-temp-buffer (insert-file-contents runtime-file)
                                                 (buffer-string))))
                (should (equal before-link (file-symlink-p launcher)))))))))))

(ert-deftest clime-test-install/refuses-unowned-runtime-before-publication ()
  "An unmarked destination is refused without replacing its bytes."
  (clime-test-install-with-fixture ctx
    (let ((runtime (plist-get ctx :runtime)))
      (make-directory runtime t)
      (clime-test-install--write (clime-test-install--path runtime "precious") "keep\n")
      (let ((result (clime-test-install--make ctx "install")))
        (ert-info ((plist-get result :output))
          (should-not (zerop (plist-get result :exit)))
          (should (string-match-p "unowned-runtime" (plist-get result :output)))
          (should (equal "keep\n" (with-temp-buffer
                                      (insert-file-contents
                                       (clime-test-install--path runtime "precious"))
                                      (buffer-string)))))))))

(ert-deftest clime-test-install/replacement-and-symlinked-prefix-remain-owned ()
  "A canonicalized symlinked prefix supports a real owned replacement."
  (clime-test-install-with-fixture ctx
    (let* ((root (plist-get ctx :root))
           (actual (clime-test-install--path root "actual prefix"))
           (linked (clime-test-install--path root "linked prefix")))
      (make-directory actual)
      (make-symbolic-link actual linked)
      (setq ctx (plist-put ctx :prefix linked))
      (setq ctx (plist-put ctx :runtime (clime-test-install--path linked "share" "fixture")))
      (setq ctx (plist-put ctx :launcher (clime-test-install--path linked "bin" "fixture")))
      (should (zerop (plist-get (clime-test-install--make ctx "install") :exit)))
      (let ((before (clime-test-install--text
                     (clime-test-install--path (plist-get ctx :runtime) "fixture.el"))))
        (clime-test-install--write
         (clime-test-install--path (plist-get ctx :build) "fixture.el")
         "(require 'fixture-dependency)\n(require 'fixture-nested)\n(defun fixture-entry () (princ \"replacement\\n\"))\n(provide 'fixture)\n")
        (let ((replacement (clime-test-install--make ctx "install")))
          (ert-info ((plist-get replacement :output))
            (should (zerop (plist-get replacement :exit))))
        (should-not (equal before (clime-test-install--text
                                   (clime-test-install--path (plist-get ctx :runtime)
                                                             "fixture.el")))))))))

(ert-deftest clime-test-install/uninstall-and-foreign-launcher-refusal ()
  "Uninstall removes only an owned pair and refuses a changed launcher."
  (clime-test-install-with-fixture ctx
    (let ((launcher (plist-get ctx :launcher)))
      (make-directory (file-name-directory launcher) t)
      (clime-test-install--write launcher "foreign\n")
      (let ((foreign (clime-test-install--make ctx "install")))
        (should-not (zerop (plist-get foreign :exit)))
        (should (string-match-p "foreign-launcher" (plist-get foreign :output))))
      (delete-file launcher)
      (should (zerop (plist-get (clime-test-install--make ctx "install") :exit)))
      (should (zerop (plist-get (clime-test-install--make ctx "uninstall") :exit)))
      (should-not (file-exists-p (plist-get ctx :runtime)))
      (should-not (file-exists-p launcher))
      (should (zerop (plist-get (clime-test-install--make ctx "install") :exit)))
      (delete-file launcher)
      (let ((result (clime-test-install--make ctx "uninstall")))
        (should-not (zerop (plist-get result :exit)))
        (should (string-match-p "foreign-launcher" (plist-get result :output)))))))

(ert-deftest clime-test-install/broken-runtime-and-launcher-fail-verification ()
  "Verification refuses a broken launcher and fails a missing runtime entry."
  (clime-test-install-with-fixture ctx
    (should (zerop (plist-get (clime-test-install--make ctx "install") :exit)))
    (delete-file (plist-get ctx :launcher))
    (let ((broken-link (clime-test-install--make ctx "verify-install")))
      (should-not (zerop (plist-get broken-link :exit)))
      (should (string-match-p "foreign-launcher" (plist-get broken-link :output))))
    (should (zerop (plist-get (clime-test-install--make ctx "install") :exit)))
    (delete-file (clime-test-install--path (plist-get ctx :runtime) "fixture.el"))
    (delete-file (clime-test-install--path (plist-get ctx :runtime) "fixture.elc"))
    (should-not (zerop (plist-get (clime-test-install--make ctx "verify-install") :exit)))))

(ert-deftest clime-test-install/default-goal-and-real-home-remain-untouched ()
  "Including the fragment does not select validation or write the real HOME."
  (clime-test-install-with-fixture ctx
    (let* ((real-bin (expand-file-name "bin" (getenv "HOME")))
           (before (and (file-directory-p real-bin) (directory-files real-bin nil nil t)))
           (result (clime-test-install--make ctx nil)))
      (ert-info ((plist-get result :output))
        (should (zerop (plist-get result :exit)))
        (should (string-match-p "fixture-default" (plist-get result :output))))
      (should (equal before (and (file-directory-p real-bin)
                                 (directory-files real-bin nil nil t)))))))

(ert-deftest clime-test-install/include-root-is-fixed-before-later-include ()
  "Later includes cannot redirect the shared install helper.

This uses the public targets, rather than a copied recipe: a recursive
`CLIME_INSTALL_ROOT' follows the last included fixture file and therefore
cannot find the real helper."
  (clime-test-install-with-fixture ctx
    (let* ((build (plist-get ctx :build))
           (makefile (clime-test-install--path build "Makefile"))
           (after (clime-test-install--path build "after.mk"))
           (source (directory-file-name clime-test-install--source-root)))
      (clime-test-install--write after "# Must not affect the installer root.\n")
      (clime-test-install--write
       makefile
       (format "APP := fixture\nENTRY := fixture.el\nFEATURE := fixture\nENTRY_FUNCTION := fixture-entry\nMODULES := fixture.el lib/fixture-dependency.el lib/nested/fixture-nested.el\nLIB_DIRS := lib lib/nested\nRESOURCES := NOTICE\nINSTALL_SMOKE := smoke\ninclude %s/mk/install.mk\ninclude %s\n"
               source after))
      (dolist (goal '("install" "verify-install" "uninstall"))
        (let ((result (clime-test-install--make ctx goal)))
          (ert-info ((format "%s: %s" goal (plist-get result :output)))
            (should (zerop (plist-get result :exit))))))
      ;; The same include must resolve the helper when Make is started from a
      ;; different directory with `-f', not only after a normal `-C' run.
      (let ((result (clime-test-install--run
                     (or clime-test-install--make-program (executable-find "make"))
                     (list "-C" (plist-get ctx :outside) "-f" makefile
                           "clime-install-check")
                     (clime-test-install--environment ctx)
                     (plist-get ctx :outside))))
        (ert-info ((plist-get result :output))
          (should (zerop (plist-get result :exit))))))))

(ert-deftest clime-test-install/compiler-and-generator-disable-native-subr-trampolines ()
  "Only installer-time compilation and generation disable native trampolines."
  (let ((installer (clime-test-install--path clime-test-install--source-root
                                             "tools" "clime-install")))
    (with-temp-buffer
      (insert-file-contents installer)
      (let ((source (buffer-string)))
        ;; Destination compilation disables both triggers.  The launcher sets
        ;; no JIT or trampoline policy; its only native-code setting is
        ;; `load-no-native' (launcher-ignores-user-native-code).
        (should (string-match-p
                 "setq native-comp-jit-compilation nil native-comp-enable-subr-trampolines nil"
                 source))
        ;; Generation has its own process and must not inherit the trigger.
        (let ((guard (string-search
                      "--eval '(setq native-comp-enable-subr-trampolines nil)'"
                      source))
              (load (string-search "-l clime-install-launcher" source)))
          (should guard)
          (should load)
          (should (< guard load))))))
  (clime-test-install-with-fixture ctx
    (let ((install (clime-test-install--make ctx "install")))
      (ert-info ((plist-get install :output))
        (should (zerop (plist-get install :exit))))
    (should-not (string-search
                 "native-comp"
                 (clime-test-install--text (plist-get ctx :launcher)))))))

(ert-deftest clime-test-install/launcher-ignores-user-native-code ()
  "A user eln-cache entry for a runtime library never replaces its bytecode.
An interactive Emacs that loads the installed runtime may native-compile it
into the user's eln-cache in a session the installer does not control (oc-gtv:
a macro from an unrequired feature compiled as a function call).  Batch Emacs
swaps an .elc for a matching .eln whatever `native-comp-jit-compilation' says."
  (skip-unless (and (fboundp 'native-comp-available-p) (native-comp-available-p)))
  (clime-test-install-with-fixture ctx
    (let ((install (clime-test-install--make ctx "install")))
      (ert-info ((plist-get install :output))
        (should (zerop (plist-get install :exit)))))
    (let* ((runtime (plist-get ctx :runtime))
           (installed (clime-test-install--path runtime "lib" "fixture-dependency.el"))
           (poison (clime-test-install--path (plist-get ctx :root) "poison"
                                             "fixture-dependency.el"))
           (cache (file-name-as-directory
                   (clime-test-install--path (plist-get ctx :home) ".emacs.d" "eln-cache")))
           (eln (comp-el-to-eln-filename installed cache))
           (probe "(progn (require 'fixture-dependency) (princ fixture-dependency))"))
      (should (file-exists-p installed))
      (clime-test-install--write
       poison "(defconst fixture-dependency \"native-poison\")\n(provide 'fixture-dependency)\n")
      (make-directory (file-name-directory eln) t)
      (let ((native-comp-eln-load-path (list cache)))
        (native-compile poison eln))
      (should (file-exists-p eln))
      ;; Non-vacuity: a plain batch Emacs with the runtime's load path takes
      ;; the planted .eln, so the launcher result below is not by accident.
      (let ((plain (clime-test-install--run
                    (plist-get ctx :emacs)
                    (list "--batch" "-Q" "-L" runtime
                          "-L" (clime-test-install--path runtime "lib")
                          "--eval" probe)
                    (clime-test-install--environment ctx)
                    (plist-get ctx :outside))))
        (ert-info ((plist-get plain :output))
          (should (zerop (plist-get plain :exit)))
          (should (string-search "native-poison" (plist-get plain :output)))))
      (let ((smoke (clime-test-install--run
                    (plist-get ctx :launcher) '("smoke")
                    (clime-test-install--environment ctx)
                    (plist-get ctx :outside))))
        (ert-info ((plist-get smoke :output))
          (should (zerop (plist-get smoke :exit)))
          (should (string-search "fixture smoke dependency nested"
                                 (plist-get smoke :output)))
          (should-not (string-search "native-poison" (plist-get smoke :output))))))))

(provide 'clime-install-tests)
;;; clime-install-tests.el ends here
