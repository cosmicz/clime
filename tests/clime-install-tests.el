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
  ;; Make accepts environment values for ?= declarations and hook selectors.
  ;; A denylist cannot contain future output paths or unknown parent hooks.
  (append extra
          (list (concat "HOME=" (plist-get ctx :home))
                (concat "TMPDIR=" (plist-get ctx :tmp))
                (concat "PATH=" (mapconcat #'identity
                                           (list (plist-get ctx :emacs-bin)
                                                 "/usr/bin" "/bin" "/usr/sbin" "/sbin")
                                           ":"))
                "LANG=en_US.UTF-8" "LC_ALL=en_US.UTF-8")))

(defvar clime-test-install--make-program nil
  "Make executable used by the shared installer controls.")

(defun clime-test-install--make (ctx goal &optional extra arguments)
  "Run fixture make GOAL with isolated environment and EXTRA assignments.
ARGUMENTS are further make command-line arguments, such as variable
assignments, which Make also exports to every recipe."
  (clime-test-install--run
   (or clime-test-install--make-program
       (getenv "CLIME_TEST_MAKE")
       (executable-find "make")
       (ert-fail "make unavailable"))
   (append (list "-C" (plist-get ctx :build))
           (and goal (list goal))
           (list (concat "PREFIX=" (plist-get ctx :prefix))
                 (concat "EMACS=" (plist-get ctx :emacs)))
           arguments)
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
     "(require 'fixture-dependency)\n(require 'fixture-nested)\n(defun fixture-entry ()\n  (when (getenv \"CLIME_INSTALL_TRACE\")\n    (write-region (format \"entry pid=%d env=%s\\n\" (emacs-pid) (or (getenv \"INSTALL_PRE_EVAL\") \"unset\")) nil (getenv \"CLIME_INSTALL_TRACE\") t 'silent))\n  (when (getenv \"CLIME_INSTALL_REQUIRE_AMBIENT\") (require 'ambient))\n  (let ((record (getenv \"CLIME_INSTALL_RECORD\"))\n        (history (getenv \"CLIME_INSTALL_HISTORY\")))\n    (when (and record (file-exists-p record))\n      (error \"fixture entry called twice\"))\n    (when record (with-temp-file record (insert \"one\\n\")))\n    (when history\n      (with-temp-file history\n        (prin1 (mapcar #'car load-history) (current-buffer))))\n    (princ (format \"fixture smoke %s %s\\n\" fixture-dependency fixture-nested))))\n(when (and noninteractive (equal (getenv \"CLIME_MAIN_APP\") \"fixture\"))\n  (fixture-entry))\n(provide 'fixture)\n")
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
  "Publication preserves or replaces the runtime, resource and manifest together."
  (clime-test-install-with-fixture ctx
    (let ((record (clime-test-install--path (plist-get ctx :root) "entry")))
      (should (zerop (plist-get
                      (clime-test-install--make
                       ctx "install" (list (concat "CLIME_INSTALL_RECORD=" record)))
                      :exit)))
      (let ((runtime-file (clime-test-install--path (plist-get ctx :runtime) "fixture.el"))
            (resource-file (clime-test-install--path (plist-get ctx :runtime) "NOTICE"))
            (manifest-file (clime-test-install--path (plist-get ctx :runtime)
                                                    ".clime-install-manifest"))
            (replacement "replacement resource\n")
            (launcher (plist-get ctx :launcher)))
        (let ((before-runtime (with-temp-buffer (insert-file-contents runtime-file) (buffer-string)))
              (before-resource (clime-test-install--text resource-file))
              (before-manifest (clime-test-install--text manifest-file))
              (before-link (file-symlink-p launcher)))
          (clime-test-install--write
           (clime-test-install--path (plist-get ctx :build) "fixture.el")
           "(defun fixture-entry () (princ \"new\\n\"))\n(provide 'fixture)\n")
          (clime-test-install--write
           (clime-test-install--path (plist-get ctx :build) "NOTICE") replacement)
          (should-not (equal before-resource replacement))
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
                (should (equal before-resource (clime-test-install--text resource-file)))
                (should (equal before-manifest (clime-test-install--text manifest-file)))
                (should (equal before-link (file-symlink-p launcher))))))
          (let ((result (clime-test-install--make ctx "install")))
            (ert-info ((plist-get result :output))
              (should (zerop (plist-get result :exit)))))
          (should-not (equal before-runtime (clime-test-install--text runtime-file)))
          (should (equal replacement (clime-test-install--text resource-file)))
          (should-not (equal before-manifest (clime-test-install--text manifest-file)))
          (should (member (concat "resource-sha256=" (secure-hash 'sha256 replacement)
                                  " NOTICE")
                          (split-string (clime-test-install--text manifest-file) "\n" t)))
          (should (equal before-link (file-symlink-p launcher))))))))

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

;;; INSTALL_PRE_EVAL: one app form before the first app load

(defun clime-test-install--load-launcher-library ()
  "Load the installer's launcher library from the candidate source tree."
  (let ((load-path (cons (expand-file-name "tools" clime-test-install--source-root)
                         load-path)))
    (require 'clime-install-launcher)))

(defconst clime-test-install--pre-eval-text
  "(progn (defvar fixture-pre-eval 0) (setq fixture-pre-eval (1+ fixture-pre-eval)) (defvar fixture-pre-text \"it's \\\\ $HOME `x` #\") (let ((phase (cond (load-file-name \"runtime\") ((file-exists-p \".clime-install\") \"compile\") (t \"tooling\"))) (trace (getenv \"CLIME_INSTALL_TRACE\"))) (when trace (write-region (format \"form %s pid=%d\\n\" phase (emacs-pid)) nil trace t 'silent)) (when (and (equal phase \"runtime\") (getenv \"FIXTURE_FAIL_RUNTIME\")) (error \"pre-eval runtime boom\")) (when (and (equal phase \"compile\") (getenv \"FIXTURE_FAIL_COMPILE\")) (error \"pre-eval compile boom\"))))"
  "The app form exactly as the installer receives it, after Make expansion.
It counts its evaluations, carries quote, backslash, dollar, backtick and
hash in a string, and appends its phase to CLIME_INSTALL_TRACE: \"runtime\"
in a launcher, \"compile\" in the destination compiler, whose directory is
the stage, and \"tooling\" anywhere else.  FIXTURE_FAIL_RUNTIME and
FIXTURE_FAIL_COMPILE make it signal in one phase only.")

(defconst clime-test-install--pre-eval-make
  "(progn (defvar fixture-pre-eval 0) (setq fixture-pre-eval (1+ fixture-pre-eval)) (defvar fixture-pre-text \"it's \\\\ $$HOME `x` \\#\") (let ((phase (cond (load-file-name \"runtime\") ((file-exists-p \".clime-install\") \"compile\") (t \"tooling\"))) (trace (getenv \"CLIME_INSTALL_TRACE\"))) (when trace (write-region (format \"form %s pid=%d\\n\" phase (emacs-pid)) nil trace t 'silent)) (when (and (equal phase \"runtime\") (getenv \"FIXTURE_FAIL_RUNTIME\")) (error \"pre-eval runtime boom\")) (when (and (equal phase \"compile\") (getenv \"FIXTURE_FAIL_COMPILE\")) (error \"pre-eval compile boom\"))))"
  "The same form as written in a Makefile: $$ for $, \\# for #.")

(defconst clime-test-install--pre-eval-witness
  "fixture smoke dependency pre=1 compiled=1 text=it's \\ $HOME `x` # nested"
  "Smoke output when the form ran once before each first dependency load.")

(defun clime-test-install--use-pre-eval (ctx make-value)
  "Declare MAKE-VALUE as fixture CTX's INSTALL_PRE_EVAL and add load witnesses.
The dependency reports the form's runtime state when it is loaded and, through
`eval-when-compile', the state it saw when the destination compiled it."
  (let ((makefile (clime-test-install--path (plist-get ctx :build) "Makefile")))
    (clime-test-install--write
     makefile
     (replace-regexp-in-string
      "^include " (concat "INSTALL_PRE_EVAL := " make-value "\ninclude ")
      (clime-test-install--text makefile) t t)))
  (clime-test-install--write
   (clime-test-install--path (plist-get ctx :build) "lib" "fixture-dependency.el")
   (concat "(defconst fixture-dependency\n"
           "  (format \"dependency pre=%s compiled=%s text=%s\"\n"
           "          (if (boundp 'fixture-pre-eval) (symbol-value 'fixture-pre-eval) \"none\")\n"
           "          (eval-when-compile\n"
           "            (if (boundp 'fixture-pre-eval) (symbol-value 'fixture-pre-eval) \"none\"))\n"
           "          (if (boundp 'fixture-pre-text) (symbol-value 'fixture-pre-text) \"none\")))\n"
           "(provide 'fixture-dependency)\n")))

(defun clime-test-install--trace-file (ctx name)
  "Return a fresh trace path NAME under fixture CTX, deleting any old one."
  (let ((file (clime-test-install--path (plist-get ctx :root) name)))
    (when (file-exists-p file) (delete-file file))
    file))

(defun clime-test-install--trace (file)
  "Return FILE's trace as (KIND DETAIL PID) lists, oldest first.
A form line has its phase as DETAIL; an entry line has the INSTALL_PRE_EVAL
value its process saw.  A missing FILE is an empty trace."
  (and (file-exists-p file)
       (mapcar (lambda (line)
                 (cond
                  ((string-match "\\`form \\([a-z]+\\) pid=\\([0-9]+\\)\\'" line)
                   (list 'form (match-string 1 line) (match-string 2 line)))
                  ((string-match "\\`entry pid=\\([0-9]+\\) env=\\(.*\\)\\'" line)
                   (list 'entry (match-string 2 line) (match-string 1 line)))
                  (t (list 'unknown line nil))))
               (split-string (clime-test-install--text file) "\n" t))))

(defun clime-test-install--trace-shape (file)
  "Return FILE's trace without process ids."
  (mapcar (lambda (event) (list (nth 0 event) (nth 1 event)))
          (clime-test-install--trace file)))

(defun clime-test-install--smoke (ctx &optional extra)
  "Run fixture CTX's installed launcher with `smoke' and EXTRA environment."
  (clime-test-install--run (plist-get ctx :launcher) '("smoke")
                           (clime-test-install--environment ctx extra)
                           (plist-get ctx :outside)))

(defun clime-test-install--stage-leftovers (ctx)
  "Return installer stage or verify directories left beside CTX's runtime."
  (let ((share (file-name-directory (directory-file-name (plist-get ctx :runtime)))))
    (and (file-directory-p share)
         (directory-files share nil "\\`\\.clime-install-"))))

(ert-deftest clime-test-install/pre-eval-validation ()
  "INSTALL_PRE_EVAL is exactly one form on one line, or empty.
The remainder after the form must be only spaces or tabs, anchored at both
ends; Emacs's own --eval trailing check does not enforce that.  Validation
reads the form and never evaluates it."
  (clime-test-install--load-launcher-library)
  (dolist (text '("(a) (b)" "(a) junk" "(a))" "(a) ; c" "(a" "(a)\n" "(a)\r"
                  "\n(a)" "(a)\n(b)" " " "\t"))
    (ert-info ((format "refuse %S" text))
      (should-error (clime-install-launcher--validate-pre-eval text))))
  ;; "nil" is a readable form, not absent metadata.
  (dolist (text '("(a)" "  (a)  " "(a)\t" "'sym" "(setq x \"a b\")" "nil"))
    (ert-info ((format "accept %S" text))
      (should (equal text (clime-install-launcher--validate-pre-eval text)))))
  (should-not (clime-install-launcher--validate-pre-eval nil))
  (should-not (clime-install-launcher--validate-pre-eval ""))
  (let ((witness (make-temp-file "clime-pre-eval-witness-")))
    (delete-file witness)
    (unwind-protect
        (let ((text (format "(write-region \"x\" nil %S)" witness)))
          (should (equal text (clime-install-launcher--validate-pre-eval text)))
          (should-not (file-exists-p witness)))
      (when (file-exists-p witness) (delete-file witness)))))

(ert-deftest clime-test-install/pre-eval-before-first-runtime-and-compile-load ()
  "The app form runs once in the compiler and once per launcher run, never in tooling.
It runs before each process's first app load, its text crosses Make, the
environment and argv byte-exactly, and it is baked into the trampoline after
load-path isolation and the native-code guard and recorded in the manifest."
  (clime-test-install-with-fixture ctx
    (clime-test-install--use-pre-eval ctx clime-test-install--pre-eval-make)
    (let* ((trace (clime-test-install--trace-file ctx "install-trace"))
           (install (clime-test-install--make
                     ctx "install" (list (concat "CLIME_INSTALL_TRACE=" trace)))))
      (ert-info ((plist-get install :output))
        (should (zerop (plist-get install :exit)))
        (should (string-search clime-test-install--pre-eval-witness
                               (plist-get install :output))))
      ;; Validation and launcher generation evaluate nothing; the compiler
      ;; and the smoke launcher are separate processes, one form each.
      (let ((events (clime-test-install--trace trace)))
        (should (equal `((form "compile") (form "runtime")
                         (entry ,clime-test-install--pre-eval-text))
                       (clime-test-install--trace-shape trace)))
        (should-not (equal (nth 2 (nth 0 events)) (nth 2 (nth 1 events))))
        (should (equal (nth 2 (nth 1 events)) (nth 2 (nth 2 events))))))
    (let* ((trace (clime-test-install--trace-file ctx "run-trace"))
           (smoke (clime-test-install--smoke
                   ctx (list (concat "CLIME_INSTALL_TRACE=" trace)))))
      (ert-info ((plist-get smoke :output))
        (should (zerop (plist-get smoke :exit)))
        (should (equal (concat clime-test-install--pre-eval-witness "\n")
                       (plist-get smoke :output))))
      (should (equal '((form "runtime") (entry "unset"))
                     (clime-test-install--trace-shape trace))))
    (let* ((launcher (clime-test-install--text (plist-get ctx :launcher)))
           (embedded (prin1-to-string clime-test-install--pre-eval-text))
           (guard (string-search "load-no-native" launcher))
           (isolation (string-search "(setq load-path" launcher))
           (form (string-search embedded launcher))
           (require-app (string-search "(require 'fixture)" launcher)))
      (should guard)
      (should isolation)
      (should form)
      (should require-app)
      (should (< guard isolation form require-app))
      ;; Exactly one baked copy: the runtime evaluates that text, never a
      ;; reprinted object.
      (should-not (string-search embedded launcher (1+ form))))
    (should (member (concat "pre_eval=" clime-test-install--pre-eval-text)
                    (split-string (clime-test-install--text
                                   (clime-test-install--path
                                    (plist-get ctx :runtime) ".clime-install-manifest"))
                                  "\n")))
    (dolist (file '("tools/clime-install" "tools/clime-install-launcher.el" "mk/install.mk"))
      (should-not (string-match-p
                   "futur" (downcase (clime-test-install--text
                                      (clime-test-install--path
                                       clime-test-install--source-root file))))))))

(ert-deftest clime-test-install/pre-eval-baked-and-verify-ignores-current-value ()
  "The installed runtime runs the baked form whatever INSTALL_PRE_EVAL says later.
verify-install receives a current value, malformed or erroring, and still
verifies the baked runtime without validating or evaluating that value."
  (clime-test-install-with-fixture ctx
    (clime-test-install--use-pre-eval ctx clime-test-install--pre-eval-make)
    (let ((install (clime-test-install--make ctx "install")))
      (ert-info ((plist-get install :output))
        (should (zerop (plist-get install :exit)))))
    (let* ((trace (clime-test-install--trace-file ctx "environment-trace"))
           (other "(defvar fixture-pre-text \"from-environment\")")
           (smoke (clime-test-install--smoke
                   ctx (list (concat "CLIME_INSTALL_TRACE=" trace)
                             (concat "INSTALL_PRE_EVAL=" other)))))
      (ert-info ((plist-get smoke :output))
        (should (zerop (plist-get smoke :exit)))
        (should (string-search clime-test-install--pre-eval-witness
                               (plist-get smoke :output))))
      (should (equal `((form "runtime") (entry ,other))
                     (clime-test-install--trace-shape trace))))
    ;; A command-line assignment is exported to the verify recipe too, so
    ;; the helper and its smoke run really receive these values.
    (dolist (current '("(setq fixture-pre-eval 1) (setq fixture-pre-eval 2)"
                       "(error \"verify must not evaluate this\")"))
      (let* ((trace (clime-test-install--trace-file ctx "verify-trace"))
             (verify (clime-test-install--make
                      ctx "verify-install" (list (concat "CLIME_INSTALL_TRACE=" trace))
                      (list (concat "INSTALL_PRE_EVAL=" current)))))
        (ert-info ((format "%S\n%s" current (plist-get verify :output)))
          (should (zerop (plist-get verify :exit)))
          (should (string-search clime-test-install--pre-eval-witness
                                 (plist-get verify :output)))
          (should (equal `((form "runtime") (entry ,current))
                         (clime-test-install--trace-shape trace))))))))

(ert-deftest clime-test-install/pre-eval-invalid-refuses-before-staging ()
  "A malformed or multi-form value refuses before staging, loads or publication.
A PATH shim records every `mktemp' call of the helper, so a validator that
ran after the stage was created, and cleaned it up, still fails."
  (dolist (make-value
           '("(write-region \"x\" nil (getenv \"CLIME_INSTALL_TRACE\")) (setq fixture-pre-eval 2)"
             "(write-region \"x\" nil (getenv \"CLIME_INSTALL_TRACE\")"))
    (clime-test-install-with-fixture ctx
      (let ((mktemp-trace (clime-test-install--trace-file ctx "mktemp-trace"))
            (trace (clime-test-install--trace-file ctx "form-trace")))
        (clime-test-install--write
         (clime-test-install--path (plist-get ctx :emacs-bin) "mktemp")
         "#!/bin/sh\nprintf '%s\\n' \"$*\" >> \"$CLIME_INSTALL_MKTEMP_TRACE\"\nexec /usr/bin/mktemp \"$@\"\n"
         #o755)
        (clime-test-install--use-pre-eval ctx make-value)
        (let ((install (clime-test-install--make
                        ctx "install"
                        (list (concat "CLIME_INSTALL_MKTEMP_TRACE=" mktemp-trace)
                              (concat "CLIME_INSTALL_TRACE=" trace)))))
          (ert-info ((format "%S\n%s" make-value (plist-get install :output)))
            (should-not (zerop (plist-get install :exit)))
            (should (string-search "REFUSE reason=invalid-pre-eval"
                                   (plist-get install :output)))
            (should-not (string-search "fixture smoke" (plist-get install :output)))))
        (should-not (and (file-exists-p mktemp-trace)
                         (string-search ".clime-install-stage."
                                        (clime-test-install--text mktemp-trace))))
        ;; The fresh prefix's parents are created just before the stage.
        (should-not (file-exists-p (plist-get ctx :prefix)))
        (should-not (file-exists-p trace))
        (should-not (file-symlink-p (plist-get ctx :launcher)))
        ;; Non-vacuity of the shim: a valid install records its stage.
        (clime-test-install--use-pre-eval ctx "(setq fixture-pre-eval 1)")
        (let ((install (clime-test-install--make
                        ctx "install"
                        (list (concat "CLIME_INSTALL_MKTEMP_TRACE=" mktemp-trace)))))
          (ert-info ((plist-get install :output))
            (should (zerop (plist-get install :exit)))))
        (should (string-search ".clime-install-stage."
                               (clime-test-install--text mktemp-trace)))))))

(ert-deftest clime-test-install/pre-eval-errors-fail-without-publishing ()
  "A form that errors in the compiler or the smoke run publishes nothing.
The trace shows which process raised it, and a runtime error stops the
installed launcher before its entry."
  (clime-test-install-with-fixture ctx
    (clime-test-install--use-pre-eval ctx clime-test-install--pre-eval-make)
    (let* ((trace (clime-test-install--trace-file ctx "compile-trace"))
           (install (clime-test-install--make
                     ctx "install" (list (concat "CLIME_INSTALL_TRACE=" trace)
                                         "FIXTURE_FAIL_COMPILE=1"))))
      (ert-info ((plist-get install :output))
        (should-not (zerop (plist-get install :exit)))
        (should (string-search "pre-eval compile boom" (plist-get install :output))))
      (should (equal '((form "compile")) (clime-test-install--trace-shape trace))))
    (should-not (file-exists-p (plist-get ctx :runtime)))
    (should-not (clime-test-install--stage-leftovers ctx)))
  (clime-test-install-with-fixture ctx
    (let ((first (clime-test-install--make ctx "install")))
      (ert-info ((plist-get first :output))
        (should (zerop (plist-get first :exit)))))
    (clime-test-install--use-pre-eval ctx clime-test-install--pre-eval-make)
    (let* ((trace (clime-test-install--trace-file ctx "smoke-trace"))
           (install (clime-test-install--make
                     ctx "install" (list (concat "CLIME_INSTALL_TRACE=" trace)
                                         "FIXTURE_FAIL_RUNTIME=1"))))
      (ert-info ((plist-get install :output))
        (should-not (zerop (plist-get install :exit)))
        (should (string-search "pre-eval runtime boom" (plist-get install :output))))
      (should (equal '((form "compile") (form "runtime"))
                     (clime-test-install--trace-shape trace))))
    (should-not (clime-test-install--stage-leftovers ctx))
    (let ((smoke (clime-test-install--smoke ctx)))
      (ert-info ((plist-get smoke :output))
        (should (zerop (plist-get smoke :exit)))
        (should (equal "fixture smoke dependency nested\n" (plist-get smoke :output))))))
  (clime-test-install-with-fixture ctx
    (clime-test-install--use-pre-eval ctx clime-test-install--pre-eval-make)
    (let ((install (clime-test-install--make ctx "install")))
      (ert-info ((plist-get install :output))
        (should (zerop (plist-get install :exit)))))
    (let* ((trace (clime-test-install--trace-file ctx "runtime-trace"))
           (smoke (clime-test-install--smoke
                   ctx (list (concat "CLIME_INSTALL_TRACE=" trace)
                             "FIXTURE_FAIL_RUNTIME=1"))))
      (ert-info ((plist-get smoke :output))
        (should-not (zerop (plist-get smoke :exit)))
        (should (string-search "pre-eval runtime boom" (plist-get smoke :output)))
        (should-not (string-search "fixture smoke" (plist-get smoke :output))))
      (should (equal '((form "runtime")) (clime-test-install--trace-shape trace))))))

(ert-deftest clime-test-install/pre-eval-empty-keeps-launcher-and-manifest ()
  "Unset, empty and ambient INSTALL_PRE_EVAL all install without an app form.
The fixture environment drops an ambient value, so only a deliberate one counts;
an ambient error form that leaked would fail the destination compile.  The
install target exports the empty value, so the smoke run sees it set to \"\"."
  (dolist (case '(unset empty ambient))
    (clime-test-install-with-fixture ctx
      (let* ((trace (clime-test-install--trace-file ctx "empty-trace"))
             (process-environment
              (if (eq case 'ambient)
                  (cons "INSTALL_PRE_EVAL=(error \"ambient value must not reach the fixture\")"
                        process-environment)
                process-environment))
             (install (clime-test-install--make
                       ctx "install" (list (concat "CLIME_INSTALL_TRACE=" trace))
                       (and (eq case 'empty) '("INSTALL_PRE_EVAL=")))))
        (ert-info ((format "%s\n%s" case (plist-get install :output)))
          (should (zerop (plist-get install :exit))))
        (should (equal '((entry "")) (clime-test-install--trace-shape trace))))
      (should-not (string-search "read-from-string"
                                 (clime-test-install--text (plist-get ctx :launcher))))
      (should-not (string-search "pre_eval="
                                 (clime-test-install--text
                                  (clime-test-install--path
                                   (plist-get ctx :runtime) ".clime-install-manifest")))))))

(ert-deftest clime-test-install/source-cwd-under-owned-home ()
  "Real install and verification succeed when startup abbreviates the source cwd."
  (clime-test-install-with-fixture ctx
    (let* ((home (file-truename (plist-get ctx :home)))
           (source (expand-file-name "src" home))
           (xdg (cl-loop for name in '("CONFIG" "CACHE" "DATA" "STATE")
                         collect (concat "XDG_" name "_HOME="
                                         (expand-file-name (downcase name) home)))))
      (rename-file (plist-get ctx :build) source)
      (setq ctx (plist-put ctx :home home))
      (setq ctx (plist-put ctx :build source))
      (let ((probe (clime-test-install--run
                    (plist-get ctx :emacs)
                    '("--batch" "-Q" "--eval" "(prin1 default-directory)")
                    (clime-test-install--environment ctx xdg) source)))
        (should (zerop (plist-get probe :exit)))
        (should (string-prefix-p "~" (read (plist-get probe :output)))))
      (dolist (goal '("install" "verify-install"))
        (let ((result (clime-test-install--make ctx goal xdg)))
          (ert-info ((plist-get result :output))
            (should (zerop (plist-get result :exit)))))))))

(provide 'clime-install-tests)
;;; clime-install-tests.el ends here
