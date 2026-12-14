;;; clime-batch-hygiene-tests.el --- Tests for the shared batch hygiene policy  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This file is not part of GNU Emacs.

;;; Commentary:

;; The policy must act before the application loads, so the
;; behavioural cells run a scratch app through the real launchers (a generated
;; shebang, the bundled-Clime fallback launcher and the installed runtime) and
;; compare each run with a control run of the same app without the policy.
;; The argv scan and the interactive no-op are unit cells.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'clime-test-helpers)
(require 'clime-make)

(defvar clime-test-hyg--root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Root directory of the clime project.")

(defconst clime-test-hyg--dorg-spec
  '(:services (("serve" "start")) :value-options ("--file" "-f" "--dolt-dir" "--root-id"))
  "DOrg's existing service distinction (dorg-app.el:99) as data.")

(defconst clime-test-hyg--meld-spec
  '(:services (("service" "synapse") ("service" "linear-sync"))
    :value-options ("-f" "--funcall"))
  "Meld's existing service distinction (meld-cli-app.el:30) as data.")

(defconst clime-test-hyg--app-spec
  "(:services ((\"serve\" \"start\")) :value-options (\"--root-id\"))"
  "The scratch app's service declaration, as a launcher flag value.")

;;; ─── Scratch app ───────────────────────────────────────────────────────

(defun clime-test-hyg--app-source (&optional org-first)
  "Return the scratch app source; with ORG-FIRST its first require is Org.
The app records the policy state at its first form and at exit, and marks
each run of `org-persist-write-all' and `org-persist-gc', into HYG_OUT."
  (let ((requires (if org-first
                      "(require 'org-element)\n(require 'clime)\n"
                    "(require 'clime)\n(require 'org-element)\n")))
    (concat
     ";;; hyg.el --- scratch app -*- lexical-binding: t; -*-\n"
     "(defvar hyg--out (getenv \"HYG_OUT\"))\n"
     "(defun hyg--write (form) (when hyg--out (write-region (format \"%S\\n\" form) nil hyg--out t 'silent)))\n"
     "(defun hyg--hooks () (mapcar (lambda (h) (if (symbolp h) h 'closure)) (default-value 'kill-emacs-hook)))\n"
     "(defun hyg--dump (tag) (hyg--write (list tag (if (boundp 'org-element-cache-persistent) org-element-cache-persistent 'unbound) attempt-orderly-shutdown-on-fatal-signal (hyg--hooks) (and (boundp 'org-persist-directory) org-persist-directory))))\n"
     "(hyg--dump 'start)\n"
     requires
     "(advice-add 'org-persist-write-all :before (lambda (&rest _) (hyg--write '(ran write-all))))\n"
     "(advice-add 'org-persist-gc :before (lambda (&rest _) (hyg--write '(ran gc))))\n"
     "(defun hyg--exit-dump () (hyg--dump 'exit))\n"
     "(add-hook 'kill-emacs-hook #'hyg--exit-dump -90)\n"
     "(defun hyg--ready () (let ((ready (getenv \"HYG_READY\"))) (when (and ready (not (string-empty-p ready))) (write-region \"\" nil ready nil 'silent) t)))\n"
     "(clime-app hyg :version \"1\"\n"
     "  (clime-opt root-id (\"--root-id\"))\n"
     "  (clime-command run (clime-handler (_ctx) (with-temp-buffer (org-mode) (insert \"* a\\n\") (org-element-parse-buffer)) \"ran\"))\n"
     "  (clime-command spin (clime-handler (_ctx) (hyg--ready) (while t (garbage-collect))))\n"
     "  (clime-group serve\n"
     "    (clime-command start (clime-handler (_ctx) (when (hyg--ready) (sleep-for 30)) \"served\"))))\n"
     "(defun hyg-main () (clime-run-batch hyg))\n"
     "(provide 'hyg)\n"
     "(when (clime-main-script-p 'hyg) (hyg-main))\n")))

(defun clime-test-hyg--make-context (argv)
  "Parse ARGV against the clime-make app and return the parsed context."
  (clime--build-context clime-make (clime-parse clime-make argv)))

(defun clime-test-hyg--launcher (dir name hygiene &optional org-first extra)
  "Generate launcher NAME in DIR for the scratch app through `clime-make init'.
HYGIENE nil gives the control launcher; t adds --batch-hygiene with the
app's service declaration.  EXTRA is appended to the init argv."
  (let ((source (expand-file-name (concat name ".el") dir))
        (target (expand-file-name name dir)))
    (with-temp-file source (insert (clime-test-hyg--app-source org-first)))
    (clime-make--init-handler
     (clime-test-hyg--make-context
      (append (list "init" source "-o" target "--no-jit" "--env" "CLIME_MAIN_APP=hyg")
              (when hygiene
                (list "--batch-hygiene" "--batch-hygiene-spec" clime-test-hyg--app-spec))
              extra)))
    target))

(defun clime-test-hyg--read-forms (file)
  "Return every form recorded in FILE, oldest first."
  (and (file-exists-p file)
       (with-temp-buffer
         (insert-file-contents file)
         (goto-char (point-min))
         (let (forms)
           (condition-case nil
               (while t (push (read (current-buffer)) forms))
             (end-of-file nil))
           (nreverse forms)))))

(defun clime-test-hyg--run (launcher args &optional cwd)
  "Run LAUNCHER with ARGS under a fresh TMPDIR; return the observed plist.
CWD, when non-nil, is the process working directory."
  (let* ((tmp (file-name-as-directory (make-temp-file "clime-hyg-tmp-" t)))
         (out (make-temp-file "clime-hyg-out-"))
         (process-environment
          (append (list (concat "TMPDIR=" tmp) (concat "HYG_OUT=" out)
                        "CLIME_INVOCATION_ID=" "HYG_READY=")
                  process-environment))
         (default-directory (or cwd default-directory)))
    (unwind-protect
        (with-temp-buffer
          (let* ((code (apply #'call-process launcher nil t nil args))
                 (forms (clime-test-hyg--read-forms out)))
            (list :exit code
                  :stdout (string-trim (buffer-string))
                  :start (assq 'start forms)
                  :exit-dump (assq 'exit forms)
                  :ran (mapcar #'cadr (cl-remove-if-not
                                       (lambda (f) (eq (car f) 'ran)) forms))
                  :leftovers (directory-files tmp nil "\\`org-persist-")
                  :tmp tmp)))
      (delete-file out)
      (delete-directory tmp t))))

(defun clime-test-hyg--state (dump)
  "Return DUMP's policy state without the per-process directory name."
  (list (nth 1 dump) (nth 2 dump) (nth 3 dump)))

(defmacro clime-test-hyg--with-dir (&rest body)
  "Run BODY with `dir' bound to a fresh temporary directory."
  (declare (indent 0) (debug t))
  `(let ((dir (file-name-as-directory (make-temp-file "clime-hyg-" t))))
     (unwind-protect (progn ,@body)
       (delete-directory dir t))))

(defun clime-test-hyg--assert-filtered (run control)
  "Assert RUN is an ordinary batch run hardened relative to CONTROL."
  (should (equal 0 (plist-get run :exit)))
  (should (equal "ran" (plist-get run :stdout)))
  (should-not (plist-get run :leftovers))
  (let ((hooks (nth 3 (plist-get run :exit-dump)))
        (control-hooks (nth 3 (plist-get control :exit-dump))))
    ;; The control run is non-vacuous: Org registered all three hooks.
    (should (memq 'org-persist-write-all control-hooks))
    (should (memq 'org-persist-gc control-hooks))
    (should (equal '(gc write-all) (plist-get control :ran)))
    ;; Hardened: exactly write-all and gc gone, everything else in order.
    (should (equal hooks (remq 'org-persist-gc
                               (remq 'org-persist-write-all control-hooks))))
    (should (memq 'org-persist-clear-storage-maybe hooks))
    (should-not (plist-get run :ran)))
  (let ((dump (plist-get run :exit-dump)))
    (should (null (nth 1 dump)))
    (should (null (nth 2 dump)))
    ;; Org's own per-process directory, never rebound.
    (should (string-prefix-p (expand-file-name "org-persist-" (plist-get run :tmp))
                             (nth 4 dump))))
  ;; Active from the first app form, before any app require.
  (should (equal '(nil nil) (butlast (clime-test-hyg--state (plist-get run :start))))))

;;; ─── H1, H1b, H2: ordinary batch command through the generated launcher ──

(ert-deftest clime-test-batch-hygiene/launcher-ordinary-command-filtered ()
  "H1: an ordinary command leaves no org-persist dir and runs no write-all/gc."
  (clime-test-hyg--with-dir
    (let ((hyg (clime-test-hyg--launcher dir "hyg" t))
          (ctl (clime-test-hyg--launcher dir "ctl" nil)))
      (clime-test-hyg--assert-filtered (clime-test-hyg--run hyg '("run"))
                                       (clime-test-hyg--run ctl '("run"))))))

(ert-deftest clime-test-batch-hygiene/launcher-org-first-app-filtered ()
  "H1b: an app whose first require is Org is hardened just the same."
  (clime-test-hyg--with-dir
    (let ((hyg (clime-test-hyg--launcher dir "hyg" t t))
          (ctl (clime-test-hyg--launcher dir "ctl" nil t)))
      (clime-test-hyg--assert-filtered (clime-test-hyg--run hyg '("run"))
                                       (clime-test-hyg--run ctl '("run"))))))

(ert-deftest clime-test-batch-hygiene/org-persist-loaded-before-activation ()
  "H2: org-persist loaded by an earlier launcher form is filtered at once."
  (clime-test-hyg--with-dir
    (let ((hyg (clime-test-hyg--launcher dir "hyg" t nil '("--eval" "(require 'org-persist)")))
          (ctl (clime-test-hyg--launcher dir "ctl" nil nil '("--eval" "(require 'org-persist)"))))
      (clime-test-hyg--assert-filtered (clime-test-hyg--run hyg '("run"))
                                       (clime-test-hyg--run ctl '("run"))))))

;;; ─── H4, H7: declared service untouched from startup ──────────────────

(defun clime-test-hyg--assert-untouched (run control)
  "Assert service RUN kept exactly CONTROL's policy at startup and at exit."
  (should (equal 0 (plist-get run :exit)))
  (should (equal "served" (plist-get run :stdout)))
  (should (equal (clime-test-hyg--state (plist-get control :start))
                 (clime-test-hyg--state (plist-get run :start))))
  (should (equal (clime-test-hyg--state (plist-get control :exit-dump))
                 (clime-test-hyg--state (plist-get run :exit-dump))))
  (should (equal (plist-get control :ran) (plist-get run :ran)))
  ;; Non-vacuous: the control service has the full default policy.
  (should (eq t (nth 2 (plist-get control :start))))
  (should (memq 'org-persist-gc (nth 3 (plist-get control :exit-dump)))))

(ert-deftest clime-test-batch-hygiene/launcher-service-untouched ()
  "H4/H7: a declared service keeps its full policy; same app, same launcher."
  (clime-test-hyg--with-dir
    (let ((hyg (clime-test-hyg--launcher dir "hyg" t))
          (ctl (clime-test-hyg--launcher dir "ctl" nil)))
      (dolist (args '(("serve" "start") ("--root-id" "7" "serve" "start")))
        (ert-info ((format "argv %S" args))
          (clime-test-hyg--assert-untouched (clime-test-hyg--run hyg args)
                                            (clime-test-hyg--run ctl args))))
      ;; The value option consumes `serve': not the service, so hardened.
      (let ((run (clime-test-hyg--run hyg '("--root-id" "serve" "run"))))
        (should (null (nth 2 (plist-get run :start))))))))

;;; ─── F1, F2: fatal-signal policy at process level ─────────────────────

(defun clime-test-hyg--term (launcher args)
  "Start LAUNCHER with ARGS, send TERM once it is ready; return the outcome.
The value is (STATUS CODE EXIT-DUMP-P)."
  (let* ((tmp (file-name-as-directory (make-temp-file "clime-hyg-tmp-" t)))
         (ready (expand-file-name "ready" tmp))
         (out (expand-file-name "out" tmp))
         (process-environment
          (append (list (concat "TMPDIR=" tmp) (concat "HYG_OUT=" out)
                        (concat "HYG_READY=" ready))
                  process-environment))
         (proc (make-process :name "clime-hyg-term" :command (cons launcher args)
                             :buffer nil :noquery t :connection-type 'pipe)))
    (unwind-protect
        (let ((deadline (+ (float-time) 30)))
          (while (and (not (file-exists-p ready)) (< (float-time) deadline))
            (accept-process-output nil 0.05))
          (should (file-exists-p ready))
          (sleep-for 0.3)
          (signal-process proc 'SIGTERM)
          (setq deadline (+ (float-time) 30))
          (while (and (process-live-p proc) (< (float-time) deadline))
            (accept-process-output proc 0.05))
          (list (process-status proc) (process-exit-status proc)
                (and (assq 'exit (clime-test-hyg--read-forms out)) t)))
      (when (process-live-p proc) (kill-process proc))
      (delete-directory tmp t))))

(ert-deftest clime-test-batch-hygiene/term-during-gc-dies-by-signal ()
  "F1: a hardened batch child TERMed during GC dies by signal 15, not 6."
  (clime-test-hyg--with-dir
    (let ((hyg (clime-test-hyg--launcher dir "hyg" t)))
      (should (equal '(signal 15 nil) (clime-test-hyg--term hyg '("spin")))))))

(ert-deftest clime-test-batch-hygiene/term-service-orderly-shutdown ()
  "F2: a declared service TERMed keeps orderly shutdown and runs its exit hooks."
  (clime-test-hyg--with-dir
    (let ((hyg (clime-test-hyg--launcher dir "hyg" t)))
      (should (equal '(exit 15 t) (clime-test-hyg--term hyg '("serve" "start")))))))

;;; ─── H6: installed runtime through INSTALL_PRE_EVAL ───────────────────

(defun clime-test-hyg--installed-runtime (dir pre-eval)
  "Build an installed runtime under DIR with PRE-EVAL; return its launcher."
  (let ((runtime (file-name-as-directory (expand-file-name "runtime" dir))))
    (make-directory (expand-file-name "bin" runtime) t)
    (make-directory (expand-file-name "lib/web-server" runtime) t)
    (dolist (file (directory-files clime-test-hyg--root t "\\`clime.*\\.el\\'"))
      (copy-file file runtime t))
    (dolist (file (directory-files (expand-file-name "lib/web-server" clime-test-hyg--root)
                                   t "\\.el\\'"))
      (copy-file file (expand-file-name "lib/web-server/" runtime) t))
    (with-temp-file (expand-file-name "hyg.el" runtime)
      (insert (clime-test-hyg--app-source)))
    (let ((load-path (cons (expand-file-name "tools" clime-test-hyg--root) load-path)))
      (require 'clime-install-launcher))
    (let ((target (expand-file-name "bin/hyg" runtime))
          (process-environment process-environment))
      (setenv "CLIME_INSTALL_TARGET" target)
      (setenv "FEATURE" "hyg")
      (setenv "ENTRY_FUNCTION" "hyg-main")
      (setenv "LIB_DIRS" "lib/web-server")
      (setenv "INSTALL_PRE_EVAL" pre-eval)
      (funcall 'clime-install-launcher-write-from-environment)
      target)))

(ert-deftest clime-test-batch-hygiene/installed-runtime-pre-eval ()
  "H6: the INSTALL_PRE_EVAL form hardens an ordinary command, not the service."
  (clime-test-hyg--with-dir
    (let* ((form (format "(progn (require 'clime-batch-hygiene) (clime-batch-hygiene '%s))"
                         clime-test-hyg--app-spec))
           (hyg (clime-test-hyg--installed-runtime (expand-file-name "h" dir) form))
           (ctl (clime-test-hyg--installed-runtime (expand-file-name "c" dir) "")))
      (clime-test-hyg--assert-filtered (clime-test-hyg--run hyg '("run"))
                                       (clime-test-hyg--run ctl '("run")))
      (clime-test-hyg--assert-untouched (clime-test-hyg--run hyg '("serve" "start"))
                                        (clime-test-hyg--run ctl '("serve" "start"))))))

;;; ─── M2: bundled-Clime fallback launcher ──────────────────────────────

(defun clime-test-hyg--dist-srcs ()
  "Return the Makefile's explicit DIST_SRCS list."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "Makefile" clime-test-hyg--root))
    (goto-char (point-min))
    (re-search-forward "^DIST_SRCS = \\(\\(?:.*\\\\\n\\)*.*\\)$")
    (split-string (replace-regexp-in-string "\\\\\n" " " (match-string 1)) "[ \t]+" t)))

(ert-deftest clime-test-batch-hygiene/bundled-clime-fallback-launcher ()
  "M2: Clime only as a bundled executable, off `load-path', from another cwd."
  (clime-test-hyg--with-dir
    (let* ((bundle (expand-file-name "bin/clime-bundle" dir))
           (default-directory clime-test-hyg--root))
      (make-directory (file-name-directory bundle) t)
      (should (member "clime-batch-hygiene.el" (clime-test-hyg--dist-srcs)))
      (clime-make--bundle-handler
       (clime-test-hyg--make-context
        (append (list "bundle" "-o" bundle "--provide" "clime")
                (clime-test-hyg--dist-srcs))))
      (should (with-temp-buffer
                (insert-file-contents bundle)
                (search-forward "(provide 'clime-batch-hygiene)" nil t)))
      (let* ((app-dir (file-name-as-directory (expand-file-name "app" dir)))
             (launchers
              ;; Resolve Clime as the generator would from the bundle itself.
              (let ((load-path (cl-remove-if
                                (lambda (p) (locate-file "clime.el" (list p)))
                                load-path))
                    (load-file-name bundle))
                (make-directory app-dir t)
                (should (eq 'load (car (clime-make--resolve-clime-source nil))))
                (list (clime-test-hyg--launcher app-dir "hyg" t)
                      (clime-test-hyg--launcher app-dir "ctl" nil))))
             (elsewhere (file-name-as-directory (expand-file-name "elsewhere" dir))))
        (make-directory elsewhere t)
        (should-not (string-search clime-test-hyg--root
                                   (with-temp-buffer
                                     (insert-file-contents (car launchers))
                                     (buffer-string))))
        (clime-test-hyg--assert-filtered
         (clime-test-hyg--run (car launchers) '("run") elsewhere)
         (clime-test-hyg--run (cadr launchers) '("run") elsewhere))
        (clime-test-hyg--assert-untouched
         (clime-test-hyg--run (car launchers) '("serve" "start") elsewhere)
         (clime-test-hyg--run (cadr launchers) '("serve" "start") elsewhere))))))

;;; ─── H3, H5: unit cells ───────────────────────────────────────────────

(defvar org-element-cache-persistent)
(defvar clime-batch-hygiene--state)
(declare-function clime-batch-hygiene "clime-batch-hygiene" (&optional spec))
(declare-function clime-batch-hygiene--service-p "clime-batch-hygiene" (spec args))

(ert-deftest clime-test-batch-hygiene/interactive-is-noop ()
  "H3: with `noninteractive' nil nothing changes and nothing is registered."
  (require 'clime-batch-hygiene)
  (let* ((noninteractive nil)
         (clime-batch-hygiene--state nil)
         (org-element-cache-persistent t)
         (attempt-orderly-shutdown-on-fatal-signal t)
         (kill-emacs-hook (list #'ignore))
         (after-load-alist (copy-sequence after-load-alist))
         (before after-load-alist))
    (clime-batch-hygiene)
    (should (eq t org-element-cache-persistent))
    (should (eq t attempt-orderly-shutdown-on-fatal-signal))
    (should (equal (list #'ignore) kill-emacs-hook))
    (should (eq before after-load-alist))))

(ert-deftest clime-test-batch-hygiene/service-scan ()
  "H5: the app argv starts after the first \"--\"; the list is never changed."
  (require 'clime-batch-hygiene)
  (dolist (cell
           `((,clime-test-hyg--meld-spec
              ("--eval" "(princ \"app-load-placeholder\\n\")" "--" "service" "synapse") t)
             (,clime-test-hyg--meld-spec ("--" "service" "linear-sync") t)
             (,clime-test-hyg--meld-spec ("-f" "meld-cli-main" "service" "synapse") t)
             (,clime-test-hyg--meld-spec ("--eval" "(x)" "--" "--json" "--" "service" "synapse") t)
             (,clime-test-hyg--meld-spec ("--eval" "(x)" "--" "service" "other") nil)
             (,clime-test-hyg--meld-spec ("--eval" "(x)" "--" "show" "service" "synapse") nil)
             (,clime-test-hyg--dorg-spec ("--" "serve" "start") t)
             (,clime-test-hyg--dorg-spec ("--" "--root-id" "7" "serve" "start") t)
             (,clime-test-hyg--dorg-spec ("--" "--root-id=7" "serve" "start") t)
             (,clime-test-hyg--dorg-spec ("--" "--root-id" "serve" "start") nil)
             (,clime-test-hyg--dorg-spec ("--" "serve") nil)
             (,clime-test-hyg--dorg-spec ("--" "serve" "stop") nil)
             (,clime-test-hyg--dorg-spec ("--" "serve" "start" "--json") t)
             (nil ("--" "serve" "start") nil)))
    (let* ((args (copy-sequence (nth 1 cell)))
           (head args)
           (cells (let (c (tail args)) (while tail (push tail c) (setq tail (cdr tail))) c)))
      (ert-info ((format "%S %S" (car cell) (nth 1 cell)))
        (should (eq (nth 2 cell)
                    (and (clime-batch-hygiene--service-p (car cell) args) t)))
        ;; Read-only: same conses, same contents.
        (should (eq head args))
        (should (equal (nth 1 cell) args))
        (should (equal cells
                       (let (c (tail args)) (while tail (push tail c) (setq tail (cdr tail))) c)))))))

(provide 'clime-batch-hygiene-tests)
;;; clime-batch-hygiene-tests.el ends here
