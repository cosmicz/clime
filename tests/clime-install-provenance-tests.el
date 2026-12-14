;;; clime-install-provenance-tests.el --- Complete manifest provenance -*- lexical-binding: t; -*-

;;; Commentary:

;; clime-9h1m L8 continuation.  Literal, independently hashed fixture files
;; specify the v2 reader contract; they are not compiled/installed evidence.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'clime-install-tests)
(require 'clime-install-active-tests)
(require 'clime-install-interpreter-tests)
(require 'clime-install-manifest nil t)

(defun clime-test-provenance--bytes (file)
  "Return literal bytes of FILE for the independent fixture oracle."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun clime-test-provenance--fixture ()
  "Return an owned ROOT with literal v2 manifest and all four content classes."
  (let* ((root (make-temp-file "clime provenance " t))
         (files '(".clime-install" "module=unit.el" "module=unit.elc" "bin/fixture" "NOTICE"))
         (binary (clime-test-interpreter--actual))
         (manifest (concat "manifest-format=clime-install-v2\napp=fixture\n"
                           "entry=module=unit.el\nfeature=fixture\nentry_function=fixture-entry\nlib_dirs=\n"
                           "source_revision=unknown\nsource_tree=unknown\nsource_status=unknown\n"
                           "content-digest-format=sha256-v1\nresource-digest-format=sha256-v1\n"
                           "emacs_path=" binary "\nemacs_version=" emacs-version
                           "\nemacs_configuration_sha256=" (clime-test-interpreter--configuration)
                           "\nemacs_binary_sha256="
                           (secure-hash 'sha256 (clime-test-provenance--bytes binary)) "\n")))
    (clime-test-interpreter--write (expand-file-name ".clime-install" root) "clime-install-v1\n")
    (dolist (path (cdr files))
      (clime-test-interpreter--write (expand-file-name path root) (concat path " literal bytes\n")))
    (set-file-modes (expand-file-name "bin/fixture" root) #o755)
    (dolist (path files)
      (setq manifest
            (concat manifest "file=" path "\ncontent-sha256="
                    (secure-hash 'sha256
                                 (clime-test-provenance--bytes (expand-file-name path root)))
                    " " path "\n")))
    (setq manifest
          (concat manifest "resource-sha256="
                  (secure-hash 'sha256 (clime-test-provenance--bytes (expand-file-name "NOTICE" root)))
                  " NOTICE\n"))
    (clime-test-install-active--write (expand-file-name ".clime-install-manifest" root) manifest)
    (set-file-times (expand-file-name ".clime-install-manifest" root)
                    (file-attribute-modification-time (file-attributes binary)))
    root))

(defmacro clime-test-provenance--with-runtime (&rest body)
  "Run BODY with a literal RUNTIME; delete only its owned root afterwards."
  (declare (indent 0) (debug t))
  `(let ((runtime (clime-test-provenance--fixture)))
     (unwind-protect (progn ,@body) (delete-directory runtime t))))

(defun clime-test-provenance--require-api ()
  "Assert the new full-inventory port exists before testing its behavior."
  (should (fboundp 'clime-install-manifest-verify)))

(defun clime-test-provenance--refused (runtime reason)
  "Require a typed REASON from full verification of RUNTIME."
  (let ((condition (should-error (clime-install-manifest-verify runtime)
                                :type 'clime-install-manifest-error)))
    (should (eq reason (plist-get (cdr condition) :reason)))
    (should-not (plist-member (cdr condition) :bytes))))

(defun clime-test-provenance--pin (runtime binary)
  "Bind RUNTIME's independent fixture metadata and stamp to owned BINARY."
  (let* ((manifest (expand-file-name ".clime-install-manifest" runtime))
         (text (clime-test-install--text manifest)))
    (dolist (field (list (cons "emacs_path" binary)
                         (cons "emacs_binary_sha256"
                               (secure-hash 'sha256 (clime-test-provenance--bytes binary)))))
      (setq text (replace-regexp-in-string
                  (concat "^" (car field) "=[^\n]*$")
                  (concat (car field) "=" (cdr field)) text t t)))
    (clime-test-install-active--write manifest text)
    (set-file-times manifest (file-attribute-modification-time (file-attributes binary)))))

(defmacro clime-test-provenance--with-canary (&rest body)
  "Run BODY with an external owned BINARY, CANARY and literal RUNTIME."
  (declare (indent 0) (debug t))
  `(let* ((owned (file-truename (make-temp-file "clime verify interpreter " t)))
          (binary (expand-file-name "selected emacs" owned))
          (canary (expand-file-name "executed" owned)))
     (unwind-protect
         (clime-test-provenance--with-runtime
           ;; The stub ignores tooling arguments and emits only closed identity
           ;; data.  Its invocation is observable independently of the refusal.
           (clime-test-interpreter--write
            binary
            (format "#!/bin/sh\n: > %s\nprintf '%%s' %s\n"
                    (shell-quote-argument canary)
                    (shell-quote-argument
                     (prin1-to-string
                      (list :path binary :version "0.0-owned-stub"
                            :configuration-sha256 (clime-test-interpreter--configuration))))) t)
           (clime-test-provenance--pin runtime binary)
           ,@body)
       (delete-directory owned t))))

(ert-deftest clime-test-install-provenance/same-stamp-replacement-refuses-before-query ()
  "Equal mtimes cannot authorize changed executable bytes or execute the canary."
  (clime-test-provenance--with-canary
    (let ((before (clime-test-provenance--bytes binary))
          (stamp (file-attribute-modification-time (file-attributes binary))))
      (clime-test-interpreter--write binary (concat before "# replacement bytes\n") t)
      (set-file-times binary stamp)
      (should-not (equal before (clime-test-provenance--bytes binary)))
      (should (time-equal-p stamp
                            (file-attribute-modification-time
                             (file-attributes (expand-file-name ".clime-install-manifest" runtime)))))
      (let ((condition (should-error (clime-install-manifest-verify runtime)
                                    :type 'clime-install-manifest-error)))
        (should-not (file-exists-p canary))
        (should (eq 'interpreter-replaced (plist-get (cdr condition) :reason)))))))

(ert-deftest clime-test-install-provenance/missing-interpreter-refuses-without-query ()
  "Removing the owned pin gives interpreter-missing without another command."
  (clime-test-provenance--with-canary
    (should (file-executable-p binary))
    (delete-file binary)
    (clime-test-provenance--refused runtime 'interpreter-missing)
    (should-not (file-exists-p canary))))

(ert-deftest clime-test-install-provenance/matching-binary-version-drift-refuses ()
  "Matching bytes and stamp permit the query, whose wrong version must refuse."
  (clime-test-provenance--with-canary
    (clime-test-provenance--refused runtime 'interpreter-drift)
    (should (file-exists-p canary))))

(ert-deftest clime-test-install-provenance/exact-content-and-unknown-source ()
  "All content classes bind independently; unknown provenance stays explicit."
  (clime-test-provenance--require-api)
  (clime-test-provenance--with-runtime
    (let* ((result (clime-install-manifest-verify runtime))
           (source (plist-get result :source))
           (interpreter (plist-get result :interpreter)))
      (should (= 5 (plist-get result :content-count)))
      (should (equal "unknown" (plist-get source :revision)))
      (should (equal "unknown" (plist-get source :tree)))
      (should (eq 'unknown (plist-get source :status)))
      (should (equal (clime-test-interpreter--actual) (plist-get interpreter :path)))
      (should (equal emacs-version (plist-get interpreter :version)))
      (should (equal (secure-hash 'sha256
                                  (clime-test-provenance--bytes
                                   (expand-file-name ".clime-install-manifest" runtime)))
                     (plist-get result :manifest-sha256))))))

(ert-deftest clime-test-install-provenance/each-content-class-drift-refuses ()
  "A one-byte change in each source/resource/launcher/bytecode class is visible."
  (clime-test-provenance--require-api)
  (dolist (path '("module=unit.el" "module=unit.elc" "bin/fixture" "NOTICE"))
    (clime-test-provenance--with-runtime
      (let* ((file (expand-file-name path runtime))
             (before (clime-test-provenance--bytes file))
             (after (concat "!" (substring before 1))))
        (should-not (equal before after))
        (clime-test-interpreter--write file after)
        (clime-test-provenance--refused runtime 'content-mismatch)))))

(ert-deftest clime-test-install-provenance/missing-and-extra-files-refuse ()
  "The filesystem inventory must equal the listed/digested closure."
  (clime-test-provenance--require-api)
  (dolist (change '(missing extra))
    (clime-test-provenance--with-runtime
      (if (eq change 'missing)
          (delete-file (expand-file-name "module=unit.elc" runtime))
        (clime-test-interpreter--write (expand-file-name "undeclared" runtime) "extra"))
      (clime-test-provenance--refused runtime 'inventory-mismatch))))

(ert-deftest clime-test-install-provenance/inventory-mismatch-names-first-path ()
  "Physical, content and resource binding failures name their first sorted path."
  (dolist (change '(missing extra missing-digest extra-digest swapped-digest orphan-resource))
    (ert-info ((symbol-name change))
      (clime-test-provenance--with-runtime
        (let* ((manifest (expand-file-name ".clime-install-manifest" runtime))
               (before (clime-test-install--text manifest))
               (stamp (file-attribute-modification-time (file-attributes manifest)))
               (expected (if (eq change 'extra-digest) "a-ghost"
                           (if (eq change 'extra) "a-extra" "NOTICE"))))
          (pcase change
            ('missing
             (dolist (path '("module=unit.elc" "NOTICE"))
               (delete-file (expand-file-name path runtime))))
            ('extra
             (dolist (path '("z-extra" "a-extra"))
               (clime-test-interpreter--write (expand-file-name path runtime) "extra")))
            (_
             (let ((after
                    (pcase change
                      ('missing-digest
                       (replace-regexp-in-string "^content-sha256=[^\n]* NOTICE\n" "" before))
                      ('extra-digest
                       (concat before "content-sha256=" (make-string 64 ?0) " a-ghost\n"))
                      ('swapped-digest
                       (replace-regexp-in-string " NOTICE\n" " z-ghost\n" before t t))
                      ('orphan-resource
                       (replace-regexp-in-string
                        "^\\(?:file=NOTICE\\|content-sha256=[^\n]* NOTICE\\)\n" "" before)))))
               (should-not (equal before after))
               (clime-test-install-active--write manifest after)
               (set-file-times manifest stamp))))
          (let ((condition (should-error (clime-install-manifest-verify runtime)
                                        :type 'clime-install-manifest-error)))
            (should (eq 'inventory-mismatch (plist-get (cdr condition) :reason)))
            (should (equal expected (plist-get (cdr condition) :path)))))))))

(ert-deftest clime-test-install-provenance/late-inventory-loss-keeps-path ()
  "A file disappearing after enumeration retains its relative path in the refusal."
  (clime-test-provenance--with-runtime
    (let ((locate (symbol-function 'clime-install-manifest--locate)))
      (cl-letf (((symbol-function 'clime-install-manifest--locate)
                 (lambda (root path unsafe missing)
                   (when (equal path "NOTICE")
                     (delete-file (expand-file-name path runtime)))
                   (funcall locate root path unsafe missing))))
        (let ((condition (should-error (clime-install-manifest-verify runtime)
                                      :type 'clime-install-manifest-error)))
          (should (eq 'inventory-mismatch (plist-get (cdr condition) :reason)))
          (should (equal "NOTICE" (plist-get (cdr condition) :path))))))))

(ert-deftest clime-test-install-provenance/all-scalar-values-refuse-controls ()
  "Even unstructured and optional scalar values reject Unicode record controls."
  (dolist (field '("lib_dirs" "pre_eval" "installed_at"))
    (dolist (control '(9 127 133 #x2028 #x2029))
      (ert-info ((format "%s U+%04X" field control))
        (clime-test-provenance--with-runtime
          (let* ((manifest (expand-file-name ".clime-install-manifest" runtime))
                 (before (clime-test-install--text manifest))
                 (stamp (file-attribute-modification-time (file-attributes manifest)))
                 (base (replace-regexp-in-string (concat "^" field "=[^\n]*\n") "" before)))
            (clime-test-install-active--write
             manifest (concat base field "=" (string control) "\n"))
            (set-file-times manifest stamp)
            (clime-test-provenance--refused runtime 'invalid-metadata)))))))

(ert-deftest clime-test-install-provenance/writer-scalar-cannot-forge-records ()
  "The actual shared writer rejects controls before concatenating scalar data."
  (clime-test-provenance--with-runtime
    (let* ((manifest (expand-file-name ".clime-install-manifest" runtime))
           (identity (mapconcat #'identity
                                (cl-remove-if-not
                                 (lambda (line) (string-prefix-p "emacs_" line))
                                 (split-string (clime-test-install--text manifest) "\n" t)) "\n"))
           (default-directory (file-name-as-directory runtime))
           (environment '("APP=fixture" "ENTRY=module=unit.el" "FEATURE=fixture"
                          "ENTRY_FUNCTION=fixture-entry"))
           (paths '(".clime-install" "module=unit.el" "module=unit.elc" "bin/fixture" "NOTICE")))
      (let ((process-environment (cons "LIB_DIRS=." environment)))
        (clime-install-manifest--record runtime '("NOTICE") paths identity))
      (set-file-times manifest
                      (file-attribute-modification-time (file-attributes (clime-test-interpreter--actual))))
      (should (= 5 (plist-get (clime-install-manifest-verify runtime) :content-count)))
      (dolist (value '("\t" "\nactive_launcher=/forged" "\u0085" "\u2028" "\u2029"))
        (ert-info ((format "%S" value))
          (let ((before (clime-test-provenance--bytes manifest))
                (process-environment (cons (concat "LIB_DIRS=" value) environment)))
            (let ((condition (should-error
                              (clime-install-manifest--record runtime '("NOTICE") paths identity)
                              :type 'clime-install-manifest-error)))
              (should (eq 'invalid-metadata (plist-get (cdr condition) :reason))))
            (should (equal before (clime-test-provenance--bytes manifest)))))))))

(ert-deftest clime-test-install-provenance/closed-metadata-and-first-equals ()
  "Unknown/duplicate v2 fields refuse; equals in a file path remains literal."
  (clime-test-provenance--require-api)
  (dolist (extra '("source_revision=unknown\n" "invented_field=unexpected\n" duplicate-digest))
    (clime-test-provenance--with-runtime
      (let* ((file (expand-file-name ".clime-install-manifest" runtime))
             (before (clime-test-install--text file))
             (stamp (file-attribute-modification-time (file-attributes file))))
        (when (eq extra 'duplicate-digest)
          (should (string-match "^content-sha256=[^\n]*" before))
          (setq extra (concat (match-string 0 before) "\n")))
        (clime-test-install-active--write file (concat before extra))
        (set-file-times file stamp)
        (clime-test-provenance--refused runtime 'invalid-metadata)))))

(ert-deftest clime-test-install-provenance/legacy-is-missing-provenance ()
  "Legacy inventory is not a successful full-integrity verification."
  (clime-test-provenance--require-api)
  (clime-test-provenance--with-runtime
    (clime-test-install-active--write
     (expand-file-name ".clime-install-manifest" runtime) "app=fixture\nfile=NOTICE\n")
    (clime-test-provenance--refused runtime 'missing-provenance)))

(ert-deftest clime-test-install-provenance/content-inventory-bindings-are-exact ()
  "File and content-hash records form exactly the same set, without orphan digests."
  (clime-test-provenance--require-api)
  (dolist (change '(missing-digest missing-file extra-file extra-digest swapped-digest))
    (clime-test-provenance--with-runtime
      (let* ((manifest (expand-file-name ".clime-install-manifest" runtime))
             (before (clime-test-install--text manifest))
             (stamp (file-attribute-modification-time (file-attributes manifest)))
             (after
              (pcase change
                ('missing-digest
                 (replace-regexp-in-string "^content-sha256=[^\n]* NOTICE\n" "" before))
                ('missing-file (replace-regexp-in-string "^file=NOTICE\n" "" before))
                ('extra-file (concat before "file=ghost\n"))
                ('extra-digest
                 (concat before "content-sha256=" (make-string 64 ?0) " ghost\n"))
                ('swapped-digest
                 (replace-regexp-in-string
                  "^\\(content-sha256=[^\n]*\\) NOTICE$" "\\1 ghost" before)))))
        (should-not (equal before after))
        (clime-test-install-active--write manifest after)
        (set-file-times manifest stamp)
        (clime-test-provenance--refused runtime 'inventory-mismatch)))))

(ert-deftest clime-test-install-provenance/owned-metadata-is-bounded-and-read-once ()
  "Full verification reuses bounded owned reads, including the marker's content hash."
  (clime-test-provenance--require-api)
  (clime-test-provenance--with-runtime
    (let* ((root (file-truename runtime))
           (manifest (expand-file-name ".clime-install-manifest" root))
           (marker (expand-file-name ".clime-install" root))
           (stamp (file-attribute-modification-time (file-attributes manifest)))
           (limit 1048576)
           (base (concat (clime-test-install--text manifest) "pre_eval="))
           (padding (- limit (string-bytes (encode-coding-string (concat base "\n") 'utf-8-unix))))
           (read-bytes (symbol-function 'insert-file-contents-literally))
           calls)
      (should (> padding 0))
      (clime-test-install-active--write manifest (concat base (make-string padding ?x) "\n"))
      (set-file-times manifest stamp)
      (should (= limit (file-attribute-size (file-attributes manifest))))
      (cl-letf (((symbol-function 'insert-file-contents-literally)
                 (lambda (file &optional visit begin end replace)
                   (when (member file (list manifest marker))
                     (push (list :file file :begin begin :end end) calls)
                     (should (equal 0 begin))
                     (should (equal (if (equal file manifest) (1+ limit)
                                      (1+ (length "clime-install-v1\n"))) end)))
                   (funcall read-bytes file visit begin end replace))))
        (should (= 5 (plist-get (clime-install-manifest-verify root) :content-count)))
        (should (= 2 (length calls)))
        (let ((coding-system-for-write 'no-conversion))
          ;; Keep the over-limit data otherwise well formed, so removing
          ;; only the size check would admit it rather than hit syntax.
          (write-region "\n" nil manifest t 'silent))
        (should (= (1+ limit) (file-attribute-size (file-attributes manifest))))
        (set-file-times manifest stamp)
        (clime-test-provenance--refused root 'manifest-too-large)
        (should (= 4 (length calls)))))))

(defun clime-test-provenance--git (directory &rest arguments)
  "Run owned fixture git ARGUMENTS in DIRECTORY, requiring success."
  (let ((program (executable-find "git")))
    (with-temp-buffer
      (let ((default-directory (file-name-as-directory directory))
            (process-environment
             (list (concat "HOME=" directory) "PATH=/usr/bin:/bin:/usr/sbin:/sbin"
                   "LANG=en_US.UTF-8" "LC_ALL=en_US.UTF-8"
                   "GIT_CONFIG_GLOBAL=/dev/null" "GIT_CONFIG_NOSYSTEM=1")))
        (let ((exit (apply #'call-process program nil t nil
                           "-c" "core.hooksPath=/dev/null"
                           "-c" "user.name=fixture" "-c" "user.email=fixture@invalid"
                           arguments)))
          (unless (equal 0 exit) (ert-fail (list :exit exit :output (buffer-string))))
          (string-trim (buffer-string)))))))

(ert-deftest clime-test-install-provenance/worktree-and-declared-input-dirty-scope ()
  "A .git file is valid; unrelated files cannot dirty the declared-input identity."
  (should (fboundp 'clime-install-manifest--source-identity))
  (let* ((root (make-temp-file "clime source " t))
         (repo (expand-file-name "repo" root))
         (worktree (expand-file-name "worktree" root)))
    (unwind-protect
        (progn
          (make-directory repo)
          (clime-test-provenance--git repo "init" "-q")
          (clime-test-interpreter--write (expand-file-name "module.el" repo) "before\n")
          (clime-test-interpreter--write (expand-file-name ".gitignore" repo) "ignored.el\n")
          (clime-test-provenance--git repo "add" "module.el" ".gitignore")
          (clime-test-provenance--git repo "commit" "-qm" "fixture")
          (clime-test-provenance--git repo "worktree" "add" "-q" "--detach" worktree "HEAD")
          (should (file-regular-p (expand-file-name ".git" worktree)))
          (clime-test-interpreter--write (expand-file-name "unrelated" worktree) "noise\n")
          (let ((identity (clime-install-manifest--source-identity worktree '("module.el"))))
            (should (equal (clime-test-provenance--git worktree "rev-parse" "HEAD")
                           (plist-get identity :revision)))
            (should (equal (clime-test-provenance--git worktree "rev-parse" "HEAD^{tree}")
                           (plist-get identity :tree)))
            (should (eq 'clean (plist-get identity :status))))
          (clime-test-interpreter--write (expand-file-name "untracked.el" worktree) "declared\n")
          (should (eq 'dirty (plist-get
                             (clime-install-manifest--source-identity
                              worktree '("module.el" "untracked.el")) :status)))
          (clime-test-interpreter--write (expand-file-name "ignored.el" worktree) "declared\n")
          (clime-test-provenance--git worktree "check-ignore" "--quiet" "ignored.el")
          (should (eq 'dirty (plist-get
                             (clime-install-manifest--source-identity
                              worktree '("module.el" "ignored.el")) :status)))
          (clime-test-interpreter--write (expand-file-name "module.el" worktree) "after\n")
          (should (eq 'dirty (plist-get
                             (clime-install-manifest--source-identity worktree '("module.el"))
                             :status))))
      (delete-directory root t))))

(ert-deftest clime-test-install-provenance/non-git-source-is-not-ancestor-git ()
  "A non-repository subdirectory cannot borrow the ancestor revision."
  (should (fboundp 'clime-install-manifest--source-identity))
  (let* ((root (make-temp-file "clime unknown " t))
         (source (expand-file-name "plain" root)))
    (unwind-protect
        (progn
          (clime-test-provenance--git root "init" "-q")
          (clime-test-interpreter--write (expand-file-name "module.el" source) "plain\n")
          (let ((identity (clime-install-manifest--source-identity source '("module.el"))))
            (should (equal "unknown" (plist-get identity :revision)))
            (should (equal "unknown" (plist-get identity :tree)))
            (should (eq 'unknown (plist-get identity :status)))))
      (delete-directory root t))))

(defun clime-test-provenance--dependency-fixture ()
  "Return an owned source with a real local submodule and its upstream."
  (let* ((root (make-temp-file "clime dependency " t))
         (source (expand-file-name "source" root))
         (upstream (expand-file-name "upstream" root))
         (dependency (expand-file-name "lib/dep" source)))
    (condition-case err
        (progn
          (make-directory source)
          (make-directory upstream)
          (clime-test-provenance--git source "init" "-q")
          (clime-test-provenance--git upstream "init" "-q")
          (clime-test-interpreter--write (expand-file-name "root.el" source) "root\n")
          (clime-test-interpreter--write (expand-file-name "unit.el" upstream) "A\n")
          (clime-test-interpreter--write (expand-file-name "second.el" upstream) "second\n")
          (clime-test-provenance--git upstream "add" "unit.el" "second.el")
          (clime-test-provenance--git upstream "commit" "-qm" "dependency A")
          (clime-test-provenance--git source "-c" "protocol.file.allow=always"
                                      "submodule" "add" "-q" upstream "lib/dep")
          (clime-test-provenance--git source "add" "root.el")
          (clime-test-provenance--git source "commit" "-qm" "parent pins A")
          (should (file-regular-p (expand-file-name ".git" dependency)))
          (should-not (file-directory-p (expand-file-name ".git" dependency)))
          (list :root root :source source :upstream upstream :dependency dependency
                :revision (clime-test-provenance--git dependency "rev-parse" "HEAD")))
      (error (delete-directory root t) (signal (car err) (cdr err))))))

(ert-deftest clime-test-install-provenance/selected-dependency-is-not-parent-gitlink ()
  "Record selected dependency B and the distinct parent gitlink A honestly."
  (should (fboundp 'clime-install-manifest--source-identity))
  (let* ((fixture (clime-test-provenance--dependency-fixture))
         (root (plist-get fixture :root))
         (source (plist-get fixture :source))
         (dependency (plist-get fixture :dependency))
         (paths '("root.el" "lib/dep/unit.el" "lib/dep/second.el")))
    (unwind-protect
        (progn
          (let ((a (plist-get fixture :revision)))
            (let* ((before (clime-install-manifest--source-identity source paths))
                   (selected-before (car (plist-get before :dependencies))))
              (should (eq 'clean (plist-get before :status)))
              (should (eq 'clean (plist-get selected-before :status)))
              (should (equal a (plist-get selected-before :revision)))
              (should (equal a (plist-get selected-before :gitlink)))
              (clime-test-interpreter--write (expand-file-name "noise" dependency) "unselected\n")
              (should (equal before (clime-install-manifest--source-identity source paths)))
              (clime-test-interpreter--write (expand-file-name "unit.el" dependency) "working edit\n")
              (let* ((working (clime-install-manifest--source-identity source paths))
                     (selected (car (plist-get working :dependencies))))
                (should-not (equal before working))
                (should (eq 'dirty (plist-get working :status)))
                (should (eq 'dirty (plist-get selected :status)))
                (should (equal a (plist-get selected :revision)))
                (should (equal a (plist-get selected :gitlink))))
              (clime-test-interpreter--write (expand-file-name "unit.el" dependency) "A\n")
              (should (equal before (clime-install-manifest--source-identity source paths)))
              (clime-test-interpreter--write (expand-file-name "unit.el" dependency) "B\n")
              (clime-test-provenance--git dependency "add" "unit.el")
              (clime-test-provenance--git dependency "commit" "-qm" "selected B")
              (let* ((b (clime-test-provenance--git dependency "rev-parse" "HEAD"))
                     (after (clime-install-manifest--source-identity source paths))
                     (selected (car (plist-get after :dependencies))))
                (should-not (equal a b))
                (should-not (equal before after))
                (should (= 1 (length (plist-get after :dependencies))))
                (should (equal "lib/dep" (plist-get selected :path)))
                (should (equal b (plist-get selected :revision)))
                (should (equal (clime-test-provenance--git dependency "rev-parse" "HEAD^{tree}")
                               (plist-get selected :tree)))
                (should (equal a (plist-get selected :gitlink)))
                (should (eq 'clean (plist-get selected :status)))
                (should (eq 'dirty (plist-get after :status))))
              (clime-test-provenance--git dependency "checkout" "--detach" "-q" a)
              (should (equal before (clime-install-manifest--source-identity source paths))))))
      (delete-directory root t))))

(ert-deftest clime-test-install-provenance/untracked-selected-repository-is-explicit ()
  "An untracked or ignored selected clone has an unknown pin and dirty parent."
  (should (fboundp 'clime-install-manifest--source-identity))
  (let* ((fixture (clime-test-provenance--dependency-fixture))
         (source (plist-get fixture :source))
         (nested (expand-file-name "untracked/dep" source))
         (paths '("root.el" "untracked/dep/unit.el")))
    (unwind-protect
        (progn
          (clime-test-provenance--git source "-c" "protocol.file.allow=always" "clone" "-q"
                                      (plist-get fixture :upstream) nested)
          (dolist (ignored '(nil t))
            (when ignored
              (clime-test-interpreter--write (expand-file-name ".gitignore" source) "untracked/\n")
              (clime-test-provenance--git source "add" ".gitignore")
              (clime-test-provenance--git source "commit" "-qm" "ignore selected clone")
              (clime-test-provenance--git source "check-ignore" "--quiet" "untracked/dep"))
            (let* ((identity (clime-install-manifest--source-identity source paths))
                   (selected (car (plist-get identity :dependencies))))
              (should (= 1 (length (plist-get identity :dependencies))))
              (should (equal "untracked/dep" (plist-get selected :path)))
              (should (equal (plist-get fixture :revision) (plist-get selected :revision)))
              (should (equal "unknown" (plist-get selected :gitlink)))
              (should (eq 'clean (plist-get selected :status)))
              (should (eq 'dirty (plist-get identity :status))))))
      (delete-directory (plist-get fixture :root) t))))

(ert-deftest clime-test-install-provenance/transitive-owner-drift-propagates-and-restores ()
  "A selected grandchild uses its immediate parent's pin and dirt propagates."
  (should (fboundp 'clime-install-manifest--source-identity))
  (let* ((fixture (clime-test-provenance--dependency-fixture))
         (source (plist-get fixture :source))
         (parent (plist-get fixture :dependency))
         (nested (expand-file-name "lib/nested" parent))
         (paths '("root.el" "lib/dep/lib/nested/unit.el")))
    (unwind-protect
        (progn
          (clime-test-provenance--git parent "-c" "protocol.file.allow=always"
                                      "submodule" "add" "-q" (plist-get fixture :upstream)
                                      "lib/nested")
          (clime-test-provenance--git parent "commit" "-qm" "add nested selection")
          (clime-test-provenance--git source "add" "lib/dep")
          (clime-test-provenance--git source "commit" "-qm" "pin selected parent")
          (should (file-regular-p (expand-file-name ".git" nested)))
          (let* ((a (clime-test-provenance--git nested "rev-parse" "HEAD"))
                 (before (clime-install-manifest--source-identity source paths))
                 (owners (plist-get before :dependencies)))
            (should (equal '("lib/dep" "lib/dep/lib/nested")
                           (mapcar (lambda (owner) (plist-get owner :path)) owners)))
            (should (eq 'clean (plist-get before :status)))
            (should (eq 'clean (plist-get (car owners) :status)))
            (should (equal a (plist-get (cadr owners) :gitlink)))
            (clime-test-interpreter--write (expand-file-name "noise" nested) "unselected\n")
            (should (equal before (clime-install-manifest--source-identity source paths)))
            (clime-test-interpreter--write (expand-file-name "unit.el" nested) "working edit\n")
            (let* ((working (clime-install-manifest--source-identity source paths))
                   (changed (plist-get working :dependencies)))
              (should-not (equal before working))
              (should (eq 'dirty (plist-get working :status)))
              (should (eq 'dirty (plist-get (car changed) :status)))
              (should (eq 'dirty (plist-get (cadr changed) :status))))
            (clime-test-interpreter--write (expand-file-name "unit.el" nested) "A\n")
            (should (equal before (clime-install-manifest--source-identity source paths)))
            (clime-test-interpreter--write (expand-file-name "unit.el" nested) "new child\n")
            (clime-test-provenance--git nested "add" "unit.el")
            (clime-test-provenance--git nested "commit" "-qm" "selected grandchild B")
            (let* ((b (clime-test-provenance--git nested "rev-parse" "HEAD"))
                   (after (clime-install-manifest--source-identity source paths))
                   (changed (plist-get after :dependencies)))
              (should-not (equal a b))
              (should-not (equal before after))
              (should (eq 'dirty (plist-get after :status)))
              (should (eq 'dirty (plist-get (car changed) :status)))
              (should (eq 'clean (plist-get (cadr changed) :status)))
              (should (equal a (plist-get (cadr changed) :gitlink)))
              (should (equal b (plist-get (cadr changed) :revision))))
            (clime-test-provenance--git nested "checkout" "--detach" "-q" a)
            (should (equal before (clime-install-manifest--source-identity source paths)))))
      (delete-directory (plist-get fixture :root) t))))

(ert-deftest clime-test-install-provenance/stale-git-file-never-borrows-an-ancestor ()
  "A damaged owner locator remains an explicit unknown owner until restored."
  (should (fboundp 'clime-install-manifest--source-identity))
  (let* ((fixture (clime-test-provenance--dependency-fixture))
         (source (plist-get fixture :source))
         (dependency (plist-get fixture :dependency))
         (marker (expand-file-name ".git" dependency))
         (paths '("root.el" "lib/dep/unit.el")))
    (unwind-protect
        (let ((before (clime-install-manifest--source-identity source paths))
              (original (clime-test-install--text marker)))
          (clime-test-interpreter--write marker "gitdir: missing-owned-directory\n")
          (let* ((broken (clime-install-manifest--source-identity source paths))
                 (selected (car (plist-get broken :dependencies))))
            (should-not (equal before broken))
            (should (= 1 (length (plist-get broken :dependencies))))
            (should (equal "lib/dep" (plist-get selected :path)))
            (should (equal "unknown" (plist-get selected :revision)))
            (should (equal "unknown" (plist-get selected :tree)))
            (should (eq 'unknown (plist-get selected :status)))
            (should (eq 'unknown (plist-get broken :status))))
          (clime-test-interpreter--write marker original)
          (should (equal before (clime-install-manifest--source-identity source paths))))
      (delete-directory (plist-get fixture :root) t))))

(ert-deftest clime-test-install-provenance/dependency-owners-are-unique-and-sorted ()
  "The closed v2 dependency record set rejects repeated or unordered owners."
  (clime-test-provenance--require-api)
  (clime-test-provenance--with-runtime
    (let* ((manifest (expand-file-name ".clime-install-manifest" runtime))
           (stamp (file-attribute-modification-time (file-attributes manifest)))
           (records '("dependency=lib/a unknown unknown unknown unknown\n"
                      "dependency=lib/z unknown unknown unknown unknown\n")))
      (dolist (path '("lib/a/unit.el" "lib/z/unit.el"))
        (clime-test-interpreter--write (expand-file-name path runtime) "dependency bytes\n")
        (let ((coding-system-for-write 'utf-8-unix))
          (write-region (concat "file=" path "\ncontent-sha256="
                                (secure-hash 'sha256 "dependency bytes\n") " " path "\n")
                        nil manifest t 'silent)))
      (let ((base (clime-test-install--text manifest)))
        (clime-test-install-active--write manifest (concat base (apply #'concat records)))
        (set-file-times manifest stamp)
        (should (= 7 (plist-get (clime-install-manifest-verify runtime) :content-count)))
        (dolist (changed (list (list (car records) (car records)) (reverse records)))
          (should-not (equal records changed))
          (clime-test-install-active--write manifest (concat base (apply #'concat changed)))
          (set-file-times manifest stamp)
          (clime-test-provenance--refused runtime 'invalid-metadata))))))

(defun clime-test-provenance--source-cwd-environment (home)
  "Return an environment with HOME, TMPDIR and XDG paths under owned HOME."
  (let ((process-environment (copy-sequence process-environment)))
    (setenv "HOME" home)
    (dolist (variable '("TMPDIR" "XDG_CONFIG_HOME" "XDG_CACHE_HOME"
                        "XDG_DATA_HOME" "XDG_STATE_HOME"))
      (let ((directory (expand-file-name variable home)))
        (make-directory directory t)
        (setenv variable directory)))
    process-environment))

(ert-deftest clime-test-install-provenance/source-cwd-manifests-match ()
  "The trusted absolute and HOME-abbreviated cwd produce identical manifests."
  (let* ((fixture (clime-test-provenance--dependency-fixture))
         (root (plist-get fixture :root))
         (source (file-name-as-directory (file-truename (plist-get fixture :source))))
         (stage (expand-file-name "runtime" root))
         (paths '("root.el" "lib/dep/unit.el" "NOTICE"))
         (binary (clime-test-interpreter--actual))
         (interpreter
          (concat "emacs_path=" binary "\nemacs_version=" emacs-version
                  "\nemacs_configuration_sha256=" (clime-test-interpreter--configuration)
                  "\nemacs_binary_sha256="
                  (secure-hash 'sha256 (clime-test-provenance--bytes binary))))
         (default-directory source)
         (process-environment
          (clime-test-provenance--source-cwd-environment (file-truename root)))
         (abbreviated-home-dir nil))
    (unwind-protect
        (progn
          (clime-test-interpreter--write (expand-file-name "NOTICE" source) "notice\n")
          (clime-test-provenance--git source "add" "NOTICE")
          (clime-test-provenance--git source "commit" "-qm" "fixture notice")
          (dolist (path paths)
            (clime-test-interpreter--write
             (expand-file-name path stage)
             (clime-test-provenance--bytes (expand-file-name path source))))
          (clime-test-interpreter--write
           (expand-file-name ".clime-install" stage) "clime-install-v1\n")
          (clime-test-interpreter--write
           (expand-file-name "bin/fixture" stage) "#!/bin/sh\nexit 0\n" t)
          (dolist (pair '(("APP" . "fixture") ("ENTRY" . "root.el")
                          ("FEATURE" . "fixture") ("ENTRY_FUNCTION" . "fixture-entry")
                          ("LIB_DIRS" . "lib/dep")))
            (setenv (car pair) (cdr pair)))
          (setenv "INSTALL_PRE_EVAL" nil)
          (setenv "INSTALL_ACTIVE_LAUNCHER" nil)
          (let ((abbreviated (abbreviate-file-name source))
                (manifest (expand-file-name ".clime-install-manifest" stage))
                absolute-bytes)
            (should (string-prefix-p "~" abbreviated))
            (dolist (cwd (list source abbreviated))
              ;; Require each invocation to produce its own complete manifest.
              (when (file-exists-p manifest) (delete-file manifest))
              (let ((default-directory cwd))
                (should (equal (string-prefix-p "~" cwd)
                               (string-prefix-p "~" default-directory)))
                (clime-install-manifest--record stage '("NOTICE") paths interpreter))
              (set-file-times manifest
                              (file-attribute-modification-time (file-attributes binary)))
              (let* ((bytes (clime-test-provenance--bytes manifest))
                     (verified (clime-install-manifest-verify stage))
                     (identity (plist-get verified :source)))
                (should (= 5 (plist-get verified :content-count)))
                (should (equal (clime-test-provenance--git source "rev-parse" "HEAD")
                               (plist-get identity :revision)))
                (should (equal (clime-test-provenance--git source "rev-parse" "HEAD^{tree}")
                               (plist-get identity :tree)))
                (should (eq 'clean (plist-get identity :status)))
                (should (string-search
                         (format "dependency=lib/dep %s %s clean %s\n"
                                 (plist-get fixture :revision)
                                 (clime-test-provenance--git
                                  (plist-get fixture :dependency) "rev-parse" "HEAD^{tree}")
                                 (plist-get fixture :revision)) bytes))
                ;; No time or stage fields differ: compare every manifest byte.
                (if absolute-bytes
                    (should (equal absolute-bytes bytes))
                  (setq absolute-bytes bytes))))))
      (delete-directory root t))))

(defun clime-test-provenance--source-cwd-refused (function type)
  "Require FUNCTION to refuse an owned HOME-abbreviated runtime with TYPE."
  (let* ((home (make-temp-file "clime-cwd-home-" t))
         (canonical-home (file-truename home))
         (process-environment
          (clime-test-provenance--source-cwd-environment canonical-home))
         (default-directory (file-name-as-directory canonical-home))
         (abbreviated-home-dir nil))
    (unwind-protect
        (clime-test-provenance--with-runtime
          (let ((moved (expand-file-name "runtime" canonical-home)))
            (rename-file runtime moved)
            (setq runtime moved)
            (let ((abbreviated (abbreviate-file-name runtime)))
              (should (string-prefix-p "~/" abbreviated))
              (let ((condition (should-error (funcall function abbreviated) :type type)))
                (should (eq 'invalid-argument (plist-get (cdr condition) :reason)))))))
      (delete-directory home t))))

(ert-deftest clime-test-install-provenance/source-cwd-runtime-root-stays-strict ()
  "The public runtime boundary still refuses caller-supplied tilde names."
  (clime-test-provenance--source-cwd-refused
   #'clime-install-manifest--runtime-root 'clime-install-resource-error))

(ert-deftest clime-test-install-provenance/source-cwd-verify-stays-strict ()
  "Full verification must not expand caller-supplied runtime names."
  (clime-test-provenance--source-cwd-refused
   #'clime-install-manifest-verify 'clime-install-manifest-error))

(ert-deftest clime-test-install-provenance/source-cwd-source-identity-stays-strict ()
  "Direct source-identity callers do not inherit the trusted writer exception."
  (clime-test-provenance--source-cwd-refused
   (lambda (runtime) (clime-install-manifest--source-identity runtime '("NOTICE")))
   'clime-install-manifest-error))

(provide 'clime-install-provenance-tests)
;;; clime-install-provenance-tests.el ends here
