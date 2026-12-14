;;; clime-install-resource-tests.el --- Installed resource integrity -*- lexical-binding: t; -*-

;;; Commentary:
;; Exercise the public reader against literal on-disk inventories.  Fixtures
;; describe the wire contract independently of the installation writer.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'clime-install-tests)
(require 'clime-self-install-tests)
(require 'clime-install-manifest nil t)

(declare-function clime-install-resource-read "clime-install-manifest"
                  (runtime relative-path max-bytes))

(defun clime-test-resource--write (file bytes)
  "Write literal BYTES to FILE, creating its parents."
  (make-directory (file-name-directory file) t)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert bytes)
    (let ((coding-system-for-write 'no-conversion))
      (write-region (point-min) (point-max) file nil 'silent))))

(defun clime-test-resource--bytes (file)
  "Return the literal bytes in FILE."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun clime-test-resource--inventory (runtime entries)
  "Create an owned RUNTIME containing resource ENTRIES as (PATH . BYTES)."
  (clime-test-resource--write
   (expand-file-name ".clime-install" runtime) "clime-install-v1\n")
  (let ((manifest "app=fixture\nfile=.clime-install\nresource-digest-format=sha256-v1\n"))
    (dolist (entry entries)
      (clime-test-resource--write (expand-file-name (car entry) runtime) (cdr entry))
      (setq manifest
            (concat manifest "file=" (car entry) "\nresource-sha256="
                    (secure-hash 'sha256 (cdr entry)) " " (car entry) "\n")))
    (clime-test-resource--write
     (expand-file-name ".clime-install-manifest" runtime) manifest)))

(cl-defmacro clime-test-resource-with-runtime ((runtime &optional entries) &rest body)
  "Run BODY with an owned RUNTIME populated from ENTRIES."
  (declare (indent 1) (debug ((symbolp &optional form) body)))
  (let ((root (make-symbol "root")))
    `(let* ((,root (make-temp-file "clime-resource-" t))
            (,runtime (expand-file-name "runtime" ,root)))
       (unwind-protect
           (progn
             (clime-test-resource--inventory
              ,runtime ,(or entries ''(("NOTICE" . "abc"))))
             ,@body)
         (delete-directory ,root t)))))

(defun clime-test-resource--read (runtime path limit)
  "Call the public reader with RUNTIME, PATH and LIMIT."
  (should (fboundp 'clime-install-resource-read))
  (clime-install-resource-read runtime path limit))

(defun clime-test-resource--refusal (runtime path limit reason)
  "Assert a typed REASON when reading PATH in RUNTIME with LIMIT."
  (let ((condition (should-error (clime-test-resource--read runtime path limit)
                                :type 'clime-install-resource-error)))
    (should (eq reason (plist-get (cdr condition) :reason)))
    (should-not (plist-member (cdr condition) :bytes))))

(ert-deftest clime-test-install-resource/literal-bytes-and-receipt ()
  "Return the exact binary bytes and hashes of the inventory actually read."
  (let ((payload (unibyte-string 0 255 65 13 10)))
    (clime-test-resource-with-runtime (runtime (list (cons "data/payload" payload)))
      (let* ((manifest (clime-test-resource--bytes
                        (expand-file-name ".clime-install-manifest" runtime)))
             (result (clime-test-resource--read runtime "data/payload" 5)))
        (should (equal payload (plist-get result :bytes)))
        (should-not (multibyte-string-p (plist-get result :bytes)))
        (should (equal (secure-hash 'sha256 payload)
                       (plist-get result :resource-sha256)))
        (should (equal (secure-hash 'sha256 manifest)
                       (plist-get result :manifest-sha256)))
        (should (equal "data/payload" (plist-get result :relative-path)))
        (should (equal (directory-file-name (file-truename runtime))
                       (directory-file-name (plist-get result :runtime-root))))))))

(ert-deftest clime-test-install-resource/empty-and-exact-resource-boundary ()
  "Zero bytes and exactly MAX-BYTES succeed; one byte over refuses."
  (clime-test-resource-with-runtime (runtime '(("EMPTY" . "") ("NOTICE" . "abc")))
    (should (equal "" (plist-get (clime-test-resource--read runtime "EMPTY" 0) :bytes)))
    (should (equal "abc" (plist-get (clime-test-resource--read runtime "NOTICE" 3) :bytes)))
    (clime-test-resource--refusal runtime "NOTICE" 2 'resource-too-large)))

(ert-deftest clime-test-install-resource/no-last-good-fallback ()
  "A successful read cannot authorize later changed resource bytes."
  (clime-test-resource-with-runtime (runtime)
    (should (equal "abc" (plist-get (clime-test-resource--read runtime "NOTICE" 3) :bytes)))
    (clime-test-resource--write (expand-file-name "NOTICE" runtime) "xyz")
    (clime-test-resource--refusal runtime "NOTICE" 3 'digest-mismatch)
    (clime-test-resource--inventory runtime '(("NOTICE" . "xyz")))
    (should (equal "xyz" (plist-get (clime-test-resource--read runtime "NOTICE" 3) :bytes)))))

(ert-deftest clime-test-install-resource/closed-manifest-binding ()
  "Reject malformed or ambiguous inventory bindings without policy bytes."
  (dolist (case '((legacy unsupported-format)
                  (version unsupported-format)
                  (duplicate-marker duplicate-record)
                  (duplicate-digest duplicate-record)
                  (duplicate-file duplicate-record)
                  (missing-file unlisted-resource)
                  (missing-digest unlisted-resource)
                  (bad-hash malformed-manifest)
                  (unknown-resource-record malformed-manifest)))
    (ert-info ((format "%S" (car case)))
      (clime-test-resource-with-runtime (runtime)
        (let* ((file (expand-file-name ".clime-install-manifest" runtime))
               (original (clime-test-resource--bytes file))
               (digest-line (concat "resource-sha256="
                                    "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
                                    " NOTICE\n"))
               (changed
                (pcase (car case)
                  ('legacy (replace-regexp-in-string "resource-[^\n]*\n" "" original))
                  ('version (string-replace "sha256-v1" "sha256-v9" original))
                  ('duplicate-marker (concat original "resource-digest-format=sha256-v1\n"))
                  ('duplicate-digest (concat original digest-line))
                  ('duplicate-file (concat original "file=NOTICE\n"))
                  ('missing-file (string-replace "file=NOTICE\n" "" original))
                  ('missing-digest (string-replace digest-line "" original))
                  ('bad-hash (string-replace "ba7816bf" "za7816bf" original))
                  ('unknown-resource-record (concat original "resource-mystery=value\n")))))
          (should-not (equal original changed))
          (clime-test-resource--write file changed)
          (clime-test-resource--refusal runtime "NOTICE" 3 (cadr case)))))))

(ert-deftest clime-test-install-resource/manifest-closure-covers-unrequested-digests ()
  "A digest for any path without its file entry refuses every read."
  (clime-test-resource-with-runtime (runtime)
    (let ((file (expand-file-name ".clime-install-manifest" runtime)))
      (clime-test-resource--write
       file (concat (clime-test-resource--bytes file)
                    "resource-sha256=" (make-string 64 ?0) " GHOST\n"))
      (clime-test-resource--refusal runtime "NOTICE" 3 'unlisted-resource))))

(ert-deftest clime-test-install-resource/marker-and-missing-files ()
  "Ownership marker and required files are checked on every read."
  (dolist (case '((".clime-install" invalid-runtime)
                  (".clime-install-manifest" missing-manifest)
                  ("NOTICE" missing-resource)))
    (clime-test-resource-with-runtime (runtime)
      (delete-file (expand-file-name (car case) runtime))
      (clime-test-resource--refusal runtime "NOTICE" 3 (cadr case))))
  (clime-test-resource-with-runtime (runtime)
    (clime-test-resource--write (expand-file-name ".clime-install" runtime) "foreign\n")
    (clime-test-resource--refusal runtime "NOTICE" 3 'invalid-runtime)))

(ert-deftest clime-test-install-resource/invalid-arguments-and-paths ()
  "Reject invalid inputs without resolving a different resource."
  (clime-test-resource-with-runtime (runtime)
    (dolist (limit '(-1 1.5 "3" nil))
      (clime-test-resource--refusal runtime "NOTICE" limit 'invalid-argument))
    (dolist (path '("" "/NOTICE" "../NOTICE" "./NOTICE" "a//NOTICE"
                    "a/../NOTICE" "a/./NOTICE" "NOTICE/" "a b" "a\nb"
                    "a*b" "a?b" "a[b]" "é"))
      (ert-info (path)
        (clime-test-resource--refusal runtime path 3 'invalid-path)))))

(ert-deftest clime-test-install-resource/symlink-and-directory-refusals ()
  "Never consume a symlinked file, parent, marker, manifest, or directory."
  (dolist (name '("NOTICE" ".clime-install-manifest" ".clime-install"))
    (clime-test-resource-with-runtime (runtime)
      (let* ((file (expand-file-name name runtime))
             (outside (expand-file-name "outside" (file-name-directory runtime)))
             (bytes (clime-test-resource--bytes file)))
        (clime-test-resource--write outside bytes)
        (delete-file file)
        (make-symbolic-link outside file)
        (clime-test-resource--refusal
         runtime "NOTICE" 3 (if (equal name ".clime-install") 'invalid-runtime 'unsafe-path))
        (should (equal bytes (clime-test-resource--bytes outside))))))
  (clime-test-resource-with-runtime (runtime '(("data/NOTICE" . "abc")))
    (let ((outside (expand-file-name "outside" (file-name-directory runtime))))
      (rename-file (expand-file-name "data" runtime) outside)
      (make-symbolic-link outside (expand-file-name "data" runtime))
      (clime-test-resource--refusal runtime "data/NOTICE" 3 'unsafe-path)))
  (clime-test-resource-with-runtime (runtime)
    (delete-file (expand-file-name "NOTICE" runtime))
    (make-directory (expand-file-name "NOTICE" runtime))
    (clime-test-resource--refusal runtime "NOTICE" 3 'unsafe-path)))

(ert-deftest clime-test-install-resource/symlink-inside-runtime-is-refused ()
  "A symlinked file or parent is refused even when it resolves inside the runtime."
  (clime-test-resource-with-runtime (runtime)
    (let* ((file (expand-file-name "NOTICE" runtime))
           (copy (expand-file-name "NOTICE-copy" runtime))
           (bytes (clime-test-resource--bytes file)))
      (clime-test-resource--write copy bytes)
      (delete-file file)
      (make-symbolic-link copy file)
      (clime-test-resource--refusal runtime "NOTICE" 3 'unsafe-path)
      (should (equal bytes (clime-test-resource--bytes copy)))))
  (clime-test-resource-with-runtime (runtime '(("data/NOTICE" . "abc")))
    (let ((real (expand-file-name "data-real" runtime)))
      (rename-file (expand-file-name "data" runtime) real)
      (make-symbolic-link real (expand-file-name "data" runtime))
      (clime-test-resource--refusal runtime "data/NOTICE" 3 'unsafe-path))))

(ert-deftest clime-test-install-resource/manifest-exact-boundary ()
  "A one-MiB manifest succeeds; one extra byte refuses before parsing."
  (clime-test-resource-with-runtime (runtime)
    (let* ((file (expand-file-name ".clime-install-manifest" runtime))
           (prefix (concat (clime-test-resource--bytes file) "padding="))
           (exact (concat prefix (make-string (- 1048576 (length prefix) 1) ?x) "\n")))
      (should (= 1048576 (length exact)))
      (clime-test-resource--write file exact)
      (should (equal "abc" (plist-get (clime-test-resource--read runtime "NOTICE" 3) :bytes)))
      (clime-test-resource--write file (concat exact "x"))
      (clime-test-resource--refusal runtime "NOTICE" 3 'manifest-too-large))))

(ert-deftest clime-test-install-resource/read-is-bounded-before-allocation ()
  "File read requests carry finite byte bounds, including the overflow byte."
  (clime-test-resource-with-runtime (runtime)
    (let ((original (symbol-function 'insert-file-contents-literally))
          (canonical-root (file-name-as-directory (file-truename runtime)))
          reads)
      (cl-letf (((symbol-function 'insert-file-contents-literally)
                 (lambda (file &optional visit beg end replace)
                   (when (string-prefix-p canonical-root (file-truename file))
                     (push (list (file-name-nondirectory file) beg end) reads))
                   (funcall original file visit beg end replace))))
        (clime-test-resource--read runtime "NOTICE" 3))
      (dolist (name '("NOTICE" ".clime-install-manifest" ".clime-install"))
        (should (= 1 (cl-count name reads :key #'car :test #'equal))))
      (dolist (read reads)
        (should (memq (nth 1 read) '(nil 0)))
        (should (integerp (nth 2 read)))
        (should (<= (nth 2 read)
                    (pcase (car read)
                      ("NOTICE" 4)
                      (".clime-install-manifest" 1048577)
                      (".clime-install" (1+ (length "clime-install-v1\n"))))))))))

(ert-deftest clime-test-install-resource/runtime-is-never-discovered ()
  "A valid current directory or HOME cannot replace the supplied runtime."
  (clime-test-resource-with-runtime (runtime)
    (let ((default-directory (file-name-as-directory runtime))
          (process-environment (cons (concat "HOME=" runtime) process-environment)))
      (clime-test-resource--refusal nil "NOTICE" 3 'invalid-argument)
      ;; A filesystem access bug must fail locally rather than open TRAMP.
      (let* ((remote "/clime-resource-remote:/runtime")
             operations
             (handler (lambda (operation &rest _args)
                        (if (eq operation 'file-remote-p)
                            "/clime-resource-remote:"
                          (push operation operations)
                          (signal 'file-error '("Unexpected remote operation")))))
             (file-name-handler-alist
              (cons (cons "\\`/clime-resource-remote:" handler)
                    file-name-handler-alist)))
        (should (file-remote-p remote))
        (clime-test-resource--refusal remote "NOTICE" 3 'invalid-runtime)
        (should-not operations))
      (clime-test-resource--refusal (expand-file-name "missing" runtime)
                                    "NOTICE" 3 'invalid-runtime))))

(ert-deftest clime-test-install-resource/installer-records-final-resource-bytes ()
  "The actual installer inventories every declared resource's installed bytes."
  (clime-test-install-with-fixture ctx
    (let ((result (clime-test-install--make ctx "install")))
      (ert-info ((plist-get result :output))
        (should (zerop (plist-get result :exit)))))
    (let* ((runtime (plist-get ctx :runtime))
           (manifest (clime-test-resource--bytes
                      (expand-file-name ".clime-install-manifest" runtime)))
           (bytes (clime-test-resource--bytes (expand-file-name "NOTICE" runtime)))
           (lines (split-string manifest "\n" t))
           (entry (concat "resource-sha256=" (secure-hash 'sha256 bytes) " NOTICE")))
      (should (= 1 (cl-count "resource-digest-format=sha256-v1" lines :test #'equal)))
      (should (= 1 (cl-count entry lines :test #'equal)))
      (should (equal (clime-test-install--runtime-inventory ctx)
                     (clime-test-install--manifest-files ctx)))
      (rename-file (plist-get ctx :build)
                   (expand-file-name "source unavailable" (plist-get ctx :root)))
      (should (equal bytes (plist-get (clime-test-resource--read
                                       runtime "NOTICE" (length bytes)) :bytes))))))

(ert-deftest clime-test-install-resource/installer-hashes-stage-after-source-drift ()
  "Compilation-time source drift cannot replace the staged resource digest."
  (clime-test-install-with-fixture ctx
    (let* ((source (expand-file-name "NOTICE" (plist-get ctx :build)))
           (entry (expand-file-name "fixture.el" (plist-get ctx :build)))
           (original (clime-test-resource--bytes source))
           (changed "source changed after staging\n"))
      (should-not (equal original changed))
      (clime-test-install--write
       entry (concat (clime-test-install--text entry) "\n"
                     (prin1-to-string
                      `(eval-when-compile
                         (with-temp-file ,source (insert ,changed)))) "\n"))
      (let ((result (clime-test-install--make ctx "install")))
        (ert-info ((plist-get result :output))
          (should (zerop (plist-get result :exit)))))
      (should (equal changed (clime-test-resource--bytes source)))
      (let* ((runtime (plist-get ctx :runtime))
             (result (clime-test-resource--read runtime "NOTICE" (length original))))
        (should (equal original (plist-get result :bytes)))
        (should (equal (secure-hash 'sha256 original)
                       (plist-get result :resource-sha256)))
        (should-not (equal (secure-hash 'sha256 changed)
                           (plist-get result :resource-sha256)))))))

(ert-deftest clime-test-install-resource/installed-reader-origin-without-source ()
  "A fresh process loads the shipped reader and reads an owned resource."
  (clime-test-self-install-with-fixture ctx
    (clime-test-self-install--ok (clime-test-self-install--make ctx "install"))
    (let* ((runtime (plist-get ctx :runtime))
           (bytes (clime-test-resource--bytes (expand-file-name "LICENSE" runtime)))
           (manifest (clime-test-resource--bytes
                      (expand-file-name ".clime-install-manifest" runtime)))
           (decoy (expand-file-name "decoy" (plist-get ctx :root))))
      (clime-test-self-install--hide-source ctx)
      (clime-test-install--write
       (expand-file-name "clime-install-manifest.el" decoy)
       "(error \"ambient resource reader admitted\")\n")
      (should-not (file-exists-p (plist-get ctx :build)))
      (let ((output
             (clime-test-self-install--ok
              (clime-test-install--run
               (plist-get ctx :emacs)
               (list "--batch" "-Q" "-L" runtime "--eval"
                     (prin1-to-string
                      `(progn
                         (require 'cl-lib)
                         (require 'clime-install-manifest)
                         (let* ((origin (symbol-file 'clime-install-resource-read 'defun))
                                (history (cl-find-if
                                          (lambda (item)
                                            (member '(provide . clime-install-manifest)
                                                    (cdr item)))
                                          load-history))
                                (result (clime-install-resource-read
                                         ,runtime "LICENSE" ,(length bytes))))
                           (cl-assert (and origin (file-in-directory-p origin ,runtime)))
                           (cl-assert (and (car history)
                                           (file-in-directory-p (car history) ,runtime)))
                           (cl-assert (equal ,bytes (plist-get result :bytes)))
                           (cl-assert (not (multibyte-string-p (plist-get result :bytes))))
                           (cl-assert (equal ,(secure-hash 'sha256 bytes)
                                             (plist-get result :resource-sha256)))
                           (cl-assert (equal ,(secure-hash 'sha256 manifest)
                                             (plist-get result :manifest-sha256)))
                           (princ "resource-origin-ok\n")))))
               (clime-test-install--environment
                ctx (list (concat "EMACSLOADPATH=" decoy ":")))
               (plist-get ctx :outside)))))
        (should (string-match-p "resource-origin-ok" output))))))

(ert-deftest clime-test-install-resource/installer-empty-and-binary-inventories ()
  "Inventory empty declarations and multiple resources without decoding bytes."
  (dolist (entries (list nil
                        (list (cons "EMPTY" "")
                              (cons "data/payload" (unibyte-string 0 255 13 10))
                              (cons "NOTICE" "fixture notice\n"))))
    (ert-info ((format "%S" (mapcar #'car entries)))
      (clime-test-install-with-fixture ctx
        (let ((makefile (expand-file-name "Makefile" (plist-get ctx :build))))
          (dolist (entry entries)
            (clime-test-resource--write
             (expand-file-name (car entry) (plist-get ctx :build)) (cdr entry)))
          (clime-test-install--write
           makefile (concat (clime-test-install--text makefile)
                            "\nRESOURCES := "
                            (mapconcat #'car entries " ") "\n")))
        (let ((result (clime-test-install--make ctx "install")))
          (ert-info ((plist-get result :output))
            (should (zerop (plist-get result :exit)))))
        (let* ((runtime (plist-get ctx :runtime))
               (manifest (clime-test-resource--bytes
                          (expand-file-name ".clime-install-manifest" runtime)))
               (lines (split-string manifest "\n" t)))
          (should (= 1 (cl-count "resource-digest-format=sha256-v1"
                                 lines :test #'equal)))
          (should (= (length entries)
                     (cl-count-if (lambda (line)
                                    (string-prefix-p "resource-sha256=" line))
                                  lines)))
          (should (equal (clime-test-install--runtime-inventory ctx)
                         (clime-test-install--manifest-files ctx)))
          (dolist (entry entries)
            (let ((record (concat "resource-sha256="
                                  (secure-hash 'sha256 (cdr entry)) " " (car entry))))
              (should (= 1 (cl-count record lines :test #'equal)))
              (should (equal (cdr entry)
                             (plist-get (clime-test-resource--read
                                         runtime (car entry) (length (cdr entry)))
                                        :bytes)))))
          (unless entries
            (should-not (file-exists-p (expand-file-name "NOTICE" runtime)))))))))

(ert-deftest clime-test-install-resource/smoke-mutation-preserves-old-tuple ()
  "A smoke that changes a resource cannot publish its stage over the old tuple."
  (clime-test-install-with-fixture ctx
    (should (zerop (plist-get (clime-test-install--make ctx "install") :exit)))
    (let* ((runtime (plist-get ctx :runtime))
           (manifest-file (expand-file-name ".clime-install-manifest" runtime))
           (resource-file (expand-file-name "NOTICE" runtime))
           (before-manifest (clime-test-resource--bytes manifest-file))
           (before-resource (clime-test-resource--bytes resource-file))
           (before-link (file-symlink-p (plist-get ctx :launcher))))
      (clime-test-install--write
       (expand-file-name "fixture.el" (plist-get ctx :build))
       (concat "(defvar fixture-runtime (file-name-directory load-file-name))\n"
               "(defun fixture-entry ()\n"
               "  (with-temp-file (expand-file-name \"NOTICE\" fixture-runtime)\n"
               "    (insert \"changed by smoke\\n\"))\n"
               "  (princ \"smoke ran\\n\"))\n(provide 'fixture)\n"))
      (clime-test-install--write
       (expand-file-name "NOTICE" (plist-get ctx :build)) "replacement resource\n")
      (let ((result (clime-test-install--make ctx "install")))
        (ert-info ((plist-get result :output))
          (should-not (zerop (plist-get result :exit)))
          (should (string-match-p "digest-mismatch" (plist-get result :output)))))
      (should (equal before-resource (clime-test-resource--bytes resource-file)))
      (should (equal before-manifest (clime-test-resource--bytes manifest-file)))
      (should (equal before-link (file-symlink-p (plist-get ctx :launcher)))))))

(ert-deftest clime-test-install-resource/declared-module-and-resource-cannot-escape ()
  "Both families refuse traversal and absolute names before copying anything."
  (dolist (case '(("MODULES" "escaped.el" "(provide 'escaped)\n")
                  ("RESOURCES" "escaped.txt" "replacement\n")))
    (ert-info ((car case))
      (clime-test-install-with-fixture ctx
        (let* ((name (nth 1 case))
               (outside (expand-file-name name (plist-get ctx :root)))
               (sibling (expand-file-name (concat "share/" name) (plist-get ctx :prefix)))
               (makefile (expand-file-name "Makefile" (plist-get ctx :build))))
          (clime-test-install--write outside (nth 2 case))
          (clime-test-install--write sibling "preserve sibling\n")
          (let ((original (clime-test-install--text makefile)))
            ;; Both spellings refer to the same owned source file.
            (dolist (declaration (list (concat "../" name) outside))
              (clime-test-install--write
               makefile (concat original "\n" (car case) " += " declaration "\n"))
              (let ((result (clime-test-install--make ctx "install")))
                (ert-info ((format "%S" (list declaration (plist-get result :output))))
                  (should (equal "preserve sibling\n" (clime-test-resource--bytes sibling)))
                  (should (equal (nth 2 case) (clime-test-resource--bytes outside)))
                  (should-not (zerop (plist-get result :exit)))
                  (should (string-match-p
                           "^clime install: REFUSE reason=invalid-path path="
                           (plist-get result :output)))
                  (should-not (file-exists-p (plist-get ctx :runtime))))))))))))

(ert-deftest clime-test-install-resource/installer-refuses-unsafe-declared-sources ()
  "Modules and resources cannot follow symlink sources or copy directories."
  (dolist (family '("MODULES" "RESOURCES"))
    (dolist (kind '(parent-link file-link directory))
      (ert-info ((format "%S" (list family kind)))
        (clime-test-install-with-fixture ctx
          (let* ((name (if (equal family "MODULES") "extra.el" "payload"))
                 (relative (concat "declared/" name))
                 (parent (expand-file-name "declared" (plist-get ctx :build)))
                 (source (expand-file-name name parent))
                 (outside (expand-file-name "external-source" (plist-get ctx :root)))
                 (outside-file (expand-file-name name outside))
                 (makefile (expand-file-name "Makefile" (plist-get ctx :build)))
                 (bytes "(provide 'extra)\n"))
            (clime-test-resource--write outside-file bytes)
            (pcase kind
              ('parent-link (make-symbolic-link outside parent))
              ('file-link
               (make-directory parent)
               (make-symbolic-link outside-file source))
              ('directory (make-directory source t)))
            (clime-test-install--write
             makefile (concat (clime-test-install--text makefile)
                              "\n" family " += " relative "\n"))
            (let ((result (clime-test-install--make ctx "install")))
              (ert-info ((plist-get result :output))
                (should-not (zerop (plist-get result :exit)))
                (should (string-match-p
                         "^clime install: REFUSE reason=unsafe-path path="
                         (plist-get result :output)))
                (should-not (file-exists-p (plist-get ctx :runtime)))
                (should-not (file-exists-p (plist-get ctx :launcher)))
                (should (equal bytes (clime-test-resource--bytes outside-file)))))))))))

(ert-deftest clime-test-install-resource/declaration-glob-is-not-expanded ()
  "An otherwise valid matching file cannot hide a forbidden declaration glob."
  (clime-test-install-with-fixture ctx
    (let ((makefile (expand-file-name "Makefile" (plist-get ctx :build))))
      (clime-test-install--write
       (expand-file-name "policy.data" (plist-get ctx :build)) "policy\n")
      (clime-test-install--write
       makefile (concat (clime-test-install--text makefile) "\nRESOURCES := *.data\n"))
      (let ((result (clime-test-install--make ctx "install")))
        (ert-info ((plist-get result :output))
          (should-not (zerop (plist-get result :exit)))
          (should (string-match-p
                   "^clime install: REFUSE reason=invalid-path path="
                   (plist-get result :output)))
          (should-not (file-exists-p (plist-get ctx :runtime))))))))

(defun clime-test-resource--literal (directory relative)
  "Return RELATIVE beneath DIRECTORY without home-directory expansion."
  (concat (file-name-as-directory directory) relative))

(ert-deftest clime-test-install-resource/tilde-components-stay-literal ()
  "A component starting with a tilde names a runtime file, never a home."
  (clime-test-resource-with-runtime (runtime)
    (let* ((decoy (expand-file-name "home" (file-name-directory runtime)))
           (process-environment (cons (concat "HOME=" decoy) process-environment))
           (manifest-file (expand-file-name ".clime-install-manifest" runtime))
           (manifest (clime-test-resource--bytes manifest-file)))
      (clime-test-resource--write (expand-file-name "NOTICE" decoy) "decoy")
      (dolist (entry '(("~/NOTICE" . "owned first") ("sub/~" . "owned final")))
        (clime-test-resource--write
         (clime-test-resource--literal runtime (car entry)) (cdr entry))
        (setq manifest
              (concat manifest "file=" (car entry) "\nresource-sha256="
                      (secure-hash 'sha256 (cdr entry)) " " (car entry) "\n")))
      (clime-test-resource--write manifest-file manifest)
      (dolist (entry '(("~/NOTICE" . "owned first") ("sub/~" . "owned final")))
        (ert-info ((car entry))
          (should (equal (cdr entry)
                         (plist-get (clime-test-resource--read
                                     runtime (car entry) (length (cdr entry)))
                                    :bytes)))))
      (should (equal "decoy" (clime-test-resource--bytes
                              (expand-file-name "NOTICE" decoy)))))))

(ert-deftest clime-test-install-resource/cyclic-runtime-is-invalid ()
  "A symlink cycle in the supplied runtime is a typed refusal, not an error."
  (let ((root (make-temp-file "clime-resource-cycle-" t)))
    (unwind-protect
        (let ((first (expand-file-name "first" root))
              (second (expand-file-name "second" root)))
          (make-symbolic-link second first)
          (make-symbolic-link first second)
          (dolist (runtime (list first (expand-file-name "runtime" first)))
            (ert-info (runtime)
              (clime-test-resource--refusal runtime "NOTICE" 3 'invalid-runtime))))
      (delete-directory root t))))

(ert-deftest clime-test-install-resource/installer-keeps-tilde-declarations-literal ()
  "Installer copies, compiles and hashes tilde declarations from the source tree."
  (clime-test-install-with-fixture ctx
    (let* ((build (plist-get ctx :build))
           (home (plist-get ctx :home))
           (makefile (expand-file-name "Makefile" build))
           (module "(defconst tilde-extra \"owned module\")\n(provide 'tilde-extra)\n")
           (payload "owned payload\n"))
      (clime-test-resource--write (clime-test-resource--literal build "~/extra.el") module)
      (clime-test-resource--write (clime-test-resource--literal build "~/payload") payload)
      (clime-test-resource--write (expand-file-name "extra.el" home) "(error \"home module\")\n")
      (clime-test-resource--write (expand-file-name "payload" home) "home payload\n")
      (clime-test-install--write
       makefile (concat (clime-test-install--text makefile)
                        "\nMODULES += ~/extra.el\nRESOURCES += ~/payload\n"))
      (let ((result (clime-test-install--make ctx "install")))
        (ert-info ((plist-get result :output))
          (should (zerop (plist-get result :exit)))))
      (let* ((runtime (plist-get ctx :runtime))
             (lines (split-string (clime-test-resource--bytes
                                   (expand-file-name ".clime-install-manifest" runtime))
                                  "\n" t)))
        (should (equal payload (clime-test-resource--bytes
                                (clime-test-resource--literal runtime "~/payload"))))
        (should (file-regular-p (clime-test-resource--literal runtime "~/extra.elc")))
        (should (member (concat "resource-sha256=" (secure-hash 'sha256 payload)
                                " ~/payload")
                        lines))
        (should (equal (clime-test-install--runtime-inventory ctx)
                       (clime-test-install--manifest-files ctx)))
        (should (equal payload
                       (plist-get (clime-test-resource--read
                                   runtime "~/payload" (length payload))
                                  :bytes))))
      (should (equal "home payload\n"
                     (clime-test-resource--bytes (expand-file-name "payload" home)))))))

(provide 'clime-install-resource-tests)
;;; clime-install-resource-tests.el ends here
