;;; clime-install-interpreter-tests.el --- Pinned interpreter contract -*- lexical-binding: t; -*-

;;; Commentary:

;; Shared interpreter collection and unchanged ordinary-launcher controls.
;; The ten unfinished clime-dxy5 launcher specs are preserved at
;; feature/dxy5-launcher-continuation (e60ade3), per the A2 split ruling.
;; No host binary edit or active alias switch.

;;; Code:

(require 'ert)
(require 'cl-lib)
(let ((load-path (cons (expand-file-name
                       "../tools" (file-name-directory
                                   (or load-file-name buffer-file-name)))
                      load-path)))
  (require 'clime-install-launcher))
(require 'clime-install-manifest nil t)

(defconst clime-test-interpreter--test-directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing this spec and its baseline golden fixture.")

(defun clime-test-interpreter--write (file text &optional executable)
  "Write TEXT to FILE, creating parents; make it EXECUTABLE when requested."
  (make-directory (file-name-directory file) t)
  (with-temp-file file (insert text))
  (when executable (set-file-modes file #o755)))

(defun clime-test-interpreter--actual ()
  "Return the current process's actual canonical Emacs executable."
  (file-truename (expand-file-name invocation-name invocation-directory)))

(defun clime-test-interpreter--configuration ()
  "Return the specified configuration digest, independent of the writer."
  (let ((print-escape-multibyte t) (print-escape-nonascii t)
        (print-level nil) (print-length nil))
    (secure-hash 'sha256
                 (encode-coding-string
                  (prin1-to-string (vector system-configuration system-configuration-options))
                  'utf-8-unix))))

(defun clime-test-interpreter--manifest (ctx &optional path version configuration)
  "Write an owned header for CTX using PATH, VERSION and CONFIGURATION."
  (let* ((root (plist-get ctx :runtime))
         (manifest (expand-file-name ".clime-install-manifest" root))
         (binary (or path (clime-test-interpreter--actual))))
    (clime-test-interpreter--write
     manifest (format "manifest-format=clime-install-v2\napp=fixture\nemacs_path=%s\nemacs_version=%s\nemacs_configuration_sha256=%s\nfile=fixture.el\nfile=bin/fixture\n"
                      binary (or version emacs-version)
                      (or configuration (clime-test-interpreter--configuration))))
    ;; The accepted reference choice must preserve this timestamp across
    ;; generation publication; compare against the actual selected binary.
    (set-file-times manifest
                    (file-attribute-modification-time
                     (file-attributes (if (file-exists-p binary) binary
                                        (clime-test-interpreter--actual)))))))

(defun clime-test-interpreter--fixture ()
  "Create a plain app and generate its installed-style launcher, without install."
  (let* ((root (make-temp-file "clime interpreter " t))
         (runtime (expand-file-name "runtime/" root))
         (launcher (expand-file-name "bin/fixture" runtime))
         (home (expand-file-name "home" root))
         (tmp (expand-file-name "tmp" root))
         (path (expand-file-name "path" root))
         (canary (expand-file-name "unexpected-exec" root))
         (ctx (list :root root :runtime runtime :launcher launcher
                    :home home :tmp tmp :path path :canary canary)))
    (dolist (dir (list (file-name-directory launcher) home tmp path))
      (make-directory dir t))
    (clime-test-interpreter--write
     (expand-file-name ".clime-install" runtime) "clime-install-v1\n")
    (clime-test-interpreter--write
     (expand-file-name "fixture.el" runtime)
     "(defun fixture-entry () (princ \"{\\\"ok\\\":true}\\n\"))\n(provide 'fixture)\n")
    (make-symbolic-link (clime-test-interpreter--actual) (expand-file-name "emacs" path))
    (clime-test-interpreter--manifest ctx)
    (let ((process-environment
           (list (concat "CLIME_INSTALL_TARGET=" launcher)
                 "FEATURE=fixture" "ENTRY_FUNCTION=fixture-entry" "LIB_DIRS=")))
      (clime-install-launcher-write-from-environment))
    (set-file-modes launcher #o755)
    ctx))

(defmacro clime-test-interpreter--with-fixture (&rest body)
  "Run BODY with CTX; remove only its disposable root afterwards."
  (declare (indent 0) (debug t))
  `(let ((ctx (clime-test-interpreter--fixture)))
     (unwind-protect (progn ,@body)
       (delete-directory (plist-get ctx :root) t))))

(ert-deftest clime-test-install-interpreter/nil-default-shebang-is-byte-identical ()
  "The internal installed-interpreter seam cannot change ordinary launchers."
  (let ((golden (expand-file-name "fixtures/clime-install-default-shebang.txt"
                                 clime-test-interpreter--test-directory)))
    (should (equal (with-temp-buffer (insert-file-contents-literally golden) (buffer-string))
                   (clime-make--make-shebang '("CLIME_MAIN_APP=fixture")
                                             " -L \"$D/..\"" t)))))

(ert-deftest clime-test-install-interpreter/selection-pins-binary-not-dispatcher ()
  "The selector records what the invoked Emacs reports, never a wrapper spelling."
  (should (fboundp 'clime-install-interpreter-identity))
  (clime-test-interpreter--with-fixture
    (let ((wrapper (expand-file-name "dispatcher" (plist-get ctx :root))))
      (clime-test-interpreter--write
       wrapper (format "#!/bin/sh\nif test -x %s; then exec %s \"$@\"; else exec %s \"$@\"; fi\n"
                       (shell-quote-argument (expand-file-name "absent primary" (plist-get ctx :root)))
                       (shell-quote-argument (expand-file-name "absent primary" (plist-get ctx :root)))
                       (shell-quote-argument (clime-test-interpreter--actual))) t)
      (let* ((print-length 1) (print-level 1)
             (identity (clime-install-interpreter-identity wrapper)))
        (should (equal (clime-test-interpreter--actual) (plist-get identity :path)))
        (should-not (equal wrapper (plist-get identity :path)))
        (should (equal emacs-version (plist-get identity :version)))
        (should (equal (clime-test-interpreter--configuration)
                       (plist-get identity :configuration-sha256)))
        (should (equal (with-temp-buffer
                         (set-buffer-multibyte nil)
                         (insert-file-contents-literally (clime-test-interpreter--actual))
                         (secure-hash 'sha256 (current-buffer)))
                       (plist-get identity :binary-sha256)))))))

(ert-deftest clime-test-install-interpreter/selection-rejects-malformed-observation ()
  "A tooling command's malformed identity is refused as data, without evaluation."
  (should (fboundp 'clime-install-interpreter-identity))
  (clime-test-interpreter--with-fixture
    (let* ((stub (expand-file-name "bad observer" (plist-get ctx :root)))
           (valid (list :path (clime-test-interpreter--actual) :version emacs-version
                        :configuration-sha256 (clime-test-interpreter--configuration)))
           (good (prin1-to-string valid)))
      (dolist (text (list "(:path 7 :version \"fake\" :configuration-sha256 \"bad\")"
                         (prin1-to-string (append valid (list :version emacs-version)))
                         (prin1-to-string (append valid '(:invented "field")))
                         (concat good " (error \"observer text evaluated\")")))
        (clime-test-interpreter--write
         stub (format "#!/bin/sh\nprintf '%%s\\n' %s\n" (shell-quote-argument text)) t)
        (let ((condition (should-error (clime-install-interpreter-identity stub)
                                      :type 'clime-install-manifest-error)))
          (should (eq 'invalid-metadata (plist-get (cdr condition) :reason))))))))

(provide 'clime-install-interpreter-tests)
;;; clime-install-interpreter-tests.el ends here
