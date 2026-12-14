;;; clime-reload-tests.el --- Tests for clime-reload module coverage  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This file is not part of GNU Emacs.

;;; Commentary:

;; `clime-reload' reloads the core module list, then every optional
;; module that is already loaded.  A module missing from both lists is
;; silently left stale, as `clime-skill' once was.

;;; Code:

(require 'ert)
(require 'clime)
(require 'clime-skill)
(require 'clime-install-manifest)
(require 'clime-test-helpers)

(defconst clime-test-reload--root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Root directory of the clime project.")

(defconst clime-test-reload--unlisted '(clime clime-make-main)
  "Module files deliberately absent from the reload lists.
`clime' reloads itself; `clime-make-main' runs `clime-run-batch' on load.")

(ert-deftest clime-test-reload/every-module-listed-once ()
  "Each clime module file is in exactly one reload list."
  (let ((listed (append clime--modules clime--optional-modules)))
    (dolist (file (directory-files clime-test-reload--root nil
                                   "\\`clime\\(?:-[a-z-]+\\)?\\.el\\'"))
      (let ((mod (intern (file-name-sans-extension file))))
        (unless (memq mod clime-test-reload--unlisted)
          (should (equal (list mod (cl-count mod listed))
                         (list mod 1))))))))

(ert-deftest clime-test-reload/reloads-loaded-skill-exporter ()
  "A loaded `clime-skill' is reloaded by `clime-reload'."
  (let* ((original (symbol-function 'clime-skill-manifest))
         (sentinel (lambda (&rest _) 'stale)))
    (unwind-protect
        (progn
          (fset 'clime-skill-manifest sentinel)
          (let ((inhibit-message t))
            (clime-reload))
          (should-not (eq (symbol-function 'clime-skill-manifest) sentinel)))
      (when (eq (symbol-function 'clime-skill-manifest) sentinel)
        (fset 'clime-skill-manifest original)))))

(ert-deftest clime-test-reload/reloads-loaded-install-manifest ()
  "A loaded `clime-install-manifest' is reloaded by `clime-reload'."
  (let* ((original (symbol-function 'clime-install-manifest-valid-path-p))
         (sentinel (lambda (&rest _) 'stale)))
    (unwind-protect
        (progn
          (fset 'clime-install-manifest-valid-path-p sentinel)
          (let ((inhibit-message t))
            (clime-reload))
          (should-not (eq (symbol-function 'clime-install-manifest-valid-path-p)
                          sentinel)))
      (when (eq (symbol-function 'clime-install-manifest-valid-path-p) sentinel)
        (fset 'clime-install-manifest-valid-path-p original)))))

(ert-deftest clime-test-reload/leaves-unloaded-install-manifest-unloaded ()
  "`clime-reload' does not load `clime-install-manifest' when it is absent.
Consumers load the manifest reader from an owned runtime by its own feature,
so reloading clime must not pull it in eagerly."
  (let ((real-featurep (symbol-function 'featurep))
        (loaded nil))
    (cl-letf (((symbol-function 'featurep)
               (lambda (feature &optional subfeature)
                 (and (not (eq feature 'clime-install-manifest))
                      (funcall real-featurep feature subfeature)))))
      (let ((record (lambda (file &rest _) (push file loaded))))
        (advice-add 'load :before record)
        (unwind-protect
            (let ((inhibit-message t))
              (clime-reload))
          (advice-remove 'load record))))
    (should loaded)
    (should-not (cl-find-if (lambda (file)
                              (string-prefix-p "clime-install-manifest."
                                               (file-name-nondirectory file)))
                            loaded))))

(provide 'clime-reload-tests)

;;; clime-reload-tests.el ends here
