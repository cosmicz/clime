;;; clime-install-environment-tests.el --- Fixture isolation controls -*- lexical-binding: t; -*-

;;; Commentary:

;; The child environment is a capability boundary: arbitrary parent variables
;; must not select a helper, a Makefile, or an output outside the owned prefix.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'clime-install-tests)

(defun clime-test-install--poison (ctx)
  "Create owned sibling poison destinations for CTX; return their environment."
  (let* ((root (expand-file-name "poison-sibling" (plist-get ctx :root)))
         (canary (expand-file-name "canary" root))
         (helper (expand-file-name "helper" root))
         (makefile (expand-file-name "Makefile" root)))
    (clime-test-install--write
     helper (format "#!/bin/sh\n: > %s\nexit 91\n" (shell-quote-argument canary)) #o755)
    (clime-test-install--write
     makefile (format "$(shell touch %s)\n" (shell-quote-argument canary)))
    (append
     (mapcar (lambda (pair) (concat (car pair) "=" (expand-file-name (cdr pair) root)))
             '(("PREFIX" . "prefix") ("BINDIR" . "bin") ("DATADIR" . "share")
               ("CLIME_INSTALL_RECORD" . "record") ("CLIME_INSTALL_HISTORY" . "history")))
     (list (concat "CLIME_INSTALL=" helper) (concat "MAKEFILES=" makefile)
           "CLIME_INSTALL_FAIL_AFTER_VERIFY=1"
           "CLIME_INSTALL_FAIL_DURING_PUBLISH=after-runtime"
           "MAKEFLAGS=-e" "GNUMAKEFLAGS=--warn-undefined-variables"
           "UNRELATED_SECRET=must-not-reach-child"))))

(defun clime-test-install--poison-snapshot (ctx)
  "Return paths, modes and bytes below CTX's owned poison sibling."
  (let ((root (expand-file-name "poison-sibling" (plist-get ctx :root))))
    (mapcar (lambda (file)
              (list (file-relative-name file root) (file-modes file)
                    (if (file-directory-p file) :directory
                      (with-temp-buffer
                        (set-buffer-multibyte nil)
                        (insert-file-contents-literally file)
                        (buffer-string)))))
            (sort (directory-files-recursively root "." t) #'string<))))

(ert-deftest clime-test-install-environment/only-explicit-child-capabilities ()
  "Parent Make/output hooks and unknown future variables never cross the boundary."
  (clime-test-install-with-fixture ctx
    (let* ((poison (clime-test-install--poison ctx))
           (process-environment (append poison process-environment))
           (environment (clime-test-install--environment ctx '("INTENTIONAL=value"))))
      (dolist (assignment poison)
        (let ((name (car (split-string assignment "="))))
          (should-not (cl-find-if (lambda (item) (string-prefix-p (concat name "=") item))
                                 environment))))
      (should (member "INTENTIONAL=value" environment))
      (should (member (concat "HOME=" (plist-get ctx :home)) environment))
      (should (member (concat "TMPDIR=" (plist-get ctx :tmp)) environment))
      (should (member (concat "PATH=" (plist-get ctx :emacs-bin)
                             ":/usr/bin:/bin:/usr/sbin:/sbin") environment))
      (should (equal '("HOME" "INTENTIONAL" "LANG" "LC_ALL" "PATH" "TMPDIR")
                     (sort (mapcar (lambda (item) (car (split-string item "=")))
                                   environment) #'string<))))))

(provide 'clime-install-environment-tests)
;;; clime-install-environment-tests.el ends here
