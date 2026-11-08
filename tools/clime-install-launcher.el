;;; clime-install-launcher.el --- Generate installed Clime app launchers -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This file is not part of GNU Emacs.

;;; Commentary:

;; `tools/clime-install' calls this helper at build time.  It deliberately
;; delegates the polyglot wrapper to `clime-make--write-shebang': an installed
;; runtime must not grow a second, subtly different shell/Emacs bootstrap.

;;; Code:

(require 'clime-make)

(defconst clime-install-launcher--native-code-guard "(setq load-no-native t)"
  "Pre-load eval form that keeps an installed launcher on installed bytecode.
Batch Emacs never JIT-compiles, but `load' still swaps an .elc for a
matching .eln anywhere in `native-comp-eln-load-path', including the user's
eln-cache.  An interactive Emacs that loads the installed runtime writes
that cache from compile sessions the installer does not control, and a
library compiled there without a feature whose macros it uses turns those
macros into function calls.  `native-comp-jit-compilation' does not stop
the swap; `load-no-native' does.")

(defun clime-install-launcher--required-environment (name)
  "Return required environment NAME, or signal a precise error."
  (or (getenv name)
      (error "clime install launcher: missing %s" name)))

(defun clime-install-launcher--runtime-source (feature entry-function lib-dirs)
  "Return a source trampoline for FEATURE ENTRY-FUNCTION and LIB-DIRS.
The generated wrapper loads this source text.  It narrows `load-path' to the
installed runtime plus the launcher Emacs's own lisp tree before requiring the
application, then invokes the declared entry exactly once."
  (let ((body
         `(let* ((runtime (file-name-as-directory
                            (expand-file-name ".."
                                              (file-name-directory
                                               (or load-file-name buffer-file-name)))))
                 (standard-library (file-name-as-directory
                                    (file-truename lisp-directory)))
                 (declared ',(cons "." lib-dirs)))
            (let (standard-paths)
              (dolist (path load-path)
                (when (and (file-directory-p path)
                           (file-in-directory-p (file-truename path)
                                                standard-library))
                  (push path standard-paths)))
              (setq load-path
                    (append (mapcar (lambda (path) (expand-file-name path runtime))
                                    declared)
                            (nreverse standard-paths))))
            (require ',(intern feature))
            (funcall #',(intern entry-function)))))
    (concat ";;; generated installed-runtime trampoline -- do not edit\n"
            (prin1-to-string body) "\n")))

(defun clime-install-launcher-write-from-environment ()
  "Generate one installed launcher from the install helper environment."
  (let* ((target (clime-install-launcher--required-environment "CLIME_INSTALL_TARGET"))
         (feature (clime-install-launcher--required-environment "FEATURE"))
         (entry-function
          (clime-install-launcher--required-environment "ENTRY_FUNCTION"))
         (lib-dirs (split-string (or (getenv "LIB_DIRS") "") " " t))
         (load-paths
          (concat " -L \"$D/..\""
                  (mapconcat (lambda (dir) (format " -L \"$D/../%s\"" dir))
                             lib-dirs ""))))
    (with-temp-file target
      (insert (clime-install-launcher--runtime-source feature entry-function lib-dirs)))
    ;; The application may retain a source-file main guard keyed by this
    ;; variable.  Clear it in the generated process so this trampoline is the
    ;; sole entry owner rather than dispatching once during `require' and once
    ;; below.
    (clime-make--write-shebang target '("CLIME_MAIN_APP=") load-paths t t
                               (list clime-install-launcher--native-code-guard))))

(provide 'clime-install-launcher)
;;; clime-install-launcher.el ends here
