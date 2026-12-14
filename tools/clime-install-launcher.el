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

(defun clime-install-launcher--validate-pre-eval (text)
  "Return TEXT if it is exactly one Emacs Lisp form on one line, else signal.
Nil or empty TEXT means no form and returns nil.  Only spaces or tabs may
follow the form: the whole remainder is matched, because Emacs's own
--eval trailing check searches from the end and so accepts anything.  The
form is read, never evaluated."
  (unless (or (null text) (string-empty-p text))
    (when (string-match-p "[\n\r]" text)
      (error "INSTALL_PRE_EVAL must be one line"))
    (let ((end (condition-case err
                   (cdr (read-from-string text))
                 (error (error "INSTALL_PRE_EVAL does not read as a form: %s"
                               (error-message-string err))))))
      (unless (string-match-p "\\`[ \t]*\\'" (substring text end))
        (error "INSTALL_PRE_EVAL must be exactly one form, found more after it: %s"
               (string-trim (substring text end)))))
    text))

(defun clime-install-launcher-validate-from-environment ()
  "Validate INSTALL_PRE_EVAL for the install helper; exit 1 if it is invalid."
  (condition-case err
      (clime-install-launcher--validate-pre-eval (getenv "INSTALL_PRE_EVAL"))
    (error
     (princ (format "clime install: %s\n" (error-message-string err))
            #'external-debugging-output)
     (kill-emacs 1))))

(defun clime-install-launcher--runtime-source (feature entry-function lib-dirs
                                                       &optional pre-eval)
  "Return a source trampoline for FEATURE ENTRY-FUNCTION and LIB-DIRS.
The generated wrapper loads this source text.  It narrows `load-path' to the
installed runtime plus the launcher Emacs's own lisp tree before requiring the
application, then invokes the declared entry exactly once.  PRE-EVAL, the
validated app form text, runs between the two as its own top-level form, so it
cannot see the isolation's locals.  It stays text, evaluated from the same
bytes the caller declared, rather than a reprinted object."
  (let ((isolation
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
                            (nreverse standard-paths))))))
        (entry `(progn (require ',(intern feature))
                       (funcall #',(intern entry-function)))))
    (concat ";;; generated installed-runtime trampoline -- do not edit\n"
            (if pre-eval
                (concat (prin1-to-string isolation) "\n"
                        (prin1-to-string `(eval (car (read-from-string ,pre-eval)) t))
                        "\n" (prin1-to-string entry))
              ;; Without an app form the trampoline keeps its original
              ;; single form, byte for byte.
              (prin1-to-string (append isolation (cdr entry))))
            "\n")))

(defun clime-install-launcher-write-from-environment ()
  "Generate one installed launcher from the install helper environment."
  (let* ((target (clime-install-launcher--required-environment "CLIME_INSTALL_TARGET"))
         (feature (clime-install-launcher--required-environment "FEATURE"))
         (entry-function
          (clime-install-launcher--required-environment "ENTRY_FUNCTION"))
         (lib-dirs (split-string (or (getenv "LIB_DIRS") "") " " t))
         (pre-eval (clime-install-launcher--validate-pre-eval
                    (getenv "INSTALL_PRE_EVAL")))
         (load-paths
          (concat " -L \"$D/..\""
                  (mapconcat (lambda (dir) (format " -L \"$D/../%s\"" dir))
                             lib-dirs ""))))
    (with-temp-file target
      (insert (clime-install-launcher--runtime-source
               feature entry-function lib-dirs pre-eval)))
    ;; The application may retain a source-file main guard keyed by this
    ;; variable.  Clear it in the generated process so this trampoline is the
    ;; sole entry owner rather than dispatching once during `require' and once
    ;; below.
    (clime-make--write-shebang target '("CLIME_MAIN_APP=") load-paths t t
                               (list clime-install-launcher--native-code-guard))))

(provide 'clime-install-launcher)
;;; clime-install-launcher.el ends here
