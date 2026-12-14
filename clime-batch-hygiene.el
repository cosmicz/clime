;;; clime-batch-hygiene.el --- Shared batch process policy for clime apps  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cosmin Octavian

;; Author: Cosmin Octavian <cosmicz@protonmail.com>

;; SPDX-License-Identifier: MIT
;; This file is not part of GNU Emacs.

;;; Commentary:

;; One opt-in policy for short-lived `emacs --batch' commands, applied before
;; the application loads, so org-backed apps need not each carry a copy
;; ahead of their own requires.
;;
;; In a short-lived batch process it:
;;
;; - sets `attempt-orderly-shutdown-on-fatal-signal' to nil, so a TERM that
;;   lands during garbage collection terminates the process with the signal's
;;   default action instead of running `kill-emacs-hook' from the signal
;;   handler, which aborts;
;; - sets `org-element-cache-persistent' to nil before Org loads;
;; - once org-persist is loaded, removes only `org-persist-write-all' and
;;   `org-persist-gc' from `kill-emacs-hook'.  `org-persist-clear-storage-maybe'
;;   stays: under -Q it deletes the process's own org-persist-XXXXXX temporary
;;   directory, and stripping it leaked one directory per launch
;;   (observed in production).  `org-persist-directory' is never touched.
;;
;; A declared long-lived service is left exactly as it would have loaded:
;; nothing is set and nothing is registered.  The service distinction is data,
;; read from argv at activation because no application code exists yet:
;;
;;   (:services (("serve" "start")) :value-options ("--root-id"))
;;
;; Activation goes through the existing pre-load injection points, never the
;; application itself: `clime-make init --batch-hygiene' emits the form after
;; the launcher's -L paths and before the app-load eval, and an installed
;; runtime takes the same form as INSTALL_PRE_EVAL.
;;
;; This file requires nothing, not even the rest of Clime, so loading it ahead
;; of the application costs nothing and adds no Org dependency.

;;; Code:

(defvar org-element-cache-persistent)
(declare-function org-persist-write-all "org-persist" (&optional associated))
(declare-function org-persist-gc "org-persist" ())

(defvar clime-batch-hygiene--state nil
  "How this process was classified; the first activation wins.
The value is nil before activation, then `batch', `service' or
`interactive'.")

(defun clime-batch-hygiene--app-argv (args)
  "Return the application argv within ARGS without copying or changing it.
A launcher's own later `--eval' forms precede its \"--\" separator, and a
form is Lisp text, never the bare string \"--\".  So the tail after the first
\"--\" is the application's argv; with no separator it is all of ARGS."
  (let ((separator (member "--" args)))
    (if separator (cdr separator) args)))

(defun clime-batch-hygiene--positionals (args value-options limit)
  "Return up to LIMIT positional tokens of the application argv in ARGS.
Each token in VALUE-OPTIONS consumes the following token as its value; every
other token starting with \"-\" is skipped."
  (let ((tail (clime-batch-hygiene--app-argv args))
        positionals)
    (while (and tail (< (length positionals) limit))
      (let ((token (car tail)))
        (setq tail (cdr tail))
        (cond
         ((member token value-options) (setq tail (cdr tail)))
         ((string-prefix-p "-" token))
         (t (push token positionals)))))
    (nreverse positionals)))

(defun clime-batch-hygiene--service-p (spec args)
  "Return non-nil when ARGS names a service declared in SPEC.
A service path matches when it equals the leading positionals."
  (let ((services (plist-get spec :services))
        (limit 0))
    (dolist (path services) (setq limit (max limit (length path))))
    (when services
      (let ((positionals (clime-batch-hygiene--positionals
                          args (plist-get spec :value-options) limit))
            found)
        (dolist (path services found)
          (when (equal path (butlast positionals (- (length positionals)
                                                    (length path))))
            (setq found t)))))))

(defun clime-batch-hygiene--string-list-p (value)
  "Return non-nil when VALUE is a proper list of strings."
  (and (proper-list-p value)
       (not (memq nil (mapcar #'stringp value)))))

(defun clime-batch-hygiene-spec-error (spec)
  "Return a message describing why SPEC is invalid, or nil when it is valid.
SPEC is a plist with optional :services, a list of command paths (each a
non-empty list of strings), and :value-options, a list of option strings."
  (let ((services (and (proper-list-p spec) (plist-get spec :services))))
    (cond
     ((not (and (proper-list-p spec) (zerop (% (length spec) 2))))
      "spec must be a plist")
     ((let ((keys spec) bad)
        (while keys
          (unless (memq (car keys) '(:services :value-options)) (setq bad t))
          (setq keys (cddr keys)))
        bad)
      "spec keys are :services and :value-options")
     ((not (and (proper-list-p services)
                (not (memq nil (mapcar (lambda (path)
                                         (and (consp path)
                                              (clime-batch-hygiene--string-list-p path)))
                                       services)))))
      ":services must be a list of command paths, each a list of strings")
     ((not (clime-batch-hygiene--string-list-p (plist-get spec :value-options)))
      ":value-options must be a list of strings"))))

(defun clime-batch-hygiene--filter-org-persist ()
  "Remove only the org-persist index writers from `kill-emacs-hook'."
  (remove-hook 'kill-emacs-hook #'org-persist-write-all)
  (remove-hook 'kill-emacs-hook #'org-persist-gc))

(defun clime-batch-hygiene (&optional spec)
  "Apply the short-lived batch policy unless argv names a service in SPEC.
No-op in an interactive Emacs and on every call after the first.  See the
file commentary for the policy and SPEC's shape."
  (let ((reason (clime-batch-hygiene-spec-error spec)))
    (when reason
      (signal 'wrong-type-argument (list 'clime-batch-hygiene reason spec))))
  (unless clime-batch-hygiene--state
    (setq clime-batch-hygiene--state
          (cond
           ((not noninteractive) 'interactive)
           ((clime-batch-hygiene--service-p spec command-line-args-left) 'service)
           (t 'batch)))
    (when (eq clime-batch-hygiene--state 'batch)
      (setq attempt-orderly-shutdown-on-fatal-signal nil
            org-element-cache-persistent nil)
      ;; Runs at once when org-persist is already loaded.
      (with-eval-after-load 'org-persist
        (clime-batch-hygiene--filter-org-persist)))
    clime-batch-hygiene--state))

(provide 'clime-batch-hygiene)
;;; clime-batch-hygiene.el ends here
