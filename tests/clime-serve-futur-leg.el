;;; clime-serve-futur-leg.el --- C10 Futur leg of top-level dispatch  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This file is not part of GNU Emacs.

;;; Commentary:

;; The consumer-shaped witness for top-level dispatch (acceptance leg C10).
;; Only a fresh batch Emacs started by
;; `clime-test-serve/tl-futur-wait-lawful-only-at-top-level' loads this
;; file, after it has set `futur-use-threads' to nil and loaded the
;; reviewed futur.el by absolute path.  Clime itself never requires Futur.
;;
;; One handler waits on a Futur with `futur-blocking-wait-to-get-result'.
;; Marked top-level, it runs from `clime-serve-run-pending' and an inline
;; request sent during its wait is answered before the Futur delivers.
;; The same handler on an inline route runs inside the network filter,
;; where Futur refuses to block: the mode, not timing, makes the wait lawful.
;; `clime-serve-futur-leg-main' prints one CLIME-C10-RESULT line.

;;; Code:

(require 'cl-lib)
(require 'clime)
(require 'clime-serve)

(declare-function futur-new "futur" (builder))
(declare-function futur-deliver-value "futur" (futur val))
(declare-function futur-blocking-wait-to-get-result "futur" (futur &optional error-fun))

(defvar clime-serve-futur-leg--port nil
  "Port of the running leg server.")

(defvar clime-serve-futur-leg--during nil
  "Client of the inline request sent while the top-level handler waits.")

(defvar clime-serve-futur-leg--during-done-at-delivery nil
  "Whether that inline request was answered when the Futur delivered.")

(defvar clime-serve-futur-leg--events nil
  "Terminal invocation events, newest first.")

(defun clime-serve-futur-leg--send (target)
  "GET TARGET from the leg server without waiting; return a client cell.
The cell is (PROCESS . OUTPUT)."
  (let* ((client (cons nil ""))
         (proc (open-network-stream "clime-futur-leg" nil "127.0.0.1"
                                    clime-serve-futur-leg--port)))
    (setcar client proc)
    (set-process-coding-system proc 'binary 'binary)
    (set-process-filter proc (lambda (_p s) (setcdr client (concat (cdr client) s))))
    (process-send-string
     proc (format "GET %s HTTP/1.1\r\nHost: 127.0.0.1\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
                  target))
    client))

(defun clime-serve-futur-leg--status (client)
  "Return CLIENT's response status once its headers arrived, else nil."
  (let ((out (cdr client)))
    (and (string-search "\r\n\r\n" out)
         (string-match "\\`HTTP/[0-9.]+ \\([0-9]+\\)" out)
         (string-to-number (match-string 1 out)))))

(defun clime-serve-futur-leg--pump-until (pred)
  "Serve input until PRED returns non-nil, for at most ten seconds."
  (let ((deadline (+ (float-time) 10)))
    (while (and (not (funcall pred)) (< (float-time) deadline))
      (accept-process-output nil 0.02))))

(defun clime-serve-futur-leg--wait-handler (ctx)
  "Wait on a Futur delivered after half a second and return \"waited\".
For a top-level request CTX, first send an inline request to the server."
  (let ((futur (futur-new #'ignore)))
    (when (clime-serve-request-deadline ctx)
      (setq clime-serve-futur-leg--during (clime-serve-futur-leg--send "/health")))
    (run-with-timer 0.5 nil
                    (lambda ()
                      (setq clime-serve-futur-leg--during-done-at-delivery
                            (and clime-serve-futur-leg--during
                                 (clime-serve-futur-leg--status clime-serve-futur-leg--during)
                                 t))
                      (futur-deliver-value futur "waited")))
    (futur-blocking-wait-to-get-result futur)))

(defvar clime-serve-futur-leg--app
  (clime-make-app
   :name "futur-leg"
   :children
   (list (cons "health" (clime-make-command :name "health" :handler (lambda (_ctx) "ok")))
         (cons "top" (clime-make-command
                      :name "top" :handler #'clime-serve-futur-leg--wait-handler
                      :adapter-policies '((http . (:dispatch top-level :bound 5)))))
         (cons "inline" (clime-make-command
                         :name "inline" :handler #'clime-serve-futur-leg--wait-handler)))
   :on-invocation (lambda (event) (push event clime-serve-futur-leg--events)))
  "The leg's app: one waiting handler, marked top-level and inline.")

(defun clime-serve-futur-leg-main ()
  "Run the positive and negative legs and print their observations."
  (let* ((server (clime-serve clime-serve-futur-leg--app :port 0))
         (clime-serve-futur-leg--port (process-contact (ws-process server) :service))
         (result nil))
    (unwind-protect
        (let ((top (clime-serve-futur-leg--send "/top")))
          (clime-serve-futur-leg--pump-until
           (lambda () (clime-serve-run-pending server)))
          (clime-serve-futur-leg--pump-until
           (lambda () (clime-serve-futur-leg--status top)))
          (let ((negative (clime-serve-futur-leg--send "/inline")))
            (clime-serve-futur-leg--pump-until
             (lambda () (clime-serve-futur-leg--status negative)))
            (setq result
                  (list :top-status (clime-serve-futur-leg--status top)
                        :top-waited (and (string-match-p "waited" (cdr top)) t)
                        :during-status (and clime-serve-futur-leg--during
                                            (clime-serve-futur-leg--status
                                             clime-serve-futur-leg--during))
                        :during-done-at-delivery clime-serve-futur-leg--during-done-at-delivery
                        :negative-status (clime-serve-futur-leg--status negative)
                        :phases (mapcar #'clime-invocation-event-phase
                                        (reverse clime-serve-futur-leg--events))
                        :negative-error (clime-invocation-event-error-message
                                         (car clime-serve-futur-leg--events))))))
      (clime-serve-stop server))
    (princ (format "CLIME-C10-RESULT: %S\n" result))))

(provide 'clime-serve-futur-leg)
;;; clime-serve-futur-leg.el ends here
