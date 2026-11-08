;;; clime-test-helpers.el --- Test utilities for clime  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Shared test utilities, macros, and helpers.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'json)

(defun clime-test-json-member (name object)
  "Return NAME from decoded OBJECT with symbol or string JSON keys."
  (cdr (or (assq name object) (assoc (symbol-name name) object))))

(defun clime-test-json-envelope (text)
  "Assert TEXT is one complete ok/data/error object, returning its alist.
This reader accepts only the new default contract, with no legacy fallback."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let* ((json-object-type 'alist) (json-false :json-false) (json-null nil)
           (object (json-read)))
      (should (listp object))
      (should (equal (sort (mapcar (lambda (pair) (format "%s" (car pair))) object) #'string<)
                     '("data" "error" "ok")))
      (skip-chars-forward " \t\r\n")
      (should (eobp))
      object)))

(defun clime-test-json-success-data (text)
  "Assert a default success envelope in TEXT and return its data."
  (let ((object (clime-test-json-envelope text)))
    (should (eq t (clime-test-json-member 'ok object)))
    (should-not (clime-test-json-member 'error object))
    (clime-test-json-member 'data object)))

(defun clime-test-json-error (text)
  "Assert a default failure envelope in TEXT and return its typed error."
  (let* ((object (clime-test-json-envelope text))
         (error (clime-test-json-member 'error object)))
    (should (eq :json-false (clime-test-json-member 'ok object)))
    (should-not (clime-test-json-member 'data object))
    (should (stringp (clime-test-json-member 'reason error)))
    (should (stringp (clime-test-json-member 'message error)))
    (should-not (or (assq 'code error) (assoc "code" error)))
    error))

(defun clime-test-json-only-item (text)
  "Assert TEXT contains one emitted success item and return that item."
  (let ((items (clime-test-json-success-data text)))
    (should (vectorp items))
    (should (= 1 (length items)))
    (aref items 0)))

;;; ─── Message Capture ──────────────────────────────────────────────────

(defvar clime-test--message-log 'inactive
  "When a list, captures messages during tests.
Set to `inactive' to disable capturing.")

(defun clime-test--capture-message (fn fmt &rest args)
  "Advice around `message' to capture output during tests.
Calls FN with FMT and ARGS while recording the formatted message."
  (when (and fmt (listp clime-test--message-log))
    (push (apply #'format-message fmt args) clime-test--message-log))
  (apply fn fmt args))

(advice-add 'message :around #'clime-test--capture-message)

;;; ─── Temp Directory ───────────────────────────────────────────────────

(defmacro clime-test-with-temp-dir (&rest body)
  "Execute BODY with a temporary directory as `default-directory'."
  (declare (indent 0) (debug t))
  `(let ((temp-dir (make-temp-file "clime-test-" t)))
     (unwind-protect
         (let ((default-directory (file-name-as-directory temp-dir)))
           ,@body)
       (delete-directory temp-dir t))))

;;; ─── Message Log ──────────────────────────────────────────────────────

(defmacro clime-test-with-messages (&rest body)
  "Execute BODY while capturing messages.
Bind `clime-test--message-log' to a list during execution."
  (declare (indent 0) (debug t))
  `(let ((clime-test--message-log nil))
     ,@body
     (nreverse clime-test--message-log)))

(provide 'clime-test-helpers)
;;; clime-test-helpers.el ends here
