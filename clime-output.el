;;; clime-output.el --- Output protocol for clime  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cosmin Octavian

;; Author: Cosmin Octavian <cosmicz@protonmail.com>

;; SPDX-License-Identifier: MIT
;; This file is not part of GNU Emacs.

;;; Commentary:

;; Format-driven output protocol.  Every output mode is a
;; `clime-output-format' — including the default text mode.  The active
;; format struct encapsulates all output behavior: encoding, error
;; handling, accumulation, finalization.
;;
;; `clime-out--active-format' is always non-nil (defaults to text).
;; Handlers call `clime-out', `clime-out-error', and
;; `clime-out-emit' which dispatch through the active format.
;;
;; In buffered mode (streaming=nil), items and errors accumulate in
;; `clime-out--items' and `clime-out--errors'.  After the handler
;; returns, `clime-out--flush' passes both to the format's finalize
;; function which controls the output envelope.
;;
;; JSON encoding conventions:
;;   nil     → JSON null
;;   :json-false → JSON false
;;   vectors → JSON arrays (use [] for empty array, NOT nil)
;;   plists/alists → JSON objects

;;; Code:

(require 'json)
(require 'clime-core)

(declare-function clime-result-exit-code "clime-run" (result))

;;; ─── JSON Encoding ────────────────────────────────────────────────────

(defun clime-json-encode (data)
  "Encode DATA as a JSON string.
Thin wrapper around `json-encode'.  See commentary for encoding
conventions (nil→null, vectors→arrays, :json-false→false)."
  (json-encode data))

;;; ─── Default Format ───────────────────────────────────────────────────

(defconst clime-output-default-format
  (clime-make-output-format
   :name 'text
   :flags '("--text")
   :streaming t
   :encoder (lambda (data) (format "%s" data))
   :error-handler (lambda (msg) (message "Error: %s" msg)))
  "Default text output format.  Always-streaming, princ-based.
Not a CLI option — just a behavior container for text mode.")

;;; ─── Legacy Aliases (must precede defvar of targets) ─────────────────

(defvaralias 'clime--active-output-format 'clime-out--active-format)
(defvaralias 'clime--output-items 'clime-out--items)
(defvaralias 'clime--output-errors 'clime-out--errors)

;;; ─── Dynamic State ────────────────────────────────────────────────────

(defvar clime-out--active-format clime-output-default-format
  "The active output format struct.
Always non-nil.  Bound by `clime-run' to the detected format or
the default text format.")

(defvar clime-out--items nil
  "Accumulated output items (buffered mode only).
Items are appended in emission order.")

(defvar clime-out--errors nil
  "Accumulated error strings (buffered mode only).
Errors are appended in chronological order.")

;;; ─── Active Format Query ──────────────────────────────────────────────

(defun clime-out-format ()
  "Return the name symbol of the active output format.
E.g. `text', `json', `yaml'.  Handlers use this to branch on
output format: (eq (clime-out-format) \\='json)."
  (clime-output-format-name clime-out--active-format))

;;; ─── Output Functions ─────────────────────────────────────────────────

(defun clime-out (data &rest keys)
  "Output DATA via the active format.
KEYS is an optional plist.  Recognized keys:
  :text STRING — in text mode, emit STRING (with newline) instead
                 of encoding DATA.  Ignored by structured formats.
Streaming: encode and princ immediately.
Buffered: append to `clime-out--items' (flushed later)."
  (let ((fmt clime-out--active-format))
    (if (clime-output-format-streaming fmt)
        (let ((text (plist-get keys :text)))
          (if (and text (eq (clime-output-format-name fmt) 'text))
              (princ (concat text "\n"))
            (princ (funcall (clime-output-format-encoder fmt) data))))
      (setq clime-out--items (nconc clime-out--items (list data)))))
  data)

(defun clime-out-text (text)
  "Emit TEXT with newline in text mode; no-op for structured formats.
Use for headers, labels, and decoration with no structured equivalent."
  (when (eq (clime-output-format-name clime-out--active-format) 'text)
    (princ (concat text "\n")))
  nil)

(defun clime-out-error (msg)
  "Report error MSG via the active format.
Streaming: dispatches to the format's error-handler (immediate).
Buffered: appends to `clime-out--errors' (handled at finalize)."
  (let ((fmt clime-out--active-format))
    (if (clime-output-format-streaming fmt)
        (funcall (clime-output-format-error-handler fmt) msg)
      (setq clime-out--errors (nconc clime-out--errors (list msg))))))

(defun clime-out-emit (data)
  "Emit DATA immediately, bypassing the accumulator.
Always encodes via the active format's encoder."
  (princ (funcall (clime-output-format-encoder clime-out--active-format) data))
  data)

;;; ─── Finalize ─────────────────────────────────────────────────────────

(defun clime-out--encodable-details (details)
  "Return DETAILS whole when JSON-encodable, otherwise an unavailable marker."
  (condition-case nil
      (progn (clime-json-encode details) details)
    (error '((unavailable . t)))))

(defun clime-out--default-buffered-p (format)
  "Return non-nil when FORMAT uses default buffered boundary rendering.
Custom finalizers and error callbacks retain ownership of their output."
  (and (not (clime-output-format-streaming format))
       (null (clime-output-format-finalize format))
       (eq (clime-output-format-error-handler format) #'clime--default-output-error)))

(defconst clime-output-default-response-contract
  '(:summary "Check ok before reading data.  Success has error=null; failure has data=null and error.reason/error.message with optional error.details.  Emitted items form a data array; otherwise data is the handler return.  Check the exit status; diagnostics belong on stderr."
    :success-example "{\"ok\":true,\"data\":{\"value\":1},\"error\":null}"
    :failure-example "{\"ok\":false,\"data\":null,\"error\":{\"reason\":\"refused\",\"message\":\"Refused\"}}")
  "Canonical documentation of the default buffered response boundary.")

(defun clime-output-response-contract (format)
  "Return the static response contract of output FORMAT.
The returned plist adds :kind (default, custom or unspecified).  Unknown
encoders get logical examples, never a promise about serialized JSON.
No output callback is executed.  Revalidate mutable declaration data."
  (let ((declared (clime-output-format-response-contract format)))
    (clime-output-validate-response-contract declared)
    (cond
     ((clime-out--default-buffered-p format)
      (if (eq (clime-output-format-encoder format) #'clime--default-output-encode)
          (cons :kind (cons 'default (copy-sequence clime-output-default-response-contract)))
        (list :kind 'default
              :summary (concat (plist-get clime-output-default-response-contract :summary)
                               "  Serialization is encoder-specific; examples show logical fields.")
              :success-example "ok=true; data=handler return or emitted items; error=null"
              :failure-example "ok=false; data=null; error={reason,message,optional details}")))
     (declared (cons :kind (cons 'custom (copy-sequence declared))))
     (t (list :kind 'unspecified :summary
              "Response contract is app-specific/unspecified; consult the application's guidance.")))))

(defun clime-out--finalize-default (items retval errors &optional result)
  "Wrap buffered output in exactly ok, data and error members.
ITEMS is a list of accumulated `clime-out' items (may be nil).
RETVAL is the handler's return value.
ERRORS is a list of error strings (may be nil).
RESULT, when supplied, is the canonical outcome and typed-error authority.
Without RESULT, ERRORS use the fixed reason clime-out-error.
Successful ITEMS always form a vector and override RETVAL.  Empty success
has null data.  Failure discards payload; encodable details are preserved whole."
  (let* ((failure (if result (/= 0 (clime-result-exit-code result)) errors))
         (typed (and failure
                     (if result (clime-dispatch-response-error result)
                       (list :reason 'clime-out-error :message (format "%s" (car errors))))))
         (details (plist-get typed :details)))
    `((ok . ,(if failure :json-false t))
      (data . ,(unless failure (if items (vconcat items) retval)))
      (error . ,(when failure
                  (append (list (cons 'reason (plist-get typed :reason))
                                (cons 'message (plist-get typed :message)))
                          (when details
                            (list (cons 'details (clime-out--encodable-details details))))))))))

(defun clime-out--finalize-accepts-result-p (fn)
  "Return non-nil when finalizer FN accepts a fourth RESULT argument.
True only for a fixed maximum of at least four with at most four required
arguments.  `&rest' finalizers deliberately keep the three-argument call so
an existing variadic finalizer never gains an extra positional argument."
  (let ((arity (func-arity fn)))
    (and (<= (car arity) 4)
         (integerp (cdr arity))
         (>= (cdr arity) 4))))

(defun clime-out--flush (finalize retval &optional result)
  "Flush accumulated output using FINALIZE function.
FINALIZE receives (items retval errors) and returns data to encode; a
finalizer that accepts four arguments also receives RESULT, the canonical
pre-render `clime-dispatch-response' (borrowed, read-only).
Defaults to `clime-out--finalize-default'.
RETVAL is the handler's return value (passed through to finalize).
Reads items from `clime-out--items' and errors from `clime-out--errors'."
  (let* ((items clime-out--items)
         (errors clime-out--errors)
         (fn (or finalize #'clime-out--finalize-default))
         (data (if (clime-out--finalize-accepts-result-p fn)
                   (funcall fn items retval errors result)
                 (funcall fn items retval errors))))
    (setq clime-out--items nil)
    (setq clime-out--errors nil)
    (when data
      (princ (funcall (clime-output-format-encoder clime-out--active-format) data)))))

;;; ─── Backward Compatibility ───────────────────────────────────────────

(defalias 'clime-output 'clime-out)
(defalias 'clime-output-error 'clime-out-error)
(defalias 'clime-output-stream 'clime-out-emit)
(defalias 'clime-output-text 'clime-out-text)
(defalias 'clime-output-name 'clime-out-format)
(make-obsolete 'clime-output 'clime-out "0.5.0")
(make-obsolete 'clime-output-error 'clime-out-error "0.5.0")
(make-obsolete 'clime-output-stream 'clime-out-emit "0.5.0")
(make-obsolete 'clime-output-text 'clime-out-text "0.5.0")
(make-obsolete 'clime-output-name 'clime-out-format "0.5.0")

(provide 'clime-output)
;;; clime-output.el ends here
