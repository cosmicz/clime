;;; clime-pipe.el --- Pipe/stdin transport for clime  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cosmin Octavian

;; Author: Cosmin Octavian <cosmicz@protonmail.com>

;; SPDX-License-Identifier: MIT
;; This file is not part of GNU Emacs.

;;; Commentary:

;; Readable sexp request/response transport for warm Clime workers.  This
;; adapter normalizes pipe frames into `clime-dispatch-request' records,
;; dispatches through `clime-dispatch-run-request', and writes printable
;; response frames.  It does not depend on `clime-serve' or web-server.
;;
;; Frames cross the stream only through `clime-data': requests are decoded
;; by its inert, bounded parser, never by `read', and responses are
;; encoded by its printer under `clime-pipe-frame-limits'.

;; Undeclared top-level input names yield status 400 after route and adapter
;; policy checks.  For extensible data, declare a payload parameter and put
;; dynamic keys inside its value.  Shared admission does not alter decoding.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'clime-core)
(require 'clime-dispatch)
(require 'clime-data)

(defconst clime-pipe-request-tag :clime/pipe-request
  "Tag at the head of pipe request frames.")

(defconst clime-pipe-response-tag :clime/pipe-response
  "Tag at the head of pipe response frames.")

(defconst clime-pipe-version 1
  "Readable pipe protocol version.")

(defconst clime-pipe-frame-limits
  '(:max-bytes 16777216 :max-depth 10000 :max-nodes 1000000
    :max-string-bytes 16777216)
  "`clime-data' limits for one pipe frame, request or response.
Finite bounds on v1 frames that keep the 5000-deep plain-data frames
v1 accepts; a frame past them is a client fault.")

(define-error 'clime-pipe-error "Pipe transport error")

(defun clime-pipe--plist-p (value)
  "Return non-nil when VALUE is a plist.
Total: an improper or circular list is not a plist and never signals."
  (and (proper-list-p value)
       (cl-evenp (length value))
       (cl-loop for (key _val) on value by #'cddr
                always (keywordp key))))

(defun clime-pipe--frame-plist (frame expected-tag)
  "Return payload plist from FRAME after checking EXPECTED-TAG and version."
  (unless (and (consp frame)
               (eq (car frame) expected-tag)
               (equal (cadr frame) clime-pipe-version))
    (signal 'clime-pipe-error
            (list (format "Expected %S version %s frame"
                          expected-tag clime-pipe-version))))
  (let ((payload (cddr frame)))
    (unless (clime-pipe--plist-p payload)
      (signal 'clime-pipe-error
              (list "Pipe frame payload must be a plist")))
    payload))

(defun clime-pipe-frame-id (frame)
  "Return best-effort request id from FRAME, or nil."
  (let ((fields (cdr-safe (cdr-safe frame))))
    (when (clime-pipe--plist-p fields)
      (plist-get fields :id))))

(defun clime-pipe--validate-wire-value (value field)
  "Signal if VALUE under FIELD is not plain pipe wire data.
The data rules are the dispatch port's own
\(`clime-dispatch--wire-data-violation'); this only maps a violation to
`clime-pipe-error' so it becomes a structured 400."
  (when-let* ((reason (clime-dispatch--wire-data-violation value)))
    (signal 'clime-pipe-error
            (list (format "Pipe request %s must be plain data (%s)"
                          field reason)))))

(defun clime-pipe--input-from-frame (input)
  "Convert INPUT plist into a `clime-dispatch-input'."
  (unless (clime-pipe--plist-p input)
    (signal 'clime-pipe-error (list "Pipe input must be a plist")))
  (let ((tail input))
    (while tail
      (unless (memq (car tail) '(:name :value :source :metadata))
        (signal 'clime-pipe-error
                (list (format "Unknown pipe input key %S" (car tail)))))
      (setq tail (cddr tail))))
  (clime-pipe--validate-wire-value (plist-get input :value) ":value")
  (clime-pipe--validate-wire-value (plist-get input :metadata) ":input metadata")
  (clime-make-dispatch-input
   :name (plist-get input :name)
   :value (plist-get input :value)
   :source (or (plist-get input :source) 'pipe)
   :metadata (plist-get input :metadata)))

(defun clime-pipe-request-from-frame (frame)
  "Normalize readable request FRAME into a `clime-dispatch-request'."
  (let* ((payload (clime-pipe--frame-plist frame clime-pipe-request-tag))
         (id (plist-get payload :id))
         (path (plist-get payload :path))
         (inputs (plist-get payload :inputs))
         (metadata (plist-get payload :metadata)))
    (unless (or (null id) (stringp id))
      (signal 'clime-pipe-error (list "Pipe request :id must be a string")))
    (unless (and (listp path) (cl-every #'stringp path))
      (signal 'clime-pipe-error
              (list "Pipe request :path must be a list of strings")))
    (unless (or (null inputs) (listp inputs))
      (signal 'clime-pipe-error (list "Pipe request :inputs must be a list")))
    (clime-pipe--validate-wire-value metadata ":metadata")
    (clime-make-dispatch-request
     :surface 'serve
     :adapter 'pipe
     :path path
     :format (plist-get payload :format)
     :inputs (mapcar #'clime-pipe--input-from-frame inputs)
     :metadata metadata
     :correlation-id id)))

(defun clime-pipe-response-frame (id response)
  "Convert dispatch RESPONSE into a readable pipe response frame for ID."
  (list clime-pipe-response-tag clime-pipe-version
        :id id
        :outcome (clime-dispatch-frame-outcome response)
        :status (clime-dispatch-response-status response)
        :body (or (clime-dispatch-response-body response) "")
        :content-type (or (clime-dispatch-response-content-type response)
                          "text/plain; charset=utf-8")
        :error-type (clime-dispatch-response-error-type response)
        :error-message (clime-dispatch-response-error-message response)
        :metadata (clime-dispatch-response-metadata response)))

(defun clime-pipe--rejected-response (message)
  "Build a rejected dispatch response for malformed pipe request MESSAGE."
  (clime-make-dispatch-response
   :outcome 'rejected
   :body (concat message "\n")
   :content-type "text/plain; charset=utf-8"
   :error-type 'clime-pipe-malformed-request
   :error-message message
   :adapter-data '(:status 400)))

(defun clime-pipe--policy-rejection (node _request _fmt _start-time)
  "Return pipe adapter policy rejection for NODE, or nil."
  (when-let ((policy (cdr (assq 'pipe (clime-node-adapter-policies node)))))
    (cond
     ((not (clime-pipe--plist-p policy))
      (clime-pipe--rejected-response "Pipe adapter policy must be a plist"))
     (policy
      (clime-pipe--rejected-response
       (format "Unsupported pipe adapter policy on `%s'"
               (clime-node-name node))))
     (t nil))))

(defun clime-pipe--reject (app message)
  "Reject a pipe frame with MESSAGE as one invocation of APP."
  (clime-dispatch-reject app (clime-pipe--rejected-response message)
                         :surface 'serve :adapter 'pipe))

(defun clime-pipe--dispatch-response (app frame default-format)
  "Dispatch request FRAME against APP and return the dispatch response.
A frame that cannot become a dispatch request is a client fault: a 400
rejection that is still one invocation with one event."
  (let ((request nil)
        (conversion-error nil))
    (condition-case err
        (setq request (clime-pipe-request-from-frame frame))
      (error (setq conversion-error (error-message-string err))))
    (if conversion-error
        (clime-pipe--reject app conversion-error)
      (clime-dispatch-run-request
       app request default-format
       :input-preparer #'clime-dispatch--wire-input-plan
       :policy-rejector #'clime-pipe--policy-rejection))))

(defun clime-pipe-dispatch-frame (app frame &optional default-format)
  "Dispatch readable request FRAME against APP and return a response frame.
A frame that cannot become a dispatch request is a client fault: a 400
rejection that is still one invocation with one event."
  (clime-pipe-response-frame
   (clime-pipe-frame-id frame)
   (clime-pipe--dispatch-response app frame default-format)))

(defun clime-pipe--partial-id (text)
  "Return best-effort request id parsed from partial frame TEXT."
  (when (string-match ":id[[:space:]\n]+\"\\([^\"]*\\)\"" text)
    (match-string 1 text)))

(defun clime-pipe--refusal-message (err)
  "Return the client-facing message for `clime-data' refusal ERR.
The message names the reason only; it never echoes the frame."
  (let ((reason (plist-get (cdr err) :reason)))
    (cond
     ((eq reason 'truncated) "Truncated pipe request frame")
     ((eq (car err) 'clime-data-limit)
      (format "Pipe request frame exceeds the frame limits (%s)" reason))
     (t (format "Malformed pipe request frame (%s)" reason)))))

(defun clime-pipe--read-next (input &optional refill)
  "Decode the next frame from buffer INPUT at point and move past it.
Without REFILL, INPUT holds all of its text.  With it, REFILL appends
more stream text to INPUT and returns nil once the stream has ended, so
an incomplete frame is accumulated rather than refused.
Return (:frame OBJECT), (:error MESSAGE ID), or (:eof)."
  (with-current-buffer input
    (let ((eof (null refill))
          (result nil))
      (while (not result)
        (skip-chars-forward " \t\n\r\f")
        ;; Staged text starts at the frame, so the staging bound is the
        ;; frame's byte bound.
        (when refill
          (delete-region (point-min) (point)))
        (cond
         ((not (eobp))
          (let ((start (point)))
            (condition-case err
                (let ((decoded (clime-data-decode input :start start
                                                  :limits clime-pipe-frame-limits
                                                  :eof eof)))
                  (goto-char (cdr decoded))
                  (setq result (list :frame (car decoded))))
              (clime-data-incomplete
               (unless (funcall refill)
                 (setq eof t)))
              (clime-data-error
               (setq result (clime-pipe--decode-refusal err start refill))))))
         ((or eof (not (funcall refill)))
          (setq result (list :eof)))))
      result)))

(defun clime-pipe--decode-refusal (err start refill)
  "Return the :error result for refusal ERR of the frame at START.
A truncated frame consumes the rest of the input.  When REFILL reports
that staging was cut at the frame bound, the refused frame owns all of
the staged text, whatever lines it spans: it is discarded and REFILL
drains the rest of the cut physical line, so no tail is read as new
frames.  Any other refusal resumes on the line after START."
  (if (eq (plist-get (cdr err) :reason) 'truncated)
      (let ((remaining (buffer-substring-no-properties start (point-max))))
        (goto-char (point-max))
        (list :error (clime-pipe--refusal-message err)
              (clime-pipe--partial-id remaining)))
    (if (and refill (funcall refill 'cut-p))
        (progn (goto-char (point-max))
               (funcall refill 'drain))
      (goto-char start)
      (forward-line 1))
    (list :error (clime-pipe--refusal-message err) nil)))

(defun clime-pipe--staged-bytes ()
  "Return the bytes of text in the current buffer."
  (- (position-bytes (point-max)) (position-bytes (point-min))))

(defun clime-pipe--stage (source max-bytes)
  "Insert characters from SOURCE at point through the end of a line.
Stop early once the buffer holds more than MAX-BYTES bytes: one
character past the frame bound shows the decoder the bound crossed.
Return `line', `cut', `end' (SOURCE ended with nothing inserted) or
`end-some' (SOURCE ended after some text)."
  (let ((any nil)
        (status nil))
    (while (not status)
      (let ((char (funcall source)))
        (if (null char)
            (setq status (if any 'end-some 'end))
          (insert char)
          (setq any t)
          (cond ((eq char ?\n) (setq status 'line))
                ((> (clime-pipe--staged-bytes) max-bytes)
                 (setq status 'cut))))))
    status))

(defun clime-pipe--line-source (stream)
  "Return a character source for the next line of STREAM, or nil at its end.
A function STREAM is its own source.  Standard input (t) is read a line
at a time by `read-from-minibuffer', the only stdin reader batch Emacs
offers, so that line exists whole for the moment it is read; the source
then yields it and a newline, and only the staged part is retained."
  (if (functionp stream)
      stream
    (condition-case nil
        (let ((line (read-from-minibuffer ""))
              (pos 0))
          (lambda ()
            (cond ((< pos (length line)) (prog1 (aref line pos) (cl-incf pos)))
                  ((= pos (length line)) (cl-incf pos) ?\n))))
      (end-of-file nil))))

(defun clime-pipe--stream-refill (stream buffer)
  "Return a refill function staging lines of STREAM in BUFFER.
Called with no argument it appends the next line, stopping one character
past the `:max-bytes' of `clime-pipe-frame-limits', and returns non-nil
when it appended text; it returns nil once STREAM has ended or the bound
is already crossed.  Called with `cut-p' it returns non-nil while the
last staged line was cut short at the bound; with `drain' it discards
the rest of that line."
  (let ((ended nil)
        (cut nil))
    (lambda (&optional op)
      (let ((max-bytes (plist-get clime-pipe-frame-limits :max-bytes)))
        (cond
         ((eq op 'cut-p) cut)
         ((eq op 'drain)
          (when cut
            (setq cut nil)
            ;; A standard-input line was consumed whole when it was read.
            (when (functionp stream)
              (let ((char (funcall stream)))
                (while (and char (/= char ?\n))
                  (setq char (funcall stream)))
                (unless char (setq ended t))))))
         ((or ended
              (> (with-current-buffer buffer (clime-pipe--staged-bytes))
                 max-bytes))
          nil)
         (t
          (let ((source (clime-pipe--line-source stream)))
            (if (null source)
                (progn (setq ended t) nil)
              (with-current-buffer buffer
                (save-excursion
                  (goto-char (point-max))
                  (pcase (clime-pipe--stage source max-bytes)
                    ('line (setq cut nil) t)
                    ('cut (setq cut t) t)
                    ('end-some (setq ended t) t)
                    (_ (setq ended t) nil))))))))))))

(defun clime-pipe--write-frame (output frame)
  "Write FRAME to OUTPUT as one line encoded by `clime-data-encode'."
  (let ((text (concat (clime-data-encode frame :limits clime-pipe-frame-limits)
                      "\n")))
    (cond
     ((bufferp output)
      (with-current-buffer output
        (goto-char (point-max))
        (insert text)))
     ((processp output)
      (process-send-string output text))
     ((functionp output)
      (funcall output text))
     (t
      (princ text output)))))

(defun clime-pipe--send (output id response)
  "Write the frame for dispatch RESPONSE to request ID on OUTPUT.
A response the codec refuses (say, a body past the frame limits) is
answered as an internal fault instead; dispatch already closed its
lifecycle, so this emits no second event.  Should even that frame be
refused, it goes out without the id."
  (condition-case err
      (clime-pipe--write-frame output (clime-pipe-response-frame id response))
    (clime-data-error
     (let ((fault (clime-dispatch--fault-response err nil nil)))
       (condition-case nil
           (clime-pipe--write-frame output (clime-pipe-response-frame id fault))
         (clime-data-error
          (clime-pipe--write-frame output (clime-pipe-response-frame nil fault))))))))

(defun clime-pipe--serve (app input refill output default-format)
  "Answer every frame of buffer INPUT for APP on OUTPUT; return the count.
REFILL is as for `clime-pipe--read-next'.  When it is non-nil INPUT is
private staging, so consumed text is dropped as frames are answered."
  (let ((count 0)
        (done nil))
    (while (not done)
      (pcase (clime-pipe--read-next input refill)
        (`(:eof)
         (setq done t))
        (`(:error ,message ,id)
         (clime-pipe--send output id (clime-pipe--reject app message))
         (setq count (1+ count)))
        (`(:frame ,frame)
         (clime-pipe--send
          output (clime-pipe-frame-id frame)
          (condition-case err
              (clime-pipe--dispatch-response app frame default-format)
            ;; Client faults are answered inside the dispatch frame, so
            ;; only an internal fault that escaped dispatch (under
            ;; `debug-on-error') reaches here.  It is a 500, not a
            ;; client refusal, and dispatch already closed its
            ;; lifecycle, so no second event is emitted.
            (error (clime-dispatch--fault-response err nil nil))))
         (setq count (1+ count))))
      (when refill
        (with-current-buffer input
          (delete-region (point-min) (point)))))
    count))

(defun clime-pipe-run-worker (app input output &optional default-format)
  "Run warm pipe worker for APP from INPUT to OUTPUT.
INPUT is a buffer read from point, a function returning one character
per call and nil at its end, or t for standard input in batch mode.
OUTPUT is a buffer, process, function, or standard print target.
Returns the number of response frames written."
  (if (bufferp input)
      (clime-pipe--serve app input nil output default-format)
    (unless (or (functionp input) (eq input t))
      (signal 'wrong-type-argument (list 'clime-pipe-input input)))
    (let ((staging (generate-new-buffer " *clime-pipe-input*" t)))
      (unwind-protect
          (clime-pipe--serve app staging
                             (clime-pipe--stream-refill input staging)
                             output default-format)
        (kill-buffer staging)))))

(provide 'clime-pipe)
;;; clime-pipe.el ends here
