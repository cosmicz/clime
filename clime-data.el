;;; clime-data.el --- Bounded inert data codec for clime  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cosmin Octavian

;; Author: Cosmin Octavian <cosmicz@protonmail.com>

;; SPDX-License-Identifier: MIT
;; This file is not part of GNU Emacs.

;;; Commentary:

;; One restricted, inert grammar for Lisp-data wire text, decoded without
;; the general Lisp reader.  `read' builds whatever the text names: a
;; `#s(hash-table test T ...)' literal runs the hash callbacks registered
;; for T while the table is filled, before any validator sees the value.
;; This parser recognizes data syntax only, compares the hash test as
;; text, and builds tables only with `eq', `eql' or `equal'.
;;
;; Grammar: integers, floats, strings, symbols and keywords, lists
;; (dotted pairs included), vectors, bool-vectors `#&N"..."' and hash
;; tables `#s(hash-table [size N] [test eq|eql|equal] [rehash-size R]
;; [rehash-threshold R] [data (KEY VALUE ...)])'.  Every other `#'
;; dispatch, quote syntax, character literal and comment is invalid
;; syntax.  Wire whitespace is space, tab, newline, return and form feed.
;;
;; LIMITS is required on both operations: positive integers for
;; `:max-bytes', `:max-depth', `:max-nodes' and `:max-string-bytes'.
;; Bytes are the input's (internal, UTF-8) bytes counted from START,
;; whitespace included; exact-one decoding counts the whole region.
;; Depth counts containers: a top-level list, vector or hash table is 1
;; and atoms add nothing.  Every atom and container, nil included, is one
;; node.  String bytes are the decoded bytes of all strings and
;; bool-vector data together.  A limit is checked before the value that
;; would cross it is built.
;;
;; Refusals signal `clime-data-incomplete', `clime-data-invalid' or
;; `clime-data-limit', children of `clime-data-error', whose data is the
;; plist (:reason REASON).  REASON is `incomplete', `invalid-syntax',
;; `trailing-input', `truncated', `unsupported-value', `byte-limit',
;; `depth-limit', `node-limit' or `string-limit'.  No condition carries
;; input text.  `unsupported-value' covers values outside the grammar
;; when encoding, and symbols naming LF or CR both ways: v1 has no
;; spelling that keeps such a symbol on one line.  An invalid LIMITS
;; is a programmer error and signals `wrong-type-argument' instead.
;;
;; The codec decides syntax and size only.  It returns symbols as data
;; and never consults the function namespace; request, response and query
;; semantics stay with the callers' validators.

;;; Code:

(require 'cl-lib)
(require 'rx)

(define-error 'clime-data-error "Clime data refused")
(define-error 'clime-data-incomplete "Clime data incomplete" 'clime-data-error)
(define-error 'clime-data-invalid "Clime data invalid" 'clime-data-error)
(define-error 'clime-data-limit "Clime data exceeds a limit" 'clime-data-error)

(defconst clime-data--limit-keys
  '(:max-bytes :max-depth :max-nodes :max-string-bytes)
  "Keys every LIMITS plist must carry, each a positive integer.")

(defconst clime-data--whitespace " \t\n\r\f"
  "Wire whitespace as a `skip-chars-forward' set.")

(defconst clime-data--constituents "^\0-\40 \"';#()[]`,\\\\"
  "Plain symbol and number characters as a `skip-chars-forward' set.
The excluded characters end a token in the Emacs reader too; a backslash
escapes the character after it.")

(defconst clime-data--integer-regexp "\\`[-+]?[0-9]+\\.?\\'"
  "Integer token syntax; a trailing dot still means a decimal integer.")

(defconst clime-data--float-regexp
  (rx bos (? (any "-+"))
      (or (seq (* digit) "." (+ digit)
               (? (any "eE") (or (seq (? (any "-+")) (+ digit)) "+INF" "+NaN")))
          (seq (+ digit) (? ".")
               (any "eE") (or (seq (? (any "-+")) (+ digit)) "+INF" "+NaN")))
      eos)
  "Float token syntax, as the Emacs reader recognizes it.")

(defconst clime-data--max-integer-digits
  (1+ (ceiling (* integer-width (log 2 10))))
  "Decimal digits beyond which an integer token is refused.
The Emacs reader refuses integers wider than `integer-width' bits;
refusing the digits first also bounds the conversion cost.")

(defconst clime-data--hash-tests '(("eq" . eq) ("eql" . eql) ("equal" . equal))
  "Hash test tokens accepted, by exact text, and the test each names.")

(defconst clime-data--hash-fields
  '("size" "test" "rehash-size" "rehash-threshold" "data")
  "Hash-table descriptor fields accepted, each at most once.
`weakness' is absent on purpose: a weak table is not plain data.")

(defconst clime-data--symbol-escape-regexp
  (rx (any (0 . 32) #xa0 "\"';#()[]`,\\"))
  "Symbol-name characters the encoder escapes with a backslash.")

(defconst clime-data--string-escape-regexp
  (rx (any "\"\\" (0 . 31) 127))
  "String characters the encoder writes as escapes.")

;;; ─── Limits and refusals ─────────────────────────────────────────────

(defun clime-data--check-limits (limits)
  "Return LIMITS when it holds a positive integer for every required key.
Anything else is a programmer error, signalled as `wrong-type-argument'
so that it is never mistaken for a refusal of untrusted data."
  (unless (and (proper-list-p limits)
               (cl-evenp (length limits))
               (cl-every (lambda (key)
                           (let ((value (plist-get limits key)))
                             (and (integerp value) (> value 0))))
                         clime-data--limit-keys))
    (signal 'wrong-type-argument (list 'clime-data-limits limits)))
  limits)

(defun clime-data--refuse (condition reason)
  "Signal CONDITION with the stable data plist for REASON."
  (signal condition (list :reason reason)))

(defun clime-data--invalid ()
  "Refuse the input as invalid syntax."
  (clime-data--refuse 'clime-data-invalid 'invalid-syntax))

;;; ─── Decoder state ───────────────────────────────────────────────────

;; Bound only for the duration of one decode.
(defvar clime-data--eof nil
  "Non-nil when no input follows the decoded region.")
(defvar clime-data--capped nil
  "Non-nil when the region was cut at the byte limit and input follows.")
(defvar clime-data--limits nil
  "The LIMITS of the current decode.")
(defvar clime-data--nodes 0
  "Values begun so far in the current decode.")
(defvar clime-data--string-bytes 0
  "Decoded string bytes so far in the current decode.")

(defun clime-data--need-more ()
  "Refuse input that ends before the value does.
Cut at the byte limit it is a limit refusal; at the end of all input it
is truncated; otherwise more input may complete it."
  (cond
   (clime-data--capped (clime-data--refuse 'clime-data-limit 'byte-limit))
   (clime-data--eof (clime-data--refuse 'clime-data-invalid 'truncated))
   (t (clime-data--refuse 'clime-data-incomplete 'incomplete))))

(defun clime-data--count-node ()
  "Count one value, refusing it when it would cross the node limit."
  (when (> (cl-incf clime-data--nodes)
           (plist-get clime-data--limits :max-nodes))
    (clime-data--refuse 'clime-data-limit 'node-limit)))

(defun clime-data--count-string-bytes (n)
  "Count N decoded string bytes, refusing them past the string limit."
  (when (> (cl-incf clime-data--string-bytes n)
           (plist-get clime-data--limits :max-string-bytes))
    (clime-data--refuse 'clime-data-limit 'string-limit)))

;;; ─── Tokens ──────────────────────────────────────────────────────────

(defun clime-data--token-start-p (char)
  "Return non-nil when CHAR can begin a symbol or number token."
  (not (or (<= char 32) (= char #xa0)
           (memq char '(?\" ?\' ?\; ?# ?\( ?\) ?\[ ?\] ?` ?, ??)))))

(defun clime-data--read-token (toplevel)
  "Scan the symbol or number token at point and return (NAME . ESCAPED).
ESCAPED is non-nil when any character was backslash-escaped.  A token
that reaches the end of the region may continue, so it needs more input
unless it is TOPLEVEL and no input follows.  Nothing is interned."
  (let ((pieces nil) (escaped nil) (done nil))
    (while (not done)
      (let ((start (point)))
        (skip-chars-forward clime-data--constituents)
        (when (> (point) start)
          (push (buffer-substring-no-properties start (point)) pieces)))
      (cond
       ((eobp)
        (if (and toplevel clime-data--eof (not clime-data--capped))
            (setq done t)
          (clime-data--need-more)))
       ((eq (char-after) ?\\)
        (forward-char 1)
        (when (eobp) (clime-data--need-more))
        (when (memq (char-after) '(?\n ?\r))
          (clime-data--refuse 'clime-data-invalid 'unsupported-value))
        (push (char-to-string (char-after)) pieces)
        (forward-char 1)
        (setq escaped t))
       (t (setq done t))))
    (cons (mapconcat #'identity (nreverse pieces) "") escaped)))

(defun clime-data--integer (name)
  "Return the integer spelled by NAME, refusing one too wide for Emacs."
  (when (> (- (length name) (if (memq (aref name 0) '(?- ?+)) 1 0))
           clime-data--max-integer-digits)
    (clime-data--invalid))
  (string-to-number name))

(defun clime-data--token-value (token)
  "Return the number or symbol that TOKEN (NAME . ESCAPED) spells."
  (let ((name (car token)))
    (cond
     ((cdr token) (intern name))
     ((string-match-p clime-data--integer-regexp name)
      (clime-data--integer name))
     ((string-match-p clime-data--float-regexp name)
      (string-to-number name))
     (t (intern name)))))

;;; ─── Strings and bool-vectors ────────────────────────────────────────

(defun clime-data--hex-escape (min max)
  "Read MIN to MAX hex digits at point and return their value.
Fewer than MIN digits is invalid; digits running to the end of the
region need more input."
  (let ((start (point)))
    (skip-chars-forward "0-9a-fA-F" (min (point-max) (+ start max)))
    (when (and (eobp) (< (- (point) start) max))
      (clime-data--need-more))
    (when (< (- (point) start) min)
      (clime-data--invalid))
    (string-to-number (buffer-substring-no-properties start (point)) 16)))

(defun clime-data--read-escape ()
  "Decode the string escape whose backslash precedes point.
Return nil for an escape that adds nothing, a character, or (raw . BYTE)
for an octal or hex escape the Emacs reader reads as a raw byte."
  (when (eobp) (clime-data--need-more))
  (let ((c (char-after)))
    (forward-char 1)
    (pcase c
      ((or ?\n ?\s) nil)
      (?n ?\n) (?t ?\t) (?r ?\r) (?f ?\f) (?a 7) (?b 8) (?v 11)
      (?e 27) (?s 32) (?d 127) (?\" ?\") (?\\ ?\\)
      ((guard (<= ?0 c ?7))
       (let ((value (- c ?0)) (digits 1))
         (while (and (< digits 3)
                     (progn (when (eobp) (clime-data--need-more)) t)
                     (<= ?0 (char-after) ?7))
           (setq value (+ (* value 8) (- (char-after) ?0)))
           (cl-incf digits)
           (forward-char 1))
         (cond ((< value 128) value)
               ((< value 256) (cons 'raw value))
               (t value))))
      (?x (let ((value (clime-data--hex-escape 1 8)))
            (cond ((< value 128) value)
                  ((< value 256) (cons 'raw value))
                  ((<= value (max-char)) value)
                  (t (clime-data--invalid)))))
      (?u (clime-data--checked-char (clime-data--hex-escape 4 4)))
      (?U (clime-data--checked-char (clime-data--hex-escape 8 8)))
      (_ (clime-data--invalid)))))

(defun clime-data--checked-char (value)
  "Return VALUE when it is a Unicode code point, else refuse it."
  (if (<= value #x10ffff) value (clime-data--invalid)))

(defun clime-data--read-string ()
  "Decode the string literal whose opening quote is at point.
Like the Emacs reader, the string is unibyte when raw-byte escapes appear
without any multibyte character."
  (forward-char 1)
  (let ((pieces nil) (multibyte nil) (raw nil) (done nil))
    (while (not done)
      (let ((start (point)))
        (skip-chars-forward "^\"\\\\")
        (when (> (point) start)
          (let ((chunk (buffer-substring-no-properties start (point))))
            (clime-data--count-string-bytes (string-bytes chunk))
            (if (multibyte-string-p chunk)
                (when (> (string-bytes chunk) (length chunk))
                  (setq multibyte t))
              (when (string-match-p "[^\0-\177]" chunk)
                (setq raw t)))
            (push chunk pieces))))
      (cond
       ((eobp) (clime-data--need-more))
       ((eq (char-after) ?\") (forward-char 1) (setq done t))
       (t
        (forward-char 1)
        (pcase (clime-data--read-escape)
          ('nil nil)
          (`(raw . ,byte)
           (clime-data--count-string-bytes 1)
           (setq raw t)
           (push (unibyte-string byte) pieces))
          (char
           (let ((piece (char-to-string char)))
             (clime-data--count-string-bytes (string-bytes piece))
             (when (>= char 128) (setq multibyte t))
             (push piece pieces)))))))
    (let ((string (mapconcat #'identity (nreverse pieces) "")))
      (if (and raw (not multibyte))
          (string-to-unibyte string)
        string))))

(defun clime-data--read-bool-vector ()
  "Decode `#&N\"...\"' with point just after the `&'."
  (let ((start (point)))
    (skip-chars-forward "0-9")
    (when (eobp) (clime-data--need-more))
    (unless (and (> (point) start)
                 (<= (- (point) start) 15)
                 (eq (char-after) ?\"))
      (clime-data--invalid))
    (let* ((length (string-to-number (buffer-substring-no-properties start (point))))
           (data (clime-data--read-string))
           (bytes (condition-case nil
                      (string-to-unibyte data)
                    (error (clime-data--invalid)))))
      (unless (= (length bytes) (/ (+ length 7) 8))
        (clime-data--invalid))
      (let ((vector (make-bool-vector length nil)))
        (dotimes (i length)
          (aset vector i (/= 0 (logand (aref bytes (ash i -3))
                                       (ash 1 (logand i 7))))))
        vector))))

;;; ─── Containers ──────────────────────────────────────────────────────

(cl-defstruct (clime-data--frame
               (:constructor clime-data--frame (kind))
               (:copier nil) (:predicate nil))
  "One open container while decoding."
  kind      ; `list', `vector', `hash', or `hash-data' (the data list)
  items     ; values so far, newest first
  state     ; list: nil, `dot' (tail expected) or `tail' (tail read)
  tail      ; list: the dotted tail
  fields    ; hash: descriptor field names seen
  (test 'eql))

(defun clime-data--add (frame value)
  "Add decoded VALUE to the open FRAME."
  (pcase (clime-data--frame-state frame)
    ('dot (setf (clime-data--frame-tail frame) value
                (clime-data--frame-state frame) 'tail))
    ('tail (clime-data--invalid))
    (_ (push value (clime-data--frame-items frame)))))

(defun clime-data--dot (frame)
  "Accept a dotted-pair dot inside FRAME."
  (unless (and frame
               (eq (clime-data--frame-kind frame) 'list)
               (clime-data--frame-items frame)
               (null (clime-data--frame-state frame)))
    (clime-data--invalid))
  (setf (clime-data--frame-state frame) 'dot))

(defun clime-data--finish-list (frame)
  "Return the list FRAME holds."
  (let ((items (nreverse (clime-data--frame-items frame))))
    (pcase (clime-data--frame-state frame)
      ('dot (clime-data--invalid))
      ('tail (setcdr (last items) (clime-data--frame-tail frame))))
    items))

(defun clime-data--hash-field (frame)
  "Consume one descriptor field of hash FRAME at point.
Return non-nil when the field is `data', whose list is decoded next.
Field names and the test are compared as text and never interned."
  (unless (clime-data--token-start-p (char-after))
    (clime-data--invalid))
  (let* ((token (clime-data--read-token nil))
         (name (car token)))
    (when (or (cdr token)
              (not (member name clime-data--hash-fields))
              (member name (clime-data--frame-fields frame)))
      (clime-data--invalid))
    (push name (clime-data--frame-fields frame))
    (skip-chars-forward clime-data--whitespace)
    (when (eobp) (clime-data--need-more))
    (if (equal name "data")
        (progn
          (unless (eq (char-after) ?\() (clime-data--invalid))
          (forward-char 1)
          t)
      (unless (clime-data--token-start-p (char-after))
        (clime-data--invalid))
      (let* ((token (clime-data--read-token nil))
             (text (car token)))
        (when (cdr token) (clime-data--invalid))
        (pcase name
          ("test"
           (setf (clime-data--frame-test frame)
                 (or (cdr (assoc text clime-data--hash-tests))
                     (clime-data--invalid))))
          ("size"
           (unless (string-match-p "\\`[0-9]+\\'" text) (clime-data--invalid)))
          (_
           (unless (or (string-match-p clime-data--integer-regexp text)
                       (string-match-p clime-data--float-regexp text))
             (clime-data--invalid))))
        nil))))

(defun clime-data--finish-hash (frame)
  "Return a new hash table holding the data of hash FRAME.
The table is built only after all of its data decoded, with a test that
runs no registered callback."
  (let* ((data (clime-data--frame-items frame))
         (table (make-hash-table :test (clime-data--frame-test frame)
                                 :size (/ (length data) 2))))
    (while data
      (puthash (pop data) (pop data) table))
    table))

(defun clime-data--open (stack kind depth)
  "Return STACK with a new KIND container at nesting DEPTH pushed.
Count the container as a node and refuse it past the depth limit."
  (clime-data--count-node)
  (when (>= depth (plist-get clime-data--limits :max-depth))
    (clime-data--refuse 'clime-data-limit 'depth-limit))
  (cons (clime-data--frame kind) stack))

(defun clime-data--close (frame char)
  "Close FRAME at closing CHAR and return its value.
A hash data list returns its items in order instead."
  (pcase (clime-data--frame-kind frame)
    ('list (unless (eq char ?\)) (clime-data--invalid))
           (clime-data--finish-list frame))
    ('vector (unless (eq char ?\]) (clime-data--invalid))
             (vconcat (nreverse (clime-data--frame-items frame))))
    ('hash-data (unless (and (eq char ?\))
                             (cl-evenp (length (clime-data--frame-items frame))))
                  (clime-data--invalid))
                (nreverse (clime-data--frame-items frame)))))

(defun clime-data--open-dispatch (stack depth)
  "Handle `#' at point and return (STACK . VALUE-OR-NIL).
`#s(hash-table' opens a hash container; `#&' decodes a bool vector;
every other dispatch is invalid."
  (forward-char 1)
  (when (eobp) (clime-data--need-more))
  (pcase (char-after)
    (?s
     (forward-char 1)
     (when (eobp) (clime-data--need-more))
     (unless (eq (char-after) ?\() (clime-data--invalid))
     (forward-char 1)
     (skip-chars-forward clime-data--whitespace)
     (when (eobp) (clime-data--need-more))
     (unless (clime-data--token-start-p (char-after)) (clime-data--invalid))
     (let ((token (clime-data--read-token nil)))
       (unless (and (not (cdr token)) (equal (car token) "hash-table"))
         (clime-data--invalid)))
     (list (clime-data--open stack 'hash depth)))
    (?&
     (forward-char 1)
     (clime-data--count-node)
     (cons stack (list (clime-data--read-bool-vector))))
    (_ (clime-data--invalid))))

;;; ─── Decoder ─────────────────────────────────────────────────────────

(defun clime-data--parse ()
  "Decode one value at point in the narrowed buffer and return it.
The parse is iterative: an explicit STACK of open containers replaces
recursion, so depth is bounded by the limit, not `max-lisp-eval-depth'."
  (let ((stack nil) (depth 0) (result nil) (done nil))
    (while (not done)
      (skip-chars-forward clime-data--whitespace)
      (when (eobp) (clime-data--need-more))
      (let ((top (car stack)) (c (char-after)) (produced nil) (value nil))
        (cond
         ((and top (eq (clime-data--frame-kind top) 'hash))
          (if (eq c ?\))
              (progn (forward-char 1)
                     (pop stack) (cl-decf depth)
                     (setq value (clime-data--finish-hash top) produced t))
            (when (clime-data--hash-field top)
              (push (clime-data--frame 'hash-data) stack))))
         ((memq c '(?\) ?\]))
          (forward-char 1)
          (unless top (clime-data--invalid))
          (setq value (clime-data--close top c))
          (pop stack)
          (if (eq (clime-data--frame-kind top) 'hash-data)
              (setf (clime-data--frame-items (car stack)) value)
            (cl-decf depth)
            (setq produced t)))
         ((memq c '(?\( ?\[))
          (setq stack (clime-data--open stack (if (eq c ?\() 'list 'vector) depth))
          (cl-incf depth)
          (forward-char 1))
         ((eq c ?\")
          (clime-data--count-node)
          (setq value (clime-data--read-string) produced t))
         ((eq c ?#)
          (let ((step (clime-data--open-dispatch stack depth)))
            (if (cdr step)
                (setq value (cadr step) produced t)
              (setq stack (car step))
              (cl-incf depth))))
         ((not (clime-data--token-start-p c))
          (clime-data--invalid))
         (t
          (let ((token (clime-data--read-token (null stack))))
            (if (and (equal (car token) ".") (not (cdr token)))
                (clime-data--dot top)
              (clime-data--count-node)
              (setq value (clime-data--token-value token) produced t)))))
        (when produced
          (if stack
              (clime-data--add (car stack) value)
            (setq result value done t)))))
    result))

(defun clime-data--decode-region (beg end limits eof require-eof)
  "Decode one value from BEG to END of the current buffer under LIMITS.
EOF and REQUIRE-EOF are as for `clime-data-decode'.  Return
\(VALUE . NEXT-POSITION)."
  (let ((case-fold-search nil)
        (clime-data--limits limits)
        (clime-data--eof eof)
        (clime-data--capped nil)
        (clime-data--nodes 0)
        (clime-data--string-bytes 0)
        (max-bytes (plist-get limits :max-bytes))
        (cap end))
    (if require-eof
        (when (> (- (position-bytes end) (position-bytes beg)) max-bytes)
          (clime-data--refuse 'clime-data-limit 'byte-limit))
      (let ((target (+ (position-bytes beg) max-bytes)))
        (when (< target (position-bytes end))
          (setq cap (byte-to-position target)
                clime-data--capped t)
          (while (> (position-bytes cap) target)
            (cl-decf cap)))))
    (narrow-to-region beg cap)
    (goto-char beg)
    (let* ((value (clime-data--parse))
           (next (point)))
      (when require-eof
        (skip-chars-forward clime-data--whitespace)
        (unless (eobp)
          (clime-data--refuse 'clime-data-invalid 'trailing-input)))
      (cons value next))))

(cl-defun clime-data-decode (text &key start end limits eof require-eof)
  "Decode one value from TEXT and return (VALUE . NEXT-POSITION).
TEXT is a string, or a buffer whose positions START and END then are.
START and END bound the region (default: all of TEXT).  Leading wire
whitespace is skipped and NEXT-POSITION is just after the value, where a
coalesced next value begins.  LIMITS is required; see the commentary.
A string TEXT is copied only up to one character past `:max-bytes'.

With EOF nil, input that ends inside a value signals
`clime-data-incomplete', so a caller can append more text and retry.
With EOF non-nil the same input is a truncated `clime-data-invalid'.
REQUIRE-EOF demands that only whitespace follow the value (exact-one
mode, for whole files and planner text) and counts the whole region
against `:max-bytes'.  The general Lisp reader is never called."
  (clime-data--check-limits limits)
  (if (bufferp text)
      (with-current-buffer text
        (save-excursion
          (save-restriction
            (widen)
            (clime-data--decode-region (or start (point-min)) (or end (point-max))
                                       limits eof require-eof))))
    (let* ((start (or start 0))
           (end (or end (length text)))
           (max-bytes (plist-get limits :max-bytes)))
      ;; Every character is at least one byte.  Exact-one mode refuses a
      ;; region of more characters than bytes allowed without copying it;
      ;; prefix mode stages one character past that, which is enough for
      ;; the region check to see the bound crossed.
      (when (and require-eof (> (- end start) max-bytes))
        (clime-data--refuse 'clime-data-limit 'byte-limit))
      (with-temp-buffer
        (unless (multibyte-string-p text)
          (set-buffer-multibyte nil))
        (insert (substring-no-properties text start
                                         (min end (+ start max-bytes 1))))
        (let ((decoded (clime-data--decode-region (point-min) (point-max)
                                                  limits eof require-eof)))
          (cons (car decoded) (+ start (- (cdr decoded) (point-min)))))))))

;;; ─── Encoder ─────────────────────────────────────────────────────────

(defun clime-data--unsupported ()
  "Refuse a value outside the grammar."
  (clime-data--refuse 'clime-data-invalid 'unsupported-value))

(defun clime-data--symbol-text (symbol)
  "Return the wire spelling of interned SYMBOL."
  (let ((name (symbol-name symbol)))
    (unless (and (> (length name) 0)
                 (eq (intern-soft name) symbol)
                 (not (string-match-p "[\n\r]" name)))
      (clime-data--unsupported))
    (let ((text (replace-regexp-in-string clime-data--symbol-escape-regexp
                                          "\\\\\\&" name t)))
      ;; A name that would read as a number, a dot or a character literal
      ;; keeps its symbol reading through an escaped first character.
      (if (and (not (eq (aref text 0) ?\\))
               (or (string-match-p clime-data--integer-regexp name)
                   (string-match-p clime-data--float-regexp name)
                   (equal name ".")
                   (eq (aref name 0) ??)))
          (concat "\\" text)
        text))))

(defun clime-data--escape-char (char)
  "Return the string escape for CHAR."
  (pcase char
    (?\" "\\\"") (?\\ "\\\\") (?\n "\\n") (?\t "\\t")
    (_ (format "\\%03o" char))))

(defun clime-data--byte-text (byte)
  "Return the spelling of BYTE inside a string literal of raw bytes."
  (if (or (< byte 32) (>= byte 127) (memq byte '(?\" ?\\)))
      (clime-data--escape-char byte)
    (char-to-string byte)))

(defun clime-data--string-text (string)
  "Return the wire spelling of STRING, which must carry no properties.
Newlines and other control characters are escaped, so the text holds no
raw newline.  A unibyte string writes its non-ASCII bytes as octal
escapes, which decode back to the same unibyte string."
  (when (object-intervals string) (clime-data--unsupported))
  (when (and (multibyte-string-p string)
             (memq 'eight-bit (find-charset-string string)))
    (clime-data--unsupported))
  (concat
   "\""
   (if (and (not (multibyte-string-p string))
            (string-match-p "[^\0-\177]" string))
       (mapconcat #'clime-data--byte-text string "")
     (replace-regexp-in-string clime-data--string-escape-regexp
                               (lambda (s) (clime-data--escape-char (aref s 0)))
                               string t t))
   "\""))

(defun clime-data--bool-vector-bytes (vector)
  "Return the data bytes of the bool vector VECTOR, low bit first."
  (let ((bytes (make-list (/ (+ (length vector) 7) 8) 0)))
    (dotimes (i (length vector))
      (when (aref vector i)
        (let ((cell (nthcdr (ash i -3) bytes)))
          (setcar cell (logior (car cell) (ash 1 (logand i 7)))))))
    bytes))

(defun clime-data--bool-vector-text (bytes length)
  "Return the wire spelling of a LENGTH-bit bool vector holding BYTES."
  (concat "#&" (number-to-string length) "\""
          (mapconcat #'clime-data--byte-text bytes "")
          "\""))

(defun clime-data--mark (seen object)
  "Record container OBJECT in SEEN, refusing one reached twice."
  (when (gethash object seen) (clime-data--unsupported))
  (puthash object t seen))

(defun clime-data--push-elements (stack elements depth open close)
  "Return STACK with OPEN, ELEMENTS at DEPTH and CLOSE queued in order.
ELEMENTS is newest first, as collected."
  (push close stack)
  (let ((first t))
    (dolist (element elements)
      (unless first (push " " stack))
      (push (cons element depth) stack)
      (setq first nil)))
  (push open stack)
  stack)

(defun clime-data--expand (value depth seen stack)
  "Return STACK with container VALUE at enclosing DEPTH expanded.
SEEN records containers, refusing shared or circular structure."
  (let ((inner (1+ depth)))
    (cond
     ((consp value)
      (let ((elements nil) (tail value))
        (while (consp tail)
          (clime-data--mark seen tail)
          (push (car tail) elements)
          (setq tail (cdr tail)))
        (if (null tail)
            (clime-data--push-elements stack elements inner "(" ")")
          ;; Dotted: the elements close with " . ", then the tail, then ")".
          (clime-data--push-elements (cons (cons tail inner) (cons ")" stack))
                                     elements inner "(" " . "))))
     ((vectorp value)
      (clime-data--mark seen value)
      (clime-data--push-elements stack (reverse (append value nil)) inner "[" "]"))
     (t
      (unless (and (memq (hash-table-test value) '(eq eql equal))
                   (null (hash-table-weakness value)))
        (clime-data--unsupported))
      (clime-data--mark seen value)
      (let ((elements nil))
        (maphash (lambda (key val) (push key elements) (push val elements)) value)
        (clime-data--push-elements
         stack elements inner
         (format "#s(hash-table test %s data (" (hash-table-test value))
         "))"))))))

(cl-defun clime-data-encode (value &key limits)
  "Return the wire text of VALUE under the required LIMITS.
The text uses only the decoder's grammar, written under fixed settings
that ignore the caller's print variables, and holds no raw LF or CR.
Unsupported values, propertized strings, symbols naming LF or CR,
custom-test or weak hash tables, and shared or circular structure
signal `clime-data-invalid'; crossing a limit signals `clime-data-limit'
before the text grows past it."
  (clime-data--check-limits limits)
  (let ((case-fold-search nil)
        (float-output-format nil)
        (max-bytes (plist-get limits :max-bytes))
        (max-depth (plist-get limits :max-depth))
        (max-nodes (plist-get limits :max-nodes))
        (max-strings (plist-get limits :max-string-bytes))
        (seen (make-hash-table :test #'eq))
        (stack (list (cons value 0)))
        (bytes 0) (nodes 0) (strings 0))
    (with-temp-buffer
      (while stack
        (let* ((item (pop stack))
               (text
                (if (stringp item)
                    item
                  (let ((value (car item)) (depth (cdr item)))
                    (when (> (cl-incf nodes) max-nodes)
                      (clime-data--refuse 'clime-data-limit 'node-limit))
                    (cond
                     ((numberp value) (number-to-string value))
                     ((symbolp value) (clime-data--symbol-text value))
                     ((stringp value)
                      (when (> (cl-incf strings (string-bytes value)) max-strings)
                        (clime-data--refuse 'clime-data-limit 'string-limit))
                      (clime-data--string-text value))
                     ((bool-vector-p value)
                      (let ((data (clime-data--bool-vector-bytes value)))
                        (when (> (cl-incf strings (length data)) max-strings)
                          (clime-data--refuse 'clime-data-limit 'string-limit))
                        (clime-data--bool-vector-text data (length value))))
                     ((or (consp value) (vectorp value) (hash-table-p value))
                      (when (>= depth max-depth)
                        (clime-data--refuse 'clime-data-limit 'depth-limit))
                      (setq stack (clime-data--expand value depth seen stack))
                      nil)
                     (t (clime-data--unsupported)))))))
          (when text
            (when (> (cl-incf bytes (string-bytes text)) max-bytes)
              (clime-data--refuse 'clime-data-limit 'byte-limit))
            (insert text))))
      (buffer-string))))

(provide 'clime-data)
;;; clime-data.el ends here
