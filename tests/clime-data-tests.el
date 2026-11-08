;;; clime-data-tests.el --- Bounded inert data codec  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Specification of `clime-data-decode' and `clime-data-encode': one
;; restricted, inert data grammar parsed without the general Lisp reader,
;; with required byte, depth, node and string budgets, typed incomplete,
;; invalid and limit conditions, prefix decoding for split or coalesced
;; streams and an exact-one mode for files and planner text.
;;
;; The codec establishes syntactic inertness and resource bounds only.
;; Request, response and query semantics stay with their callers.

;;; Code:

(require 'ert)
(require 'cl-lib)

(condition-case nil
    (require 'clime-data)
  (error nil))

;;; ─── Fixtures ────────────────────────────────────────────────────────

(defvar clime-test-data--callbacks 0
  "Calls made into the test-local registered hash-table test.")

(define-hash-table-test 'clime-test-data--counting
  (lambda (a b) (cl-incf clime-test-data--callbacks) (equal a b))
  (lambda (k) (cl-incf clime-test-data--callbacks) (sxhash-equal k)))

(defconst clime-test-data--roomy
  '(:max-bytes 65536 :max-depth 64 :max-nodes 4096 :max-string-bytes 65536)
  "Generous limits for grammar tests that are not about limits.")

(defun clime-test-data--require ()
  "Assert the codec API exists."
  (should (featurep 'clime-data))
  (should (fboundp 'clime-data-decode))
  (should (fboundp 'clime-data-encode))
  (dolist (c '(clime-data-error clime-data-incomplete clime-data-invalid
               clime-data-limit))
    (should (get c 'error-conditions))))

(defun clime-test-data--decode-one (text &optional limits)
  "Decode exactly one value from TEXT under LIMITS; return the value."
  (car (clime-data-decode text :limits (or limits clime-test-data--roomy)
                          :eof t :require-eof t)))

(defun clime-test-data--refusal (thunk)
  "Call THUNK; return (CONDITION . REASON) of the codec refusal it signals."
  (condition-case err
      (progn (funcall thunk) :no-error)
    (clime-data-error
     (cons (car err) (plist-get (cdr err) :reason)))))

(defun clime-test-data--deep-equal (a b)
  "Return non-nil when A and B are the same data, comparing hash tables
by test and contents rather than identity."
  (cond
   ((and (hash-table-p a) (hash-table-p b))
    (and (eq (hash-table-test a) (hash-table-test b))
         (= (hash-table-count a) (hash-table-count b))
         (let ((ok t))
           (maphash (lambda (k v)
                      (let ((other (gethash k b :clime-test-data--absent)))
                        (unless (and (not (eq other :clime-test-data--absent))
                                     (clime-test-data--deep-equal v other))
                          (setq ok nil))))
                    a)
           ok)))
   ((and (consp a) (consp b))
    (and (clime-test-data--deep-equal (car a) (car b))
         (clime-test-data--deep-equal (cdr a) (cdr b))))
   ((and (vectorp a) (vectorp b))
    (and (= (length a) (length b))
         (cl-every #'clime-test-data--deep-equal a b)))
   (t (equal a b))))

(defun clime-test-data--table (test &rest pairs)
  "Return a hash table with TEST holding PAIRS."
  (let ((h (make-hash-table :test test)))
    (while pairs (puthash (pop pairs) (pop pairs) h))
    h))

;;; ─── API shape and conditions ────────────────────────────────────────

(ert-deftest clime-test-data/api-and-conditions-exist ()
  "The public codec and its condition hierarchy exist."
  (clime-test-data--require)
  (dolist (c '(clime-data-incomplete clime-data-invalid clime-data-limit))
    (should (memq 'clime-data-error (get c 'error-conditions)))))

(ert-deftest clime-test-data/limits-are-required-and-validated ()
  "Missing or non-positive limits are a programmer error, not a data refusal."
  (clime-test-data--require)
  (dolist (limits (list nil
                        '(:max-bytes 10 :max-depth 2 :max-nodes 5)
                        '(:max-bytes 0 :max-depth 2 :max-nodes 5 :max-string-bytes 5)
                        '(:max-bytes 10 :max-depth -1 :max-nodes 5 :max-string-bytes 5)
                        '(:max-bytes 10 :max-depth 2 :max-nodes 5 :max-string-bytes "5")))
    (let ((err (should-error (clime-data-decode "1" :limits limits :eof t))))
      (should-not (memq 'clime-data-error (get (car err) 'error-conditions))))
    (let ((err (should-error (clime-data-encode 1 :limits limits))))
      (should-not (memq 'clime-data-error (get (car err) 'error-conditions))))))

;;; ─── Inertness: no callback-bearing construction ─────────────────────

(ert-deftest clime-test-data/custom-hash-test-refused-with-zero-callbacks ()
  "A literal naming a registered custom hash test is refused before any
callback runs; the counter is zeroed before decode, not after."
  (clime-test-data--require)
  (setq clime-test-data--callbacks 0)
  (let ((r (clime-test-data--refusal
            (lambda ()
              (clime-test-data--decode-one
               "(:map #s(hash-table test clime-test-data--counting data (\"k\" \"v\" \"j\" \"w\")))")))))
    (should (eq 'clime-data-invalid (car r))))
  (should (= 0 clime-test-data--callbacks)))

(ert-deftest clime-test-data/executable-and-reader-dispatch-refused ()
  "Every non-data reader construct is refused as invalid syntax."
  (clime-test-data--require)
  (dolist (text '("#s(clime-dispatch-response completed nil)"   ; non-hash record
                  "#s(foo 1 2)"
                  "#.(setq clime-test-data--callbacks 99)"      ; read-time eval
                  "#'car"                                       ; function syntax
                  "#[(x) \"\\300\\207\" [x] 1]"                ; byte-code
                  "#^[nil nil x x]"                             ; char-table
                  "#(\"abc\" 0 3 (face bold))"                  ; propertized string
                  "#1=(a . #1#)"                                ; shared/circular label
                  "(a #1=(b) #1#)"
                  "#@00"
                  "#xFF"
                  "#zunknown"))
    (should (equal (list text 'clime-data-invalid 'invalid-syntax)
                   (cons text (let ((r (clime-test-data--refusal
                                        (lambda () (clime-test-data--decode-one text)))))
                                (list (car-safe r) (cdr-safe r))))))))

(ert-deftest clime-test-data/bool-vector-syntax-is-data ()
  "The printed bool-vector form is accepted data."
  (clime-test-data--require)
  (should (equal (make-bool-vector 3 t) (clime-test-data--decode-one "#&3\"\\a\""))))

(ert-deftest clime-test-data/hash-descriptor-is-strict ()
  "Only canonical hash-table fields are accepted, each at most once.
Every explicit weakness field is refused: weak tables are not plain data,
and Emacs prints weakness only when it is non-nil."
  (clime-test-data--require)
  (dolist (text '("#s(hash-table test equal test eq data ())"
                  "#s(hash-table test equal data () data ())"
                  "#s(hash-table test equal frobs 3 data ())"
                  "#s(hash-table test equal weakness key data ())"
                  "#s(hash-table test equal weakness nil data ())"   ; any weakness field
                  "#s(hash-table weakness value)"
                  "#s(hash-table test my-test data ())"
                  "#s(hash-table test equal data (1))"          ; odd data
                  "#s(hash-table test equal data 7)"))
    (should (eq 'clime-data-invalid
                (car-safe (clime-test-data--refusal
                           (lambda () (clime-test-data--decode-one text))))))))

(ert-deftest clime-test-data/canonical-hash-spellings-accepted ()
  "Both the Emacs 29 and Emacs 30 printed hash-table forms decode."
  (clime-test-data--require)
  (let ((h29 (clime-test-data--decode-one
              "#s(hash-table size 2 test equal rehash-size 1.5 rehash-threshold 0.8125 data (\"a\" 1 \"b\" 2))"))
        (h30 (clime-test-data--decode-one
              "#s(hash-table test eql data (1 one 2 two))"))
        (heq (clime-test-data--decode-one "#s(hash-table data (k v))")))
    (should (clime-test-data--deep-equal h29 (clime-test-data--table 'equal "a" 1 "b" 2)))
    (should (clime-test-data--deep-equal h30 (clime-test-data--table 'eql 1 'one 2 'two)))
    ;; Without a test field the table is the default eql table.
    (should (eq 'eql (hash-table-test heq)))))

(ert-deftest clime-test-data/dangerous-text-in-strings-is-inert ()
  "Reader syntax inside a correctly quoted string is plain data, and an
escaped quote cannot end the string early."
  (clime-test-data--require)
  (should (equal "#.(kill-emacs)" (clime-test-data--decode-one "\"#.(kill-emacs)\"")))
  (should (equal '("x\") #.(y) #s(hash-table test z)" 1)
                 (clime-test-data--decode-one "(\"x\\\") #.(y) #s(hash-table test z)\" 1)")))
  (should (equal "a\\b\"c" (clime-test-data--decode-one "\"a\\\\b\\\"c\""))))

(ert-deftest clime-test-data/trailing-input-refused-in-exact-one-mode ()
  "Exact-one mode accepts trailing whitespace only."
  (clime-test-data--require)
  (should (equal '(1) (clime-test-data--decode-one " (1) \n\t ")))
  (dolist (text '("1 2" "(1) (2)" "(1)x" "\"a\"\"b\""))
    (should (equal (list text 'clime-data-invalid 'trailing-input)
                   (cons text (let ((r (clime-test-data--refusal
                                        (lambda () (clime-test-data--decode-one text)))))
                                (list (car-safe r) (cdr-safe r))))))))

;;; ─── Native round trips ──────────────────────────────────────────────

(defconst clime-test-data--round-trip-values
  (list nil t :json-false 0 -7 9007199254740993 most-negative-fixnum 1.5 -2.0e3
        "" "plain" "é漢字" "line\nbreak \"quoted\" back\\slash\ttab"
        "9007199254740993"                      ; opaque string id
        'foo :kw 'car 'read-from-string     ; fbound symbols are inert data
        (intern "a b") (intern "#not-dispatch") (intern "1x") (intern "12")
        '(1 . 2) '(1 2 (3 . 4) nil) '(a nil b) '(quote x)
        [] [1 [2 [3]] "s"] (make-bool-vector 3 t) (make-bool-vector 0 nil)
        '(:id "abc" :value nil :flag :json-false :error (:type clime-not-found :reason missing :message "m" :details ((id . "9007199254740993")))))
  "Native values the codec must round-trip.")

(ert-deftest clime-test-data/native-values-round-trip ()
  "Supported values encode to a string that decodes to the same value."
  (clime-test-data--require)
  (dolist (value clime-test-data--round-trip-values)
    (let ((text (clime-data-encode value :limits clime-test-data--roomy)))
      (should (stringp text))
      (should (equal (list value t)
                     (list value (clime-test-data--deep-equal
                                  value (clime-test-data--decode-one text))))))))

(ert-deftest clime-test-data/safe-hash-maps-round-trip ()
  "eq, eql and equal hash maps round-trip, nested inside other data."
  (clime-test-data--require)
  (dolist (value (list (clime-test-data--table 'equal "k" "v" "n" nil "f" :json-false)
                       (clime-test-data--table 'eq 'a 1 :b '(2))
                       (clime-test-data--table 'eql 1 "one" 2.5 "two")
                       (list :map (clime-test-data--table 'equal "x" [1 2]))
                       (make-hash-table :test 'equal)))
    (should (clime-test-data--deep-equal
             value (clime-test-data--decode-one
                    (clime-data-encode value :limits clime-test-data--roomy))))))

(ert-deftest clime-test-data/absent-present-nil-and-false-stay-distinct ()
  "Key presence, a present nil and :json-false survive a round trip."
  (clime-test-data--require)
  (let ((decoded (clime-test-data--decode-one
                  (clime-data-encode '(:present nil :flag :json-false :zero 0)
                                     :limits clime-test-data--roomy))))
    (should (plist-member decoded :present))
    (should (null (plist-get decoded :present)))
    (should (eq :json-false (plist-get decoded :flag)))
    (should-not (plist-member decoded :absent))))

(ert-deftest clime-test-data/encoder-ignores-ambient-print-settings ()
  "Encoding uses fixed settings, not the caller's print variables."
  (clime-test-data--require)
  (let* ((value (list "a\nb" (make-list 20 'x) [[[[[1]]]]] (intern "a b")))
         (text (let ((print-length 2) (print-level 1) (print-escape-newlines nil)
                     (print-circle t) (print-quoted nil) (print-escape-multibyte t)
                     (float-output-format "%.1f"))
                 (clime-data-encode value :limits clime-test-data--roomy))))
    (should (clime-test-data--deep-equal value (clime-test-data--decode-one text)))
    (should-not (string-match-p "\n" text))))

(ert-deftest clime-test-data/encoder-rejects-unsupported-shared-and-circular ()
  "Unsupported, shared or circular values are refused, not printed."
  (clime-test-data--require)
  (let* ((shared (list 1 2))
         (circular (list 1 2)))
    (setcdr (cdr circular) circular)
    ;; Real function objects, not symbols: #'car would only be the
    ;; symbol car, which is inert data.  A byte-compiled closure is a
    ;; function object on Emacs 29 too, where an interpreted closure is
    ;; a plain list.
    (dolist (value (list (current-buffer) (byte-compile '(lambda () 1))
                         (symbol-function 'car) (point-marker)
                         (make-char-table 'test) (propertize "x" 'face 'bold)
                         (clime-test-data--table 'clime-test-data--counting "k" "v")
                         (make-hash-table :test 'equal :weakness 'key)
                         (list shared shared) circular
                         (record 'clime-test-data--rec 1)))
      (should (eq 'clime-data-invalid
                  (car-safe (clime-test-data--refusal
                             (lambda () (clime-data-encode value :limits clime-test-data--roomy)))))))))

;;; ─── Prefix decoding: split and coalesced streams ────────────────────

(defconst clime-test-data--frame
  "(:id \"é\\\"x\" :v [1 2.5 \"a b\"] :m #s(hash-table test equal data (\"k\" (nil . t))))"
  "A frame with escapes, multibyte text, a vector and a safe map.")

(ert-deftest clime-test-data/every-split-is-incomplete-then-completes ()
  "Each proper prefix is incomplete with :eof nil and truncated with :eof t;
the full frame decodes and reports where the next value starts."
  (clime-test-data--require)
  (let* ((frame clime-test-data--frame)
         (stream (concat frame "\n" frame))
         (n (length frame)))
    (dotimes (k n)
      (when (> k 0)
        (let ((prefix (substring frame 0 k)))
          (should (equal (list k 'clime-data-incomplete)
                         (list k (car-safe (clime-test-data--refusal
                                            (lambda ()
                                              (clime-data-decode prefix :limits clime-test-data--roomy
                                                                 :eof nil)))))))
          (should (equal (list k 'clime-data-invalid 'truncated)
                         (cons k (let ((r (clime-test-data--refusal
                                           (lambda ()
                                             (clime-data-decode prefix :limits clime-test-data--roomy
                                                                :eof t)))))
                                   (list (car-safe r) (cdr-safe r)))))))))
    (let* ((first (clime-data-decode stream :limits clime-test-data--roomy :eof nil))
           (second (clime-data-decode stream :start (cdr first)
                                      :limits clime-test-data--roomy :eof t)))
      (should (= n (cdr first)))
      (should (clime-test-data--deep-equal (car first) (car second)))
      (should (= (length stream) (cdr second))))))

(ert-deftest clime-test-data/coalesced-values-decode-in-order ()
  "Coalesced values decode one at a time from the reported positions."
  (clime-test-data--require)
  (let ((text "(1)(2) \"three\"\n:four 5")
        (pos 0)
        (values nil))
    (while (< pos (length (string-trim-right text)))
      (let ((r (clime-data-decode text :start pos :limits clime-test-data--roomy :eof t)))
        (push (car r) values)
        (setq pos (cdr r))))
    (should (equal '((1) (2) "three" :four 5) (nreverse values)))))

(ert-deftest clime-test-data/atom-at-end-of-input-depends-on-eof ()
  "A number at the end of the available bytes may continue unless :eof."
  (clime-test-data--require)
  (should (eq 'clime-data-incomplete
              (car-safe (clime-test-data--refusal
                         (lambda () (clime-data-decode "12" :limits clime-test-data--roomy
                                                       :eof nil))))))
  (should (equal '(12 . 2) (clime-data-decode "12" :limits clime-test-data--roomy :eof t)))
  (should (equal '(12 . 2) (clime-data-decode "12 " :limits clime-test-data--roomy :eof nil))))

(ert-deftest clime-test-data/start-and-end-bound-the-region ()
  "START and END select the region decoded."
  (clime-test-data--require)
  (should (equal '((1) . 5)
                 (clime-data-decode "xx(1)yy" :start 2 :end 5
                                    :limits clime-test-data--roomy :eof t :require-eof t))))

;;; ─── Exact limits and limit plus one ─────────────────────────────────

(defun clime-test-data--limits (&rest overrides)
  "Return roomy limits with OVERRIDES applied."
  (let ((l (copy-sequence clime-test-data--roomy)))
    (while overrides (setq l (plist-put l (pop overrides) (pop overrides))))
    l))

(defconst clime-test-data--limit-reasons
  '((:max-bytes . byte-limit) (:max-depth . depth-limit)
    (:max-nodes . node-limit) (:max-string-bytes . string-limit))
  "The refusal reason for each limit key.")

(defun clime-test-data--limit-pair (text key exact)
  "Assert TEXT decodes with KEY at EXACT and is refused at EXACT minus one."
  (should (clime-test-data--decode-one-ok text (clime-test-data--limits key exact)))
  (should (equal (list text key 'clime-data-limit
                       (cdr (assq key clime-test-data--limit-reasons)))
                 (cons text
                       (cons key
                             (let ((r (clime-test-data--refusal
                                       (lambda ()
                                         (clime-test-data--decode-one
                                          text (clime-test-data--limits key (1- exact)))))))
                               (list (car-safe r) (cdr-safe r))))))))

(defun clime-test-data--decode-one-ok (text limits)
  "Return t when TEXT decodes under LIMITS."
  (clime-test-data--decode-one text limits)
  t)

(ert-deftest clime-test-data/byte-limit-counts-original-input ()
  "Bytes count the original input, whitespace included, multibyte as bytes."
  (clime-test-data--require)
  (clime-test-data--limit-pair "(1 2 3)" :max-bytes 7)
  (clime-test-data--limit-pair "  (1 2)\n" :max-bytes 8)
  (clime-test-data--limit-pair "\"é\"" :max-bytes 4)
  ;; An incomplete prefix longer than the bound is a limit refusal, so an
  ;; accumulating caller cannot grow without bound.
  (should (equal '(clime-data-limit . byte-limit)
                 (clime-test-data--refusal
                  (lambda () (clime-data-decode "(1 2 3 4 5 6"
                                                :limits (clime-test-data--limits :max-bytes 8)
                                                :eof nil))))))

(ert-deftest clime-test-data/depth-limit-counts-containers ()
  "A top-level container is depth 1, each nested container adds one, atoms none."
  (clime-test-data--require)
  (clime-test-data--limit-pair "(1 (2 (3)))" :max-depth 3)
  (clime-test-data--limit-pair "[[[]]]" :max-depth 3)
  (clime-test-data--limit-pair "#s(hash-table test equal data (\"k\" (1)))" :max-depth 2)
  (should (clime-test-data--decode-one-ok "5" (clime-test-data--limits :max-depth 1))))

(ert-deftest clime-test-data/node-limit-counts-every-value ()
  "Every scalar and container is one node."
  (clime-test-data--require)
  (clime-test-data--limit-pair "(1 2 3)" :max-nodes 4)
  (clime-test-data--limit-pair "(1 . 2)" :max-nodes 3)
  (clime-test-data--limit-pair "[1 [2]]" :max-nodes 4)
  (clime-test-data--limit-pair "#s(hash-table test equal data (\"k\" \"v\"))" :max-nodes 3)
  (clime-test-data--limit-pair "(nil nil)" :max-nodes 3))

(ert-deftest clime-test-data/string-limit-is-cumulative-decoded-bytes ()
  "String bytes are summed over all decoded strings, multibyte as bytes."
  (clime-test-data--require)
  (clime-test-data--limit-pair "(\"ab\" \"cd\")" :max-string-bytes 4)
  (clime-test-data--limit-pair "(\"é\" \"a\\\"\")" :max-string-bytes 4))

(ert-deftest clime-test-data/encoder-honours-the-same-limits ()
  "Encoding stops before crossing a limit."
  (clime-test-data--require)
  (should (stringp (clime-data-encode '(1 2 3) :limits (clime-test-data--limits :max-nodes 4))))
  (should (equal '(clime-data-limit . node-limit)
                 (clime-test-data--refusal
                  (lambda () (clime-data-encode '(1 2 3)
                                                :limits (clime-test-data--limits :max-nodes 3))))))
  (should (equal '(clime-data-limit . string-limit)
                 (clime-test-data--refusal
                  (lambda () (clime-data-encode '("ab" "cd")
                                                :limits (clime-test-data--limits :max-string-bytes 3)))))))

(ert-deftest clime-test-data/wide-collections-within-limits ()
  "Wide collections decode within limits and count each element."
  (clime-test-data--require)
  (let* ((value (number-sequence 1 1000))
         (text (clime-data-encode value :limits (clime-test-data--limits :max-nodes 1001))))
    (should (equal value (clime-test-data--decode-one
                          text (clime-test-data--limits :max-nodes 1001))))
    (should (equal '(clime-data-limit . node-limit)
                   (clime-test-data--refusal
                    (lambda () (clime-test-data--decode-one
                                text (clime-test-data--limits :max-nodes 1000))))))))

;;; ─── Review contract additions ───────────────────────────────────────

(ert-deftest clime-test-data/decoder-never-uses-the-general-reader ()
  "Decoding works with `read' and `read-from-string' unavailable, so the
codec cannot pre-scan and then delegate to the Lisp reader."
  (clime-test-data--require)
  (cl-letf (((symbol-function 'read)
             (lambda (&rest _) (error "General reader called")))
            ((symbol-function 'read-from-string)
             (lambda (&rest _) (error "General reader called"))))
    ;; Explicit expected values: a decoded nil is a success, not a failure.
    (dolist (case (list (list "(:id \"r\\\"1\" :n -12 :f 1.5 :big 9007199254740993 :v [1 (2 . 3)])"
                              (list :id "r\"1" :n -12 :f 1.5 :big 9007199254740993
                                    :v (vector 1 (cons 2 3))))
                        (list "#s(hash-table test equal data (\"k\" (nil t :json-false)))"
                              (clime-test-data--table 'equal "k" '(nil t :json-false)))
                        (list "(a\\ b :kw \"é漢\" #&3\"\\a\")"
                              (list (intern "a b") :kw "é漢" (make-bool-vector 3 t)))
                        (list "nil" nil)))
      (pcase-let ((`(,text ,expected) case))
        (should (equal (list text t)
                       (list text (clime-test-data--deep-equal
                                   expected (clime-test-data--decode-one text)))))))))

(ert-deftest clime-test-data/unknown-hash-test-is-not-interned ()
  "An unregistered hash-test token is refused by lexical comparison and is
never interned."
  (clime-test-data--require)
  (let ((name (format "clime-test-data--fresh-%x%x" (random most-positive-fixnum)
                      (random most-positive-fixnum))))
    (should-not (intern-soft name))
    (should (eq 'clime-data-invalid
                (car-safe (clime-test-data--refusal
                           (lambda ()
                             (clime-test-data--decode-one
                              (concat "#s(hash-table test " name " data (\"k\" \"v\"))")))))))
    (should-not (intern-soft name))))

(ert-deftest clime-test-data/conditions-carry-a-stable-plist-and-no-input ()
  "Every refusal carries a keyword plist whose :reason is a documented
symbol, and never echoes the untrusted input."
  (clime-test-data--require)
  (let ((marker "SECRET-MARKER-7f3a"))
    (dolist (case `((,(format "(\"%s\" #.(x))" marker) nil t)
                    (,(format "(\"%s\") 2" marker) nil t)
                    (,(format "(\"%s\"" marker) nil t)
                    (,(format "(\"%s\"" marker) nil nil)
                    (,(format "(\"%s\" (((1))))" marker) (:max-depth 2) t)
                    (,(format "(\"%s\")" marker) (:max-string-bytes 3) t)
                    (,(format "(\"%s\" 1 2 3)" marker) (:max-nodes 3) t)
                    (,(format "(\"%s\")" marker) (:max-bytes 5) t)))
      (pcase-let ((`(,text ,overrides ,eof) case))
        (condition-case err
            (progn
              (clime-data-decode text
                                 :limits (apply #'clime-test-data--limits overrides)
                                 :eof eof :require-eof eof)
              (should (equal (list text :refused) (list text :decoded))))
          (clime-data-error
           (let ((data (cdr err)))
             (should (equal (list text t)
                            (list text (and (listp data) (cl-evenp (length data))
                                            (cl-loop for (k _v) on data by #'cddr
                                                     always (keywordp k))))))
             (should (memq (plist-get data :reason)
                           '(invalid-syntax trailing-input truncated incomplete
                             byte-limit depth-limit node-limit string-limit)))
             (should-not (string-match-p marker (prin1-to-string err)))
             (should-not (string-match-p marker (error-message-string err))))))))))

;;; ─── Source review corrections ───────────────────────────────────────

(defun clime-test-data--largest-staging (thunk)
  "Call THUNK; return the most buffer bytes seen right after any `insert'."
  (let ((largest 0)
        (original (symbol-function 'insert)))
    (cl-letf (((symbol-function 'insert)
               (lambda (&rest args)
                 (prog1 (apply original args)
                   (setq largest (max largest (1- (position-bytes (point-max)))))))))
      (funcall thunk))
    largest))

(ert-deftest clime-test-data/string-input-is-staged-within-the-byte-bound ()
  "Decoding a string stages at most a small constant factor of the byte
limit, so an oversized ASCII or multibyte input is refused without being
copied whole, and a bounded value before a huge tail still decodes."
  (clime-test-data--require)
  (let ((limits (clime-test-data--limits :max-bytes 100)))
    (dolist (filler '(?x ?é))
      (let ((text (concat "(\"" (make-string 100000 filler) "\")")))
        (dolist (mode '((:eof t :require-eof t) (:eof nil) (:eof t)))
          (let* ((refusal nil)
                 (largest (clime-test-data--largest-staging
                           (lambda ()
                             (setq refusal (clime-test-data--refusal
                                            (lambda () (apply #'clime-data-decode text
                                                              :limits limits mode))))))))
            (should (equal (list filler mode '(clime-data-limit . byte-limit) t)
                           (list filler mode refusal (<= largest (* 4 101)))))))))
    ;; START, END and NEXT keep their character positions.
    (let ((text (concat "zz(1) " (make-string 100000 ?é))))
      (should (equal '((1) . 5)
                     (clime-data-decode text :start 2 :limits limits :eof nil))))))

(ert-deftest clime-test-data/line-breaking-symbols-are-unsupported ()
  "A symbol whose name holds LF or CR is refused both ways, so no encoded
value carries a raw line break; escaped spaces and tabs stay data."
  (clime-test-data--require)
  (dolist (name '("a\nb" "a\rb" "\n"))
    (should (equal (list name '(clime-data-invalid . unsupported-value))
                   (list name (clime-test-data--refusal
                               (lambda () (clime-data-encode (intern name)
                                                             :limits clime-test-data--roomy)))))))
  (dolist (text '("a\\\nb" "a\\\rb" "(x \\\n)"))
    (should (equal (list text '(clime-data-invalid . unsupported-value))
                   (list text (clime-test-data--refusal
                               (lambda () (clime-test-data--decode-one text)))))))
  (should (eq (intern "a b\tc") (clime-test-data--decode-one
                                 (clime-data-encode (intern "a b\tc")
                                                    :limits clime-test-data--roomy)))))

(ert-deftest clime-test-data/encoded-values-hold-no-line-break ()
  "Every encodable value, line breaks in its strings or bool-vector bytes
included, encodes without a raw LF or CR."
  (clime-test-data--require)
  (let ((bits (make-bool-vector 16 nil)))
    ;; Bytes 10 and 13: bits 1, 3 and 8, 10, 11.
    (dolist (i '(1 3 8 10 11)) (aset bits i t))
    (dolist (value (append clime-test-data--round-trip-values
                           (list "a\r\nb\rc\n" (string-to-unibyte "x\r\n\300")
                                 bits (intern "tab\there")
                                 (list :body "line1\nline2\r" :sym (intern "a b")))))
      (let ((text (clime-data-encode value :limits clime-test-data--roomy)))
        (should (equal (list value nil)
                       (list value (string-match-p "[\n\r]" text))))
        (should (clime-test-data--deep-equal value (clime-test-data--decode-one text)))))))

(provide 'clime-data-tests)
;;; clime-data-tests.el ends here
