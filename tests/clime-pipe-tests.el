;;; clime-pipe-tests.el --- Tests for pipe/stdin transport  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Tests for the readable pipe/stdin transport over the shared dispatch core.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'clime-core)
(require 'clime-dsl)

(defconst clime-test-pipe--serve-feature-before-require (featurep 'clime-serve)
  "Whether `clime-serve' was loaded before requiring `clime-pipe'.")

(defconst clime-test-pipe--web-server-feature-before-require (featurep 'web-server)
  "Whether `web-server' was loaded before requiring `clime-pipe'.")

(condition-case nil
    (require 'clime-pipe)
  (error nil))

(defconst clime-test-pipe--serve-feature-after-require (featurep 'clime-serve)
  "Whether `clime-serve' was loaded by requiring `clime-pipe'.")

(defconst clime-test-pipe--web-server-feature-after-require (featurep 'web-server)
  "Whether `web-server' was loaded by requiring `clime-pipe'.")

(defun clime-test-pipe--require ()
  "Assert the pipe transport API is available."
  (should (featurep 'clime-pipe))
  (should (fboundp 'clime-pipe-request-from-frame))
  (should (fboundp 'clime-pipe-response-frame))
  (should (fboundp 'clime-pipe-dispatch-frame))
  (should (fboundp 'clime-pipe-run-worker)))

(eval '(clime-app clime-test--pipe-app
         :version "1.0"
         (clime-command echo
           (clime-arg name :required t)
           (clime-handler (ctx)
             (format "hello:%s" (clime-ctx-get ctx 'name))))
         (clime-command need
           (clime-arg value :required t)
           (clime-handler (ctx)
             (format "need:%s" (clime-ctx-get ctx 'value))))
         (clime-command boom
           (clime-handler (_ctx)
             (error "boom"))))
      t)

(defun clime-test-pipe--request (id path &optional inputs metadata)
  "Build a pipe request frame with ID, PATH, INPUTS, and METADATA."
  `(:clime/pipe-request 1
    :id ,id
    :path ,path
    :inputs ,inputs
    :metadata ,metadata))

(defun clime-test-pipe--frames-from-string (text)
  "Read all pipe frames from TEXT."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let (frames done)
      (while (not done)
        (condition-case nil
            (push (read (current-buffer)) frames)
          (end-of-file (setq done t))))
      (nreverse frames))))

(defun clime-test-pipe--run-worker-for-app (app frames)
  "Run pipe worker for APP and FRAMES, returning response frames."
  (with-temp-buffer
    (dolist (frame frames)
      (prin1 frame (current-buffer))
      (terpri (current-buffer)))
    (goto-char (point-min))
    (let ((input (current-buffer))
          (output (generate-new-buffer " *clime-pipe-output*")))
      (unwind-protect
          (progn
            (clime-pipe-run-worker app input output)
            (with-current-buffer output
              (clime-test-pipe--frames-from-string (buffer-string))))
        (kill-buffer output)))))

(defun clime-test-pipe--run-worker (&rest frames)
  "Run pipe worker for FRAMES and return response frames."
  (clime-test-pipe--run-worker-for-app clime-test--pipe-app frames))

(ert-deftest clime-test-pipe/request-frame-normalizes-to-dispatch-request ()
  "Readable pipe request frames become transport-neutral dispatch requests."
  (clime-test-pipe--require)
  (let* ((frame (clime-test-pipe--request
                 "req-1" '("echo")
                 '((:name name :value "Ada" :source pipe))
                 '(:session "s1")))
         (request (clime-pipe-request-from-frame frame)))
    (should (memq 'pipe clime-dispatch-adapters))
    (should (clime-dispatch-request-p request))
    (should (eq (clime-dispatch-request-surface request) 'serve))
    (should (eq (clime-dispatch-request-adapter request) 'pipe))
    (should (equal (clime-dispatch-request-path request) '("echo")))
    (should (equal (clime-dispatch-request-correlation-id request) "req-1"))
    (should (eq clime-test-pipe--serve-feature-after-require
                clime-test-pipe--serve-feature-before-require))
    (should (eq clime-test-pipe--web-server-feature-after-require
                clime-test-pipe--web-server-feature-before-require))))

(ert-deftest clime-test-pipe/worker-success-response-frame ()
  "Worker loop dispatches one request and writes a completed response frame."
  (clime-test-pipe--require)
  (let* ((frames (clime-test-pipe--run-worker
                  (clime-test-pipe--request
                   "req-1" '("echo" "Ada") nil nil)))
         (response (car frames)))
    (should (= 1 (length frames)))
    (should (eq (car response) :clime/pipe-response))
    (should (equal (plist-get (cddr response) :id) "req-1"))
    (should (eq (plist-get (cddr response) :outcome) 'completed))
    (should (equal (plist-get (cddr response) :status) 200))
    (should (string-match-p "hello:Ada" (plist-get (cddr response) :body)))))

(ert-deftest clime-test-pipe/usage-and-runtime-statuses ()
  "Usage and runtime failures map to 400 and 500 style response frames."
  (clime-test-pipe--require)
  (let* ((frames (clime-test-pipe--run-worker
                  (clime-test-pipe--request "usage" '("need") nil nil)
                  (clime-test-pipe--request "runtime" '("boom") nil nil)))
         (usage (nth 0 frames))
         (runtime (nth 1 frames)))
    (should (= 2 (length frames)))
    (should (eq (plist-get (cddr usage) :outcome) 'usage-error))
    (should (equal (plist-get (cddr usage) :status) 400))
    (should (eq (plist-get (cddr runtime) :outcome) 'runtime-error))
    (should (equal (plist-get (cddr runtime) :status) 500))))

(ert-deftest clime-test-pipe/worker-reuses-stream-for-sequential-ids ()
  "A warm worker handles sequential frames and preserves response ids in order."
  (clime-test-pipe--require)
  (let ((frames (clime-test-pipe--run-worker
                 (clime-test-pipe--request "one" '("echo" "Ada") nil nil)
                 (clime-test-pipe--request "two" '("echo" "Grace") nil nil))))
    (should (= 2 (length frames)))
    (should (equal (plist-get (cddr (nth 0 frames)) :id) "one"))
    (should (equal (plist-get (cddr (nth 1 frames)) :id) "two"))
    (should (eq (plist-get (cddr (nth 0 frames)) :outcome) 'completed))
    (should (eq (plist-get (cddr (nth 1 frames)) :outcome) 'completed))))

(ert-deftest clime-test-pipe/malformed-frame-survives-worker-loop ()
  "Malformed frames produce 400 responses and do not stop later requests."
  (clime-test-pipe--require)
  (let* ((frames (clime-test-pipe--run-worker
                  '(:not-a-clime-request 1 :id "bad")
                  (clime-test-pipe--request "ok" '("echo" "Ada") nil nil)))
         (bad (nth 0 frames))
         (ok (nth 1 frames)))
    (should (= 2 (length frames)))
    (should (equal (plist-get (cddr bad) :id) "bad"))
    (should (eq (plist-get (cddr bad) :outcome) 'rejected))
    (should (equal (plist-get (cddr bad) :status) 400))
    (should (eq (plist-get (cddr ok) :outcome) 'completed))))

(ert-deftest clime-test-pipe/rejects-callables-in-values-and-metadata ()
  "Callable payloads are rejected as structured 400 responses."
  (clime-test-pipe--require)
  (let* ((byte-code (byte-compile (lambda () "nope")))
         (frames (clime-test-pipe--run-worker
                  (clime-test-pipe--request
                   "value-bytecode" '("echo")
                   `((:name name :value ,byte-code :source pipe))
                   nil)
                  (clime-test-pipe--request
                   "metadata-bytecode" '("echo" "Ada")
                   nil
                   (list :callback byte-code))
                  (clime-test-pipe--request
                   "record-data" '("echo" "Ada")
                   nil
                   (list :record (record 'clime-pipe-test "data"))))))
    (should (= 3 (length frames)))
    (should (eq (plist-get (cddr (nth 0 frames)) :outcome) 'rejected))
    (should (equal (plist-get (cddr (nth 0 frames)) :status) 400))
    (should (eq (plist-get (cddr (nth 1 frames)) :outcome) 'rejected))
    (should (equal (plist-get (cddr (nth 1 frames)) :status) 400))
    ;; Records are not wire data: `read' can forge internal structs
    ;; (0.9.0 supersedes the earlier inert-record allowance).
    (should (eq (plist-get (cddr (nth 2 frames)) :outcome) 'rejected))
    (should (equal (plist-get (cddr (nth 2 frames)) :status) 400))))

(ert-deftest clime-test-pipe/rejects-non-data-wire-values ()
  "Hash-table, propertized and circular payloads get structured 400s."
  (clime-test-pipe--require)
  (let* ((byte-code (byte-compile (lambda () "nope")))
         (table (make-hash-table :test #'equal))
         (circular (list 'a 'b))
         (frames nil))
    (puthash byte-code "v" table)
    (setcdr (cdr circular) circular)
    (let ((print-circle t))
      (setq frames (clime-test-pipe--run-worker
                    (clime-test-pipe--request
                     "table-key" '("echo" "Ada") nil (list :t table))
                    (clime-test-pipe--request
                     "propertized" '("echo")
                     `((:name name :value ,(propertize "Ada" 'p byte-code)
                              :source pipe)))
                    (clime-test-pipe--request
                     "circular" '("echo" "Ada") nil (list :c circular))
                    (clime-test-pipe--request
                     "long" '("echo" "Ada") nil
                     (list :items (number-sequence 1 5000))))))
    (should (= 4 (length frames)))
    (dotimes (i 3)
      (should (equal (list i (plist-get (cddr (nth i frames)) :outcome)
                           (plist-get (cddr (nth i frames)) :status))
                     (list i 'rejected 400))))
    (should (eq (plist-get (cddr (nth 3 frames)) :outcome) 'completed))))

(defun clime-test-pipe--deep-text (depth)
  "Return DEPTH nested parentheses around a string, as raw frame text.
Written by hand: `prin1' refuses nesting this deep, but `read' accepts it."
  (concat (make-string depth ?\() "\"leaf\"" (make-string depth ?\))))

(ert-deftest clime-test-pipe/accepts-deep-raw-frame ()
  "A 5000-deep plain-data value in a raw frame is data, not a nesting error."
  (clime-test-pipe--require)
  (let ((output (generate-new-buffer " *clime-pipe-output*")))
    (unwind-protect
        (with-temp-buffer
          (insert "(:clime/pipe-request 1 :id \"deep\" :path (\"echo\" \"Ada\")"
                  " :metadata (:d " (clime-test-pipe--deep-text 5000) "))\n")
          (goto-char (point-min))
          (clime-pipe-run-worker clime-test--pipe-app (current-buffer) output)
          (let ((frame (car (with-current-buffer output
                              (clime-test-pipe--frames-from-string (buffer-string))))))
            (should (equal (plist-get (cddr frame) :id) "deep"))
            (should (eq (plist-get (cddr frame) :outcome) 'completed))
            (should (equal (plist-get (cddr frame) :status) 200))))
      (kill-buffer output))))

(defvar clime-test-pipe--read-eval-marker nil
  "Marker used to verify pipe reads do not evaluate #. forms.")

(ert-deftest clime-test-pipe/read-eval-syntax-is-not-executed ()
  "Read-time eval syntax is rejected without executing arbitrary Elisp."
  (clime-test-pipe--require)
  (let ((clime-test-pipe--read-eval-marker nil))
    (with-temp-buffer
      (insert "#.(setq clime-test-pipe--read-eval-marker t)\n")
      (goto-char (point-min))
      (let ((input (current-buffer))
            (output (generate-new-buffer " *clime-pipe-output*")))
        (unwind-protect
            (progn
              (clime-pipe-run-worker clime-test--pipe-app input output)
              (with-current-buffer output
                (let* ((frames (clime-test-pipe--frames-from-string
                                (buffer-string)))
                       (response (car frames)))
                  (should-not clime-test-pipe--read-eval-marker)
                  (should (= 1 (length frames)))
                  (should (eq (plist-get (cddr response) :outcome) 'rejected))
                  (should (equal (plist-get (cddr response) :status) 400)))))
          (kill-buffer output))))))

(ert-deftest clime-test-pipe/explicit-pipe-policy-rejects-through-hook ()
  "Explicit unsupported pipe policies reject through the dispatch policy hook."
  (clime-test-pipe--require)
  (let ((calls 0))
    (let* ((app (clime-make-app
                 :name "pipe-policy"
                 :children
                 (list (cons "guard"
                             (clime-make-command
                              :name "guard"
                              :adapter-policies '((pipe . (:unsupported t)))
                              :handler (lambda (_ctx)
                                         (setq calls (1+ calls))
                                         "guard"))))))
           (frames (clime-test-pipe--run-worker-for-app
                    app (list (clime-test-pipe--request
                               "policy" '("guard") nil nil))))
           (response (car frames)))
      (should (= 1 (length frames)))
      (should (= calls 0))
      (should (eq (plist-get (cddr response) :outcome) 'rejected))
      (should (equal (plist-get (cddr response) :status) 400))
      (should (string-match-p "Unsupported pipe adapter policy"
                              (plist-get (cddr response) :error-message))))))

(ert-deftest clime-test-pipe/truncated-final-frame-yields-structured-error ()
  "A partial final frame produces a rejected response instead of an uncaught crash."
  (clime-test-pipe--require)
  (with-temp-buffer
    (insert "(:clime/pipe-request 1 :id \"bad\" :path (\"echo\"")
    (goto-char (point-min))
    (let ((input (current-buffer))
          (output (generate-new-buffer " *clime-pipe-output*")))
      (unwind-protect
          (progn
            (clime-pipe-run-worker clime-test--pipe-app input output)
            (with-current-buffer output
              (let* ((frames (clime-test-pipe--frames-from-string
                              (buffer-string)))
                     (response (car frames)))
                (should (= 1 (length frames)))
                (should (equal (plist-get (cddr response) :id) "bad"))
                (should (eq (plist-get (cddr response) :outcome) 'rejected))
                (should (equal (plist-get (cddr response) :status) 400)))))
        (kill-buffer output)))))

;;; ─── Frame outcome projection and fault classes ───────────────────────

(defvar clime-test-pipe--echo-calls 0
  "How many times the frame app's echo handler ran.")

(eval '(clime-app clime-test--pipe-frame-app
         :version "1.0"
         (clime-command echo
           (clime-arg name :required t)
           (clime-handler (ctx)
             (cl-incf clime-test-pipe--echo-calls)
             (format "hello:%s" (clime-ctx-get ctx 'name))))
         (clime-command helpme
           (clime-handler (ctx)
             (signal 'clime-help-requested
                     (list :node (clime-context-command ctx)
                           :path (clime-context-path ctx)))))
         (clime-command boom
           (clime-handler (_ctx) (error "boom"))))
      t)

(defmacro clime-test-pipe--with-events (app var &rest body)
  "Run BODY with VAR bound to (INVOCATION-EVENTS . LIFECYCLE-PHASES) of APP."
  (declare (indent 2))
  (let ((saved-inv (gensym "inv")) (saved-life (gensym "life")))
    `(let ((,var (cons nil nil))
           (,saved-inv (clime-app-on-invocation ,app))
           (,saved-life (clime-app-on-lifecycle ,app)))
       (unwind-protect
           (progn
             (setf (clime-app-on-invocation ,app)
                   (list (lambda (e) (setcar ,var (append (car ,var) (list e)))))
                   (clime-app-on-lifecycle ,app)
                   (list (lambda (e)
                           (setcdr ,var (append (cdr ,var)
                                                (list (clime-invocation-event-phase e)))))))
             ,@body)
         (setf (clime-app-on-invocation ,app) ,saved-inv
               (clime-app-on-lifecycle ,app) ,saved-life)))))

(defun clime-test-pipe--frame (response key)
  "Return KEY from pipe RESPONSE frame."
  (plist-get (cddr response) key))

(defun clime-test-pipe--assert-one-rejected-event (events)
  "Assert EVENTS holds exactly one rejected pipe invocation with no path."
  (should (= 1 (length (car events))))
  (let ((e (caar events)))
    (should (eq 'rejected (clime-invocation-event-phase e)))
    (should (eq 'pipe (clime-invocation-event-adapter e)))
    (should (null (clime-invocation-event-path e)))
    (should (= 400 (clime-invocation-event-response-status e))))
  (should (equal '(started rejected) (cdr events))))

(ert-deftest clime-test-pipe/served-help-frame-outcome-stays-completed ()
  "A handler-signalled help keeps the v1 frame vocabulary: completed, 200.
The canonical result and the event say help; only the frame projects it."
  (clime-test-pipe--require)
  (clime-test-pipe--with-events clime-test--pipe-frame-app events
    (let ((response (car (clime-test-pipe--run-worker-for-app
                          clime-test--pipe-frame-app
                          (list (clime-test-pipe--request "h" '("helpme")))))))
      (should (eq 'completed (clime-test-pipe--frame response :outcome)))
      (should (equal 200 (clime-test-pipe--frame response :status)))
      (should (eq 'help (clime-invocation-event-phase (caar events)))))))

(ert-deftest clime-test-pipe/malformed-frame-emits-one-rejected-event ()
  "An unrecognized frame is one rejected invocation with exactly one event."
  (clime-test-pipe--require)
  (clime-test-pipe--with-events clime-test--pipe-frame-app events
    (let ((response (car (clime-test-pipe--run-worker-for-app
                          clime-test--pipe-frame-app
                          (list '(:not-a-clime-request 1 :id "bad"))))))
      (should (eq 'rejected (clime-test-pipe--frame response :outcome)))
      (should (equal 400 (clime-test-pipe--frame response :status)))
      (clime-test-pipe--assert-one-rejected-event events))))

(ert-deftest clime-test-pipe/truncated-frame-emits-one-rejected-event ()
  "A truncated final frame is one rejected invocation with exactly one event."
  (clime-test-pipe--require)
  (clime-test-pipe--with-events clime-test--pipe-frame-app events
    (with-temp-buffer
      (insert "(:clime/pipe-request 1 :id \"bad\" :path (\"echo\"")
      (goto-char (point-min))
      (let ((input (current-buffer))
            (output (generate-new-buffer " *clime-pipe-output*")))
        (unwind-protect
            (progn
              (clime-pipe-run-worker clime-test--pipe-frame-app input output)
              (let ((response (car (with-current-buffer output
                                     (clime-test-pipe--frames-from-string
                                      (buffer-string))))))
                (should (equal 400 (clime-test-pipe--frame response :status)))))
          (kill-buffer output))))
    (clime-test-pipe--assert-one-rejected-event events)))

(ert-deftest clime-test-pipe/conversion-failure-is-client-fault-with-one-event ()
  "A frame that cannot become a request is a client fault: 400 and one event."
  (clime-test-pipe--require)
  (clime-test-pipe--with-events clime-test--pipe-frame-app events
    (let ((response (car (clime-test-pipe--run-worker-for-app
                          clime-test--pipe-frame-app
                          (list (clime-test-pipe--request "c" "not-a-list"))))))
      (should (eq 'rejected (clime-test-pipe--frame response :outcome)))
      (should (equal 400 (clime-test-pipe--frame response :status)))
      (clime-test-pipe--assert-one-rejected-event events))))

(ert-deftest clime-test-pipe/fault-escaping-dispatch-is-internal-500 ()
  "Under `debug-on-error', an internal dispatch fault escapes dispatch; the
worker answers it as runtime-error 500, not as a 400 client refusal, and
emits no second terminal event (dispatch already emitted `aborted')."
  (clime-test-pipe--require)
  (clime-test-pipe--with-events clime-test--pipe-frame-app events
    (let ((response
           (let ((debug-on-error t))
             (cl-letf (((symbol-function 'clime--prepare-tree)
                        (lambda (&rest _) (error "Tree preparation failed"))))
               (car (clime-test-pipe--run-worker-for-app
                     clime-test--pipe-frame-app
                     (list (clime-test-pipe--request "f" '("echo" "Ada")))))))))
      (should (eq 'runtime-error (clime-test-pipe--frame response :outcome)))
      (should (equal 500 (clime-test-pipe--frame response :status)))
      (should (null (car events)))
      (should (equal '(started aborted) (cdr events))))))

(ert-deftest clime-test-pipe/fault-inside-dispatch-is-runtime-500-with-one-event ()
  "Without `debug-on-error', dispatch answers an internal fault itself:
runtime-error 500 and exactly one terminal event."
  (clime-test-pipe--require)
  (clime-test-pipe--with-events clime-test--pipe-frame-app events
    (let ((response
           (let ((debug-on-error nil))
             (cl-letf (((symbol-function 'clime--prepare-tree)
                        (lambda (&rest _) (error "Tree preparation failed"))))
               (car (clime-test-pipe--run-worker-for-app
                     clime-test--pipe-frame-app
                     (list (clime-test-pipe--request "f" '("echo" "Ada")))))))))
      (should (eq 'runtime-error (clime-test-pipe--frame response :outcome)))
      (should (equal 500 (clime-test-pipe--frame response :status)))
      (should (= 1 (length (car events))))
      (should (equal '(started runtime-error) (cdr events))))))

(ert-deftest clime-test-pipe/handler-begun-fault-is-indeterminate ()
  "A fault after the handler began and did not return is indeterminate (500)."
  (clime-test-pipe--require)
  (clime-test-pipe--with-events clime-test--pipe-frame-app events
    (let* ((tripped nil)
           (orig (symbol-function 'clime-run--annotate-event))
           (response
            (let ((debug-on-error nil))
              (cl-letf (((symbol-function 'clime-run--annotate-event)
                         (lambda (&rest args)
                           (if tripped
                               (apply orig args)
                             (setq tripped t)
                             (error "Annotation failed")))))
                (car (clime-test-pipe--run-worker-for-app
                      clime-test--pipe-frame-app
                      (list (clime-test-pipe--request "i" '("boom")))))))))
      (should tripped)
      (should (eq 'indeterminate (clime-test-pipe--frame response :outcome)))
      (should (equal 500 (clime-test-pipe--frame response :status)))
      (should (= 1 (length (car events)))))))

(ert-deftest clime-test-pipe/improper-list-frame-is-one-rejection-and-service-continues ()
  "An improper-list frame is one rejected invocation; the next request runs."
  (clime-test-pipe--require)
  (clime-test-pipe--with-events clime-test--pipe-frame-app events
    (let ((frames (clime-test-pipe--run-worker-for-app
                   clime-test--pipe-frame-app
                   (list '(:clime/pipe-request 1 :id . broken)
                         (clime-test-pipe--request "ok" '("echo" "Ada"))))))
      (should (= 2 (length frames)))
      (should (eq 'rejected (clime-test-pipe--frame (nth 0 frames) :outcome)))
      (should (equal 400 (clime-test-pipe--frame (nth 0 frames) :status)))
      (should (eq 'completed (clime-test-pipe--frame (nth 1 frames) :outcome)))
      (should (equal '(rejected completed)
                     (mapcar #'clime-invocation-event-phase (car events))))
      (should (equal '(started rejected started completed) (cdr events))))))

(ert-deftest clime-test-pipe/frame-id-is-total ()
  "Best-effort id extraction never signals on malformed frames."
  (clime-test-pipe--require)
  (dolist (frame '((:clime/pipe-request 1 :id . broken)
                   (:a . b)
                   (:a)
                   42
                   "text"))
    (should (null (condition-case err
                      (progn (clime-pipe-frame-id frame) nil)
                    (error err))))))

;;; ─── Raw-input inertness and frame limits ─────────────────────────────

(defvar clime-test-pipe--callbacks 0
  "Calls made into the test-local registered hash-table test.")

(define-hash-table-test 'clime-test-pipe--counting
  (lambda (a b) (cl-incf clime-test-pipe--callbacks) (equal a b))
  (lambda (k) (cl-incf clime-test-pipe--callbacks) (sxhash-equal k)))

(defun clime-test-pipe--raw-worker (app text)
  "Run the pipe worker for APP over raw TEXT; return the response frames."
  (let ((output (generate-new-buffer " *clime-pipe-output*")))
    (unwind-protect
        (with-temp-buffer
          (insert text)
          (goto-char (point-min))
          (clime-pipe-run-worker app (current-buffer) output)
          (with-current-buffer output
            (clime-test-pipe--frames-from-string (buffer-string))))
      (kill-buffer output))))

(ert-deftest clime-test-pipe/raw-custom-hash-frame-runs-no-callback ()
  "A raw frame naming a registered custom hash test is refused with zero
callbacks from before decode through refusal; the worker then serves the
next frame."
  (clime-test-pipe--require)
  (clime-test-pipe--with-events clime-test--pipe-frame-app events
    (setq clime-test-pipe--callbacks 0
          clime-test-pipe--echo-calls 0)
    (let ((frames (clime-test-pipe--raw-worker
                   clime-test--pipe-frame-app
                   (concat "(:clime/pipe-request 1 :id \"raw\" :path (\"echo\" \"Ada\")"
                           " :metadata (:map #s(hash-table test clime-test-pipe--counting"
                           " data (\"k\" \"v\" \"j\" \"w\"))))\n"
                           "(:clime/pipe-request 1 :id \"ok\" :path (\"echo\" \"Ada\"))\n"))))
      (should (= 0 clime-test-pipe--callbacks))
      ;; Only the valid second frame reached the handler.
      (should (= 1 clime-test-pipe--echo-calls))
      (should (= 2 (length frames)))
      (should (eq 'rejected (clime-test-pipe--frame (nth 0 frames) :outcome)))
      (should (equal 400 (clime-test-pipe--frame (nth 0 frames) :status)))
      (should (eq 'completed (clime-test-pipe--frame (nth 1 frames) :outcome)))
      (should (equal '(rejected completed)
                     (mapcar #'clime-invocation-event-phase (car events)))))))

(ert-deftest clime-test-pipe/raw-ordinary-map-frame-still-works ()
  "Control: an ordinary equal-test map in a raw frame is plain data."
  (clime-test-pipe--require)
  (let ((frames (clime-test-pipe--raw-worker
                 clime-test--pipe-frame-app
                 (concat "(:clime/pipe-request 1 :id \"map\" :path (\"echo\" \"Ada\")"
                         " :metadata (:map #s(hash-table test equal data (\"k\" \"v\"))))\n"))))
    (should (eq 'completed (clime-test-pipe--frame (car frames) :outcome)))))

(ert-deftest clime-test-pipe/frame-limits-are-pinned ()
  "The v1 pipe frame limits are finite and recorded."
  (clime-test-pipe--require)
  (should (boundp 'clime-pipe-frame-limits))
  (should (equal '(:max-bytes 16777216 :max-depth 10000 :max-nodes 1000000
                   :max-string-bytes 16777216)
                 clime-pipe-frame-limits)))

(ert-deftest clime-test-pipe/frame-deeper-than-limit-is-a-client-fault ()
  "A frame nested beyond the depth limit is one 400 client fault, and the
existing 5000-deep frame stays within it."
  (clime-test-pipe--require)
  (let ((frames (clime-test-pipe--raw-worker
                 clime-test--pipe-frame-app
                 (concat "(:clime/pipe-request 1 :id \"deep\" :path (\"echo\" \"Ada\")"
                         " :metadata (:d " (clime-test-pipe--deep-text 10001) "))\n"
                         "(:clime/pipe-request 1 :id \"ok\" :path (\"echo\" \"Ada\"))\n"))))
    (should (= 2 (length frames)))
    (should (eq 'rejected (clime-test-pipe--frame (nth 0 frames) :outcome)))
    (should (equal 400 (clime-test-pipe--frame (nth 0 frames) :status)))
    (should (eq 'completed (clime-test-pipe--frame (nth 1 frames) :outcome)))))

(ert-deftest clime-test-pipe/response-frames-use-the-shared-encoder ()
  "Response frames are one line written by the shared codec, independent of
ambient print settings, and decode with the pipe limits."
  (clime-test-pipe--require)
  (should (fboundp 'clime-data-decode))
  (let* ((output (generate-new-buffer " *clime-pipe-output*")))
    (unwind-protect
        (let ((print-length 1) (print-level 1) (print-escape-newlines nil))
          (with-temp-buffer
            (insert "(:clime/pipe-request 1 :id \"nl\" :path (\"echo\" \"a\\nb\"))\n")
            (goto-char (point-min))
            (clime-pipe-run-worker clime-test--pipe-frame-app (current-buffer) output))
          (let* ((text (with-current-buffer output (buffer-string)))
                 (lines (split-string (string-trim-right text) "\n"))
                 (frame (car (clime-data-decode text :limits clime-pipe-frame-limits
                                                :eof t :require-eof t))))
            (should (= 1 (length lines)))
            (should (equal "nl" (clime-test-pipe--frame frame :id)))
            (should (string-match-p "hello:a\nb" (clime-test-pipe--frame frame :body)))))
      (kill-buffer output))))

(defmacro clime-test-pipe--counting-codec (decodes encodes &rest body)
  "Run BODY counting calls into the shared codec in DECODES and ENCODES."
  (declare (indent 2))
  (let ((dec (gensym "dec")) (enc (gensym "enc")))
    `(let ((,dec (symbol-function 'clime-data-decode))
           (,enc (symbol-function 'clime-data-encode)))
       (cl-letf (((symbol-function 'clime-data-decode)
                  (lambda (&rest args) (cl-incf ,decodes) (apply ,dec args)))
                 ((symbol-function 'clime-data-encode)
                  (lambda (&rest args) (cl-incf ,encodes) (apply ,enc args))))
         ,@body))))

(ert-deftest clime-test-pipe/worker-delegates-to-the-shared-codec ()
  "The pipe worker decodes requests and encodes responses through the
shared codec, not a second parser or serializer."
  (clime-test-pipe--require)
  (should (fboundp 'clime-data-decode))
  (should (fboundp 'clime-data-encode))
  (let ((decodes 0) (encodes 0))
    (clime-test-pipe--counting-codec decodes encodes
      (let ((frames (clime-test-pipe--raw-worker
                     clime-test--pipe-frame-app
                     "(:clime/pipe-request 1 :id \"a\" :path (\"echo\" \"Ada\"))\n")))
        (should (= 1 (length frames)))))
    (should (>= decodes 1))
    (should (>= encodes 1))))

;; Under these limits a 2000-character echo request fits, but its response,
;; whose body repeats the name, crosses the string budget.
(defconst clime-test-pipe--tight-limits
  '(:max-bytes 65536 :max-depth 64 :max-nodes 4096 :max-string-bytes 2020)
  "Frame limits that admit the request but refuse its echoed response.")

(ert-deftest clime-test-pipe/unencodable-response-is-an-internal-fault ()
  "A response the codec refuses is one 500 fault frame for the same id,
and the worker goes on serving."
  (clime-test-pipe--require)
  (let* ((clime-pipe-frame-limits clime-test-pipe--tight-limits)
         (frames (clime-test-pipe--raw-worker
                  clime-test--pipe-frame-app
                  (concat "(:clime/pipe-request 1 :id \"big\" :path (\"echo\" \""
                          (make-string 2000 ?x) "\"))\n"
                          "(:clime/pipe-request 1 :id \"ok\" :path (\"echo\" \"Ada\"))\n"))))
    (should (= 2 (length frames)))
    (should (equal "big" (clime-test-pipe--frame (nth 0 frames) :id)))
    (should (eq 'runtime-error (clime-test-pipe--frame (nth 0 frames) :outcome)))
    (should (equal 500 (clime-test-pipe--frame (nth 0 frames) :status)))
    (should (eq 'completed (clime-test-pipe--frame (nth 1 frames) :outcome)))))

(ert-deftest clime-test-pipe/stream-input-accumulates-split-frames ()
  "A character-stream INPUT is decoded as its lines arrive: a frame split
across lines completes, and one cut off by the end of the stream is a
single truncated refusal."
  (clime-test-pipe--require)
  (let* ((text (concat "(:clime/pipe-request 1 :id \"s1\"\n"
                       " :path (\"echo\" \"Ada\"))\n"
                       "(:clime/pipe-request 1 :id \"s2\" :path (\"echo\""))
         (pos 0)
         (stream (lambda (&optional _unread)
                   (when (< pos (length text))
                     (prog1 (aref text pos) (cl-incf pos)))))
         (output (generate-new-buffer " *clime-pipe-output*")))
    (unwind-protect
        (progn
          (should (= 2 (clime-pipe-run-worker clime-test--pipe-frame-app stream output)))
          (let ((frames (with-current-buffer output
                          (clime-test-pipe--frames-from-string (buffer-string)))))
            (should (equal '("s1" "s2")
                           (mapcar (lambda (f) (clime-test-pipe--frame f :id)) frames)))
            (should (eq 'completed (clime-test-pipe--frame (nth 0 frames) :outcome)))
            (should (eq 'rejected (clime-test-pipe--frame (nth 1 frames) :outcome)))
            (should (equal 400 (clime-test-pipe--frame (nth 1 frames) :status)))
            (should (equal "Truncated pipe request frame"
                           (clime-test-pipe--frame (nth 1 frames) :error-message)))))
      (kill-buffer output))))

(defun clime-test-pipe--char-stream (text)
  "Return a function stream yielding the characters of TEXT, then nil."
  (let ((pos 0))
    (lambda (&optional _unread)
      (when (< pos (length text))
        (prog1 (aref text pos) (cl-incf pos))))))

(ert-deftest clime-test-pipe/stream-staging-is-bounded-by-the-frame-limit ()
  "A physical line longer than the frame limit is staged only up to the
limit in bytes, drained, refused once with no handler effect, and the
next frame is served."
  (clime-test-pipe--require)
  (dolist (filler '(?x ?é))
    ;; 512 bytes admit every response frame but not the 100000-character line.
    (let* ((clime-pipe-frame-limits
            '(:max-bytes 512 :max-depth 64 :max-nodes 4096 :max-string-bytes 512))
           (text (concat "(:clime/pipe-request 1 :id \"big\" :path (\"echo\" \""
                         (make-string 100000 filler) "\"))\n"
                         "(:clime/pipe-request 1 :id \"ok\" :path (\"echo\" \"Ada\"))\n"))
           (output (generate-new-buffer " *clime-pipe-output*"))
           (largest 0)
           (original (symbol-function 'insert)))
      (setq clime-test-pipe--echo-calls 0)
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'insert)
                       (lambda (&rest args)
                         (prog1 (apply original args)
                           (setq largest (max largest (1- (position-bytes (point-max)))))))))
              (clime-pipe-run-worker clime-test--pipe-frame-app
                                     (clime-test-pipe--char-stream text) output))
            (let ((frames (with-current-buffer output
                            (clime-test-pipe--frames-from-string (buffer-string)))))
              (should (equal (list filler t) (list filler (<= largest (+ 512 4)))))
              (should (= 2 (length frames)))
              (should (eq 'rejected (clime-test-pipe--frame (nth 0 frames) :outcome)))
              (should (equal 400 (clime-test-pipe--frame (nth 0 frames) :status)))
              (should (equal "ok" (clime-test-pipe--frame (nth 1 frames) :id)))
              (should (eq 'completed (clime-test-pipe--frame (nth 1 frames) :outcome)))
              (should (= 1 clime-test-pipe--echo-calls))))
        (kill-buffer output)))))

(ert-deftest clime-test-pipe/cut-line-after-an-earlier-line-is-one-refusal ()
  "When a frame crosses the staging bound on a later physical line, the
whole frame and the rest of that line are discarded: one 400, no handler
effect, then the next frame is served."
  (clime-test-pipe--require)
  (let* ((clime-pipe-frame-limits
          '(:max-bytes 512 :max-depth 64 :max-nodes 4096 :max-string-bytes 512))
         (text (concat "(:clime/pipe-request 1 :id \"big\"\n"
                       " :path (\"echo\" \"" (make-string 100000 ?x) "\"))\n"
                       "(:clime/pipe-request 1 :id \"ok\" :path (\"echo\" \"Ada\"))\n"))
         (output (generate-new-buffer " *clime-pipe-output*")))
    (setq clime-test-pipe--echo-calls 0)
    (unwind-protect
        (let ((count (clime-pipe-run-worker clime-test--pipe-frame-app
                                            (clime-test-pipe--char-stream text) output))
              (frames (with-current-buffer output
                        (clime-test-pipe--frames-from-string (buffer-string)))))
          (should (equal '(2 2) (list count (length frames))))
          (should (eq 'rejected (clime-test-pipe--frame (nth 0 frames) :outcome)))
          (should (equal 400 (clime-test-pipe--frame (nth 0 frames) :status)))
          (should (equal "ok" (clime-test-pipe--frame (nth 1 frames) :id)))
          (should (eq 'completed (clime-test-pipe--frame (nth 1 frames) :outcome)))
          (should (= 1 clime-test-pipe--echo-calls)))
      (kill-buffer output))))

(ert-deftest clime-test-pipe/completed-cut-line-does-not-drain-later-lines ()
  "A line cut at the staging bound whose frames still fit, once completed,
leaves later recovery line-based: a malformed next line is one 400 and
the line after it is served."
  (clime-test-pipe--require)
  (let* ((clime-pipe-frame-limits
          '(:max-bytes 512 :max-depth 64 :max-nodes 4096 :max-string-bytes 512))
         ;; Line 1 holds two frames, 523 bytes together; each fits alone.
         (text (concat "(:clime/pipe-request 1 :id \"ok1\" :path (\"echo\" \"A\")) "
                       "(:clime/pipe-request 1 :id \"ok2\" :path (\"echo\" \"B\")"
                       " :metadata (:pad \"" (make-string 400 ?x) "\"))\n"
                       "#.junk\n"
                       "(:clime/pipe-request 1 :id \"ok3\" :path (\"echo\" \"C\"))\n"))
         (output (generate-new-buffer " *clime-pipe-output*")))
    (unwind-protect
        (progn
          (clime-pipe-run-worker clime-test--pipe-frame-app
                                 (clime-test-pipe--char-stream text) output)
          (let ((frames (with-current-buffer output
                          (clime-test-pipe--frames-from-string (buffer-string)))))
            (should (equal '(("ok1" completed) ("ok2" completed) (nil rejected)
                             ("ok3" completed))
                           (mapcar (lambda (f) (list (clime-test-pipe--frame f :id)
                                                     (clime-test-pipe--frame f :outcome)))
                                   frames)))))
      (kill-buffer output))))

(ert-deftest clime-test-pipe/response-frames-are-one-physical-line ()
  "Each response frame is written as exactly one line, even when the body
and error message hold line breaks."
  (clime-test-pipe--require)
  (let ((output (generate-new-buffer " *clime-pipe-output*")))
    (unwind-protect
        (progn
          (with-temp-buffer
            (insert "(:clime/pipe-request 1 :id \"a\" :path (\"echo\" \"x\\r\\ny\"))\n"
                    "(:clime/pipe-request 1 :id \"b\" :path (\"boom\"))\n")
            (goto-char (point-min))
            (clime-pipe-run-worker clime-test--pipe-frame-app (current-buffer) output))
          (let* ((text (with-current-buffer output (buffer-string)))
                 (lines (split-string text "\n" t)))
            (should (= 2 (length lines)))
            (dolist (line lines)
              (should-not (string-match-p "\r" line))
              (should (car (clime-data-decode line :limits clime-pipe-frame-limits
                                              :eof t :require-eof t))))))
      (kill-buffer output))))

(provide 'clime-pipe-tests)
;;; clime-pipe-tests.el ends here
