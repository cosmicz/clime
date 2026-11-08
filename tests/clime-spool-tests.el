;;; clime-spool-tests.el --- Tests for file-spool transport  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Tests for the readable file-spool transport over the shared dispatch core.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'clime-core)
(require 'clime-dsl)

(defconst clime-test-spool--serve-feature-before-require (featurep 'clime-serve)
  "Whether `clime-serve' was loaded before requiring `clime-spool'.")

(defconst clime-test-spool--web-server-feature-before-require (featurep 'web-server)
  "Whether `web-server' was loaded before requiring `clime-spool'.")

(condition-case nil
    (require 'clime-spool)
  (error nil))

(defconst clime-test-spool--serve-feature-after-require (featurep 'clime-serve)
  "Whether `clime-serve' was loaded by requiring `clime-spool'.")

(defconst clime-test-spool--web-server-feature-after-require (featurep 'web-server)
  "Whether `web-server' was loaded by requiring `clime-spool'.")

(defun clime-test-spool--require ()
  "Assert the spool transport API is available."
  (should (featurep 'clime-spool))
  (should (fboundp 'clime-spool-request-from-frame))
  (should (fboundp 'clime-spool-response-frame))
  (should (fboundp 'clime-spool-submit-request))
  (should (fboundp 'clime-spool-process-one))
  (should (fboundp 'clime-spool-cleanup-stale)))

(eval '(clime-app clime-test--spool-app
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

(defmacro clime-test-spool--with-root (root &rest body)
  "Bind ROOT to a fresh temporary spool directory while running BODY."
  (declare (indent 1) (debug (symbolp body)))
  `(let ((,root (make-temp-file "clime-spool-test-" t)))
     (unwind-protect
         (progn ,@body)
       (when (file-directory-p ,root)
         (delete-directory ,root t)))))

(defun clime-test-spool--request (id path &optional inputs metadata auth)
  "Build a spool request frame with ID, PATH, INPUTS, METADATA, and AUTH."
  `(:clime/spool-request 1
    :id ,id
    :path ,path
    :inputs ,inputs
    :metadata ,metadata
    :auth ,auth))

(defun clime-test-spool--read-frame (file)
  "Read one frame from FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let ((read-eval nil))
      (read (current-buffer)))))

(defun clime-test-spool--response-file (root id)
  "Return response file path for ID under ROOT."
  (expand-file-name (concat id ".response")
                    (expand-file-name "responses" root)))

(defun clime-test-spool--request-file (root id)
  "Return request file path for ID under ROOT."
  (expand-file-name (concat id ".request")
                    (expand-file-name "requests" root)))

(defun clime-test-spool--write-request (root frame)
  "Write FRAME as a complete request file under ROOT."
  (clime-spool-write-request-file root (plist-get (cddr frame) :id) frame))

(defun clime-test-spool--write-hostile-request (root frame)
  "Write non-data FRAME under ROOT as a hostile client could.
The Clime client writer refuses FRAME, so it is printed with `prin1'
instead, honouring the caller's `print-circle'."
  (let ((id (plist-get (cddr frame) :id)))
    (should-error (clime-spool-write-request-file root id frame)
                  :type 'clime-spool-error)
    (with-temp-file (clime-test-spool--request-file root id)
      (let ((print-length nil) (print-level nil))
        (prin1 frame (current-buffer))
        (terpri (current-buffer))))))

(defun clime-test-spool--process (root &optional capability)
  "Process one request under ROOT using optional CAPABILITY."
  (clime-spool-process-one clime-test--spool-app root nil
                           :capability capability))

(ert-deftest clime-test-spool/request-frame-normalizes-to-dispatch-request ()
  "Spool request frames become transport-neutral dispatch requests."
  (clime-test-spool--require)
  (let* ((frame (clime-test-spool--request
                 "req-1" '("echo")
                 '((:name name :value "Ada" :source spool))
                 '(:client "sandbox-1")
                 '(:capability "secret")))
         (request (clime-spool-request-from-frame frame)))
    (should (memq 'spool clime-dispatch-adapters))
    (should (clime-dispatch-request-p request))
    (should (eq (clime-dispatch-request-surface request) 'serve))
    (should (eq (clime-dispatch-request-adapter request) 'spool))
    (should (equal (clime-dispatch-request-path request) '("echo")))
    (should (equal (clime-dispatch-request-correlation-id request) "req-1"))
    (should (equal (clime-dispatch-request-auth-context request)
                   '(:capability "secret")))
    (should (eq clime-test-spool--serve-feature-after-require
                clime-test-spool--serve-feature-before-require))
    (should (eq clime-test-spool--web-server-feature-after-require
                clime-test-spool--web-server-feature-before-require))))

(ert-deftest clime-test-spool/client-writes-request-atomically ()
  "Client request writes leave a complete final file and no tmp request."
  (clime-test-spool--require)
  (clime-test-spool--with-root root
    (let ((frame (clime-test-spool--request "req-1" '("echo" "Ada"))))
      (clime-spool-submit-request root frame :wait nil)
      (should (file-exists-p (clime-test-spool--request-file root "req-1")))
      (should-not (directory-files (expand-file-name "requests" root)
                                   nil "\\.tmp-"))
      (should (equal (clime-test-spool--read-frame
                      (clime-test-spool--request-file root "req-1"))
                     frame)))))

(ert-deftest clime-test-spool/process-one-dispatches-and-writes-response ()
  "Authority claims one complete request and writes a correlated response."
  (clime-test-spool--require)
  (clime-test-spool--with-root root
    (clime-test-spool--write-request
     root (clime-test-spool--request "req-1" '("echo" "Ada")))
    (should (equal (clime-test-spool--process root) "req-1"))
    (should-not (file-exists-p (clime-test-spool--request-file root "req-1")))
    (let ((response (clime-test-spool--read-frame
                     (clime-test-spool--response-file root "req-1"))))
      (should (eq (car response) :clime/spool-response))
      (should (equal (plist-get (cddr response) :id) "req-1"))
      (should (eq (plist-get (cddr response) :outcome) 'completed))
      (should (equal (plist-get (cddr response) :status) 200))
      (should (string-match-p "hello:Ada"
                              (plist-get (cddr response) :body))))))

(ert-deftest clime-test-spool/warm-authority-processes-sequential-requests ()
  "Sequential scans reuse the same warm app and preserve response ids."
  (clime-test-spool--require)
  (clime-test-spool--with-root root
    (clime-test-spool--write-request
     root (clime-test-spool--request "one" '("echo" "Ada")))
    (clime-test-spool--write-request
     root (clime-test-spool--request "two" '("echo" "Grace")))
    (should (equal (sort (list (clime-test-spool--process root)
                               (clime-test-spool--process root))
                         #'string<)
                   '("one" "two")))
    (should (file-exists-p (clime-test-spool--response-file root "one")))
    (should (file-exists-p (clime-test-spool--response-file root "two")))))

(ert-deftest clime-test-spool/capability-rejects-before-route-lookup ()
  "Configured capability rejects missing auth before route walking.
The rejection is one invocation: exactly one rejected event, and the route
walker is never called."
  (clime-test-spool--require)
  (let ((invocations 0)
        (walks 0))
    (let* ((app (clime-make-app
                 :name "spool-auth"
                 :on-invocation (lambda (_event)
                                  (setq invocations (1+ invocations)))
                 :children
                 (list (cons "known"
                             (clime-make-command
                              :name "known"
                              :handler (lambda (_ctx) "known")))))))
      (clime-test-spool--with-root root
        (clime-test-spool--write-request
         root (clime-test-spool--request "auth" '("missing-route")
                                         nil nil '(:capability "wrong")))
        (let ((orig-walk (symbol-function 'clime-dispatch-walk-path)))
          (cl-letf (((symbol-function 'clime-dispatch-walk-path)
                     (lambda (&rest args) (cl-incf walks) (apply orig-walk args))))
            (should (equal (clime-spool-process-one app root nil
                                                    :capability "secret")
                           "auth"))))
        (let ((response (clime-test-spool--read-frame
                         (clime-test-spool--response-file root "auth"))))
          (should (= walks 0))
          (should (= invocations 1))
          (should (eq (plist-get (cddr response) :outcome) 'rejected))
          (should (equal (plist-get (cddr response) :status) 401)))))))

(ert-deftest clime-test-spool/rejects-callables-in-values-metadata-and-auth ()
  "Callable payloads are rejected as structured 400 responses."
  (clime-test-spool--require)
  (clime-test-spool--with-root root
    (let ((byte-code (byte-compile (lambda () "nope"))))
      (clime-test-spool--write-hostile-request
       root
       (clime-test-spool--request
        "value-callable" '("echo")
        `((:name name :value ((nested [,byte-code])) :source spool))))
      (clime-test-spool--write-hostile-request
       root
       (clime-test-spool--request
        "metadata-callable" '("echo" "Ada")
        nil (list :callbacks (vector byte-code))))
      (clime-test-spool--write-hostile-request
       root
       (clime-test-spool--request
        "auth-callable" '("echo" "Ada")
        nil nil (list :capability "secret" :callback byte-code))))
    (dotimes (_ 3)
      (should (clime-test-spool--process root)))
    (dolist (id '("value-callable" "metadata-callable" "auth-callable"))
      (let ((response (clime-test-spool--read-frame
                       (clime-test-spool--response-file root id))))
        (should (eq (plist-get (cddr response) :outcome) 'rejected))
        (should (equal (plist-get (cddr response) :status) 400))))))

(ert-deftest clime-test-spool/rejects-non-data-wire-values ()
  "Hash-table, record, propertized and shared payloads get structured 400s."
  (clime-test-spool--require)
  (clime-test-spool--with-root root
    (let* ((byte-code (byte-compile (lambda () "nope")))
           (table (make-hash-table :test #'equal))
           (shared (list 1 2)))
      (puthash "k" byte-code table)
      (let ((print-circle t))
        (clime-test-spool--write-hostile-request
         root (clime-test-spool--request
               "table-callable" '("echo")
               `((:name name :value ,table :source spool))))
        (clime-test-spool--write-hostile-request
         root (clime-test-spool--request
               "forged-record" '("echo" "Ada")
               nil (list :input (record 'clime-dispatch-input 'x 1 'spool nil))))
        (clime-test-spool--write-hostile-request
         root (clime-test-spool--request
               "propertized-auth" '("echo" "Ada")
               nil nil (list :capability (propertize "secret" 'p byte-code))))
        (clime-test-spool--write-hostile-request
         root (clime-test-spool--request
               "shared-metadata" '("echo" "Ada")
               nil (list :a shared :b shared))))
      (dotimes (_ 4)
        (should (clime-test-spool--process root)))
      (dolist (id '("table-callable" "forged-record" "propertized-auth"
                    "shared-metadata"))
        (let ((response (clime-test-spool--read-frame
                         (clime-test-spool--response-file root id))))
          (should (equal (list id (plist-get (cddr response) :outcome)
                               (plist-get (cddr response) :status))
                         (list id 'rejected 400))))))))

(ert-deftest clime-test-spool/accepts-long-plain-metadata ()
  "A long plain list is data, not a nesting-depth failure."
  (clime-test-spool--require)
  (clime-test-spool--with-root root
    (clime-test-spool--write-request
     root (clime-test-spool--request
           "long" '("echo" "Ada") nil
           (list :items (number-sequence 1 5000))))
    (should (clime-test-spool--process root))
    (let ((response (clime-test-spool--read-frame
                     (clime-test-spool--response-file root "long"))))
      (should (eq (plist-get (cddr response) :outcome) 'completed)))))

(ert-deftest clime-test-spool/malformed-frame-is-quarantined-and-loop-continues ()
  "Malformed request files are quarantined and later requests still run."
  (clime-test-spool--require)
  (clime-test-spool--with-root root
    (clime-spool-ensure-root root)
    (with-temp-file (clime-test-spool--request-file root "bad")
      (insert "(:clime/spool-request 999 :id \"bad\" :path (\"echo\"))\n"))
    (clime-test-spool--write-request
     root (clime-test-spool--request "ok" '("echo" "Ada")))
    (should (equal (clime-test-spool--process root) "bad"))
    (should (file-exists-p (expand-file-name "bad.request"
                                             (expand-file-name "quarantine" root))))
    (should (file-exists-p (clime-test-spool--response-file root "bad")))
    (should (equal (clime-test-spool--process root) "ok"))
    (let ((response (clime-test-spool--read-frame
                     (clime-test-spool--response-file root "ok"))))
      (should (eq (plist-get (cddr response) :outcome) 'completed)))))

(defvar clime-test-spool--handled 0
  "Handler runs recorded by `clime-test-spool--counting-app'.")

(defun clime-test-spool--counting-app ()
  "Return an app whose echo handler counts its runs."
  (clime-make-app
   :name "spool-count" :version "1"
   :children
   (list (cons "echo"
               (clime-make-command
                :name "echo"
                :args (list (clime-make-arg :name 'name))
                :handler (lambda (_ctx)
                           (cl-incf clime-test-spool--handled)
                           "echoed"))))))

(defun clime-test-spool--file-text (file)
  "Return FILE contents as a string."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(defconst clime-test-spool--victim-bytes
  "(:clime/spool-response 1 :id \"victim\" :outcome completed)\n"
  "Known bytes of an in-flight response another request must not touch.")

(ert-deftest clime-test-spool/frame-id-mismatch-cannot-target-another-response ()
  "A request file naming another :id is rejected before dispatch.
The handler never runs, the other id's response is byte-identical, and
the 400 lands in the requester's own filename slot."
  (clime-test-spool--require)
  (clime-test-spool--with-root root
    (clime-spool-ensure-root root)
    (let ((app (clime-test-spool--counting-app))
          (victim (clime-test-spool--response-file root "victim"))
          (clime-test-spool--handled 0))
      (with-temp-file victim (insert clime-test-spool--victim-bytes))
      (with-temp-file (clime-test-spool--request-file root "a")
        (prin1 (clime-test-spool--request "victim" '("echo" "Ada"))
               (current-buffer)))
      (clime-test-spool--write-request
       root (clime-test-spool--request "ok" '("echo" "Ada")))
      (should (equal (clime-spool-process-one app root) "a"))
      (should (= clime-test-spool--handled 0))
      (should (equal (clime-test-spool--file-text victim)
                     clime-test-spool--victim-bytes))
      (let ((response (clime-test-spool--read-frame
                       (clime-test-spool--response-file root "a"))))
        (should (equal (plist-get (cddr response) :id) "a"))
        (should (eq (plist-get (cddr response) :outcome) 'rejected))
        (should (equal (plist-get (cddr response) :status) 400)))
      (should (file-exists-p (expand-file-name "a.request"
                                               (expand-file-name "quarantine" root))))
      ;; The loop continues, and the counter is live: a matching request runs.
      (should (equal (clime-spool-process-one app root) "ok"))
      (should (= clime-test-spool--handled 1))
      (should (eq (plist-get (cddr (clime-test-spool--read-frame
                                    (clime-test-spool--response-file root "ok")))
                             :outcome)
                  'completed)))))

(ert-deftest clime-test-spool/malformed-frame-error-stays-in-filename-slot ()
  "An unreadable frame naming another :id gets its 400 under its own filename.
An in-flight victim response is byte-identical; an absent one stays absent."
  (clime-test-spool--require)
  (clime-test-spool--with-root root
    (clime-spool-ensure-root root)
    (let ((victim (clime-test-spool--response-file root "victim")))
      (with-temp-file victim (insert clime-test-spool--victim-bytes))
      (with-temp-file (clime-test-spool--request-file root "a")
        (insert "(:clime/spool-request 1 :id \"victim\" :path (\"echo\"\n"))
      (with-temp-file (clime-test-spool--request-file root "b")
        (insert "(:clime/spool-request 1 :id \"ghost\" :path (\"echo\"\n"))
      (should (equal (clime-test-spool--process root) "a"))
      (should (equal (clime-test-spool--process root) "b"))
      (should (equal (clime-test-spool--file-text victim)
                     clime-test-spool--victim-bytes))
      (should-not (file-exists-p (clime-test-spool--response-file root "ghost")))
      (dolist (id '("a" "b"))
        (let ((response (clime-test-spool--read-frame
                         (clime-test-spool--response-file root id))))
          (should (equal (list id (plist-get (cddr response) :id)
                               (plist-get (cddr response) :status))
                         (list id id 400))))))))

(ert-deftest clime-test-spool/accepts-deep-raw-request ()
  "A hand-written 5000-deep plain-data request completes; the walk is iterative."
  (clime-test-spool--require)
  (clime-test-spool--with-root root
    (clime-spool-ensure-root root)
    (with-temp-file (clime-test-spool--request-file root "deep")
      (insert "(:clime/spool-request 1 :id \"deep\" :path (\"echo\" \"Ada\")"
              " :metadata (:d " (make-string 5000 ?\() "\"leaf\"" (make-string 5000 ?\))
              "))\n"))
    (should (equal (clime-test-spool--process root) "deep"))
    (let ((response (clime-test-spool--read-frame
                     (clime-test-spool--response-file root "deep"))))
      (should (eq (plist-get (cddr response) :outcome) 'completed))
      (should (equal (plist-get (cddr response) :status) 200)))))

(ert-deftest clime-test-spool/forged-record-request-quarantined-with-400 ()
  "A read-forged struct in wire data is rejected: 400 response, file quarantined."
  (clime-test-spool--require)
  (clime-test-spool--with-root root
    (clime-spool-ensure-root root)
    (with-temp-file (clime-test-spool--request-file root "rec")
      (insert "(:clime/spool-request 1 :id \"rec\" :path (\"echo\" \"Ada\")"
              " :metadata (:r #s(clime-dispatch-input x 1 spool nil)))\n"))
    (should (equal (clime-test-spool--process root) "rec"))
    (let ((response (clime-test-spool--read-frame
                     (clime-test-spool--response-file root "rec"))))
      (should (eq (plist-get (cddr response) :outcome) 'rejected))
      (should (equal (plist-get (cddr response) :status) 400)))
    (should (file-exists-p (expand-file-name "rec.request"
                                             (expand-file-name "quarantine" root))))
    (should-not (directory-files (expand-file-name "processing" root) nil "rec"))))

(defvar clime-test-spool--read-eval-marker nil
  "Marker used to verify spool reads do not evaluate #. forms.")

(ert-deftest clime-test-spool/read-eval-syntax-is-not-executed ()
  "Read-time eval syntax is rejected without executing arbitrary Elisp."
  (clime-test-spool--require)
  (let ((clime-test-spool--read-eval-marker nil))
    (clime-test-spool--with-root root
      (clime-spool-ensure-root root)
      (with-temp-file (clime-test-spool--request-file root "eval")
        (insert "(:clime/spool-request 1 :id \"eval\" :path (\"echo\") ")
        (insert ":metadata #.(setq clime-test-spool--read-eval-marker t))\n"))
      (should (equal (clime-test-spool--process root) "eval"))
      (let ((response (clime-test-spool--read-frame
                       (clime-test-spool--response-file root "eval"))))
        (should-not clime-test-spool--read-eval-marker)
        (should (eq (plist-get (cddr response) :outcome) 'rejected))
        (should (equal (plist-get (cddr response) :status) 400))))))

(ert-deftest clime-test-spool/unsafe-request-filename-is-quarantined ()
  "Unsafe request filename entries are quarantined without killing the loop."
  (clime-test-spool--require)
  (clime-test-spool--with-root root
    (clime-spool-ensure-root root)
    (let ((unsafe (expand-file-name ".request"
                                    (expand-file-name "requests" root))))
      (with-temp-file unsafe
        (insert "(:clime/spool-request 1 :id \".\" :path (\"echo\"))\n"))
      (should-not (clime-test-spool--process root))
      (should (file-exists-p (expand-file-name
                              ".request"
                              (expand-file-name "quarantine" root)))))))

(ert-deftest clime-test-spool/symlink-request-is-quarantined-not-followed ()
  "Authority rejects symlink request entries before claim/read."
  (clime-test-spool--require)
  (skip-unless (fboundp 'make-symbolic-link))
  (clime-test-spool--with-root root
    (clime-spool-ensure-root root)
    (let ((outside (make-temp-file "clime-spool-outside-")))
      (unwind-protect
          (progn
            (with-temp-file outside
              (prin1 (clime-test-spool--request "link" '("echo" "Ada"))
                     (current-buffer)))
            (make-symbolic-link outside
                                (clime-test-spool--request-file root "link"))
            (should (equal (clime-test-spool--process root) "link"))
            (should (file-exists-p (expand-file-name
                                    "link.request"
                                    (expand-file-name "quarantine" root))))
            (should-not (file-exists-p
                         (clime-test-spool--response-file root "link"))))
        (when (file-exists-p outside)
          (delete-file outside))))))

(ert-deftest clime-test-spool/claim-by-rename-has-single-winner ()
  "Two claims of the same request yield one winner and one nil loser."
  (clime-test-spool--require)
  (clime-test-spool--with-root root
    (clime-test-spool--write-request
     root (clime-test-spool--request "race" '("echo" "Ada")))
    (let ((request-file (clime-test-spool--request-file root "race")))
      (should (clime-spool-claim-request root request-file))
      (should-not (clime-spool-claim-request root request-file)))))

(ert-deftest clime-test-spool/cleanup-stays-inside-spool-root ()
  "Stale tmp and processing cleanup does not delete outside-root files."
  (clime-test-spool--require)
  (clime-test-spool--with-root root
    (clime-spool-ensure-root root)
    (let ((outside (make-temp-file "clime-spool-keep-"))
          (tmp (expand-file-name "stale.request.tmp-test"
                                 (expand-file-name "requests" root)))
          (processing (expand-file-name "stale.request"
                                        (expand-file-name "processing" root))))
      (unwind-protect
          (progn
            (with-temp-file tmp (insert "tmp"))
            (with-temp-file processing (insert "processing"))
            (set-file-times tmp '(0 0))
            (set-file-times processing '(0 0))
            (clime-spool-cleanup-stale root 1)
            (should-not (file-exists-p tmp))
            (should-not (file-exists-p processing))
            (should (file-exists-p outside)))
        (when (file-exists-p outside)
          (delete-file outside))))))

(ert-deftest clime-test-spool/client-submit-waits-for-response ()
  "Client can submit and wait using only filesystem reads and writes."
  (clime-test-spool--require)
  (clime-test-spool--with-root root
    (let ((frame (clime-test-spool--request "req-1" '("echo" "Ada"))))
      (clime-spool-submit-request root frame :wait nil)
      (clime-test-spool--process root)
      (let ((response (clime-spool-wait-for-response root "req-1" 0.2)))
        (should (eq (plist-get (cddr response) :outcome) 'completed))
        (should (equal (plist-get (cddr response) :id) "req-1"))))))

(ert-deftest clime-test-spool/explicit-spool-policy-rejects-through-hook ()
  "Explicit unsupported spool policies reject through the dispatch policy hook."
  (clime-test-spool--require)
  (let ((calls 0))
    (let* ((app (clime-make-app
                 :name "spool-policy"
                 :children
                 (list (cons "guard"
                             (clime-make-command
                              :name "guard"
                              :adapter-policies '((spool . (:unsupported t)))
                              :handler (lambda (_ctx)
                                         (setq calls (1+ calls))
                                         "guard")))))))
      (clime-test-spool--with-root root
        (clime-test-spool--write-request
         root (clime-test-spool--request "policy" '("guard")))
        (should (equal (clime-spool-process-one app root nil) "policy"))
        (let ((response (clime-test-spool--read-frame
                         (clime-test-spool--response-file root "policy"))))
          (should (= calls 0))
          (should (eq (plist-get (cddr response) :outcome) 'rejected))
          (should (equal (plist-get (cddr response) :status) 400))
          (should (string-match-p "Unsupported spool adapter policy"
                                  (plist-get (cddr response)
                                             :error-message))))))))

;;; ─── Frame outcome projection and fault classes ───────────────────────

(eval '(clime-app clime-test--spool-frame-app
         :version "1.0"
         (clime-command echo
           (clime-arg name :required t)
           (clime-handler (ctx) (format "hello:%s" (clime-ctx-get ctx 'name))))
         (clime-command helpme
           (clime-handler (ctx)
             (signal 'clime-help-requested
                     (list :node (clime-context-command ctx)
                           :path (clime-context-path ctx))))))
      t)

(defmacro clime-test-spool--with-events (app var &rest body)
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

(defun clime-test-spool--frame (root id key)
  "Return KEY from the response frame for ID under ROOT."
  (plist-get (cddr (clime-test-spool--read-frame
                    (clime-test-spool--response-file root id)))
             key))

(defun clime-test-spool--assert-one-event (events phase status)
  "Assert EVENTS holds one spool invocation with PHASE and STATUS, no path."
  (should (= 1 (length (car events))))
  (let ((e (caar events)))
    (should (eq phase (clime-invocation-event-phase e)))
    (should (eq 'spool (clime-invocation-event-adapter e)))
    (should (null (clime-invocation-event-path e)))
    (should (= status (clime-invocation-event-response-status e))))
  (should (equal (list 'started phase) (cdr events))))

(ert-deftest clime-test-spool/served-help-frame-outcome-stays-completed ()
  "A handler-signalled help keeps the v1 frame vocabulary: completed, 200."
  (clime-test-spool--require)
  (clime-test-spool--with-events clime-test--spool-frame-app events
    (clime-test-spool--with-root root
      (clime-test-spool--write-request
       root (clime-test-spool--request "h" '("helpme")))
      (should (equal "h" (clime-spool-process-one clime-test--spool-frame-app root nil)))
      (should (eq 'completed (clime-test-spool--frame root "h" :outcome)))
      (should (equal 200 (clime-test-spool--frame root "h" :status)))
      (should (eq 'help (clime-invocation-event-phase (caar events)))))))

(ert-deftest clime-test-spool/malformed-frame-emits-one-rejected-event ()
  "A malformed request file is one rejected invocation with one event."
  (clime-test-spool--require)
  (clime-test-spool--with-events clime-test--spool-frame-app events
    (clime-test-spool--with-root root
      (clime-spool-ensure-root root)
      (with-temp-file (clime-test-spool--request-file root "bad")
        (insert "(:clime/spool-request 999 :id \"bad\" :path (\"echo\"))\n"))
      (should (equal "bad" (clime-spool-process-one clime-test--spool-frame-app root nil)))
      (should (equal 400 (clime-test-spool--frame root "bad" :status)))
      (clime-test-spool--assert-one-event events 'rejected 400))))

(ert-deftest clime-test-spool/conversion-failure-is-client-fault-with-one-event ()
  "A frame that cannot become a request is a client fault: 400 and one event."
  (clime-test-spool--require)
  (clime-test-spool--with-events clime-test--spool-frame-app events
    (clime-test-spool--with-root root
      (clime-test-spool--write-request
       root (clime-test-spool--request "c" "not-a-list"))
      (should (equal "c" (clime-spool-process-one clime-test--spool-frame-app root nil)))
      (should (eq 'rejected (clime-test-spool--frame root "c" :outcome)))
      (should (equal 400 (clime-test-spool--frame root "c" :status)))
      (clime-test-spool--assert-one-event events 'rejected 400))))

(ert-deftest clime-test-spool/storage-fault-before-dispatch-is-internal-500 ()
  "A storage fault reading the claimed file is internal: runtime-error 500
with one event, not a 400 client refusal."
  (clime-test-spool--require)
  (clime-test-spool--with-events clime-test--spool-frame-app events
    (clime-test-spool--with-root root
      (clime-test-spool--write-request
       root (clime-test-spool--request "s" '("echo" "Ada")))
      (cl-letf (((symbol-function 'clime-spool-read-frame-file)
                 (lambda (&rest _)
                   (signal 'file-error '("Reading request" "Input/output error")))))
        (should (equal "s" (clime-spool-process-one clime-test--spool-frame-app root nil))))
      (should (eq 'runtime-error (clime-test-spool--frame root "s" :outcome)))
      (should (equal 500 (clime-test-spool--frame root "s" :status)))
      (clime-test-spool--assert-one-event events 'runtime-error 500))))

(ert-deftest clime-test-spool/improper-list-frame-is-one-rejection ()
  "An improper-list frame passed to the dispatch frame is one rejection."
  (clime-test-spool--require)
  (clime-test-spool--with-events clime-test--spool-frame-app events
    (let ((response (clime-spool-dispatch-frame
                     clime-test--spool-frame-app
                     '(:clime/spool-request 1 :id . broken))))
      (should (eq 'rejected (plist-get (cddr response) :outcome)))
      (should (equal 400 (plist-get (cddr response) :status)))
      (clime-test-spool--assert-one-event events 'rejected 400))))

(ert-deftest clime-test-spool/frame-id-is-total ()
  "Best-effort id extraction never signals on malformed frames."
  (clime-test-spool--require)
  (dolist (frame '((:clime/spool-request 1 :id . broken) (:a . b) (:a) 42 "text"))
    (should (null (condition-case err
                      (progn (clime-spool-frame-id frame) nil)
                    (error err))))))

;;; ─── Raw-input inertness and frame limits ─────────────────────────────

(defvar clime-test-spool--callbacks 0
  "Calls made into the test-local registered hash-table test.")

(define-hash-table-test 'clime-test-spool--counting
  (lambda (a b) (cl-incf clime-test-spool--callbacks) (equal a b))
  (lambda (k) (cl-incf clime-test-spool--callbacks) (sxhash-equal k)))

(defun clime-test-spool--exercise-raw-map (custom)
  "Process one raw spool request whose metadata holds a hash literal.
CUSTOM selects the registered counting test instead of equal.  The worker
requires a capability that the request lacks.  Counting starts before the
request file is written or read."
  (let ((handler-called nil) (events nil))
    (setq clime-test-spool--callbacks 0)
    (let ((app (clime-make-app
                :name "spool-raw"
                :on-invocation (list (lambda (e) (push e events)))
                :children (list
                           (cons "echo" (clime-make-command
                                         :name "echo"
                                         :handler (lambda (_ctx) (setq handler-called t) "ok")))))))
      (clime-test-spool--with-root root
        (clime-spool-ensure-root root)
        (with-temp-file (clime-test-spool--request-file root "reader")
          (insert "(:clime/spool-request 1 :id \"reader\" :path (\"echo\")"
                  " :metadata (:map #s(hash-table test "
                  (if custom "clime-test-spool--counting" "equal")
                  " data (\"k\" \"v\" \"j\" \"w\"))))\n"))
        (should (equal "reader" (clime-spool-process-one app root nil
                                                         :capability "fixture-required")))
        (let ((fields (cddr (clime-test-spool--read-frame
                             (clime-test-spool--response-file root "reader")))))
          (should (= (if custom 400 401) (plist-get fields :status)))
          (should (eq 'rejected (plist-get fields :outcome))))
        (should-not handler-called)
        (should (= 1 (length events)))
        (should-not (directory-files (expand-file-name "processing" root) nil "^[^.]"))
        (when custom
          (should (= 1 (length (directory-files (expand-file-name "quarantine" root)
                                                nil "^[^.]")))))
        (should (= 0 clime-test-spool--callbacks))))))

(ert-deftest clime-test-spool/raw-ordinary-map-still-requires-capability ()
  "Control: an ordinary map gets the capability refusal with zero callbacks."
  (clime-test-spool--require)
  (clime-test-spool--exercise-raw-map nil))

(ert-deftest clime-test-spool/raw-custom-hash-request-runs-no-callback ()
  "A raw custom-hash request is refused (400, quarantine, one event, no
handler) with zero callbacks from before decode through refusal."
  (clime-test-spool--require)
  (clime-test-spool--exercise-raw-map t))

(ert-deftest clime-test-spool/client-response-read-runs-no-callback ()
  "The client side refuses a response file naming a custom hash test with a
spool error and zero callbacks."
  (clime-test-spool--require)
  (setq clime-test-spool--callbacks 0)
  (clime-test-spool--with-root root
    (clime-spool-ensure-root root)
    (with-temp-file (clime-test-spool--response-file root "resp")
      (insert "(:clime/spool-response 1 :id \"resp\" :outcome completed :status 200"
              " :body \"\" :metadata (:map #s(hash-table test clime-test-spool--counting"
              " data (\"k\" \"v\" \"j\" \"w\"))))\n"))
    (should-error (clime-spool-wait-for-response root "resp" 1)
                  :type 'clime-spool-error)
    (should (= 0 clime-test-spool--callbacks))))

(ert-deftest clime-test-spool/frame-limits-are-pinned ()
  "The v1 spool frame limits are finite and recorded."
  (clime-test-spool--require)
  (should (boundp 'clime-spool-frame-limits))
  (should (equal '(:max-bytes 16777216 :max-depth 10000 :max-nodes 1000000
                   :max-string-bytes 16777216)
                 clime-spool-frame-limits)))

(ert-deftest clime-test-spool/oversized-request-is-a-client-fault ()
  "A request file larger than the byte limit is a 400 client fault with
quarantine, not an unbounded read; a later request still runs."
  (clime-test-spool--require)
  (clime-test-spool--with-root root
    (clime-spool-ensure-root root)
    (with-temp-file (clime-test-spool--request-file root "big")
      (insert "(:clime/spool-request 1 :id \"big\" :path (\"echo\" \"Ada\") :metadata (:s \""
              (make-string (1+ (plist-get clime-spool-frame-limits :max-bytes)) ?x)
              "\"))\n"))
    (clime-test-spool--write-request
     root (clime-test-spool--request "zz-ok" '("echo" "Ada")))
    (should (equal "big" (clime-test-spool--process root)))
    (should (equal 400 (plist-get (cddr (clime-test-spool--read-frame
                                         (clime-test-spool--response-file root "big")))
                                  :status)))
    (should (= 1 (length (directory-files (expand-file-name "quarantine" root) nil "^[^.]"))))
    (should (equal "zz-ok" (clime-test-spool--process root)))))

(defmacro clime-test-spool--counting-codec (decodes encodes &rest body)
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

(ert-deftest clime-test-spool/boundaries-delegate-to-the-shared-codec ()
  "Request writing, authority request reading, response writing and client
response reading all go through the shared codec."
  (clime-test-spool--require)
  (should (fboundp 'clime-data-decode))
  (should (fboundp 'clime-data-encode))
  (clime-test-spool--with-root root
    (clime-spool-ensure-root root)
    (let ((decodes 0) (encodes 0))
      ;; Client writes the request.
      (clime-test-spool--counting-codec decodes encodes
        (clime-test-spool--write-request
         root (clime-test-spool--request "c1" '("echo" "Ada"))))
      (should (= 0 decodes))
      (should (>= encodes 1))
      ;; Authority reads the request and writes the response.
      (setq decodes 0 encodes 0)
      (clime-test-spool--counting-codec decodes encodes
        (should (equal "c1" (clime-test-spool--process root))))
      (should (>= decodes 1))
      (should (>= encodes 1))
      ;; Client reads the response.
      (setq decodes 0 encodes 0)
      (clime-test-spool--counting-codec decodes encodes
        (let ((response (clime-spool-wait-for-response root "c1" 1)))
          (should (eq 'completed (plist-get (cddr response) :outcome)))))
      (should (>= decodes 1))
      (should (= 0 encodes)))))

(ert-deftest clime-test-spool/unencodable-response-is-an-internal-fault ()
  "A response the codec refuses is written as a 500 fault under the same
id instead of being dropped."
  (clime-test-spool--require)
  ;; The 2000-character request fits; its echoed response crosses the
  ;; string budget.
  (let ((clime-spool-frame-limits
         '(:max-bytes 65536 :max-depth 64 :max-nodes 4096 :max-string-bytes 2020)))
    (clime-test-spool--with-root root
      (clime-test-spool--write-request
       root (clime-test-spool--request "big" (list "echo" (make-string 2000 ?x))))
      (should (equal "big" (clime-test-spool--process root)))
      (let ((fields (cddr (clime-test-spool--read-frame
                           (clime-test-spool--response-file root "big")))))
        (should (equal "big" (plist-get fields :id)))
        (should (eq 'runtime-error (plist-get fields :outcome)))
        (should (equal 500 (plist-get fields :status)))))))

(ert-deftest clime-test-spool/frame-file-read-is-bounded ()
  "Reading a frame file takes at most the byte limit plus one byte, however
large the file is, and refuses it as a spool error."
  (clime-test-spool--require)
  (let ((clime-spool-frame-limits
         '(:max-bytes 100 :max-depth 64 :max-nodes 4096 :max-string-bytes 100))
        (largest 0))
    (clime-test-spool--with-root root
      (clime-spool-ensure-root root)
      (let ((file (clime-test-spool--request-file root "huge"))
            (original (symbol-function 'insert-file-contents-literally)))
        (with-temp-file file
          (insert "(:clime/spool-request 1 :id \"huge\" :path (\"echo\" \""
                  (make-string 100000 ?x) "\"))\n"))
        (cl-letf (((symbol-function 'insert-file-contents-literally)
                   (lambda (&rest args)
                     (prog1 (apply original args)
                       (setq largest (max largest (buffer-size)))))))
          (should-error (clime-spool-read-frame-file file) :type 'clime-spool-error))
        (should (<= 1 largest 101))))))

(provide 'clime-spool-tests)
;;; clime-spool-tests.el ends here
