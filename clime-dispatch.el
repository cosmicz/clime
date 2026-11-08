;;; clime-dispatch.el --- Transport-neutral dispatch runner  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cosmin Octavian

;; Author: Cosmin Octavian <cosmicz@protonmail.com>

;; SPDX-License-Identifier: MIT
;; This file is not part of GNU Emacs.

;;; Commentary:

;; Shared dispatch core for adapter-normalized requests.  Adapters own
;; transport parsing and wire response mapping; this module owns route
;; resolution, value seeding, output format selection, execution, status
;; mapping, and dispatch lifecycle events.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'clime-core)
(require 'clime-run)
(require 'clime-output)

(define-error 'clime-dispatch-not-found "Route not found" 'clime-not-found)

(defvar clime-dispatch--default-json-format
  (clime-make-output-format :name 'json :flags '("--json")
                            :help "Output as JSON")
  "Fallback JSON format for injected introspection dispatch.")

(defun clime-dispatch--next-unfilled-arg (node values)
  "Return the next positional arg on NODE not yet in VALUES, or nil."
  (or (cl-find-if (lambda (arg)
                    (eq (clime-arg-nargs arg) :rest))
                  (clime-node-args node))
      (cl-find-if (lambda (arg)
                    (not (clime-values-get values (clime-param-name arg))))
                  (clime-node-args node))))

(defun clime-dispatch-walk-path (tree segments &optional surface)
  "Walk TREE by SEGMENTS on SURFACE, returning (:node N :path P :values V).
SURFACE defaults to `serve' for existing adapters."
  (setq surface (or surface 'serve))
  (unless (clime-node-surface-eligible-p tree surface)
    (signal 'clime-dispatch-not-found
            (list (format "Root unavailable on %s" surface))))
  (let ((node tree)
        (path (list (clime-node-name tree)))
        (values nil))
    (dolist (seg segments)
      (let* ((match (and (clime-branch-p node)
                         (clime-group-find-child-path-on-surface
                          node seg surface)))
             (child (and (eq (plist-get match :status) 'eligible)
                         (car (last (plist-get match :path))))))
        (cond
         (child
            (progn
              (setq node child)
              (push (clime-node-name child) path)))
         (match
          (signal 'clime-dispatch-not-found
                  (list (format "Path segment unavailable on %s: %s"
                                surface seg))))
         (t
          (let ((arg (clime-dispatch--next-unfilled-arg node values)))
            (if arg
                (let ((name (clime-param-name arg)))
                  (if (eq (clime-arg-nargs arg) :rest)
                      (let ((existing (clime-values-value values name)))
                        (setq values (clime-values-set
                                      values name
                                      (append (and (listp existing) existing)
                                              (list seg))
                                      'user)))
                    (setq values (clime-values-set values name seg 'user))))
              (signal 'clime-dispatch-not-found
                      (list (format "No match for path segment: %s" seg)))))))))
    (list :node node :path (nreverse path) :values values)))

(defun clime-dispatch-seed-inputs (values inputs)
  "Seed VALUES from accepted dispatch INPUTS."
  (dolist (input inputs)
    (let ((val (clime-dispatch-input-value input)))
      (when (or (null val) (equal val ""))
        (setq val t))
      (setq values (clime-values-set values
                                     (clime-dispatch-input-name input)
                                     val 'user))))
  values)

(defun clime-dispatch-content-type-for-format (fmt)
  "Return MIME content-type string for output format FMT."
  (if (null fmt)
      "text/plain; charset=utf-8"
    (pcase (clime-output-format-name fmt)
      ('json "application/json")
      ('html "text/html")
      ('yaml "text/yaml")
      (_ "text/plain; charset=utf-8"))))

(defun clime-dispatch-extract-suffix (segments app)
  "Try to strip a format suffix from the last element of SEGMENTS for APP."
  (let* ((formats (clime-app-output-formats app))
         (last-seg (car (last segments))))
    (if (or (null formats) (null last-seg)
            (not (string-match "\\`\\(.+\\)\\.\\([^.]+\\)\\'" last-seg)))
        (cons segments nil)
      (let* ((base (match-string 1 last-seg))
             (ext  (match-string 2 last-seg))
             (fmt  (cl-find (intern ext) formats
                            :key #'clime-output-format-name)))
        (if fmt
            (cons (append (butlast segments) (list base)) fmt)
          (cons segments nil))))))

(defun clime-dispatch-response-status (response)
  "Return RESPONSE's HTTP-style status, projected from its outcome.
Adapter-built responses keep authority through `adapter-data' :http-status
or :status.  Otherwise the status is a function of the outcome alone; it is
never inferred from a CLI exit code."
  (or (plist-get (clime-dispatch-response-adapter-data response) :http-status)
      (plist-get (clime-dispatch-response-adapter-data response) :status)
      (pcase (clime-dispatch-response-outcome response)
        ((or 'completed 'help 'version 'partial) 200)
        ('usage-error 400)
        ('rejected 403)
        ((or 'not-found 'no-handler) 404)
        (_ 500))))

(cl-defun clime-dispatch--finalize-invocation
    (app request response &key invocation-id start-time event event-path)
  "Deliver the one terminal event closing an existing dispatch lifecycle.
INVOCATION-ID and START-TIME are those minted by `clime-dispatch-run-request'.
EVENT is the runner's annotated event when the handler path ran; otherwise a
terminal event carrying INVOCATION-ID is built here.  Never emits a start."
  (setq event
        (or event
            (clime-invocation-event--create
             :app app
             :invocation-id invocation-id
             :surface (clime-dispatch-request-surface request)
             :path (or event-path (clime-dispatch-request-path request))
             :format (clime-dispatch-response-format response)
             :start-time start-time)))
  (clime-dispatch--complete-event app response event
                                  (clime-dispatch-request-surface request)
                                  (clime-dispatch-request-adapter request)
                                  start-time event-path))

(defun clime-dispatch--complete-event
    (app response event surface adapter start-time event-path)
  "Set EVENT's adapter fields from RESPONSE and deliver it once for APP.
The canonical fields (phase, error mirrors, exit code, result) come from
`clime-run--annotate-event', the same owner the runners use."
  (let ((outcome (clime-dispatch-response-outcome response)))
    (clime-run--annotate-event event response)
    (setf (clime-invocation-event-surface event) surface
          (clime-invocation-event-adapter event) adapter
          (clime-invocation-event-response-status event)
          (clime-dispatch-response-status response)
          (clime-invocation-event-duration event)
          (- (float-time) (or (clime-invocation-event-start-time event)
                              start-time)))
    (when (and event-path (memq outcome '(not-found rejected)))
      (setf (clime-invocation-event-path event) event-path
            (clime-invocation-event-display-path event) nil))
    (when-let ((message (or (clime-dispatch-response-error-message response)
                            (and (memq outcome '(not-found rejected))
                                 (string-trim-right
                                  (or (clime-dispatch-response-body response) ""))))))
      (setf (clime-invocation-event-error-message event) message)))
  ;; Dispatch owns terminal delivery because it enriches the runner result with
  ;; final adapter status.  The runner finalizer only retains its event.
  (clime-run--fire-lifecycle app event)
  (clime-run--fire-invocation app event))

(defun clime-dispatch-frame-outcome (response)
  "Return RESPONSE's outcome in the v1 local-RPC frame vocabulary.
Help, version and no-handler results are reported as `completed', so
existing frames are unchanged; the canonical outcome stays on the result
and its event.  Partial and indeterminate appear only for results that
use those outcomes."
  (pcase (clime-dispatch-response-outcome response)
    ((or 'help 'version 'no-handler) 'completed)
    (outcome outcome)))

(cl-defun clime-dispatch-reject (app response &key surface adapter path)
  "Deliver rejection RESPONSE for APP as one complete invocation.
For refusals decided before `clime-dispatch-run-request' is entered, such as
HTTP authentication or an undecodable local-RPC frame.  SURFACE and ADAPTER
are required; PATH, when given, is a list of untrusted segments.  No request
is taken, so a caller never has to normalize or parse input to reject it.
A fresh lifecycle is opened and closed here.  Returns RESPONSE."
  (unless (memq surface clime-dispatch-surfaces)
    (error "clime-dispatch-reject: unknown :surface %S" surface))
  (unless (memq adapter clime-dispatch-adapters)
    (error "clime-dispatch-reject: unknown :adapter %S" adapter))
  (unless (and (listp path) (cl-every #'stringp path))
    (error "clime-dispatch-reject: :path must be a list of strings"))
  (unless (and (clime-dispatch-response-p response)
               (memq (clime-dispatch-response-outcome response)
                     '(rejected runtime-error)))
    (error "clime-dispatch-reject: response must be a rejected or runtime-error result"))
  (let ((abort-finalizer nil)
        (clime-run--lifecycle-terminal-delivered nil))
    (unwind-protect
        (let* ((start-time (float-time))
               (clime-run--invocation-id (clime-run--new-invocation-id))
               (_start (setq abort-finalizer
                             (clime-run--start-lifecycle app surface start-time)))
               (event (clime-invocation-event--create
                       :app app
                       :invocation-id clime-run--invocation-id
                       :surface surface
                       :path path
                       :format (clime-dispatch-response-format response)
                       :start-time start-time)))
          (clime-dispatch--complete-event app response event surface adapter
                                          start-time path)
          response)
      (when clime-run--lifecycle-terminal-delivered
        (clime-run--unregister-abort-finalizer abort-finalizer)))))

(defun clime-dispatch--not-found-response (segments fmt message)
  "Build a route not-found response for SEGMENTS with MESSAGE."
  (clime-make-dispatch-response
   :outcome 'not-found
   :body message
   :format fmt
   :content-type "text/plain; charset=utf-8"
   :error (list :type 'clime-dispatch-not-found :message message)
   :metadata (list :event-path segments)))

(defun clime-dispatch--fault-response (err event fmt)
  "Build the response for internal fault ERR during dispatch.
EVENT, when non-nil, is the runner's in-flight event.  The outcome is
`indeterminate' only on positive evidence that the handler began and did not
return; otherwise it is `runtime-error'."
  (let* ((began (and event
                     (clime-invocation-event-handler-invoked-p event)
                     (not (clime-invocation-event-returned-p event))))
         (message (error-message-string err)))
    (clime-make-dispatch-response
     :outcome (if began 'indeterminate 'runtime-error)
     :body (concat message "\n")
     :format fmt
     :content-type "text/plain; charset=utf-8"
     :error (list :type (if began 'clime-indeterminate (car err))
                  :reason (car err)
                  :message message))))

(cl-defun clime-dispatch-run-request
    (app request &optional default-format
         &key policy-rejector default-json-format)
  "Dispatch normalized REQUEST to APP and return the canonical result.
DEFAULT-FORMAT is used when no path suffix overrides the output format.
POLICY-REJECTOR, when non-nil, is called with NODE, REQUEST, active
format, and start time.  It must return nil or a `clime-dispatch-response'.
The lifecycle opened here is closed by exactly one terminal event."
  (let ((abort-finalizer nil)
        (clime-run--lifecycle-terminal-delivered nil)
        (clime-run--active-invocation-event nil))
    (unwind-protect
        (let* ((start-time (float-time))
               ;; A normalized adapter request is a new invocation, even when
               ;; its worker was entered through an enclosing CLI invocation.
               (invocation-id (clime-run--new-invocation-id))
               (clime-run--invocation-id invocation-id)
               (_start-event (setq abort-finalizer
                                   (clime-run--start-lifecycle
                                    app (clime-dispatch-request-surface request)
                                    start-time)))
               (raw-segments (clime-dispatch-request-path request))
               (suffix-result (clime-dispatch-extract-suffix raw-segments app))
               (segments (car suffix-result))
               (suffix-fmt (cdr suffix-result))
               ;; `_api' JSON default is kept in the core deliberately: injected
               ;; introspection nodes dispatch through this same route runner,
               ;; while injection itself stays adapter-owned.
               (api-fmt (when (and (null default-format)
                                   (equal (car segments) "_api"))
                          (or (cl-find 'json (clime-app-output-formats app)
                                       :key #'clime-output-format-name)
                              default-json-format
                              clime-dispatch--default-json-format)))
               (active-fmt (or suffix-fmt default-format api-fmt))
               (finalize
                (lambda (response &optional event event-path)
                  (clime-dispatch--finalize-invocation
                   app request response
                   :invocation-id invocation-id :start-time start-time
                   :event event :event-path event-path)
                  response)))
          (condition-case err
              (let* ((tree (clime--prepare-tree app))
                     (walk (clime-dispatch-walk-path
                            tree segments (clime-dispatch-request-surface request)))
                     (node (plist-get walk :node))
                     (path (plist-get walk :path))
                     (values (plist-get walk :values))
                     (handler (clime-node-handler node)))
                (unless handler
                  (signal 'clime-dispatch-not-found
                          (list (format "No handler at path: /%s"
                                        (string-join segments "/")))))
                (let ((rejection (and policy-rejector
                                      (funcall policy-rejector
                                               node request active-fmt start-time))))
                  (if rejection
                      (progn
                        (unless (clime-dispatch-response-p rejection)
                          (error "clime-dispatch-run-request: policy hook returned %S"
                                 rejection))
                        (funcall finalize rejection nil raw-segments))
                    (setq values (clime-dispatch-seed-inputs
                                  values (clime-dispatch-request-inputs request)))
                    (let* ((invocation-event nil)
                           (result
                            (let ((clime-out--active-format
                                   (or active-fmt clime-out--active-format))
                                  (clime--invocation-surface
                                   (clime-dispatch-request-surface request))
                                  (clime-run--invocation-event-finalizer
                                   (lambda (_event-app event)
                                     (setq invocation-event event))))
                              (clime-run-result-from-values
                               app node path values request))))
                      (setf (clime-dispatch-response-format result) active-fmt
                            (clime-dispatch-response-content-type result)
                            (clime-dispatch-content-type-for-format active-fmt))
                      (funcall finalize result
                               (or invocation-event clime-run--active-invocation-event)
                               (if (memq (clime-dispatch-response-outcome result)
                                         '(not-found rejected))
                                   segments
                                 path))))))
            (clime-dispatch-not-found
             (funcall finalize
                      (clime-dispatch--not-found-response segments active-fmt (cadr err))
                      nil segments))
            (error
             (if debug-on-error
                 ;; Developer mode: keep the backtrace.  Emit an explicit
                 ;; lifecycle abort first so long-lived workers' start records
                 ;; cannot be mistaken for a killed process.
                 (progn
                   (clime-run--fire-lifecycle
                    app
                    (clime-invocation-event--create
                     :app app :invocation-id invocation-id
                     :surface (clime-dispatch-request-surface request)
                     :phase 'aborted :observer 'self
                     :error-type (car err) :error-message (error-message-string err)
                     :start-time start-time
                     :duration (- (float-time) start-time)))
                   (signal (car err) (cdr err)))
               (funcall finalize
                        (clime-dispatch--fault-response
                         err clime-run--active-invocation-event active-fmt)
                        clime-run--active-invocation-event)))))
      (when clime-run--lifecycle-terminal-delivered
        (clime-run--unregister-abort-finalizer abort-finalizer)))))

(provide 'clime-dispatch)
;;; clime-dispatch.el ends here
