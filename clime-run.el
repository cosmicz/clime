;;; clime-run.el --- Dispatch and runner for clime  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cosmin Octavian

;; Author: Cosmin Octavian <cosmicz@protonmail.com>

;; SPDX-License-Identifier: MIT
;; This file is not part of GNU Emacs.

;;; Commentary:

;; Command dispatch and handler invocation.  Connects parsing → context
;; creation → handler invocation → output → exit code.

;;; Code:

(require 'cl-lib)
(require 'clime-core)
(require 'clime-parse)
(require 'clime-help)
(require 'clime-output)
(require 'clime-dotenv)

(declare-function clime-telemetry-invocation-record "clime-telemetry" (event))
(declare-function clime-telemetry--append-line "clime-telemetry" (file line))

;;; ─── Invocation Surface / Error Capture ────────────────────────────────

(defvar clime-run--launcher-timeout nil
  "Non-nil in a process started by a generated v3+ batch launcher.
Written by a launcher pre-eval, never inherited through the environment.
This capability marker controls launcher help; it is not authorization or
proof that a timeout was selected.")

(defvar clime-run--batch-launcher-help nil
  "Whether the current batch entry may display generated-launcher help.
Request and client entry points clear it even in a v3-launched host.")

(defvar clime--invocation-surface nil
  "Entry surface for the current invocation, bound by the entry points.
`clime-run' uses `cli' directly; `clime-run-from-values' reads this var,
defaulting to `run-from-values'.  Bound to `serve' by serve dispatch and
to `invoke' by the interactive runner.")

(defvar clime-run--invocation-event-finalizer nil
  "Internal adapter callback for finalized invocation events.
When nil, runners deliver events directly to app hooks.  Dispatch binds this
to a function of (APP EVENT) so it can add final adapter response metadata
before delivering the same event exactly once.")

(defvar clime-run--active-invocation-event nil
  "Internal in-flight event retained by adapter dispatch across nonlocal exit.")

(defvar clime-run--invocation-id nil
  "Dynamically inherited lifecycle ID for nested invocation boundaries.")

(defvar clime-run--supervisor-invocation-id-consumed nil
  "Whether this process has consumed its supervisor lifecycle ID.")

(defvar clime-run--lifecycle-terminal-delivered nil
  "Dynamically scoped flag set after this boundary emits a terminal event.")

(defun clime-run--new-invocation-id ()
  "Return an opaque random lifecycle ID without process or host identity."
  (secure-hash
   'sha256
   (mapconcat (lambda (_ignored)
                (format "%x" (random most-positive-fixnum)))
              (number-sequence 1 8) ":")))

(defun clime-run--current-invocation-id ()
  "Return a supervisor-provided ID once, or a newly generated lifecycle ID.
Callers establishing nested boundaries must use `clime-run--new-invocation-id'
directly.  Only an outer process boundary may consume CLIME_INVOCATION_ID."
  (let ((supervisor-id
         (and (not clime-run--supervisor-invocation-id-consumed)
              (getenv "CLIME_INVOCATION_ID"))))
    (if supervisor-id
        (progn
          (setq clime-run--supervisor-invocation-id-consumed t)
          supervisor-id)
      (clime-run--new-invocation-id))))

(defun clime-run--fire-lifecycle (app event)
  "Fire opt-in lifecycle hooks for APP with EVENT without changing results."
  (unless (eq (clime-invocation-event-phase event) 'started)
    (setq clime-run--lifecycle-terminal-delivered t))
  (when app
    (dolist (hook (clime-app-on-lifecycle app))
      (condition-case err
          (funcall hook event)
        (error
         (message "clime: on-lifecycle hook error: %s"
                  (error-message-string err)))))))

(defun clime-run--register-abort-finalizer (app surface start-time argv)
  "Arrange a self-observed aborted terminal when the `kill-emacs-hook' runs."
  (when (clime-app-on-lifecycle app)
    (let* ((invocation-id clime-run--invocation-id)
           (finalizer
            (lambda ()
              (clime-run--fire-lifecycle
               app
               (clime-invocation-event--create
                :app app :invocation-id invocation-id :surface surface
                :phase 'aborted :observer 'self :argv argv
                :error-type 'aborted :start-time start-time)))))
      (add-hook 'kill-emacs-hook finalizer)
      finalizer)))

(defun clime-run--unregister-abort-finalizer (finalizer)
  "Remove this boundary's FINALIZER after it emits a terminal event."
  (when finalizer
    (remove-hook 'kill-emacs-hook finalizer)))

(defun clime-run--start-lifecycle (app surface start-time &optional argv)
  "Synchronously emit APP's initial lifecycle record for SURFACE.
The record intentionally has no path because it is emitted before parsing."
  (let ((event (clime-invocation-event--create
                :app app :invocation-id clime-run--invocation-id
                :surface surface :phase 'started :argv argv
                :start-time start-time)))
    (clime-run--fire-lifecycle app event)
    (clime-run--register-abort-finalizer app surface start-time argv)))

;;; ─── Context Builder ───────────────────────────────────────────────────

(defun clime--build-context (app parse-result &optional request)
  "Build a `clime-context' from APP and PARSE-RESULT."
  (clime-context--create
   :app app
   :command (clime-parse-result-command parse-result)
   :path (clime-parse-result-path parse-result)
   :params (clime-parse-result-params parse-result)
   :request request))

;;; ─── Help Printing ─────────────────────────────────────────────────────

(defun clime--print-help (data)
  "Print help or version from help-requested signal DATA."
  (let ((node (plist-get data :node))
        (path (or (plist-get data :display-path)
                  (plist-get data :path)))
        (version-p (plist-get data :version)))
    (if version-p
        (princ (clime-format-version node))
      (princ (clime-format-help node path)))))

;;; ─── Result Classification and CLI Projection ────────────────────────

(defun clime-result-exit-code (result)
  "Return the native CLI exit code projected from RESULT's outcome.
Success outcomes exit 0, usage errors 2 and every other failure class 1.
Only the outcome is read; the response's exit-code hint is not honoured."
  (pcase (clime-dispatch-response-outcome result)
    ((or 'completed 'help 'version 'no-handler) 0)
    ('usage-error 2)
    (_ 1)))

(defconst clime-run--command-error-outcomes
  '((clime-not-found . not-found)
    (clime-rejected . rejected)
    (clime-indeterminate . indeterminate))
  "Outcome for each `clime-command-error' condition, most specific first.")

(defun clime-run--invalid-error (reason message)
  "Return a fail-closed `clime-result-invalid' error for REASON and MESSAGE."
  (cons 'runtime-error
        (list :type 'clime-result-invalid :reason reason :message message)))

(defun clime-run--command-error (type outcome data)
  "Classify `clime-command-error' TYPE with signal DATA into OUTCOME.
DATA is (MESSAGE . PLIST) with optional :reason and :details.  Malformed
data is a handler bug and fails closed as `clime-result-invalid'."
  (let ((message (car-safe data))
        (plist (cdr-safe data)))
    (cond
     ((not (stringp message))
      (clime-run--invalid-error
       type (format "%s: signal message must be a string, got %S" type message)))
     ((not (and (listp plist) (cl-evenp (length plist))
                (cl-loop for (key _val) on plist by #'cddr always (keywordp key))))
      (clime-run--invalid-error type (format "%s: signal data must be (MESSAGE . PLIST)" type)))
     ((not (symbolp (plist-get plist :reason)))
      (clime-run--invalid-error type (format "%s: :reason must be a symbol" type)))
     ((and (plist-member plist :details)
           (clime-dispatch--wire-data-violation (plist-get plist :details)))
      (clime-run--invalid-error
       type (format "%s: :details must be plain data (%s)" type
                    (clime-dispatch--wire-data-violation (plist-get plist :details)))))
     (t
      (cons outcome
            (append (list :type type
                          :reason (or (plist-get plist :reason) type)
                          :message message)
                    (and (plist-member plist :details)
                         (list :details (plist-get plist :details)))))))))

(defun clime-run--usage-error (data)
  "Classify `clime-usage-error' signal DATA into (OUTCOME . TYPED-ERROR).
DATA is (MESSAGE . PLIST); besides the rendering keys :path and :params the
plist may carry :reason and :details, as command errors do."
  (let* ((plist (and (consp data) (listp (cdr data)) (cl-evenp (length (cdr data)))
                     (cdr data)))
         (reason (plist-get plist :reason))
         (details-p (plist-member plist :details)))
    (if (and details-p (clime-dispatch--wire-data-violation (plist-get plist :details)))
        (clime-run--invalid-error
         'clime-usage-error
         (format "clime-usage-error: :details must be plain data (%s)"
                 (clime-dispatch--wire-data-violation (plist-get plist :details))))
      (cons 'usage-error
            (append (list :type 'clime-usage-error
                          :reason (if (and reason (symbolp reason)) reason 'clime-usage-error)
                          :message (format "%s" (car-safe data)))
                    (and details-p (list :details (plist-get plist :details))))))))

(defun clime-run--error-from-condition (err)
  "Classify condition ERR into (OUTCOME . TYPED-ERROR).
This is the single classifier shared by every runner."
  (let* ((type (car err))
         (conditions (get type 'error-conditions)))
    (cond
     ((memq 'clime-usage-error conditions)
      (clime-run--usage-error (cdr err)))
     ((memq 'clime-command-error conditions)
      (let ((outcome (cdr (cl-find-if (lambda (entry) (memq (car entry) conditions))
                                      clime-run--command-error-outcomes))))
        (if outcome
            (clime-run--command-error type outcome (cdr err))
          (cons 'runtime-error
                (list :type type :reason type :message (error-message-string err))))))
     (t
      (cons 'runtime-error
            (list :type type :reason type :message (error-message-string err)))))))

(defun clime-run--condition-result (err)
  "Return the canonical result for condition ERR."
  (let ((failure (clime-run--error-from-condition err)))
    (clime-make-dispatch-response :outcome (car failure) :error (cdr failure))))

(defun clime-run--render-boundary-error (result legacy-renderer)
  "Render canonical error RESULT once, then return it.
LEGACY-RENDERER retains the custom or text callback's existing behavior."
  (if (clime-out--default-buffered-p clime-out--active-format)
      (let (clime-out--items clime-out--errors)
        (clime-out--flush nil nil result))
    (funcall legacy-renderer (clime-dispatch-response-error-message result)))
  result)

(defun clime-run--render-help-result (data)
  "Render help/version DATA through the selected output boundary.
Return its canonical result; default buffered data contains the old text."
  (let ((result (clime-make-dispatch-response
                 :outcome (if (plist-get data :version) 'version 'help))))
    (if (clime-out--default-buffered-p clime-out--active-format)
        (let (clime-out--items clime-out--errors)
          (clime-out--flush nil (with-output-to-string (clime--print-help data)) result))
      (clime--print-help data))
    result))

;;; ─── Handler Execution ────────────────────────────────────────────────

(defun clime-run--render-handler-error (fmt streaming message)
  "Render handler failure MESSAGE through FMT, as a signalled error would be."
  (if streaming
      (funcall (clime-output-format-error-handler fmt) message)
    (push message clime-out--errors)))

(defun clime-run--revalidate (response)
  "Return RESPONSE rebuilt through the validated constructor.
A record made with the raw constructor is held to the same rules.  A failure
record must already carry a typed error: the constructor's body
normalization exists for adapter-built responses and must not make a raw
handler record legitimate on the strength of its body text alone."
  (when (and (not (memq (clime-dispatch-response-outcome response)
                        clime-dispatch-success-outcomes))
             (null (clime-dispatch-response-error response))
             (null (clime-dispatch-response-error-type response))
             (null (clime-dispatch-response-error-message response)))
    (error "a returned %s result carries no typed error"
           (clime-dispatch-response-outcome response)))
  (apply #'clime-make-dispatch-response
         :outcome (clime-dispatch-response-outcome response)
         :error (clime-dispatch-response-error response)
         :error-type (clime-dispatch-response-error-type response)
         :error-message (clime-dispatch-response-error-message response)
         :body (clime-dispatch-response-body response)
         :format (clime-dispatch-response-format response)
         :content-type (clime-dispatch-response-content-type response)
         :metadata (clime-dispatch-response-metadata response)
         :adapter-data (clime-dispatch-response-adapter-data response)
         :exit-code (clime-dispatch-response-exit-code response)
         (and (clime-dispatch-response-value-p response)
              (list :value (clime-dispatch-response-value response)))))

(defun clime-run--semantic-result (response &optional outcome typed-error)
  "Return RESPONSE's semantic fields as a fresh result.
OUTCOME and TYPED-ERROR override the response's own when non-nil."
  (apply #'clime-make-dispatch-response
         :outcome (or outcome (clime-dispatch-response-outcome response))
         :error (if outcome typed-error (clime-dispatch-response-error response))
         (and (clime-dispatch-response-value-p response)
              (list :value (clime-dispatch-response-value response)))))

(defun clime-run--accumulated-error-result (value-result)
  "Return VALUE-RESULT, or runtime-error when `clime-out-error' accumulated.
Legacy rule: errors reported through `clime-out-error' fail a completed run."
  (if (and clime-out--errors
           (eq (clime-dispatch-response-outcome value-result) 'completed))
      (clime-run--semantic-result
       value-result 'runtime-error
       (list :type 'clime-out-error :reason 'clime-out-error
             :message (format "%s" (car clime-out--errors))))
    value-result))

(defun clime-run--interpret-return (retval fmt)
  "Interpret handler return RETVAL under active format FMT.
Return (RESULT . RENDER) where RENDER is (:value V), (:error MESSAGE) or
\(:body STRING).  A returned no-value usage error is re-signalled so it
renders exactly like a signalled one."
  (if (not (clime-dispatch-response-p retval))
      (cons (clime-run--accumulated-error-result
             (clime-make-dispatch-response :outcome 'completed :value retval))
            (list :value retval))
    (let* ((checked (condition-case err
                        (clime-run--revalidate retval)
                      (error (error-message-string err))))
           (invalid
            (lambda (message)
              (let ((failure (clime-run--invalid-error 'clime-result-invalid message)))
                (cons (clime-make-dispatch-response :outcome (car failure)
                                                    :error (cdr failure))
                      (list :error message))))))
      (cond
       ((stringp checked)
        (funcall invalid (format "clime-result-invalid: %s" checked)))
       ((clime-dispatch-response-body checked)
        (let ((own (if (clime-dispatch-response-format checked)
                       (clime-output-format-name (clime-dispatch-response-format checked))
                     'text)))
          (if (or clime-out--items clime-out--errors
                  (not (eq own (clime-output-format-name fmt))))
              (funcall invalid
                       "clime-result-invalid: returned rendered body conflicts with handler output/format")
            (cons (clime-run--semantic-result checked)
                  (list :body (clime-dispatch-response-body checked))))))
       ((or (clime-dispatch-response-adapter-data checked)
            (clime-dispatch-response-metadata checked)
            (clime-dispatch-response-format checked)
            (clime-dispatch-response-content-type checked)
            (clime-dispatch-response-exit-code checked))
        (funcall invalid
                 "clime-result-invalid: a handler result cannot set adapter-owned fields"))
       ((and (not (memq (clime-dispatch-response-outcome checked)
                        clime-dispatch-success-outcomes))
             (not (clime-dispatch-response-value-p checked)))
        (if (eq (clime-dispatch-response-outcome checked) 'usage-error)
            ;; Re-signal so it renders exactly like a signalled usage error;
            ;; the typed reason and details travel in the signal data.
            (let ((typed-error (clime-dispatch-response-error checked)))
              (signal 'clime-usage-error
                      (append (list (plist-get typed-error :message)
                                    :reason (plist-get typed-error :reason))
                              (and (plist-member typed-error :details)
                                   (list :details (plist-get typed-error :details))))))
          (cons (clime-run--semantic-result checked)
                (list :error (clime-dispatch-response-error-message checked)))))
       (t
        (cons (clime-run--accumulated-error-result (clime-run--semantic-result checked))
              (list :value (clime-dispatch-response-value checked))))))))

(defun clime-run--execute (handler ctx &optional event)
  "Call HANDLER with CTX, render its output, and return the canonical result.
Uses `clime-out--active-format' for output routing.
Re-signals `clime-usage-error' and `clime-help-requested' to caller.
When EVENT is non-nil, annotate it with handler invocation, return, and
timing data.  The result's body is left to the caller, which owns capture."
  (let* ((fmt clime-out--active-format)
         (streaming (clime-output-format-streaming fmt))
         (clime-out--items nil)
         (clime-out--errors nil)
         (retval nil)
         (failure nil)
         (_t0 (setf (clime-context-start-time ctx) (float-time))))
    (when event
      (setf (clime-invocation-event-handler-invoked-p event) t))
    (unwind-protect
        (progn
          (condition-case err
              (progn
                (setq retval (funcall handler ctx))
                (when event
                  (setf (clime-invocation-event-returned-p event) t
                        (clime-invocation-event-return-value event) retval)))
            (clime-usage-error
             (signal (car err) (cdr err)))
            (clime-help-requested
             (signal (car err) (cdr err)))
            (error
             (if debug-on-error
                 (signal (car err) (cdr err))
               (setq failure (clime-run--error-from-condition err))
               (clime-run--render-handler-error
                fmt streaming (plist-get (cdr failure) :message)))))
          (pcase-let* ((`(,result . ,render)
                        (if failure
                            (cons (clime-make-dispatch-response
                                   :outcome (car failure) :error (cdr failure))
                                  (list :rendered nil))
                          (clime-run--interpret-return retval fmt))))
            (pcase render
              (`(:body ,body) (princ body))
              (`(:error ,message)
               (clime-run--render-handler-error fmt streaming message)
               (unless streaming
                 (clime-out--flush (clime-output-format-finalize fmt) nil result)))
              (`(:rendered ,_)
               (unless streaming
                 (clime-out--flush (clime-output-format-finalize fmt) nil result)))
              (`(:value ,value)
               (if streaming
                   (when value
                     (princ (funcall (clime-output-format-encoder fmt) value))
                     (terpri))
                 (clime-out--flush (clime-output-format-finalize fmt) value result))))
            result))
      (when event
        (setf (clime-invocation-event-execution-duration event)
              (- (float-time) (clime-context-start-time ctx)))))))

(defun clime-run--annotate-event (event result)
  "Set EVENT's terminal fields from canonical RESULT, in one place.
Phase, error mirrors, exit code and result all derive from RESULT; a
handler-returned response is recorded by its semantic value."
  (let ((typed-error (clime-dispatch-response-error result)))
    (setf (clime-invocation-event-phase event) (clime-dispatch-response-outcome result)
          (clime-invocation-event-error-type event) (plist-get typed-error :type)
          (clime-invocation-event-error-message event) (plist-get typed-error :message)
          (clime-invocation-event-exit-code event) (clime-result-exit-code result)
          (clime-invocation-event-result event) result)
    (when (clime-dispatch-response-p (clime-invocation-event-return-value event))
      (setf (clime-invocation-event-return-value event)
            (and (clime-dispatch-response-value-p result)
                 (clime-dispatch-response-value result))))))

(defun clime-run--fire-invocation (app event)
  "Fire `:on-invocation' hooks on APP with the `clime-invocation-event' EVENT.
Each hook is called inside `condition-case'; errors are reported via
`message' and never propagate or alter the outcome.  After the hooks,
unless one set `inhibit-host-log' on EVENT, the event goes to the host
invocation journal, which writes only when the host opted in; an APP with
no hooks still reaches it.  No-op when APP is nil."
  (when app
    (dolist (hook (clime-app-on-invocation app))
      (condition-case err
          (funcall hook event)
        (error
         (message "clime: on-invocation hook error: %s"
                  (error-message-string err)))))
    ;; After every app hook, so a hook's veto is final; one fire per event.
    (unless (clime-invocation-event-inhibit-host-log event)
      (clime-run--write-host-journal event))))

;;; ─── Host Invocation Journal ────────────────────────────────────────────
;;
;; The host opts in to full invocation records by provisioning the private
;; directory STATE/clime/invocations, STATE being XDG_STATE_HOME when it is
;; an absolute path and ~/.local/state otherwise.  Every app built on this
;; Clime then appends one full record per finalized invocation, whatever its
;; working directory, without any per-project configuration.  An absent
;; directory is the off switch: nothing is touched and nothing is printed.
;; A present destination that is not owner-private is refused, never
;; repaired, with one bounded diagnostic; command output and exit status
;; never depend on the journal.

(defconst clime-run--host-journal-file "events.jsonl"
  "Fixed journal name, so no event field ever becomes a filename.")

(defun clime-run--host-journal-directory ()
  "Return the local host invocation directory, or nil when it is not local.
The name is built with file name handlers disabled, so a remote state home
or HOME is never contacted; a name some handler would claim is not local."
  (let* ((state (getenv "XDG_STATE_HOME"))
         (directory
          (let ((file-name-handler-alist nil))
            (expand-file-name "clime/invocations"
                              (if (and state (file-name-absolute-p state))
                                  state
                                (expand-file-name "~/.local/state"))))))
    (unless (find-file-name-handler directory 'file-attributes)
      directory)))

(defun clime-run--host-journal-unsafe (file kind)
  "Return why FILE is no private KIND (`directory' or `file'), else nil.
FILE's own attributes are read, so a symbolic link is reported, not followed.
A file must be regular: a FIFO, socket or device is the wrong type."
  (let ((attributes (file-attributes file 'integer)))
    (cond
     ((stringp (file-attribute-type attributes))
      (format "%s is a symbolic link" kind))
     ((not (string-prefix-p (if (eq kind 'directory) "d" "-")
                            (file-attribute-modes attributes)))
      (format "%s has the wrong file type" kind))
     ((/= (file-attribute-user-id attributes) (user-uid))
      (format "%s is not owned by this user" kind))
     ((/= 0 (logand (file-modes file 'nofollow) #o077))
      (format "%s is not private" kind)))))

(defun clime-run--write-host-journal (event)
  "Append EVENT's full record to the host journal when the host opted in.
Every step, from locating the directory on, is contained: a failure prints
one refusal line and never reaches the command's output or exit status."
  (condition-case err
      (let ((directory (clime-run--host-journal-directory)))
        (if (not directory)
            (message "clime: invocation journal refused (state home is not local)")
          (let ((file-name-handler-alist nil)
                (journal (expand-file-name clime-run--host-journal-file directory)))
            ;; `file-attributes' also sees a dangling symlink, which is refused.
            (when (file-attributes directory)
              (let ((reason (or (clime-run--host-journal-unsafe directory 'directory)
                                (and (file-attributes journal)
                                     (clime-run--host-journal-unsafe journal 'file)))))
                (if reason
                    (message "clime: invocation journal refused (%s)" reason)
                  (require 'clime-telemetry)
                  (let ((line (concat (json-encode
                                       (clime-telemetry-invocation-record event))
                                      "\n"))
                        (create-lockfiles nil))
                    ;; A journal created here is private from its first byte.
                    (with-file-modes #o600
                      (clime-telemetry--append-line journal line)))))))))
    ;; The condition symbol only: its data can carry supplied values.
    (error (message "clime: invocation journal refused (%s)" (car err)))))

(defun clime-run--complete-invocation (app event &optional skip-lifecycle)
  "Deliver finalized EVENT for APP directly or through an adapter finalizer.
When SKIP-LIFECYCLE is non-nil, preserve legacy completion delivery without
closing a lifecycle boundary owned by an outer runner."
  (if clime-run--invocation-event-finalizer
      (funcall clime-run--invocation-event-finalizer app event)
    (progn
      (unless skip-lifecycle
        (clime-run--fire-lifecycle app event))
      (clime-run--fire-invocation app event))))

(defun clime-run--provided-params (values)
  "Return the flat plist of VALUES whose provenance source is `user'."
  (cl-loop for (name . properties) in values
           when (and (eq (plist-get properties :source) 'user)
                     (plist-member properties :value))
           append (list name (plist-get properties :value))))

;;; ─── Values → Execute Pipeline ──────────────────────────────────────────

(defun clime-run-result-from-values (app node path values &optional request)
  "Run NODE's handler from VALUES and return the canonical result.
The result is a `clime-dispatch-response' whose body is the captured output;
format and content type are left to adapters.  Creates a parse-result,
finalizes it, builds a context, and executes the handler.

This is a trusted in-process entry for an already resolved NODE; it is
not a surface path gate.  External adapters must resolve untrusted command
paths through CLI parse, `clime-invoke', or `clime-dispatch-walk-path' before
calling this function.

APP is the root app.  NODE is the terminal node (command or group with
handler).  PATH is the command path list.  VALUES is an alist of
\(NAME . (VALUE . SOURCE)) pairs.

The terminal invocation event is delivered here, or handed to the adapter
finalizer when `clime-run--invocation-event-finalizer' is bound."
  ;; Coerce string values to declared types before building the parse-result.
  ;; CLI pass-1 and invoke UI produce typed values; this handles serve/IPC
  ;; where query params arrive as strings.
  (let ((scope (cons node (clime-node-ancestors node))))
    (setq values (clime--coerce-string-values scope values)))
  (let ((clime-run--batch-launcher-help nil)
        (abort-finalizer nil)
        (clime-run--lifecycle-terminal-delivered nil))
    (unwind-protect
        (let* ((start-time (float-time))
               (outer-id clime-run--invocation-id)
               (clime-run--invocation-id
                (or outer-id (clime-run--current-invocation-id)))
               (_start-event (unless outer-id
                               (setq abort-finalizer
                                     (clime-run--start-lifecycle
                                      app (or clime--invocation-surface 'run-from-values)
                                      start-time))))
               (event (clime-invocation-event--create
                       :app app
                       :invocation-id clime-run--invocation-id
                       :surface (or clime--invocation-surface 'run-from-values)
                       :path path :display-path path
                       :params (clime-values-plist values)
                       :provided-params (clime-run--provided-params values)
                       :command (and (clime-command-p node) node)
                       :format clime-out--active-format
                       :start-time start-time))
               (parse-result (clime-parse-result--create
                              :command (if (clime-command-p node) node nil)
                              :node node
                              :path path
                              :display-path path
                              :params (clime-values-plist values)
                              :values (copy-sequence values)
                              :tree app))
               (result nil)
               (output
                (with-output-to-string
                  (when clime-run--invocation-event-finalizer
                    (setq clime-run--active-invocation-event event))
                  (setq result
                        (condition-case err
                            (clime-dotenv-with-app-env app
                              (clime-parse-finalize parse-result)
                              (let ((ctx (clime--build-context app parse-result request)))
                                (setf (clime-invocation-event-context event) ctx
                                      (clime-invocation-event-params event) (clime-context-params ctx)
                                      (clime-invocation-event-provided-params event)
                                      (clime-run--provided-params
                                       (clime-parse-result-values parse-result))
                                      (clime-invocation-event-path event) (clime-context-path ctx))
                                (clime-run--execute (clime-node-handler node) ctx event)))
                          (clime-usage-error
                           ;; For a STRUCTURED format (e.g. clime-serve with
                           ;; a json default-format) render the message via
                           ;; the format's error handler so the body is the
                           ;; format's error envelope, not raw text.  The
                           ;; default `text' handler emits to `message'
                           ;; (stderr); keep the historical raw `princ' to
                           ;; stdout for it so plain-text callers (e.g.
                           ;; clime-invoke) are unchanged.
                           (clime-run--render-boundary-error
                            (clime-run--condition-result err)
                            (if (eq (clime-output-format-name clime-out--active-format) 'text)
                                #'princ
                              (clime-output-format-error-handler clime-out--active-format))))
                          (clime-help-requested
                           (clime-run--render-help-result (cdr err)))
                          (error
                           (let ((failed (clime-run--condition-result err)))
                             (clime-run--render-boundary-error failed #'princ))))))))
          (setf (clime-dispatch-response-body result) output)
          (clime-run--annotate-event event result)
          (setf (clime-invocation-event-duration event) (- (float-time) start-time))
          (clime-run--complete-invocation app event outer-id)
          result)
      (when clime-run--lifecycle-terminal-delivered
        (clime-run--unregister-abort-finalizer abort-finalizer)))))

(defun clime-run-from-values (app node path values &optional request)
  "Run NODE's handler from VALUES.
Return (EXIT-CODE . OUTPUT), the CLI projection of the canonical result
from `clime-run-result-from-values', which documents the arguments.

Exit codes: 0 = success/help/version, 1 = runtime error, 2 = usage error."
  (let ((result (clime-run-result-from-values app node path values request)))
    (cons (clime-result-exit-code result)
          (clime-dispatch-response-body result))))

;;; ─── Public API ────────────────────────────────────────────────────────

(defvar clime-run--exit-code-override nil
  "Exit code requested with `clime-run-set-exit-code', or nil.
Each `clime-run' binds it to nil, so a request never leaks across runs or
out of a nested run.  Only `clime-run' consults it.")

(defun clime-run-set-exit-code (code)
  "Ask the current `clime-run' to exit with CODE after a successful run.
CODE is an integer process status from 0 to 255.  It takes effect only when
the outcome is `completed', i.e. the handler returned normally with a
success outcome: usage errors keep 2, and signalled or typed failures keep
their Clime status.  The terminal lifecycle event carries the final code.
Outside `clime-run' (serve, MCP, `clime-run-from-values') it has no effect.
Return CODE."
  (unless (and (integerp code) (<= 0 code 255))
    (signal 'wrong-type-argument (list '(integer 0 255) code)))
  (setq clime-run--exit-code-override code))

(defun clime-run--final-exit-code (result)
  "Return RESULT's process exit code, honouring a success-only override."
  (if (and clime-run--exit-code-override
           (eq (clime-dispatch-response-outcome result) 'completed))
      clime-run--exit-code-override
    (clime-result-exit-code result)))

(defun clime-run--call-around (app thunk)
  "Call THUNK through APP's `:around' wrapper and return THUNK's value.
THUNK runs at most once: a second call signals without dispatching again,
and a wrapper that never calls it signals after returning."
  (let ((around (clime-app-around app)))
    (if (null around)
        (funcall thunk)
      (let ((called nil)
            (value nil))
        (funcall around
                 (lambda ()
                   (when called
                     (error "clime-run: :around called its thunk more than once"))
                   (setq called t
                         value (funcall thunk))))
        (unless called
          (error "clime-run: :around returned without calling its thunk"))
        value))))

(defun clime--collect-output-formats (node)
  "Collect output-format structs declared on NODE and its descendants.
NODE's own formats come first, so app-level (root) formats take precedence
over group-declared ones with the same flag.  Non-branch nodes (aliases)
have no formats and are skipped."
  (when (clime-group-p node)
    (append (clime-group-output-formats node)
            (cl-mapcan (lambda (entry) (clime--collect-output-formats (cdr entry)))
                       (clime-group-children node)))))

(defun clime--detect-output-format (app argv)
  "Detect active output format from APP's tree and ARGV.
Scans output-formats declared anywhere in the tree (app + group/command
subtrees) for a flag present in ARGV.  Returns the matching
`clime-output-format' struct, or nil for text mode."
  (cl-find-if (lambda (fmt)
                (cl-some (lambda (flag) (member flag argv))
                         (clime-option-flags fmt)))
              (clime--collect-output-formats app)))

(defvar clime-run--batch-entry nil
  "Non-nil until the `clime-run' started by `clime-run-batch' claims it.
That run parses its argv as launcher text; runs nested in it do not.")

(defun clime-run (app argv)
  "Run APP with ARGV, returning an exit code.
Exit codes: 0 = success/help/version, 1 = runtime error, 2 = usage error.
Does NOT call `kill-emacs'; the caller decides what to do with the code.

Output format detection: checks `clime-app-output-formats' for a matching
flag in ARGV.  When matched, `clime-out--active-format' is bound to
the format and drives all output behavior through the format struct.

Ordering: the started lifecycle event fires first, outside APP's `:around'
wrapper.  Inside it, the handler's output is written and flushed, then the
terminal lifecycle and invocation events fire carrying the final exit code,
then the wrapper's unwind forms run, and only then does `clime-run' return.
A success-only override from `clime-run-set-exit-code' is part of that final
code, so the terminal event and the return value always agree."
  ;; Reset stdin cache so each invocation reads fresh
  (setq clime--stdin-content nil)
  ;; Pre-parse output format before full parse so even parse errors emit correctly
  (let ((argv-text clime-run--batch-entry)
        ;; Claimed here, so any `clime-run' nested inside is a direct run.
        (clime-run--batch-entry nil)
        (abort-finalizer nil)
        (clime-run--lifecycle-terminal-delivered nil)
        (clime-run--exit-code-override nil))
    (unwind-protect
        (let* ((start-time (float-time))
               (clime-run--invocation-id (clime-run--current-invocation-id))
               (_start-event
                (setq abort-finalizer
                      (clime-run--start-lifecycle app 'cli start-time argv)))
         (active-fmt (clime--detect-output-format app argv))
         (clime-out--active-format (or active-fmt clime-out--active-format))
         (event (clime-invocation-event--create
                 :app app :invocation-id clime-run--invocation-id
                 :surface 'cli :argv argv
                 :format active-fmt :start-time start-time))
         (exit-code
          (clime-run--call-around
           app
           (lambda ()
             (let* ((result
                (condition-case err
                    (clime-dotenv-with-app-env app
                      (let* ((setup (clime-app-setup app))
                             (config-factory (clime-app-config app))
                             (two-pass (or setup config-factory))
                             (result (clime-parse app argv (and two-pass t) argv-text)))
                        ;; When setup or config exists: run between passes, then finalize
                        (when two-pass
                          (when setup
                            (funcall setup app result))
                          (when config-factory
                            (let ((provider (funcall config-factory app result)))
                              (when provider
                                (setf (clime-parse-result-config-provider result) provider))))
                          (clime-parse-finalize result))
                        (let* ((node (clime-parse-result-node result))
                               (handler (clime-node-handler node))
                               (ctx (clime--build-context app result)))
                          (let ((dep (clime-node-deprecated node)))
                            (when dep
                              (message "Warning: %s is deprecated%s"
                                       (clime-node-name node)
                                       (if (stringp dep) (format ". %s" dep) ""))))
                          (setf (clime-invocation-event-context event) ctx
                                (clime-invocation-event-command event) (clime-context-command ctx)
                                (clime-invocation-event-path event) (clime-context-path ctx)
                                (clime-invocation-event-display-path event) (clime-parse-result-display-path result)
                                (clime-invocation-event-params event) (clime-context-params ctx)
                                (clime-invocation-event-provided-params event)
                                (clime-run--provided-params
                                 (clime-parse-result-values result)))
                          (if handler
                              (clime-run--execute handler ctx event)
                            (let ((empty (clime-make-dispatch-response :outcome 'no-handler)))
                              (when (clime-out--default-buffered-p clime-out--active-format)
                                (let (clime-out--items clime-out--errors)
                                  (clime-out--flush nil nil empty)))
                              empty)))))
                  (clime-help-requested
                   (setf (clime-invocation-event-path event) (plist-get (cdr err) :path))
                   (clime-run--render-help-result (cdr err)))
                  (clime-usage-error
                   (let ((failed (clime-run--render-boundary-error
                                  (clime-run--condition-result err)
                                  (clime-output-format-error-handler clime-out--active-format))))
                     (when-let ((err-path (plist-get (cddr err) :path)))
                       (let ((hint (format "Try '%s --help' for more information."
                                           (string-join err-path " "))))
                         (if (clime-out--default-buffered-p clime-out--active-format)
                             (message "%s" hint)
                           (funcall (clime-output-format-error-handler clime-out--active-format) hint))))
                     (setf (clime-invocation-event-path event) (plist-get (cddr err) :path))
                     failed))
                  (error
                   ;; In debug mode, re-signal so a backtrace prints; the unified
                   ;; hook cannot receive a finalized event on this path.
                   (if debug-on-error
                       (signal (car err) (cdr err))
                     (let ((failed (clime-run--condition-result err)))
                       (clime-run--render-boundary-error
                        failed (clime-output-format-error-handler clime-out--active-format)))))))
                    (code (clime-run--final-exit-code result)))
               (clime-run--annotate-event event result)
               (setf (clime-invocation-event-exit-code event) code
                     (clime-invocation-event-duration event) (- (float-time) start-time))
               (clime-run--complete-invocation app event)
               code)))))
          exit-code)
      (when clime-run--lifecycle-terminal-delivered
        (clime-run--unregister-abort-finalizer abort-finalizer)))))

(defun clime-main-script-p (app-name)
  "Return non-nil if APP-NAME is the main entry point.
This is the Emacs equivalent of Python's `if __name__ == \"__main__\"'.
The polyglot shebang sets CLIME_MAIN_APP=<name> before invoking
Emacs; this function checks that environment variable against
APP-NAME (a symbol).  When a file is loaded transitively via
`require', the env var is absent or names a different app."
  (and noninteractive
       (string= (or (getenv "CLIME_MAIN_APP") "")
                (symbol-name app-name))))

(defun clime-run-batch (app)
  "Run APP in batch mode.
Read argv from `command-line-args-left', strip leading \"--\",
call `clime-run', then `kill-emacs' with the exit code.
When CLIME_ARGV0 is set (by the shebang), uses its basename
as the program name in usage output instead of the DSL symbol.
No-op when called from an interactive Emacs session."
  (unless noninteractive
    (display-warning 'clime
                     (format "(clime-run-batch %s) ignored in interactive mode"
                             (clime-node-name app))))
  (when noninteractive
    ;; Copy args before clearing.  Use `args' not `argv' — the latter
    ;; is a defvaralias for `command-line-args-left' and would be
    ;; clobbered by the setq below under dynamic binding.
    (let ((args command-line-args-left)
          (argv0 (getenv "CLIME_ARGV0"))
          (clime-run--batch-launcher-help clime-run--launcher-timeout))
      ;; Override usage program name with the executable filename
      (when (and argv0 (not (string-empty-p argv0)))
        (setf (clime-app-argv0 app)
              (file-name-nondirectory argv0)))
      ;; Strip leading "--" inserted by the shell wrapper
      (when (and args (string= (car args) "--"))
        (setq args (cdr args)))
      ;; Prevent Emacs from processing these args itself
      (setq command-line-args-left nil)
      (kill-emacs (let ((clime-run--batch-entry t))
                    (clime-run app args))))))

;;; ─── Emacsclient Dispatch ─────────────────────────────────────────────

(defun clime-run-client (app-sym dir &rest plist)
  "Run the clime app named by APP-SYM via emacsclient IPC.
DIR is the temp directory for file-based communication:
  DIR/argv — null-delimited argument list (input)
  DIR/in   — stdin content, read via CLIME_STDIN_FILE (input, optional)
  DIR/out  — captured stdout (output)
  DIR/err  — captured stderr/messages (output)
  DIR/exit — integer exit code (output)

PLIST accepts:
  :load-path  List of directories to add to `load-path'.
  :file       Path to the .el file defining the app (reloaded each call).

Does NOT call `kill-emacs'.  Returns nil."
  ;; Load app — always reload so file changes are picked up
  (dolist (p (plist-get plist :load-path))
    (add-to-list 'load-path p))
  (let ((app-file (plist-get plist :file)))
    (when app-file
      (load app-file nil t)))
  ;; Read args from null-delimited file
  (let* ((argv-file (expand-file-name "argv" dir))
         (args (when (file-exists-p argv-file)
                 (with-temp-buffer
                   (insert-file-contents argv-file)
                   (split-string (buffer-string) "\0" t))))
         ;; Set up stdin file if present
         (in-file (expand-file-name "in" dir))
         (process-environment
          (if (file-exists-p in-file)
              (cons (concat "CLIME_STDIN_FILE=" in-file) process-environment)
            process-environment))
         ;; Capture stdout
         (out-buf (generate-new-buffer " *clime-client-out*"))
         (err-msgs nil)
         (exit-code
          (let ((clime-run--batch-launcher-help nil)
                (standard-output out-buf)
                (inhibit-message t)
                (debug-on-error nil))
            (cl-letf (((symbol-function 'message)
                       (lambda (fmt &rest margs)
                         (push (apply #'format fmt margs) err-msgs))))
              (clime-run (symbol-value app-sym) args)))))
    ;; Write results
    (with-temp-file (expand-file-name "out" dir)
      (insert-buffer-substring out-buf))
    (with-temp-file (expand-file-name "err" dir)
      (dolist (msg (nreverse err-msgs))
        (insert msg "\n")))
    (with-temp-file (expand-file-name "exit" dir)
      (insert (number-to-string (or exit-code 0))))
    (kill-buffer out-buf)
    nil))

(provide 'clime-run)
;;; clime-run.el ends here
