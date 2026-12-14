;;; clime-serve-tests.el --- Tests for clime-serve  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Tests for HTTP serve surface — path walking, path params, values seeding,
;; dispatch, and response mapping.  Does NOT require web-server; tests pure logic.

;;; Code:

(require 'ert)
(require 'clime-core)
(require 'clime-dsl)
(require 'clime-test-helpers)

;; clime-serve may not be loadable yet, guard the require
(condition-case nil
    (require 'clime-serve)
  (error nil))

(defun clime-test-serve--require-web-server ()
  "Require `web-server' for real HTTP integration tests."
  (unless (require 'web-server nil t)
    (ert-fail
     "clime serve integration tests require web-server; run `make submodules' or add lib/web-server to `load-path'.")))

(defun clime-test-serve--request-record (request)
  "Unwrap private adapter staging around REQUEST when inspecting its record."
  (if (clime-serve--invocation-p request)
      (clime-serve--invocation-request request) request))

(defconst clime-test-serve--credential "NVPRIVATECREDENTIALCANARY"
  "Unique transport credential used to detect domain/payload leakage.")

;;; ─── Test Fixtures ──────────────────────────────────────────────────────

(eval '(clime-app clime-test--serve-app
         :version "1.0"
         (clime-command health
           :help "Health check"
           (clime-handler (ctx) "ok"))
         (clime-group db
           :help "Database commands"
           (clime-command migrate
             :help "Run migrations"
             (clime-option dry-run ("--dry-run") :help "Preview only")
             (clime-handler (ctx)
               (if (clime-ctx-get ctx 'dry-run) "dry" "migrated")))
           (clime-command seed
             :help "Seed the database"
             (clime-arg file :help "Seed file" :required t)
             (clime-handler (ctx)
               (format "seeded:%s" (clime-ctx-get ctx 'file))))))
      t)

;; App with path params: /agent/:id/start
(eval '(clime-app clime-test--serve-pathparam-app
         :version "1.0"
         (clime-group agent
           :help "Agent commands"
           (clime-arg id :help "Agent ID" :required t)
           (clime-command start
             :help "Start an agent"
             (clime-handler (ctx)
               (format "started:%s" (clime-ctx-get ctx 'id))))
           (clime-command stop
             :help "Stop an agent"
             (clime-option force ("--force") :help "Force stop")
             (clime-handler (ctx)
               (format "stopped:%s:force=%s"
                       (clime-ctx-get ctx 'id)
                       (clime-ctx-get ctx 'force))))))
      t)

(eval '(clime-app clime-test--serve-err-app
         :version "1.0"
         (clime-command boom
           :help "Always errors"
           (clime-handler (ctx)
             (error "Kaboom"))))
      t)

;; App with typed option for coercion test
(eval '(clime-app clime-test--serve-typed-app
         :version "1.0"
         (clime-command count
           :help "Count things"
           (clime-option limit ("--limit") :type 'integer :default 10
             :help "Max items")
           (clime-handler (ctx)
             (format "limit=%d" (clime-ctx-get ctx 'limit)))))
      t)

;; App with hidden command
(eval '(clime-app clime-test--serve-hidden-app
         :version "1.0"
         (clime-command visible
           :help "Visible command"
           (clime-handler (ctx) "visible"))
         (clime-command secret
           :help "Secret command"
           :hidden t
           (clime-handler (ctx) "secret")))
      t)

;; App with JSON output format for suffix tests
(eval '(clime-app clime-test--serve-fmt-app
         :version "2.0"
         :help "Format test app"
         (clime-output-format json ("--json"))
         (clime-command list
           :help "List items"
           (clime-handler (ctx)
             (clime-out '(("items" . [1 2 3])))))
         (clime-command badreq
           :help "Signals a usage (client) error"
           (clime-handler (ctx)
             (signal 'clime-usage-error (list "bad input"))))
         (clime-group db
           :help "Database"
           (clime-command status
             :help "DB status"
             (clime-handler (ctx)
               (clime-out '(("status" . "ok")))))))
      t)

(eval '(clime-app clime-test--serve-policy-app
         :version "1.0"
         :adapter-policies '((http . (:same-origin t)))
         (clime-output-format json ("--json"))
         (clime-command view
           :adapter-policies '((http . (:methods (GET)
                                        :param-sources (query))))
           (clime-option name ("--name") :type 'string)
           (clime-handler (ctx)
             (format "view:%s:%s"
                     (clime-ctx-get ctx 'name)
                     (plist-get (clime-dispatch-request-metadata
                                 (clime-context-request ctx))
                                :method))))
         (clime-command submit
           :adapter-policies '((http . (:methods (POST)
                                        :param-sources (json-body)
                                        :content-types ("application/json")
                                        :max-body-bytes 64)))
           (clime-option name ("--name") :type 'string)
           (clime-handler (ctx)
             (format "submit:%s:%s"
                     (clime-ctx-get ctx 'name)
                     (clime-dispatch-input-source
                      (car (clime-dispatch-request-inputs
                            (clime-context-request ctx)))))))
         (clime-command legacy
           (clime-option name ("--name") :type 'string)
           (clime-handler (ctx)
             (format "legacy:%s" (clime-ctx-get ctx 'name)))))
      t)

;; Inject API commands on all fixtures (mirrors clime-serve startup)
(when (featurep 'clime-serve)
  (dolist (app (list clime-test--serve-app
                     clime-test--serve-pathparam-app
                     clime-test--serve-err-app
                     clime-test--serve-typed-app
                     clime-test--serve-hidden-app
                     clime-test--serve-fmt-app
                     clime-test--serve-policy-app))
    (clime-serve--inject-api-commands app)))

;;; ─── Path Walking ───────────────────────────────────────────────────────

(ert-deftest clime-test-serve/walk-simple-command ()
  "Walk /health resolves to health command."
  (skip-unless (featurep 'clime-serve))
  (let* ((tree (clime--prepare-tree clime-test--serve-app))
         (result (clime-serve--walk-path tree '("health"))))
    (should result)
    (should (equal (clime-node-name (plist-get result :node)) "health"))))

(ert-deftest clime-test-serve/walk-nested-command ()
  "Walk /db/migrate resolves through group to command."
  (skip-unless (featurep 'clime-serve))
  (let* ((tree (clime--prepare-tree clime-test--serve-app))
         (result (clime-serve--walk-path tree '("db" "migrate"))))
    (should result)
    (should (equal (clime-node-name (plist-get result :node)) "migrate"))))

(ert-deftest clime-test-serve/walk-unknown-segment-404 ()
  "Walk with unknown segment and no arg slot signals error."
  (skip-unless (featurep 'clime-serve))
  (let ((tree (clime--prepare-tree clime-test--serve-app)))
    (should-error (clime-serve--walk-path tree '("nonexistent")))))

(ert-deftest clime-test-serve/walk-empty-path ()
  "Walk with empty segments stays at root."
  (skip-unless (featurep 'clime-serve))
  (let* ((tree (clime--prepare-tree clime-test--serve-app))
         (result (clime-serve--walk-path tree '())))
    (should result)
    (should (clime-app-p (plist-get result :node)))))

(ert-deftest clime-test-serve/introspection-omits-surface-denied-children ()
  "Serve metadata does not advertise a command unavailable on serve."
  (skip-unless (featurep 'clime-serve))
  (let* ((private (clime-make-command :name "private" :handler #'ignore
                                      :surfaces '(mcp)))
         (public (clime-make-command :name "public" :handler #'ignore))
         (app (clime-make-app :name "test" :version "1"
                              :children `(("private" . ,private)
                                          ("public" . ,public))))
         (nodes (clime-contract-nodes
                 app :surface 'serve :tree-mode 'prepared
                 :visibility 'visible :value-mode 'declared))
         (data (clime-serve--node-to-alist
                (car nodes) clime-serve--contract-policy nodes))
         (children (cdr (assoc "children" data)))
         (names (mapcar (lambda (child) (cdr (assoc "name" child))) children)))
    (should (equal names '("public")))))

(ert-deftest clime-test-serve/command-metadata-includes-conformer-options ()
  "Options declared in a command's clime-mutex appear in HTTP metadata."
  (skip-unless (featurep 'clime-serve))
  (let* ((app (clime-app clime-test--serve-mutex-app
                :version "1"
                (clime-command list
                  :help "List"
                  (clime-opt limit ("--limit") :help "Limit")
                  (clime-mutex fmt
                    (clime-opt table ("--table") :bool :help "Table")
                    (clime-opt csv ("--csv") :bool :help "CSV")
                    (clime-opt raw ("--raw") :bool :hidden t :help "Raw"))
                  (clime-handler (ctx) (ignore ctx) ""))))
         (nodes (clime-contract-nodes
                 app :surface 'serve :tree-mode 'prepared
                 :visibility 'visible :value-mode 'declared))
         (entry (cl-find-if (lambda (e) (equal (clime-node-name (car e)) "list"))
                            nodes))
         (data (clime-serve--node-to-alist entry clime-serve--contract-policy nodes))
         (names (mapcar (lambda (o) (cdr (assoc "name" o)))
                        (cdr (assoc "options" data)))))
    (should (equal names '("limit" "table" "csv")))))

;;; ─── Vendored web-server discovery ─────────────────────────────────────

(defconst clime-test-serve--root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Project root, containing clime-serve.el and lib/web-server/.")

(ert-deftest clime-test-serve/web-server-directory-ignores-call-time-load-file-name ()
  "The vendored path comes from clime-serve's own location, not the caller's.
A built clime-make shebang sets `load-file-name' to its own bin/ path."
  (skip-unless (featurep 'clime-serve))
  (let ((load-file-name (expand-file-name "bin/clime-make" clime-test-serve--root)))
    (should (equal (clime-serve--web-server-directory)
                   (expand-file-name "lib/web-server" clime-test-serve--root)))))

(defun clime-test-serve--fresh-emacs (load-dirs &rest forms)
  "Run FORMS in a fresh batch Emacs with LOAD-DIRS on `load-path'.
Return (EXIT-CODE . OUTPUT).  Nothing is loaded beforehand, as for a CLI."
  (with-temp-buffer
    (let ((rc (apply #'call-process "emacs" nil t nil "--batch" "-Q"
                     (append (mapcan (lambda (d) (list "-L" d)) load-dirs)
                             (mapcan (lambda (f) (list "--eval" (prin1-to-string f)))
                                     forms)))))
      (cons rc (buffer-string)))))

(defmacro clime-test-serve--with-sources-only (dir &rest body)
  "Bind DIR to a temp directory holding clime's sources but no lib/.
The vendored web-server is then absent from every discovery candidate."
  (declare (indent 1))
  `(let ((,dir (make-temp-file "clime-serve-sources-" t)))
     (unwind-protect
         (progn
           (dolist (f (directory-files clime-test-serve--root t "\\`clime.*\\.el\\'"))
             (make-symbolic-link f (expand-file-name (file-name-nondirectory f) ,dir)))
           ,@body)
       (delete-directory ,dir t))))

(defconst clime-test-serve--vendored-p
  (file-exists-p (expand-file-name "lib/web-server/web-server.el"
                                   clime-test-serve--root))
  "Non-nil when the vendored web-server submodule is initialised.")

(defconst clime-test-serve--probe
  '(princ (if (featurep 'web-server) "WS-LOADED" "WS-MISSING"))
  "Form printing whether web-server ended up loaded.")

(ert-deftest clime-test-serve/fresh-emacs-under-clime-make-finds-web-server ()
  "In a fresh Emacs set up like bin/clime-make, the vendored web-server loads.
No -L for web-server and no server started: only discovery is exercised."
  (skip-unless clime-test-serve--vendored-p)
  (let ((r (clime-test-serve--fresh-emacs
            (list clime-test-serve--root)
            `(setq load-file-name ,(expand-file-name "bin/clime-make"
                                                     clime-test-serve--root))
            '(require 'clime-serve)
            '(clime-serve--ensure-web-server)
            clime-test-serve--probe)))
    (ert-info ((cdr r) :prefix "subprocess output: ")
      (should (equal (car r) 0))
      (should (string-search "WS-LOADED" (cdr r))))))

(ert-deftest clime-test-serve/fresh-emacs-source-load-finds-web-server ()
  "Ordinary source loading (no outer load-file-name) finds the vendored copy."
  (skip-unless clime-test-serve--vendored-p)
  (let ((r (clime-test-serve--fresh-emacs
            (list clime-test-serve--root)
            '(require 'clime-serve)
            '(clime-serve--ensure-web-server)
            clime-test-serve--probe)))
    (ert-info ((cdr r) :prefix "subprocess output: ")
      (should (equal (car r) 0))
      (should (string-search "WS-LOADED" (cdr r))))))

(ert-deftest clime-test-serve/absent-web-server-gives-actionable-diagnostic ()
  "With no web-server anywhere, clime-serve says what is missing and how to fix it."
  (clime-test-serve--with-sources-only dir
    (let ((r (clime-test-serve--fresh-emacs
              (list dir)
              '(require 'clime-serve)
              '(condition-case err
                   (progn (clime-serve--ensure-web-server) (princ "NO-ERROR"))
                 (error (princ (format "DIAG: %s" (error-message-string err))))))))
      (ert-info ((cdr r) :prefix "subprocess output: ")
        (should (string-search "DIAG: " (cdr r)))
        (should (string-search "web-server" (cdr r)))
        (should (string-search "make submodules" (cdr r)))
        (should (string-search "-L" (cdr r)))))))

(ert-deftest clime-test-serve/explicit-load-path-and-already-loaded-web-server ()
  "An explicit -L works without a vendored copy; a loaded web-server short-circuits."
  (skip-unless clime-test-serve--vendored-p)
  (let ((ws (expand-file-name "lib/web-server" clime-test-serve--root)))
    (clime-test-serve--with-sources-only dir
      ;; Explicit -L, as the README documents for the dist.
      (let ((r (clime-test-serve--fresh-emacs
                (list dir ws)
                `(setq load-file-name ,(expand-file-name "bin/clime-make" dir))
                '(require 'clime-serve)
                '(clime-serve--ensure-web-server)
                clime-test-serve--probe)))
        (ert-info ((cdr r) :prefix "explicit -L: ")
          (should (equal (car r) 0))
          (should (string-search "WS-LOADED" (cdr r)))))
      ;; Already loaded: nothing is added to load-path.
      (let ((r (clime-test-serve--fresh-emacs
                (list dir ws)
                '(require 'web-server)
                '(require 'clime-serve)
                '(let ((before (copy-sequence load-path)))
                   (clime-serve--ensure-web-server)
                   (princ (if (equal before load-path) "LOAD-PATH-UNCHANGED" "LOAD-PATH-CHANGED")))
                clime-test-serve--probe)))
        (ert-info ((cdr r) :prefix "already loaded: ")
          (should (equal (car r) 0))
          (should (string-search "LOAD-PATH-UNCHANGED" (cdr r)))
          (should (string-search "WS-LOADED" (cdr r))))))))

;;; ─── Path Params ────────────────────────────────────────────────────────

(ert-deftest clime-test-serve/path-param-consumed-as-arg ()
  "/agent/abc123/start consumes abc123 as id arg."
  (skip-unless (featurep 'clime-serve))
  (let* ((tree (clime--prepare-tree clime-test--serve-pathparam-app))
         (result (clime-serve--walk-path tree '("agent" "abc123" "start")))
         (values (plist-get result :values)))
    (should (equal (clime-node-name (plist-get result :node)) "start"))
    (should (equal (clime-values-value values 'id) "abc123"))))

(ert-deftest clime-test-serve/path-param-different-values ()
  "Different path param values are captured correctly."
  (skip-unless (featurep 'clime-serve))
  (let* ((tree (clime--prepare-tree clime-test--serve-pathparam-app))
         (result (clime-serve--walk-path tree '("agent" "xyz789" "stop")))
         (values (plist-get result :values)))
    (should (equal (clime-node-name (plist-get result :node)) "stop"))
    (should (equal (clime-values-value values 'id) "xyz789"))))

(ert-deftest clime-test-serve/path-param-no-arg-slot-errors ()
  "Segment after all args consumed signals error."
  (skip-unless (featurep 'clime-serve))
  (let ((tree (clime--prepare-tree clime-test--serve-pathparam-app)))
    ;; agent has 1 arg (id), so 2 non-child segments should fail
    (should-error (clime-serve--walk-path tree '("agent" "id1" "id2" "start")))))

;;; ─── Query String Parsing ───────────────────────────────────────────────

(ert-deftest clime-test-serve/parse-query-string ()
  "Query string parsed to alist."
  (skip-unless (featurep 'clime-serve))
  (let ((params (clime-serve--parse-query-string "dry-run=true&format=json")))
    (should (equal (cdr (assoc "dry-run" params)) "true"))
    (should (equal (cdr (assoc "format" params)) "json"))))

(ert-deftest clime-test-serve/parse-query-string-bare-key ()
  "Query param without value parsed as key with t value."
  (skip-unless (featurep 'clime-serve))
  (let ((params (clime-serve--parse-query-string "dry-run&verbose")))
    (should (equal (cdr (assoc "dry-run" params)) t))
    (should (equal (cdr (assoc "verbose" params)) t))))

(ert-deftest clime-test-serve/parse-query-string-empty ()
  "Empty/nil query string returns nil."
  (skip-unless (featurep 'clime-serve))
  (should (null (clime-serve--parse-query-string "")))
  (should (null (clime-serve--parse-query-string nil))))

;;; ─── JSON Body Parsing ─────────────────────────────────────────────────

(ert-deftest clime-test-serve/parse-json-body ()
  "JSON body parsed to alist."
  (skip-unless (featurep 'clime-serve))
  (let ((params (clime-serve--parse-json-body "{\"file\":\"data.sql\",\"count\":3}")))
    (should (equal (cdr (assoc "file" params)) "data.sql"))
    (should (equal (cdr (assoc "count" params)) 3))))

(ert-deftest clime-test-serve/parse-json-body-empty ()
  "Empty/nil body returns nil."
  (skip-unless (featurep 'clime-serve))
  (should (null (clime-serve--parse-json-body "")))
  (should (null (clime-serve--parse-json-body nil))))

;;; ─── Values Seeding ─────────────────────────────────────────────────────

(ert-deftest clime-test-serve/seed-values-from-query-params ()
  "Query params seeded into values map with source user."
  (skip-unless (featurep 'clime-serve))
  (let* ((tree (clime--prepare-tree clime-test--serve-app))
         (node (plist-get (clime-dispatch-walk-path tree '("db" "migrate")) :node))
         (values (clime-serve--seed-values nil '(("dry-run" . "true")) node))
         (entry (clime-values-get values 'dry-run)))
    (should entry)
    (should (equal (plist-get entry :value) "true"))
    (should (equal (plist-get entry :source) 'user))))

;;; ─── Dispatch ───────────────────────────────────────────────────────────

(ert-deftest clime-test-serve/dispatch-success ()
  "Successful dispatch returns 200 with handler output."
  (skip-unless (featurep 'clime-serve))
  (let ((result (clime-serve--dispatch clime-test--serve-app '("health") nil)))
    (should (equal (plist-get result :status) 200))
    (should (string-match-p "ok" (plist-get result :body)))))

(ert-deftest clime-test-serve/dispatch-nested ()
  "Dispatch resolves nested group/command."
  (skip-unless (featurep 'clime-serve))
  (let ((result (clime-serve--dispatch clime-test--serve-app
                                       '("db" "migrate") nil)))
    (should (equal (plist-get result :status) 200))
    (should (string-match-p "migrated" (plist-get result :body)))))

(ert-deftest clime-test-serve/dispatch-with-query-params ()
  "Query params reach handler as option values."
  (skip-unless (featurep 'clime-serve))
  (let ((result (clime-serve--dispatch clime-test--serve-app
                                       '("db" "migrate")
                                       '(("dry-run" . t)))))
    (should (equal (plist-get result :status) 200))
    (should (string-match-p "dry" (plist-get result :body)))))

(ert-deftest clime-test-serve/dispatch-with-body-params ()
  "Body params reach handler as arg values."
  (skip-unless (featurep 'clime-serve))
  (let ((result (clime-serve--dispatch clime-test--serve-app
                                       '("db" "seed")
                                       '(("file" . "data.sql")))))
    (should (equal (plist-get result :status) 200))
    (should (string-match-p "seeded:data.sql" (plist-get result :body)))))

(ert-deftest clime-test-serve/dispatch-path-params ()
  "Path param values reach handler."
  (skip-unless (featurep 'clime-serve))
  (let ((result (clime-serve--dispatch clime-test--serve-pathparam-app
                                       '("agent" "abc123" "start") nil)))
    (should (equal (plist-get result :status) 200))
    (should (string-match-p "started:abc123" (plist-get result :body)))))

(ert-deftest clime-test-serve/dispatch-path-params-percent-encoded ()
  "Percent-encoded path param is decoded before reaching handler.
Regression test for URL-decode fix (clime-azs1)."
  (skip-unless (featurep 'clime-serve))
  (let ((result (clime-serve--dispatch clime-test--serve-pathparam-app
                                       '("agent" "hello%20world" "start") nil)))
    ;; Segments arrive pre-decoded by the handler layer; dispatch sees
    ;; the raw strings.  The decoding is in clime-serve--make-handler, which
    ;; runs the URL codec before calling dispatch.  So test the
    ;; handler layer via integration test below.  Here we confirm that
    ;; dispatch passes through whatever it receives — no double-encoding.
    (should (equal (plist-get result :status) 200))
    (should (string-match-p "started:hello%20world" (plist-get result :body)))))

(ert-deftest clime-test-serve/dispatch-path-params-with-options ()
  "Path params + query option params both reach handler."
  (skip-unless (featurep 'clime-serve))
  (let ((result (clime-serve--dispatch clime-test--serve-pathparam-app
                                       '("agent" "abc123" "stop")
                                       '(("force" . t)))))
    (should (equal (plist-get result :status) 200))
    (should (string-match-p "stopped:abc123" (plist-get result :body)))))

(ert-deftest clime-test-serve/dispatch-unknown-404 ()
  "Unknown path returns 404."
  (skip-unless (featurep 'clime-serve))
  (let ((result (clime-serve--dispatch clime-test--serve-app
                                       '("nonexistent") nil)))
    (should (equal (plist-get result :status) 404))))

(ert-deftest clime-test-serve/dispatch-error-500 ()
  "Handler runtime error returns 500."
  (skip-unless (featurep 'clime-serve))
  (let ((result (clime-serve--dispatch clime-test--serve-err-app
                                       '("boom") nil)))
    (should (equal (plist-get result :status) 500))))

(ert-deftest clime-test-serve/dispatch-usage-error-400-json ()
  "A handler `clime-usage-error' returns 400 with the format error envelope.
With a json default-format the body is the json error object, not raw
text (regression for the serve usage-error rendering fix)."
  (skip-unless (featurep 'clime-serve))
  (let* ((json-fmt (cl-find 'json (clime-app-output-formats
                                   clime-test--serve-fmt-app)
                            :key #'clime-output-format-name))
         (result (clime-serve--dispatch clime-test--serve-fmt-app
                                        '("badreq") nil json-fmt)))
    (should (equal (plist-get result :status) 400))
    (should (equal (plist-get result :content-type) "application/json"))
    (let ((obj (clime-test-json-error (plist-get result :body))))
      (should (equal (cdr (assq 'message obj)) "bad input")))))

;;; ─── HTTP adapter policies ──────────────────────────────────────────────

(defun clime-test-serve--query-input (name value)
  (clime-make-dispatch-input :name name :value value :source 'query))

(defun clime-test-serve--json-input (name value)
  (clime-make-dispatch-input :name name :value value :source 'json-body))

(defun clime-test-serve--request (&rest args)
  (apply #'clime-make-dispatch-request
         (list :surface 'serve
               :adapter 'http
               :path (plist-get args :path)
               :inputs (plist-get args :inputs)
               :metadata (append (list :method (or (plist-get args :method) 'GET)
                                       :content-type (plist-get args :content-type)
                                       :body-bytes (or (plist-get args :body-bytes) 0)
                                       :server-origin "http://127.0.0.1:8080")
                                 (plist-get args :metadata)))))

(ert-deftest clime-test-serve/dsl-adapter-policies-on-app-and-command ()
  "DSL stores opaque adapter policy metadata on nodes."
  (skip-unless (featurep 'clime-serve))
  (let ((cmd (cdr (assoc "submit"
                         (clime-group-children clime-test--serve-policy-app)))))
    (should (equal (cdr (assq 'http (clime-node-adapter-policies
                                     clime-test--serve-policy-app)))
                   '(:same-origin t)))
    (should (equal (plist-get (cdr (assq 'http (clime-node-adapter-policies cmd)))
                              :methods)
                   '(POST)))))

(ert-deftest clime-test-serve/policy-free-mixed-inputs-json-body-wins ()
  "Legacy policy-free routes accept mixed inputs and body duplicates win."
  (skip-unless (featurep 'clime-serve))
  (let* ((request (clime-test-serve--request
                   :path '("legacy")
                   :method 'POST
                   :content-type "application/json"
                   :inputs (list (clime-test-serve--query-input 'name "query")
                                 (clime-test-serve--json-input 'name "body"))))
         (result (clime-serve--dispatch-request clime-test--serve-policy-app
                                                request nil)))
    (should (equal (plist-get result :status) 200))
    (should (string-match-p "legacy:body" (plist-get result :body)))))

(ert-deftest clime-test-serve/http-policy-disallowed-method-405-allow ()
  "Disallowed HTTP methods reject before handler execution and set Allow."
  (skip-unless (featurep 'clime-serve))
  (let ((calls 0)
        (events nil))
    (cl-letf (((symbol-function 'clime-test-serve--counting-handler)
               (lambda (_ctx) (setq calls (1+ calls)) "called")))
      (let* ((app (clime-make-app
                   :name "policy-method"
                   :children
                   (list (cons "post"
                               (clime-make-command
                                :name "post"
                                :adapter-policies '((http . (:methods (POST))))
                                :handler #'clime-test-serve--counting-handler)))
                   :on-invocation (lambda (ev) (push ev events))))
             (request (clime-test-serve--request :path '("post") :method 'GET))
             (result (clime-serve--dispatch-request app request nil)))
        (should (equal (plist-get result :status) 405))
        (should (equal (cdr (assoc "Allow" (plist-get result :headers))) "POST"))
        (should (= calls 0))
        (should (= (length events) 1))
        (should (eq (clime-invocation-event-phase (car events)) 'rejected))))))

(ert-deftest clime-test-serve/http-policy-json-content-type-required-415 ()
  "Routes requiring JSON body reject non-JSON media types before handlers."
  (skip-unless (featurep 'clime-serve))
  (let* ((request (clime-test-serve--request
                   :path '("submit")
                   :method 'POST
                   :content-type "text/plain"
                   :inputs (list (clime-test-serve--json-input 'name "Ada"))))
         (result (clime-serve--dispatch-request clime-test--serve-policy-app
                                                request nil)))
    (should (equal (plist-get result :status) 415))))

(ert-deftest clime-test-serve/http-policy-malformed-required-json-400 ()
  "Required JSON routes turn parse failures into controlled 400 responses."
  (skip-unless (featurep 'clime-serve))
  (let* ((request (clime-test-serve--request
                   :path '("submit")
                   :method 'POST
                   :content-type "application/json"
                   :metadata '(:json-error "Malformed JSON body")))
         (result (clime-serve--dispatch-request clime-test--serve-policy-app
                                                request nil)))
    (should (equal (plist-get result :status) 400))
    (should (string-match-p "Malformed JSON" (plist-get result :body)))))

(ert-deftest clime-test-serve/http-policy-real-malformed-json-400 ()
  "Malformed JSON bytes from the web-server adapter become controlled 400s.
The header uses web-server's own uppercase keyword form."
  (skip-unless (featurep 'clime-serve))
  (let* ((request (clime-serve--request-from-web-server
                   'POST '("submit")
                   '((:CONTENT-TYPE . "application/json"))
                   "{\"name\":" "127.0.0.1" 8080 nil))
         (result (clime-serve--dispatch-request clime-test--serve-policy-app
                                                request nil)))
    (should (equal "application/json"
                   (plist-get (clime-dispatch-request-metadata (clime-test-serve--request-record request))
                              :content-type)))
    (should (equal (plist-get result :status) 400))
    (should (string-match-p "Malformed JSON" (plist-get result :body)))))

(ert-deftest clime-test-serve/http-policy-forbidden-mixed-sources-400 ()
  "Routes constrained to JSON body reject query/body mixing."
  (skip-unless (featurep 'clime-serve))
  (let* ((request (clime-test-serve--request
                   :path '("submit")
                   :method 'POST
                   :content-type "application/json; charset=utf-8"
                   :inputs (list (clime-test-serve--query-input 'name "query")
                                 (clime-test-serve--json-input 'name "body"))))
         (result (clime-serve--dispatch-request clime-test--serve-policy-app
                                                request nil)))
    (should (equal (plist-get result :status) 400))))

(ert-deftest clime-test-serve/http-policy-body-limit-413 ()
  "Route-level max body bytes rejects oversized requests."
  (skip-unless (featurep 'clime-serve))
  (let* ((request (clime-test-serve--request
                   :path '("submit")
                   :method 'POST
                   :content-type "application/json"
                   :body-bytes 65
                   :inputs (list (clime-test-serve--json-input 'name "Ada"))))
         (result (clime-serve--dispatch-request clime-test--serve-policy-app
                                                request nil)))
    (should (equal (plist-get result :status) 413))))

(ert-deftest clime-test-serve/http-policy-same-origin-403 ()
  "Same-origin policy rejects mismatched browser origins."
  (skip-unless (featurep 'clime-serve))
  (let* ((request (clime-test-serve--request
                   :path '("view")
                   :method 'GET
                   :metadata '(:origin "http://evil.example"
                               :sec-fetch-site "cross-site")
                   :inputs (list (clime-test-serve--query-input 'name "Ada"))))
         (result (clime-serve--dispatch-request clime-test--serve-policy-app
                                                request nil)))
    (should (equal (plist-get result :status) 403))))

(ert-deftest clime-test-serve/http-policy-same-origin-null-origin-403 ()
  "Same-origin policy rejects browser Origin: null."
  (skip-unless (featurep 'clime-serve))
  (let* ((request (clime-test-serve--request
                   :path '("view")
                   :method 'GET
                   :metadata '(:origin "null")
                   :inputs (list (clime-test-serve--query-input 'name "Ada"))))
         (result (clime-serve--dispatch-request clime-test--serve-policy-app
                                                request nil)))
    (should (equal (plist-get result :status) 403))))

(ert-deftest clime-test-serve/http-policy-same-origin-fetch-site-same-site-403 ()
  "Same-origin policy rejects Sec-Fetch-Site: same-site."
  (skip-unless (featurep 'clime-serve))
  (let* ((request (clime-test-serve--request
                   :path '("view")
                   :method 'GET
                   :metadata '(:origin "http://127.0.0.1:8080"
                               :sec-fetch-site "same-site")
                   :inputs (list (clime-test-serve--query-input 'name "Ada"))))
         (result (clime-serve--dispatch-request clime-test--serve-policy-app
                                                request nil)))
    (should (equal (plist-get result :status) 403))))

(ert-deftest clime-test-serve/http-policy-same-origin-fetch-site-none-accepted ()
  "Same-origin policy accepts Sec-Fetch-Site: none with a matching origin."
  (skip-unless (featurep 'clime-serve))
  (let* ((request (clime-test-serve--request
                   :path '("view")
                   :method 'GET
                   :metadata '(:origin "http://127.0.0.1:8080"
                               :sec-fetch-site "none")
                   :inputs (list (clime-test-serve--query-input 'name "Ada"))))
         (result (clime-serve--dispatch-request clime-test--serve-policy-app
                                                request nil)))
    (should (equal (plist-get result :status) 200))))

(ert-deftest clime-test-serve/http-policy-same-origin-fetch-site-absent-accepted ()
  "Same-origin policy accepts requests with no browser origin metadata."
  (skip-unless (featurep 'clime-serve))
  (let* ((request (clime-test-serve--request
                   :path '("view")
                   :method 'GET
                   :inputs (list (clime-test-serve--query-input 'name "Ada"))))
         (result (clime-serve--dispatch-request clime-test--serve-policy-app
                                                request nil)))
    (should (equal (plist-get result :status) 200))))

(ert-deftest clime-test-serve/http-policy-accepted-request-context ()
  "Accepted policy routes receive the sanitized dispatch request explicitly."
  (skip-unless (featurep 'clime-serve))
  (let* ((request (clime-test-serve--request
                   :path '("submit")
                   :method 'POST
                   :content-type "application/json; charset=utf-8"
                   :metadata '(:origin "http://127.0.0.1:8080"
                               :sec-fetch-site "same-origin")
                   :inputs (list (clime-test-serve--json-input 'name "Ada"))))
         (result (clime-serve--dispatch-request clime-test--serve-policy-app
                                                request nil)))
    (should (equal (plist-get result :status) 200))
    (should (string-match-p "submit:Ada:json-body" (plist-get result :body)))))

(ert-deftest clime-test-serve/http-policy-descendant-cannot-weaken-same-origin ()
  "Descendant :same-origin nil cannot weaken an ancestor requirement."
  (skip-unless (featurep 'clime-serve))
  (let* ((app (clime-make-app
               :name "same-origin-app"
               :adapter-policies '((http . (:same-origin t)))
               :children
               (list (cons "open"
                           (clime-make-command
                            :name "open"
                            :adapter-policies '((http . (:same-origin nil)))
                            :handler (lambda (_ctx) "open"))))))
         (request (clime-test-serve--request
                   :path '("open")
                   :method 'GET
                   :metadata '(:origin "http://evil.example"))))
    (should (equal (plist-get (clime-serve--dispatch-request app request nil)
                              :status)
                   403))))

(ert-deftest clime-test-serve/http-policy-unknown-key-fails-validation ()
  "Unknown local HTTP policy keys fail closed at validation."
  (skip-unless (featurep 'clime-serve))
  (let* ((app (clime-make-app
               :name "unknown-key"
               :children
               (list (cons "submit"
                           (clime-make-command
                            :name "submit"
                            :adapter-policies '((http . (:methdos (POST))))
                            :handler (lambda (_ctx) "submit"))))))
         (err (should-error (clime-serve--validate-http-policies app)
                            :type 'error))
         (msg (error-message-string err)))
    (should (string-match-p ":methdos" msg))
    (should (string-match-p "submit" msg))))

(ert-deftest clime-test-serve/http-policy-unknown-adapter-fails-validation ()
  "Unknown adapter policy symbols fail closed at validation."
  (skip-unless (featurep 'clime-serve))
  (let* ((app (clime-make-app
               :name "unknown-adapter"
               :children
               (list (cons "submit"
                           (clime-make-command
                            :name "submit"
                            :adapter-policies '((htttp . (:methods (POST))))
                            :handler (lambda (_ctx) "submit"))))))
         (err (should-error (clime-serve--validate-http-policies app)
                            :type 'error))
         (msg (error-message-string err)))
    (should (string-match-p "htttp" msg))
    (should (string-match-p "submit" msg))))

(ert-deftest clime-test-serve/http-policy-malformed-plist-fails-validation ()
  "Malformed local HTTP policy plists fail closed at validation."
  (skip-unless (featurep 'clime-serve))
  (let* ((app (clime-make-app
               :name "malformed-policy"
               :children
               (list (cons "submit"
                           (clime-make-command
                            :name "submit"
                            :adapter-policies '((http . (:same-origin)))
                            :handler (lambda (_ctx) "submit"))))))
         (err (should-error (clime-serve--validate-http-policies app)
                            :type 'error))
         (msg (error-message-string err)))
    (should (string-match-p "malformed" msg))
    (should (string-match-p "submit" msg))))

(ert-deftest clime-test-serve/http-policy-contradictory-methods-fail-validation ()
  "Contradictory inherited method sets fail closed at validation."
  (skip-unless (featurep 'clime-serve))
  (let* ((app (clime-make-app
               :name "contradict-methods"
               :adapter-policies '((http . (:methods (POST))))
               :children
               (list (cons "read"
                           (clime-make-command
                            :name "read"
                            :adapter-policies '((http . (:methods (GET))))
                            :handler (lambda (_ctx) "read")))))))
    (should-error (clime-serve--validate-http-policies app))))

(ert-deftest clime-test-serve/http-policy-survives-alias-and-deep-copy ()
  "Alias reconstruction and per-request deep copy preserve adapter policy."
  (skip-unless (featurep 'clime-serve))
  (eval '(clime-app clime-test--serve-policy-alias-app
           (clime-command target
             :adapter-policies '((http . (:methods (POST))))
             (clime-handler (_ctx) "target"))
           (clime-alias-for alias (target)))
        t)
  (let* ((tree (clime--prepare-tree clime-test--serve-policy-alias-app))
         (alias (clime-group-find-child tree "alias"))
         (request (clime-test-serve--request
                   :path '("alias")
                   :method 'GET))
         (events nil))
    (unwind-protect
        (progn
          (setf (clime-app-on-invocation clime-test--serve-policy-alias-app)
                (list (lambda (event) (push event events))))
          (let ((result (clime-serve--dispatch-request
                         clime-test--serve-policy-alias-app request nil)))
            (should (equal (plist-get (clime-serve--effective-http-policy alias)
                                      :methods)
                           '(POST)))
            (should (equal (plist-get result :status) 405))
            (should (= 1 (length events)))
            (should (= 405 (clime-invocation-event-response-status
                            (car events))))))
      (setf (clime-app-on-invocation clime-test--serve-policy-alias-app) nil))))

;;; ─── on-invocation events through serve ─────────────────────────────────

(ert-deftest clime-test-serve/on-invocation-surface-serve ()
  "Serve dispatch fires the unified hook with surface `serve' on success."
  (skip-unless (featurep 'clime-serve))
  (let ((evs nil))
    (unwind-protect
        (progn
          (setf (clime-app-on-invocation clime-test--serve-app)
                (list (lambda (ev) (push ev evs))))
          (let ((result (clime-serve--dispatch clime-test--serve-app '("health") nil)))
            (should (equal (plist-get result :status) 200))
            (should (= 1 (length evs)))
            (let ((ev (car evs)))
              (should (eq 'serve (clime-invocation-event-surface ev)))
              (should (eq 'completed (clime-invocation-event-phase ev)))
              (should (= 0 (clime-invocation-event-exit-code ev))))))
      (setf (clime-app-on-invocation clime-test--serve-app) nil))))

(ert-deftest clime-test-serve/on-invocation-serve-runtime-error ()
  "Serve dispatch of a failing handler fires a runtime-error event (exit 1)."
  (skip-unless (featurep 'clime-serve))
  (let ((evs nil))
    (unwind-protect
        (progn
          (setf (clime-app-on-invocation clime-test--serve-err-app)
                (list (lambda (ev) (push ev evs))))
          (let ((result (clime-serve--dispatch clime-test--serve-err-app '("boom") nil)))
            (should (equal (plist-get result :status) 500))
            (should (= 1 (length evs)))
            (let ((ev (car evs)))
              (should (eq 'serve (clime-invocation-event-surface ev)))
              (should (eq 'runtime-error (clime-invocation-event-phase ev)))
              (should (= 1 (clime-invocation-event-exit-code ev)))
              (should (string-match-p "Kaboom" (clime-invocation-event-error-message ev))))))
      (setf (clime-app-on-invocation clime-test--serve-err-app) nil))))

(ert-deftest clime-test-serve/on-invocation-unknown-route-404 ()
  "An unknown route fires a not-found event even though no handler runs."
  (skip-unless (featurep 'clime-serve))
  (let ((evs nil))
    (unwind-protect
        (progn
          (setf (clime-app-on-invocation clime-test--serve-app)
                (list (lambda (ev) (push ev evs))))
          (let ((result (clime-serve--dispatch clime-test--serve-app '("nonexistent") nil)))
            (should (equal (plist-get result :status) 404))
            (should (= 1 (length evs)))
            (let ((ev (car evs)))
              (should (eq 'serve (clime-invocation-event-surface ev)))
              (should (eq 'not-found (clime-invocation-event-phase ev)))
              (should (equal '("nonexistent") (clime-invocation-event-path ev)))
              (should (clime-invocation-event-error-message ev))
              ;; no handler executed → no context; the exit code is still
              ;; the canonical CLI projection of the not-found result
              (should (= 1 (clime-invocation-event-exit-code ev)))
              (should (null (clime-invocation-event-context ev)))
              (should (floatp (clime-invocation-event-duration ev))))))
      (setf (clime-app-on-invocation clime-test--serve-app) nil))))

(ert-deftest clime-test-serve/on-invocation-handlerless-group-404 ()
  "Dispatching to a handlerless group fires a not-found event (404)."
  (skip-unless (featurep 'clime-serve))
  (let ((evs nil))
    (unwind-protect
        (progn
          (setf (clime-app-on-invocation clime-test--serve-app)
                (list (lambda (ev) (push ev evs))))
          (let ((result (clime-serve--dispatch clime-test--serve-app '("db") nil)))
            (should (equal (plist-get result :status) 404))
            (should (= 1 (length evs)))
            (let ((ev (car evs)))
              (should (eq 'serve (clime-invocation-event-surface ev)))
              (should (eq 'not-found (clime-invocation-event-phase ev)))
              (should (equal '("db") (clime-invocation-event-path ev))))))
      (setf (clime-app-on-invocation clime-test--serve-app) nil))))

(ert-deftest clime-test-serve/on-invocation-api-detail-404-once ()
  "The /_api/commands detail-walk 404 throw fires one not-found event."
  (skip-unless (featurep 'clime-serve))
  (let ((app (clime--deep-copy-tree clime-test--serve-app))
        (evs nil))
    (unwind-protect
        (progn
          (clime-serve--inject-api-commands app)
          (setf (clime-app-on-invocation app)
                (list (lambda (ev) (push ev evs))))
          (let ((result (clime-serve--dispatch app
                                               '("_api" "commands" "missing")
                                               nil)))
            (should (equal (plist-get result :status) 404))
            (should (= 1 (length evs)))
            (let ((ev (car evs)))
              (should (eq 'serve (clime-invocation-event-surface ev)))
              (should (eq 'not-found (clime-invocation-event-phase ev)))
              (should (clime-invocation-event-handler-invoked-p ev))
              (should (floatp
                       (clime-invocation-event-execution-duration ev)))
              (should-not (clime-invocation-event-returned-p ev))
              (should (equal '("_api" "commands" "missing")
                             (clime-invocation-event-path ev)))
              (should (string-match-p
                       "Unknown command path: missing"
                       (clime-invocation-event-error-message ev))))))
      (setf (clime-app-on-invocation app) nil))))

;;; ─── Introspection ──────────────────────────────────────────────────────

(ert-deftest clime-test-serve/routes-introspection ()
  "/_routes returns available commands."
  (skip-unless (featurep 'clime-serve))
  (let ((result (clime-serve--dispatch clime-test--serve-app
                                       '("_routes") nil)))
    (should (equal (plist-get result :status) 200))
    (should (plist-get result :body))))

;;; ─── Server Lifecycle (mocked) ──────────────────────────────────────────

(ert-deftest clime-test-serve/start-and-stop ()
  "clime-serve starts a server and clime-serve-stop stops it."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (let ((port 9876)
        (server nil))
    (unwind-protect
        (progn
          (setq server (clime-serve clime-test--serve-app :port port))
          (should server)
          (should (assq port clime-serve--servers)))
      (when server
        (clime-serve-stop server))
      (should-not (assq port clime-serve--servers)))))

;;; ─── Integration Tests ──────────────────────────────────────────────────

(ert-deftest clime-test-serve/integration-http-get ()
  "Integration: start server, GET /health, verify response."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (let ((port 9877)
        (server nil))
    (unwind-protect
        (progn
          (setq server (clime-serve clime-test--serve-app :port port))
          (let* ((url-request-method "GET")
                 (buf (url-retrieve-synchronously
                       (format "http://127.0.0.1:%d/health" port) t nil 5)))
            (unwind-protect
                (with-current-buffer buf
                  (goto-char (point-min))
                  (should (search-forward "200" nil t))
                  (goto-char (point-min))
                  (search-forward "\n\n" nil t)
                  (should (string-match-p "ok" (buffer-substring (point) (point-max)))))
              (kill-buffer buf))))
      (when server (clime-serve-stop server)))))

(ert-deftest clime-test-serve/integration-nested-with-option ()
  "Integration: GET /db/migrate?dry-run returns dry."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (let ((port 9878)
        (server nil))
    (unwind-protect
        (progn
          (setq server (clime-serve clime-test--serve-app :port port))
          (let* ((url-request-method "GET")
                 (buf (url-retrieve-synchronously
                       (format "http://127.0.0.1:%d/db/migrate?dry-run" port) t nil 5)))
            (unwind-protect
                (with-current-buffer buf
                  (goto-char (point-min))
                  (search-forward "\n\n" nil t)
                  (should (string-match-p "dry" (buffer-substring (point) (point-max)))))
              (kill-buffer buf))))
      (when server (clime-serve-stop server)))))

(ert-deftest clime-test-serve/integration-path-params ()
  "Integration: GET /agent/abc123/start returns started:abc123."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (let ((port 9879)
        (server nil))
    (unwind-protect
        (progn
          (setq server (clime-serve clime-test--serve-pathparam-app :port port))
          (let* ((url-request-method "GET")
                 (buf (url-retrieve-synchronously
                       (format "http://127.0.0.1:%d/agent/abc123/start" port) t nil 5)))
            (unwind-protect
                (with-current-buffer buf
                  (goto-char (point-min))
                  (search-forward "\n\n" nil t)
                  (should (string-match-p "started:abc123"
                                          (buffer-substring (point) (point-max)))))
              (kill-buffer buf))))
      (when server (clime-serve-stop server)))))

(ert-deftest clime-test-serve/integration-path-params-percent-encoded ()
  "Integration: percent-encoded path segment is decoded before dispatch.
Regression test for URL-decode fix (clime-azs1)."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (let ((port 9882)
        (server nil))
    (unwind-protect
        (progn
          (setq server (clime-serve clime-test--serve-pathparam-app :port port))
          (let* ((url-request-method "GET")
                 (buf (url-retrieve-synchronously
                       (format "http://127.0.0.1:%d/agent/hello%%20world/start" port) t nil 5)))
            (unwind-protect
                (with-current-buffer buf
                  (goto-char (point-min))
                  (search-forward "\n\n" nil t)
                  (should (string-match-p "started:hello world"
                                          (buffer-substring (point) (point-max)))))
              (kill-buffer buf))))
      (when server (clime-serve-stop server)))))

(ert-deftest clime-test-serve/integration-404 ()
  "Integration: GET /nonexistent returns 404."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (let ((port 9880)
        (server nil))
    (unwind-protect
        (progn
          (setq server (clime-serve clime-test--serve-app :port port))
          (let* ((url-request-method "GET")
                 (buf (url-retrieve-synchronously
                       (format "http://127.0.0.1:%d/nonexistent" port) t nil 5)))
            (unwind-protect
                (with-current-buffer buf
                  (goto-char (point-min))
                  (should (search-forward "404" nil t)))
              (kill-buffer buf))))
      (when server (clime-serve-stop server)))))

(ert-deftest clime-test-serve/integration-introspection ()
  "Integration: GET /_routes returns command listing."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (let ((port 9881)
        (server nil))
    (unwind-protect
        (progn
          (setq server (clime-serve clime-test--serve-app :port port))
          (let* ((url-request-method "GET")
                 (buf (url-retrieve-synchronously
                       (format "http://127.0.0.1:%d/_routes" port) t nil 5)))
            (unwind-protect
                (with-current-buffer buf
                  (goto-char (point-min))
                  (search-forward "\n\n" nil t)
                  (let ((body (buffer-substring (point) (point-max))))
                    (should (string-match-p "/health" body))
                    (should (string-match-p "/db/migrate" body))))
              (kill-buffer buf))))
      (when server (clime-serve-stop server)))))

;;; ─── Path Walking (additional) ───────────────────────────────────────

(ert-deftest clime-test-serve/walk-path-list-correct ()
  "Walk builds correct :path list including root."
  (let* ((tree (clime--prepare-tree clime-test--serve-app))
         (result (clime-serve--walk-path tree '("db" "migrate")))
         (path (plist-get result :path)))
    ;; Path includes root app name, group, and command
    (should (equal (car path) (clime-node-name tree)))
    (should (member "db" path))
    (should (member "migrate" path))))

(ert-deftest clime-test-serve/walk-group-without-handler ()
  "Walking to a group (no handler) — walk succeeds but dispatch should 404."
  (let* ((tree (clime--prepare-tree clime-test--serve-app))
         (result (clime-serve--walk-path tree '("db"))))
    ;; Walk itself succeeds — node is the group
    (should (clime-group-p (plist-get result :node)))
    (should (equal (clime-node-name (plist-get result :node)) "db"))))

;;; ─── Dispatch (additional) ──────────────────────────────────────────────

(ert-deftest clime-test-serve/dispatch-group-no-handler-404 ()
  "Dispatching to a group with no handler returns 404."
  (let ((result (clime-serve--dispatch clime-test--serve-app '("db") nil)))
    (should (equal (plist-get result :status) 404))))

(ert-deftest clime-test-serve/dispatch-missing-required-arg-400 ()
  "Missing required arg triggers usage error → 400."
  (let ((result (clime-serve--dispatch clime-test--serve-app
                                       '("db" "seed") nil)))
    ;; seed requires 'file' arg — not provided
    (should (equal (plist-get result :status) 400))))

(ert-deftest clime-test-serve/dispatch-type-coercion ()
  "Typed option values are coerced through finalize pipeline."
  (let ((result (clime-serve--dispatch clime-test--serve-typed-app
                                       '("count")
                                       '(("limit" . "25")))))
    (should (equal (plist-get result :status) 200))
    (should (string-match-p "limit=25" (plist-get result :body)))))

(ert-deftest clime-test-serve/dispatch-type-default ()
  "Default values applied when param not provided."
  (let ((result (clime-serve--dispatch clime-test--serve-typed-app
                                       '("count") nil)))
    (should (equal (plist-get result :status) 200))
    (should (string-match-p "limit=10" (plist-get result :body)))))

(ert-deftest clime-test-serve/dispatch-empty-path-root ()
  "Empty path dispatches to root — no handler → 404."
  (let ((result (clime-serve--dispatch clime-test--serve-app '() nil)))
    (should (equal (plist-get result :status) 404))))

;;; ─── Values Seeding (additional) ────────────────────────────────────────

(ert-deftest clime-test-serve/seed-values-multiple-params ()
  "Multiple params all seeded into values map."
  (let* ((node (clime-make-command
                :name "seed" :handler #'ignore
                :args (list (clime-make-arg :name 'file))
                :options (list (clime-make-option :name 'limit :flags '("--limit"))
                               (clime-make-option :name 'verbose :flags '("--verbose")))))
         (values (clime-serve--seed-values nil
                   '(("file" . "data.sql") ("limit" . "10") ("verbose" . "true")) node))
         (file-entry (clime-values-get values 'file))
         (limit-entry (clime-values-get values 'limit)))
    (should (equal (plist-get file-entry :value) "data.sql"))
    (should (equal (plist-get limit-entry :value) "10"))
    (should (clime-values-get values 'verbose))))

(ert-deftest clime-test-serve/seed-values-preserves-walk-values ()
  "Seeding preserves values already set by path walking."
  (let* ((tree (clime--prepare-tree clime-test--serve-pathparam-app))
         (node (plist-get (clime-dispatch-walk-path tree '("agent" "abc" "stop")) :node))
         (walk-values (clime-values-set nil 'id "abc" 'user))
         (values (clime-serve--seed-values walk-values '(("force" . "true")) node)))
    (should (equal (clime-values-value values 'id) "abc"))
    (should (equal (clime-values-value values 'force) "true"))))

;;; ─── Query String Parsing (additional) ──────────────────────────────────

(ert-deftest clime-test-serve/parse-query-string-value-with-equals ()
  "Query value containing = is preserved."
  (let ((params (clime-serve--parse-query-string "expr=a=b")))
    ;; Split on the first = only; the rest is the value.
    (should (equal "a=b" (cdr (assoc "expr" params))))))

;;; ─── JSON Body Parsing (additional) ─────────────────────────────────────

(ert-deftest clime-test-serve/parse-json-body-array-returns-nil ()
  "JSON array (not object) returns nil."
  (should (null (clime-serve--parse-json-body "[1,2,3]"))))

(ert-deftest clime-test-serve/parse-json-body-nested-object ()
  "Nested JSON object values preserved as-is."
  (let ((params (clime-serve--parse-json-body "{\"config\":{\"a\":1}}")))
    (should (assoc "config" params))
    ;; Nested value is an alist
    (should (listp (cdr (assoc "config" params))))))

;;; ─── Introspection (additional) ─────────────────────────────────────────

(ert-deftest clime-test-serve/introspection-lists-commands ()
  "Introspection body contains all visible command paths."
  (let* ((result (clime-serve--dispatch clime-test--serve-app
                                         '("_routes") nil))
         (body (plist-get result :body)))
    (should (string-match-p "/health" body))
    (should (string-match-p "/db/migrate" body))
    (should (string-match-p "/db/seed" body))))

(ert-deftest clime-test-serve/introspection-excludes-hidden ()
  "Introspection excludes hidden commands."
  (let* ((result (clime-serve--dispatch clime-test--serve-hidden-app
                                         '("_routes") nil))
         (body (plist-get result :body)))
    (should (string-match-p "/visible" body))
    (should-not (string-match-p "/secret" body))))

(ert-deftest clime-test-serve/introspection-includes-help-text ()
  "Introspection includes command help text."
  (let* ((result (clime-serve--dispatch clime-test--serve-app
                                         '("_routes") nil))
         (body (plist-get result :body)))
    (should (string-match-p "Health check" body))
    (should (string-match-p "Run migrations" body))))

;;; ─── API: /_api/meta ────────────────────────────────────────────────────

(ert-deftest clime-test-serve/api-meta-returns-structured ()
  "/_api/meta returns app name, version, help via clime-out."
  (skip-unless (featurep 'clime-serve))
  (let* ((clime-out--active-format (clime-make-output-format
                                    :name 'json :flags '("--json")))
         (result (clime-serve--dispatch clime-test--serve-app
                                         '("_api" "meta") nil))
         (json-object-type 'alist)
         (json-key-type 'string)
         (parsed (clime-test-json-only-item (plist-get result :body))))
    (should (equal (plist-get result :status) 200))
    (should (equal (cdr (assoc "name" parsed)) "clime-test--serve-app"))
    (should (equal (cdr (assoc "version" parsed)) "1.0"))))

(ert-deftest clime-test-serve/api-meta-text-format ()
  "/_api/meta in text mode outputs via default format."
  (skip-unless (featurep 'clime-serve))
  (let* ((result (clime-serve--dispatch clime-test--serve-app
                                         '("_api" "meta") nil))
         (body (plist-get result :body)))
    (should (equal (plist-get result :status) 200))
    (should (string-match-p "clime-test--serve-app" body))))

;;; ─── API: /_api/commands ───────────────────────────────────────────────

(ert-deftest clime-test-serve/api-commands-returns-tree ()
  "/_api/commands returns recursive command tree."
  (skip-unless (featurep 'clime-serve))
  (let* ((clime-out--active-format (clime-make-output-format
                                    :name 'json :flags '("--json")))
         (result (clime-serve--dispatch clime-test--serve-app
                                         '("_api" "commands") nil))
         (json-object-type 'alist)
         (json-key-type 'string)
         (parsed (clime-test-json-only-item (plist-get result :body)))
         (commands (cdr (assoc "commands" parsed))))
    (should (equal (plist-get result :status) 200))
    ;; Should have health and db group
    (should (cl-some (lambda (c) (equal (cdr (assoc "name" c)) "health")) commands))
    (should (cl-some (lambda (c) (equal (cdr (assoc "name" c)) "db")) commands))))

(ert-deftest clime-test-serve/api-commands-includes-options ()
  "/_api/commands tree includes option metadata."
  (skip-unless (featurep 'clime-serve))
  (let* ((clime-out--active-format (clime-make-output-format
                                    :name 'json :flags '("--json")))
         (result (clime-serve--dispatch clime-test--serve-app
                                         '("_api" "commands") nil))
         (json-object-type 'alist)
         (json-key-type 'string)
         (parsed (clime-test-json-only-item (plist-get result :body)))
         (commands (cdr (assoc "commands" parsed)))
         (db (cl-find-if (lambda (c) (equal (cdr (assoc "name" c)) "db")) commands))
         (children (cdr (assoc "children" db)))
         (migrate (cl-find-if (lambda (c) (equal (cdr (assoc "name" c)) "migrate")) children))
         (options (cdr (assoc "options" migrate))))
    ;; migrate has --dry-run option
    (should (cl-some (lambda (o) (equal (cdr (assoc "name" o)) "dry-run")) options))))

(ert-deftest clime-test-serve/api-commands-includes-args ()
  "/_api/commands tree includes arg metadata."
  (skip-unless (featurep 'clime-serve))
  (let* ((clime-out--active-format (clime-make-output-format
                                    :name 'json :flags '("--json")))
         (result (clime-serve--dispatch clime-test--serve-app
                                         '("_api" "commands") nil))
         (json-object-type 'alist)
         (json-key-type 'string)
         (parsed (clime-test-json-only-item (plist-get result :body)))
         (commands (cdr (assoc "commands" parsed)))
         (db (cl-find-if (lambda (c) (equal (cdr (assoc "name" c)) "db")) commands))
         (children (cdr (assoc "children" db)))
         (seed (cl-find-if (lambda (c) (equal (cdr (assoc "name" c)) "seed")) children))
         (args (cdr (assoc "args" seed))))
    ;; seed has required 'file' arg
    (should (cl-some (lambda (a)
                       (and (equal (cdr (assoc "name" a)) "file")
                            (not (eq (cdr (assoc "required" a)) :json-false))))
                     args))))

(ert-deftest clime-test-serve/api-commands-preserves-choices-presence ()
  "/_api/commands omits absent choices and preserves declared choices."
  (skip-unless (featurep 'clime-serve))
  (let* ((app (eval '(clime-app clime-test--serve-choices-app
                      (clime-command inspect
                        (clime-option format ("--format")
                          :choices '("json" "text"))
                        (clime-arg target :choices '("one" "two"))
                        (clime-handler (_ctx) "ok")))))
         (_ (clime-serve--inject-api-commands app))
         (result (clime-serve--dispatch app '("_api" "commands") nil))
         (json-object-type 'alist)
         (json-key-type 'string)
         (commands (cdr (assoc "commands"
                               (clime-test-json-only-item (plist-get result :body)))))
         (inspect (aref commands 0))
         (option (aref (cdr (assoc "options" inspect)) 0))
         (arg (aref (cdr (assoc "args" inspect)) 0)))
    (should (equal (plist-get result :status) 200))
    (should (equal (cdr (assoc "choices" option)) ["json" "text"]))
    (should (equal (cdr (assoc "choices" arg)) ["one" "two"]))
    (let* ((base-result (clime-serve--dispatch clime-test--serve-app
                                                '("_api" "commands") nil))
           (base-commands
            (cdr (assoc "commands"
                        (clime-test-json-only-item (plist-get base-result :body)))))
           (db (cl-find-if (lambda (command)
                             (equal (cdr (assoc "name" command)) "db"))
                           base-commands))
           (migrate (cl-find-if (lambda (command)
                                  (equal (cdr (assoc "name" command)) "migrate"))
                                (cdr (assoc "children" db))))
           (seed (cl-find-if (lambda (command)
                               (equal (cdr (assoc "name" command)) "seed"))
                             (cdr (assoc "children" db))))
           (choiceless-option (aref (cdr (assoc "options" migrate)) 0))
           (choiceless-arg (aref (cdr (assoc "args" seed)) 0)))
      (should-not (assoc "choices" choiceless-option))
      (should-not (assoc "choices" choiceless-arg)))))

(ert-deftest clime-test-serve/api-commands-excludes-hidden ()
  "/_api/commands excludes hidden commands."
  (skip-unless (featurep 'clime-serve))
  (let* ((clime-out--active-format (clime-make-output-format
                                    :name 'json :flags '("--json")))
         (result (clime-serve--dispatch clime-test--serve-hidden-app
                                         '("_api" "commands") nil))
         (json-object-type 'alist)
         (json-key-type 'string)
         (parsed (clime-test-json-only-item (plist-get result :body)))
         (commands (cdr (assoc "commands" parsed))))
    (should (cl-some (lambda (c) (equal (cdr (assoc "name" c)) "visible")) commands))
    (should-not (cl-some (lambda (c) (equal (cdr (assoc "name" c)) "secret")) commands))))

(ert-deftest clime-test-serve/api-commands-node-type ()
  "/_api/commands nodes have correct type field."
  (skip-unless (featurep 'clime-serve))
  (let* ((clime-out--active-format (clime-make-output-format
                                    :name 'json :flags '("--json")))
         (result (clime-serve--dispatch clime-test--serve-app
                                         '("_api" "commands") nil))
         (json-object-type 'alist)
         (json-key-type 'string)
         (parsed (clime-test-json-only-item (plist-get result :body)))
         (commands (cdr (assoc "commands" parsed)))
         (health (cl-find-if (lambda (c) (equal (cdr (assoc "name" c)) "health")) commands))
         (db (cl-find-if (lambda (c) (equal (cdr (assoc "name" c)) "db")) commands)))
    (should (equal (cdr (assoc "type" health)) "command"))
    (should (equal (cdr (assoc "type" db)) "group"))))

;;; ─── API: /_api/commands/PATH ──────────────────────────────────────────

(ert-deftest clime-test-serve/api-command-detail ()
  "/_api/commands/db/migrate returns single command detail."
  (skip-unless (featurep 'clime-serve))
  (let* ((clime-out--active-format (clime-make-output-format
                                    :name 'json :flags '("--json")))
         (result (clime-serve--dispatch clime-test--serve-app
                                         '("_api" "commands" "db" "migrate") nil))
         (json-object-type 'alist)
         (json-key-type 'string)
         (parsed (clime-test-json-only-item (plist-get result :body))))
    (should (equal (plist-get result :status) 200))
    (should (equal (cdr (assoc "name" parsed)) "migrate"))
    (should (equal (cdr (assoc "help" parsed)) "Run migrations"))))

(ert-deftest clime-test-serve/api-command-detail-includes-hidden-serve-command ()
  "/_api/commands/PATH preserves detail for hidden serve commands."
  (skip-unless (featurep 'clime-serve))
  (let* ((result (clime-serve--dispatch clime-test--serve-hidden-app
                                         '("_api" "commands" "secret") nil))
         (json-object-type 'alist)
         (json-key-type 'string)
         (parsed (clime-test-json-only-item (plist-get result :body))))
    (should (equal (plist-get result :status) 200))
    (should (equal (cdr (assoc "name" parsed)) "secret"))))

(ert-deftest clime-test-serve/api-command-detail-group ()
  "/_api/commands/db returns group detail with children."
  (skip-unless (featurep 'clime-serve))
  (let* ((clime-out--active-format (clime-make-output-format
                                    :name 'json :flags '("--json")))
         (result (clime-serve--dispatch clime-test--serve-app
                                         '("_api" "commands" "db") nil))
         (json-object-type 'alist)
         (json-key-type 'string)
         (parsed (clime-test-json-only-item (plist-get result :body))))
    (should (equal (plist-get result :status) 200))
    (should (equal (cdr (assoc "name" parsed)) "db"))
    (should (equal (cdr (assoc "type" parsed)) "group"))
    (should (cdr (assoc "children" parsed)))))

(ert-deftest clime-test-serve/api-command-detail-404 ()
  "/_api/commands/nonexistent returns 404."
  (skip-unless (featurep 'clime-serve))
  (let ((result (clime-serve--dispatch clime-test--serve-app
                                        '("_api" "commands" "nonexistent") nil)))
    (should (equal (plist-get result :status) 404))))

(ert-deftest clime-test-serve/api-unknown-endpoint-404 ()
  "/_api/unknown returns 404."
  (skip-unless (featurep 'clime-serve))
  (let ((result (clime-serve--dispatch clime-test--serve-app
                                        '("_api" "bogus") nil)))
    (should (equal (plist-get result :status) 404))))

;;; ─── API: option serialization ─────────────────────────────────────────

(ert-deftest clime-test-serve/option-to-alist-fields ()
  "Option serialization includes key fields."
  (skip-unless (featurep 'clime-serve))
  (let* ((opt (clime-make-option :name 'verbose :flags '("--verbose" "-v")
                                  :help "Be verbose" :type 'string))
         (cmd (clime-make-command :name "show" :handler #'ignore
                                  :options (list opt)))
         (app (clime-make-app :name "test"
                              :children `(("show" . ,cmd))))
         (_nodes (clime-contract-nodes
                  app :surface 'serve :tree-mode 'prepared
                  :visibility 'visible :value-mode 'declared))
         (alist (clime-serve--option-to-alist opt clime-serve--contract-policy)))
    (should (equal (cdr (assoc "name" alist)) "verbose"))
    (should (equal (cdr (assoc "help" alist)) "Be verbose"))
    (should (equal (cdr (assoc "flags" alist)) ["--verbose" "-v"]))))

(ert-deftest clime-test-serve/arg-to-alist-fields ()
  "Arg serialization includes key fields."
  (skip-unless (featurep 'clime-serve))
  (let* ((arg (clime-arg--create :name 'file :help "Input file"
                                  :type 'string :required t))
         (cmd (clime-make-command :name "show" :handler #'ignore
                                  :args (list arg)))
         (app (clime-make-app :name "test"
                              :children `(("show" . ,cmd))))
         (_nodes (clime-contract-nodes
                  app :surface 'serve :tree-mode 'prepared
                  :visibility 'visible :value-mode 'declared))
         (alist (clime-serve--arg-to-alist arg clime-serve--contract-policy)))
    (should (equal (cdr (assoc "name" alist)) "file"))
    (should (equal (cdr (assoc "help" alist)) "Input file"))
    (should (equal (cdr (assoc "required" alist)) t))))

;;; ─── API: integration test ─────────────────────────────────────────────

(ert-deftest clime-test-serve/integration-api-meta ()
  "Integration: GET /_api/meta returns app data over HTTP."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (let ((port 9883)
        (server nil))
    (unwind-protect
        (progn
          (setq server (clime-serve clime-test--serve-app :port port))
          (let* ((url-request-method "GET")
                 (buf (url-retrieve-synchronously
                       (format "http://127.0.0.1:%d/_api/meta" port) t nil 5)))
            (unwind-protect
                (with-current-buffer buf
                  (goto-char (point-min))
                  (search-forward "\n\n" nil t)
                  (let ((body (buffer-substring (point) (point-max))))
                    (should (string-match-p "clime-test--serve-app" body))))
              (kill-buffer buf))))
      (when server (clime-serve-stop server)))))

;;; ─── Path Suffix Format Selection ─────────────────────────────────────

(ert-deftest clime-test-serve/suffix-json-activates-format ()
  "GET /list.json → JSON body via output format, Content-Type application/json."
  (skip-unless (featurep 'clime-serve))
  (let* ((result (clime-serve--dispatch clime-test--serve-fmt-app
                                         '("list.json") nil))
         (body (plist-get result :body))
         (ct   (plist-get result :content-type)))
    (should (equal (plist-get result :status) 200))
    ;; Body should be JSON-encoded (the handler calls clime-out with alist)
    (should (let ((parsed (clime-test-json-only-item body)))
              (equal (cdr (assq 'items parsed)) [1 2 3])))
    (should (equal ct "application/json"))))

(ert-deftest clime-test-serve/no-suffix-text-format ()
  "GET /list (no suffix) → text body, Content-Type text/plain."
  (skip-unless (featurep 'clime-serve))
  (let* ((result (clime-serve--dispatch clime-test--serve-fmt-app
                                         '("list") nil))
         (ct (plist-get result :content-type)))
    (should (equal (plist-get result :status) 200))
    (should (equal ct "text/plain; charset=utf-8"))))

(ert-deftest clime-test-serve/unknown-suffix-literal ()
  "GET /list.xml with no xml format → 404 (literal segment, no match)."
  (skip-unless (featurep 'clime-serve))
  (let* ((result (clime-serve--dispatch clime-test--serve-fmt-app
                                         '("list.xml") nil)))
    ;; .xml is not a registered format → segment stays as 'list.xml'
    ;; → no command named 'list.xml' → 404
    (should (equal (plist-get result :status) 404))))

(ert-deftest clime-test-serve/nested-path-suffix ()
  "GET /db/status.json → JSON body for nested command."
  (skip-unless (featurep 'clime-serve))
  (let* ((result (clime-serve--dispatch clime-test--serve-fmt-app
                                         '("db" "status.json") nil))
         (body (plist-get result :body))
         (ct   (plist-get result :content-type)))
    (should (equal (plist-get result :status) 200))
    (should (let ((parsed (clime-test-json-only-item body)))
              (equal (cdr (assq 'status parsed)) "ok")))
    (should (equal ct "application/json"))))

(ert-deftest clime-test-serve/suffix-only-last-segment ()
  "Suffix stripping applies only to the last path segment, not intermediate ones."
  (skip-unless (featurep 'clime-serve))
  ;; 'db.json' is not a group → 404 (suffix only stripped from last segment)
  (let* ((result (clime-serve--dispatch clime-test--serve-fmt-app
                                         '("db.json" "status") nil)))
    (should (equal (plist-get result :status) 404))))

(ert-deftest clime-test-serve/api-meta-defaults-json ()
  "/_api/meta returns JSON without .json suffix (default format on _api group)."
  (skip-unless (featurep 'clime-serve))
  (let* ((result (clime-serve--dispatch clime-test--serve-fmt-app
                                         '("_api" "meta") nil))
         (body (plist-get result :body))
         (ct   (plist-get result :content-type)))
    (should (equal (plist-get result :status) 200))
    ;; Should parse as JSON
    (should (let ((parsed (clime-test-json-only-item body)))
              (stringp (cdr (assq 'name parsed)))))
    (should (equal ct "application/json"))))

(ert-deftest clime-test-serve/no-formats-no-stripping ()
  "App without output formats: .json suffix is literal, no stripping."
  (skip-unless (featurep 'clime-serve))
  ;; clime-test--serve-app has no output formats declared
  (let* ((result (clime-serve--dispatch clime-test--serve-app
                                         '("health.json") nil)))
    ;; No formats registered → suffix is literal → no command 'health.json' → 404
    (should (equal (plist-get result :status) 404))))

(ert-deftest clime-test-serve/content-type-text-default ()
  "Dispatch without suffix returns text/plain content-type."
  (skip-unless (featurep 'clime-serve))
  (let* ((result (clime-serve--dispatch clime-test--serve-fmt-app
                                         '("list") nil))
         (ct (plist-get result :content-type)))
    (should (equal ct "text/plain; charset=utf-8"))))

;;; ─── Suffix Helpers (unit) ─────────────────────────────────────────────

(ert-deftest clime-test-serve/extract-suffix-match ()
  "extract-suffix strips known extension and returns format."
  (skip-unless (featurep 'clime-serve))
  (let* ((result (clime-serve--extract-suffix '("list.json")
                                               clime-test--serve-fmt-app)))
    (should (equal (car result) '("list")))
    (should (eq (clime-output-format-name (cdr result)) 'json))))

(ert-deftest clime-test-serve/extract-suffix-no-match ()
  "extract-suffix returns original segments when extension unknown."
  (skip-unless (featurep 'clime-serve))
  (let* ((result (clime-serve--extract-suffix '("list.xml")
                                               clime-test--serve-fmt-app)))
    (should (equal (car result) '("list.xml")))
    (should (null (cdr result)))))

(ert-deftest clime-test-serve/extract-suffix-no-dot ()
  "extract-suffix returns original segments when no dot in last segment."
  (skip-unless (featurep 'clime-serve))
  (let* ((result (clime-serve--extract-suffix '("list")
                                               clime-test--serve-fmt-app)))
    (should (equal (car result) '("list")))
    (should (null (cdr result)))))

(ert-deftest clime-test-serve/extract-suffix-no-formats ()
  "extract-suffix skips entirely when app has no output formats."
  (skip-unless (featurep 'clime-serve))
  (let* ((result (clime-serve--extract-suffix '("health.json")
                                               clime-test--serve-app)))
    (should (equal (car result) '("health.json")))
    (should (null (cdr result)))))

(ert-deftest clime-test-serve/extract-suffix-nested ()
  "extract-suffix only touches the last segment."
  (skip-unless (featurep 'clime-serve))
  (let* ((result (clime-serve--extract-suffix '("db" "status.json")
                                               clime-test--serve-fmt-app)))
    (should (equal (car result) '("db" "status")))
    (should (eq (clime-output-format-name (cdr result)) 'json))))

(ert-deftest clime-test-serve/content-type-for-format-json ()
  "content-type helper returns application/json for json format."
  (skip-unless (featurep 'clime-serve))
  (let ((fmt (clime-make-output-format :name 'json)))
    (should (equal (clime-serve--content-type-for-format fmt)
                   "application/json"))))

(ert-deftest clime-test-serve/content-type-for-format-nil ()
  "content-type helper returns text/plain for nil."
  (skip-unless (featurep 'clime-serve))
  (should (equal (clime-serve--content-type-for-format nil)
                 "text/plain; charset=utf-8")))

(ert-deftest clime-test-serve/content-type-for-format-html ()
  "content-type helper returns text/html for html format."
  (skip-unless (featurep 'clime-serve))
  (let ((fmt (clime-make-output-format :name 'html)))
    (should (equal (clime-serve--content-type-for-format fmt)
                   "text/html"))))

;;; ─── Suffix + other features ───────────────────────────────────────────

(ert-deftest clime-test-serve/suffix-with-path-params ()
  "Suffix works with path params: /agent/42/start.json."
  (skip-unless (featurep 'clime-serve))
  ;; pathparam app has no output formats → suffix is literal
  ;; Verify no crash and 404 (no format registered)
  (let* ((result (clime-serve--dispatch clime-test--serve-pathparam-app
                                         '("agent" "42" "start.json") nil)))
    (should (equal (plist-get result :status) 404))))

(ert-deftest clime-test-serve/api-defaults-to-json-without-app-format ()
  "/_api/meta on app WITHOUT a JSON format still returns JSON.
The _api group auto-declares json, so introspection endpoints default to
application/json even when the app registers no output formats."
  (skip-unless (featurep 'clime-serve))
  ;; clime-test--serve-app has no output-formats → _api still defaults to json
  (let* ((result (clime-serve--dispatch clime-test--serve-app
                                         '("_api" "meta") nil))
         (ct (plist-get result :content-type))
         (body (plist-get result :body)))
    (should (equal (plist-get result :status) 200))
    (should (equal ct "application/json"))
    ;; Body must be valid JSON with the expected app metadata
    (let ((parsed (clime-test-json-only-item body)))
      (should (equal (cdr (assq 'name parsed)) "clime-test--serve-app")))))

(ert-deftest clime-test-serve/api-commands-defaults-to-json-without-app-format ()
  "/_api/commands on app WITHOUT a JSON format returns parseable JSON."
  (skip-unless (featurep 'clime-serve))
  (let* ((result (clime-serve--dispatch clime-test--serve-app
                                         '("_api" "commands") nil))
         (ct (plist-get result :content-type))
         (body (plist-get result :body)))
    (should (equal (plist-get result :status) 200))
    (should (equal ct "application/json"))
    (let ((parsed (clime-test-json-only-item body)))
      (should (assq 'commands parsed)))))

(ert-deftest clime-test-serve/api-honors-app-json-format ()
  "/_api/meta on app WITH a registered json format still returns JSON."
  (skip-unless (featurep 'clime-serve))
  (let* ((result (clime-serve--dispatch clime-test--serve-fmt-app
                                         '("_api" "meta") nil))
         (ct (plist-get result :content-type))
         (body (plist-get result :body)))
    (should (equal (plist-get result :status) 200))
    (should (equal ct "application/json"))
    (should (json-read-from-string body))))

(ert-deftest clime-test-serve/api-group-auto-declares-json ()
  "The injected _api group carries a json output-format in its slot."
  (skip-unless (featurep 'clime-serve))
  (let* ((api (cdr (assoc "_api" (clime-group-children clime-test--serve-app))))
         (fmt (and api (cl-find 'json (clime-group-output-formats api)
                                :key #'clime-output-format-name))))
    (should api)
    (should (clime-output-format-p fmt))))

(ert-deftest clime-test-serve/suffix-404-has-content-type ()
  "404 responses include content-type text/plain."
  (skip-unless (featurep 'clime-serve))
  (let* ((result (clime-serve--dispatch clime-test--serve-fmt-app
                                         '("nonexistent.json") nil))
         (ct (plist-get result :content-type)))
    (should (equal (plist-get result :status) 404))
    (should (equal ct "text/plain; charset=utf-8"))))

(ert-deftest clime-test-serve/default-format-arg-overrides ()
  "Explicit default-format arg is used when no suffix present."
  (skip-unless (featurep 'clime-serve))
  (let* ((json-fmt (cl-find 'json (clime-app-output-formats clime-test--serve-fmt-app)
                             :key #'clime-output-format-name))
         (result (clime-serve--dispatch clime-test--serve-fmt-app
                                         '("list") nil json-fmt))
         (body (plist-get result :body))
         (ct   (plist-get result :content-type)))
    (should (equal (plist-get result :status) 200))
    (should (let ((parsed (clime-test-json-only-item body)))
              (equal (cdr (assq 'items parsed)) [1 2 3])))
    (should (equal ct "application/json"))))

;;; ─── Backward compat ───────────────────────────────────────────────────

(ert-deftest clime-test-serve/routes-still-works ()
  "/_routes plain text introspection still works."
  (skip-unless (featurep 'clime-serve))
  (let* ((result (clime-serve--dispatch clime-test--serve-app
                                         '("_routes") nil))
         (body (plist-get result :body)))
    (should (equal (plist-get result :status) 200))
    (should (string-match-p "/health" body))))

;;; ─── Query String URL-decoding ──────────────────────────────────────────

(ert-deftest clime-test-serve/query-parse-url-decodes-values ()
  "Query string values with percent-encoding are decoded."
  (skip-unless (featurep 'clime-serve))
  (let ((params (clime-serve--parse-query-string "name=hello%20world&path=%2Ffoo%2Fbar")))
    (should (equal (cdr (assoc "name" params)) "hello world"))
    (should (equal (cdr (assoc "path" params)) "/foo/bar"))))

(ert-deftest clime-test-serve/query-parse-url-decodes-keys ()
  "Query string keys with percent-encoding are decoded."
  (skip-unless (featurep 'clime-serve))
  (let ((params (clime-serve--parse-query-string "my%20key=val")))
    (should (equal (cdr (assoc "my key" params)) "val"))))

(ert-deftest clime-test-serve/query-parse-url-decodes-bare-key ()
  "Bare query param key (no =) is URL-decoded."
  (skip-unless (featurep 'clime-serve))
  (let ((params (clime-serve--parse-query-string "verbose&my%20flag")))
    (should (equal (cdr (assoc "my flag" params)) t))))

;;; ─── Double Injection Guard ────────────────────────────────────────────

(ert-deftest clime-test-serve/inject-api-commands-idempotent ()
  "Calling inject-api-commands twice does not duplicate _api."
  (skip-unless (featurep 'clime-serve))
  (let ((app (copy-sequence clime-test--serve-app)))
    ;; Simulate: inject twice
    (clime-serve--inject-api-commands app)
    (let ((count-before (length (clime-group-children app))))
      (clime-serve--inject-api-commands app)
      (should (equal count-before (length (clime-group-children app)))))))

;;; ─── Default-format resolution (clime-serve--resolve-format) ──────────

(defun clime-test--serve-json-fmt ()
  "Return the json `clime-output-format' registered on the fmt test app."
  (cl-find 'json (clime-app-output-formats clime-test--serve-fmt-app)
           :key #'clime-output-format-name))

(ert-deftest clime-test-serve/resolve-format-nil ()
  "Nil default-format resolves to nil (text behavior)."
  (skip-unless (featurep 'clime-serve))
  (should (null (clime-serve--resolve-format clime-test--serve-fmt-app nil))))

(ert-deftest clime-test-serve/resolve-format-symbol ()
  "A registered format-name symbol resolves to its format struct."
  (skip-unless (featurep 'clime-serve))
  (let ((fmt (clime-serve--resolve-format clime-test--serve-fmt-app 'json)))
    (should (clime-output-format-p fmt))
    (should (eq (clime-output-format-name fmt) 'json))))

(ert-deftest clime-test-serve/resolve-format-struct-passthrough ()
  "A format struct is returned as-is."
  (skip-unless (featurep 'clime-serve))
  (let ((fmt (clime-test--serve-json-fmt)))
    (should (eq (clime-serve--resolve-format clime-test--serve-fmt-app fmt)
                fmt))))

(ert-deftest clime-test-serve/resolve-format-unknown-errors ()
  "An unregistered format name signals an error."
  (skip-unless (featurep 'clime-serve))
  (should-error (clime-serve--resolve-format clime-test--serve-fmt-app 'xml)))

;;; ─── Default-format bare-route dispatch ────────────────────────────────

(ert-deftest clime-test-serve/default-format-bare-route-json ()
  "A bare route (no .ext suffix) honors the default-format → JSON."
  (skip-unless (featurep 'clime-serve))
  (let* ((fmt (clime-test--serve-json-fmt))
         (result (clime-serve--dispatch clime-test--serve-fmt-app
                                        '("list") nil fmt)))
    (should (equal (plist-get result :status) 200))
    (should (equal (plist-get result :content-type) "application/json"))
    (should (let ((parsed (clime-test-json-only-item (plist-get result :body))))
              (equal (cdr (assq 'items parsed)) [1 2 3])))))

;;; ─── Auth gate (clime-serve--auth-gate / --unauthorized) ───────────────

(ert-deftest clime-test-serve/auth-gate-nil-ungated ()
  "Nil auth never gates (returns nil → request proceeds)."
  (skip-unless (featurep 'clime-serve))
  (should (null (clime-serve--auth-gate nil '(:path "/x") nil))))

(ert-deftest clime-test-serve/auth-gate-allow ()
  "An allowing predicate (non-nil return) does not gate."
  (skip-unless (featurep 'clime-serve))
  (should (null (clime-serve--auth-gate (lambda (_req) t) '(:path "/x") nil))))

(ert-deftest clime-test-serve/auth-gate-reject-text ()
  "A rejecting predicate with no format → 401 text/plain."
  (skip-unless (featurep 'clime-serve))
  (let ((r (clime-serve--auth-gate (lambda (_req) nil) '(:path "/x") nil)))
    (should (equal (plist-get r :status) 401))
    (should (equal (plist-get r :content-type) "text/plain; charset=utf-8"))
    (should (string-match-p "Unauthorized" (plist-get r :body)))))

(ert-deftest clime-test-serve/auth-gate-reject-json-envelope ()
  "A rejecting predicate with the json format → 401, application/json, and a
JSON body equivalent to ((error . \"unauthorized\"))."
  (skip-unless (featurep 'clime-serve))
  (let* ((fmt (clime-test--serve-json-fmt))
         (r (clime-serve--auth-gate (lambda (_req) nil) '(:path "/x") fmt)))
    (should (equal (plist-get r :status) 401))
    (should (equal (plist-get r :content-type) "application/json"))
    (let ((parsed (json-read-from-string (plist-get r :body))))
      (should (equal (cdr (assq 'error parsed)) "unauthorized")))))

(ert-deftest clime-test-serve/auth-predicate-sees-headers ()
  "The auth predicate receives request-info with :headers reachable, so a
later bearer-token predicate can read an Authorization entry."
  (skip-unless (featurep 'clime-serve))
  (let* ((seen nil)
         (pred (lambda (req)
                 (setq seen (plist-get req :headers))
                 (equal "Bearer sekret"
                        (cdr (assoc :AUTHORIZATION (plist-get req :headers))))))
         (req-info (list :method 'GET :path "/x"
                         :headers '((:AUTHORIZATION . "Bearer sekret"))
                         :body nil)))
    ;; Allowed because the predicate finds the Authorization header.
    (should (null (clime-serve--auth-gate pred req-info nil)))
    (should (equal seen '((:AUTHORIZATION . "Bearer sekret"))))))

;;; ─── Integration: default-format + auth (real server) ──────────────────

(defun clime-test--serve-raw-get (port path)
  "Do a bare HTTP/1.0 GET of PATH on 127.0.0.1:PORT; return the raw
response string (status line + headers + CRLFCRLF + body).  Avoids
`url.el' so a 401 response is read verbatim without auth prompts or
authinfo lookups in batch."
  (let ((proc (open-network-stream "clime-test-raw" nil "127.0.0.1" port))
        (out ""))
    (set-process-coding-system proc 'binary 'binary)
    (set-process-filter proc (lambda (_p s) (setq out (concat out s))))
    (process-send-string
     proc (format "GET %s HTTP/1.0\r\nHost: 127.0.0.1:%d\r\n\r\n" path port))
    (while (accept-process-output proc 5))
    (ignore-errors (delete-process proc))
    out))

(ert-deftest clime-test-serve/integration-default-format-json ()
  "clime-serve :default-format 'json → bare /list returns application/json."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (let ((port 9890) (server nil) (auth-sources nil))
    (unwind-protect
        (progn
          (setq server (clime-serve clime-test--serve-fmt-app
                                    :port port :default-format 'json))
          (let* ((url-request-method "GET")
                 (buf (url-retrieve-synchronously
                       (format "http://127.0.0.1:%d/list" port) t nil 5)))
            (unwind-protect
                (with-current-buffer buf
                  (goto-char (point-min))
                  (should (search-forward "200" nil t))
                  (goto-char (point-min))
                  (should (re-search-forward
                           "Content-Type: application/json" nil t))
                  (goto-char (point-min))
                  (search-forward "\n\n" nil t)
                  (let ((parsed (clime-test-json-only-item
                                 (buffer-substring (point) (point-max)))))
                    (should (equal (cdr (assq 'items parsed)) [1 2 3]))))
              (kill-buffer buf))))
      (when server (clime-serve-stop server)))))

(ert-deftest clime-test-serve/integration-auth-reject-json ()
  "clime-serve :auth reject with :default-format 'json → 401, application/json,
JSON error envelope, and the handler is never invoked."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (let ((port 9891) (server nil)
        (auth (lambda (req)
                (equal "sekret"
                       (cdr (assoc "token" (plist-get req :headers)))))))
    (unwind-protect
        (progn
          (setq server (clime-serve clime-test--serve-fmt-app
                                    :port port :default-format 'json :auth auth))
          ;; No token → rejected before dispatch (raw GET: a 401 must not
          ;; drag url.el into interactive auth / authinfo in batch).
          (let* ((resp (clime-test--serve-raw-get port "/list"))
                 (sep (string-match "\r\n\r\n" resp))
                 (head (substring resp 0 sep))
                 (body (substring resp (+ sep 4)))
                 (parsed (json-read-from-string body)))
            (should (string-match-p "\\`HTTP/[0-9.]+ 401" head))
            (should (string-match-p "Content-Type: application/json" head))
            (should (equal (cdr (assq 'error parsed)) "unauthorized"))
            ;; handler never ran → no items leaked into the body
            (should-not (string-match-p "items" body))))
      (when server (clime-serve-stop server)))))

(ert-deftest clime-test-serve/integration-auth-allow ()
  "clime-serve :auth allow (token present) → 200 and handler output."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (let ((port 9892) (server nil) (auth-sources nil)
        (events nil) (saved (clime-app-on-invocation clime-test--serve-fmt-app))
        (auth (lambda (req)
                (equal clime-test-serve--credential
                       (cdr (assoc "token" (plist-get req :headers)))))))
    (unwind-protect
        (progn
          (setf (clime-app-on-invocation clime-test--serve-fmt-app)
                (list (lambda (event) (push event events))))
          (setq server (clime-serve clime-test--serve-fmt-app
                                    :port port :default-format 'json :auth auth
                                    :consumed-params '("token")))
          (let* ((url-request-method "GET")
                 (buf (url-retrieve-synchronously
                       (format "http://127.0.0.1:%d/list?token=%s" port clime-test-serve--credential)
                       t nil 5)))
            (unwind-protect
                (with-current-buffer buf
                  (goto-char (point-min))
                  (should (search-forward "200" nil t))
                  (goto-char (point-min))
                  (search-forward "\n\n" nil t)
                  (let ((parsed (clime-test-json-only-item
                                 (buffer-substring (point) (point-max)))))
                    (should (equal (cdr (assq 'items parsed)) [1 2 3]))))
              (kill-buffer buf)))
          (should (= 1 (length events)))
          (let* ((event (car events)) (ctx (clime-invocation-event-context event)))
            (should-not (plist-member (clime-invocation-event-provided-params event) 'token))
            (should-not (string-match-p clime-test-serve--credential
                                        (prin1-to-string (list (clime-context-params ctx)
                                                              (clime-context-request ctx)
                                                              (clime-invocation-event-params event)))))))
      (setf (clime-app-on-invocation clime-test--serve-fmt-app) saved)
      (when server (clime-serve-stop server)))))

(ert-deftest clime-test-serve/integration-nil-auth-ungated ()
  "clime-serve with no :auth serves without gating (200)."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (let ((port 9893) (server nil) (auth-sources nil))
    (unwind-protect
        (progn
          (setq server (clime-serve clime-test--serve-fmt-app
                                    :port port :default-format 'json))
          (let* ((url-request-method "GET")
                 (buf (url-retrieve-synchronously
                       (format "http://127.0.0.1:%d/list" port) t nil 5)))
            (unwind-protect
                (with-current-buffer buf
                  (goto-char (point-min))
                  (should (search-forward "200" nil t)))
              (kill-buffer buf))))
      (when server (clime-serve-stop server)))))

;;; ─── HTTP header authority: real headers, never query keys ──────────
;;
;; web-server's `ws-parse' gives real headers as uppercase keyword keys and
;; query/form parameters as string keys in one alist.  Policy metadata
;; (Content-Type, Origin, Sec-Fetch-Site) must come from the keyword
;; headers only; a same-named query key stays an ordinary query input.

(ert-deftest clime-test-serve/header-lookup-reads-parsed-wire-headers ()
  "Headers exactly as `ws-parse' produces them reach the policy reader,
whatever the case of the requested name."
  (clime-test-serve--require-web-server)
  (dolist (pair '(("Origin" . "https://outside.invalid")
                  ("Sec-Fetch-Site" . "cross-site")
                  ("Content-Type" . "application/json")))
    (let ((headers (ws-parse nil (concat (car pair) ": " (cdr pair)))))
      (should (keywordp (caar headers)))
      (dolist (name (list (car pair) (downcase (car pair)) (upcase (car pair))))
        (should (equal (list name (cdr pair))
                       (list name (clime-serve--header-value headers name))))))))

(ert-deftest clime-test-serve/query-keys-never-supply-policy-headers ()
  "String query keys neither invent nor shadow a header, in either list
order."
  (clime-test-serve--require-web-server)
  (dolist (pair '(("Origin" . "https://outside.invalid")
                  ("Sec-Fetch-Site" . "cross-site")
                  ("Content-Type" . "text/plain")))
    (let* ((query (list (cons (car pair) "query-forgery")
                        (cons (downcase (car pair)) "query-forgery")))
           (wire (ws-parse nil (concat (car pair) ": " (cdr pair)))))
      (should (equal (list (car pair) nil)
                     (list (car pair) (clime-serve--header-value query (car pair)))))
      (dolist (headers (list (append query wire) (append wire query)))
        (should (equal (list (car pair) (cdr pair))
                       (list (car pair)
                             (clime-serve--header-value headers (car pair)))))))))

(ert-deftest clime-test-serve/parsed-origin-rejects-cross-site-and-allows-match ()
  "Same-origin policy consumes the parsed headers: cross-site is refused
and a matching origin is allowed."
  (clime-test-serve--require-web-server)
  (dolist (case '(("https://outside.invalid" "cross-site" 403)
                  ("http://127.0.0.1:8080" "same-origin" nil)))
    (let* ((origin (nth 0 case))
           (headers (append (ws-parse nil (concat "Origin: " origin))
                            (ws-parse nil (concat "Sec-Fetch-Site: " (nth 1 case)))))
           (request (clime-serve--request-from-web-server
                     'POST '("mutate") headers nil "127.0.0.1" 8080 nil))
           (result (clime-serve--policy-rejection '(:same-origin t) (clime-serve--invocation-request request) nil request)))
      (should (equal origin (plist-get (clime-dispatch-request-metadata (clime-test-serve--request-record request))
                                       :origin)))
      (if (nth 2 case)
          (should (and result (= (clime-dispatch-response-status result) 403)))
        (should-not result)))))

(ert-deftest clime-test-serve/parsed-content-type-allows-json-and-refuses-text ()
  "A parsed JSON content type is accepted and a parsed text/plain refused."
  (clime-test-serve--require-web-server)
  (dolist (case '(("application/json" nil) ("text/plain" 415)))
    (let* ((headers (ws-parse nil (concat "Content-Type: " (car case))))
           (request (clime-serve--request-from-web-server
                     'POST '("mutate") headers "{\"x\":1}" "127.0.0.1" 8080 nil))
           (result (clime-serve--policy-rejection
                    '(:content-types ("application/json")) (clime-serve--invocation-request request) nil request)))
      (should (equal (car case) (plist-get (clime-dispatch-request-metadata (clime-test-serve--request-record request))
                                           :content-type)))
      (if (nth 1 case)
          (should (and result (= (clime-dispatch-response-status result) 415)))
        (should-not result)))))

;; Real-socket authority cases: a listener on a fixed port so that its
;; server origin is known, handlers that count their effects, and a raw
;; client that bounds every exchange by an absolute deadline.

(defconst clime-test-serve--authority-port 9915
  "Port of the header-authority listener.")

(defvar clime-test-serve--authority-calls 0
  "Handler effects observed on the header-authority app.")

(eval '(clime-app clime-test--serve-authority-app
         :version "1.0"
         (clime-output-format json ("--json"))
         (clime-command mutate
           :adapter-policies '((http . (:methods (POST) :same-origin t)))
           (clime-option origin ("--origin") :type 'string)
           (clime-option sec-fetch-site ("--sec-fetch-site") :type 'string)
           (clime-handler (ctx)
             (cl-incf clime-test-serve--authority-calls)
             (format "mutate:%s" (or (clime-ctx-get ctx 'origin) "-"))))
         (clime-command submit
           :adapter-policies '((http . (:methods (POST)
                                        :content-types ("application/json"))))
           (clime-option name ("--name") :type 'string)
           (clime-option content-type ("--content-type") :type 'string)
           (clime-handler (ctx)
             (cl-incf clime-test-serve--authority-calls)
             (format "submit:%s:%s" (clime-ctx-get ctx 'name)
                     (or (clime-ctx-get ctx 'content-type) "-")))))
      t)

(defun clime-test-serve--raw-request (port method path headers &optional body)
  "Send one HTTP/1.1 request to 127.0.0.1:PORT; return (STATUS HEAD BODY).
HEADERS is an alist of (NAME . VALUE) strings.  The request carries
Content-Length and Connection: close.  Reading stops once the response
is complete or at an absolute five-second deadline, and the connection
is always deleted."
  (let* ((body (or body ""))
         (deadline (+ (float-time) 5))
         (out "")
         (proc (open-network-stream "clime-test-serve-raw" nil "127.0.0.1" port)))
    (unwind-protect
        (progn
          (set-process-coding-system proc 'binary 'binary)
          (set-process-filter proc (lambda (_p s) (setq out (concat out s))))
          (process-send-string
           proc (concat (format "%s %s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\n"
                                method path port)
                        (mapconcat (lambda (h) (format "%s: %s\r\n" (car h) (cdr h)))
                                   headers "")
                        (format "Content-Length: %d\r\nConnection: close\r\n\r\n"
                                (string-bytes body))
                        body))
          (while (and (< (float-time) deadline)
                      (process-live-p proc)
                      (not (clime-test-serve--response-complete-p out)))
            (accept-process-output proc 0.05)))
      (ignore-errors (delete-process proc)))
    (let ((sep (string-match "\r\n\r\n" out)))
      (unless (and sep (string-match "\\`HTTP/[0-9.]+ \\([0-9]+\\)" out))
        (error "No HTTP response on port %d before the deadline" port))
      (list (string-to-number (match-string 1 out))
            (substring out 0 sep)
            (substring out (+ sep 4))))))

(defun clime-test-serve--response-complete-p (out)
  "Return non-nil when OUT holds a whole response with its declared body."
  (let ((sep (string-match "\r\n\r\n" out)))
    (and sep
         (let ((head (substring out 0 sep)))
           (if (string-match "^Content-Length: *\\([0-9]+\\)" head)
               (>= (- (string-bytes out) (+ sep 4))
                   (string-to-number (match-string 1 head)))
             nil)))))

(defmacro clime-test-serve--with-authority-server (events &rest body)
  "Run BODY against a live header-authority listener.
EVENTS is bound to the list of invocation events, newest first.  The
effect counter starts at zero and the listener always stops."
  (declare (indent 1))
  `(progn
     (skip-unless (featurep 'clime-serve))
     (clime-test-serve--require-web-server)
     (let ((server nil)
           (,events nil)
           (saved (clime-app-on-invocation clime-test--serve-authority-app))
           (debug-on-error nil))
       (setq clime-test-serve--authority-calls 0)
       (unwind-protect
           (progn
             (setf (clime-app-on-invocation clime-test--serve-authority-app)
                   (list (lambda (e) (push e ,events))))
             (setq server (clime-serve clime-test--serve-authority-app
                                       :port clime-test-serve--authority-port
                                       :default-format 'json))
             ,@body)
         (setf (clime-app-on-invocation clime-test--serve-authority-app) saved)
         (when server (clime-serve-stop server))))))

(ert-deftest clime-test-serve/real-cross-site-origin-refused-despite-query ()
  "A real cross-site Origin and Sec-Fetch-Site are refused with 403, no
handler effect and one rejected event, though the query forges a matching
origin."
  (clime-test-serve--with-authority-server events
    (let* ((port clime-test-serve--authority-port)
           (forged (format "http://127.0.0.1:%d" port))
           (response (clime-test-serve--raw-request
                      port "POST"
                      (concat "/mutate?origin=" (url-hexify-string forged)
                              "&sec-fetch-site=same-origin")
                      '(("Origin" . "https://outside.invalid")
                        ("Sec-Fetch-Site" . "cross-site")))))
      (should (equal '(403 0) (list (car response) clime-test-serve--authority-calls)))
      (should (equal '(rejected) (mapcar #'clime-invocation-event-phase events))))))

(ert-deftest clime-test-serve/real-matching-origin-allowed ()
  "Control: a real matching Origin with same-origin fetch is served."
  (clime-test-serve--with-authority-server _events
    (let* ((port clime-test-serve--authority-port)
           (response (clime-test-serve--raw-request
                      port "POST" "/mutate"
                      `(("Origin" . ,(format "http://127.0.0.1:%d" port))
                        ("Sec-Fetch-Site" . "same-origin")))))
      (should (equal '(200 1) (list (car response) clime-test-serve--authority-calls))))))

(ert-deftest clime-test-serve/same-named-query-stays-an-ordinary-input ()
  "A query key named like a policy header is an ordinary query input: it
reaches the handler as its option and does not override the real Origin."
  (clime-test-serve--with-authority-server _events
    (let* ((port clime-test-serve--authority-port)
           (response (clime-test-serve--raw-request
                      port "POST" "/mutate?origin=query-value"
                      `(("Origin" . ,(format "http://127.0.0.1:%d" port))
                        ("Sec-Fetch-Site" . "same-origin")))))
      (should (equal '(200 1) (list (car response) clime-test-serve--authority-calls)))
      (should (string-match-p "mutate:query-value" (nth 2 response))))))

(ert-deftest clime-test-serve/real-text-content-type-refused-despite-query ()
  "A real text/plain body is refused with 415 and no handler effect, though
the query forges application/json."
  (clime-test-serve--with-authority-server _events
    (let ((response (clime-test-serve--raw-request
                     clime-test-serve--authority-port "POST"
                     "/submit?content-type=application%2Fjson"
                     '(("Content-Type" . "text/plain"))
                     "{\"name\":\"Ada\"}")))
      (should (equal '(415 0) (list (car response) clime-test-serve--authority-calls))))))

(ert-deftest clime-test-serve/real-json-content-type-accepted-despite-query ()
  "A real application/json body is served, though the query forges
text/plain; the query value stays an ordinary input."
  (clime-test-serve--with-authority-server _events
    (let ((response (clime-test-serve--raw-request
                     clime-test-serve--authority-port "POST"
                     "/submit?content-type=text%2Fplain"
                     '(("Content-Type" . "application/json"))
                     "{\"name\":\"Ada\"}")))
      (should (equal '(200 1) (list (car response) clime-test-serve--authority-calls)))
      (should (string-match-p "submit:Ada:text/plain" (nth 2 response))))))

;;; ─── URL Codec (clime-25n7) ─────────────────────────────────────────────

;; URL query and path text is decoded once from the raw request-target, as
;; strict UTF-8.  Body form params come from web-server's form accessor and
;; keep their legacy decoding; this codec makes no claim about them.

(defun clime-test-serve--url-parts (url)
  "Return URL's segments, query and error as a list."
  (list (clime-serve--url-segments url)
        (clime-serve--url-query url)
        (clime-serve--url-error url)))

(defun clime-test-serve--url-refusal (thunk)
  "Return the data of the `clime-serve-malformed-url' THUNK signals, or nil."
  (condition-case err
      (progn (funcall thunk) nil)
    (clime-serve-malformed-url (cdr err))))

(ert-deftest clime-test-serve/url-codec-utf8-text ()
  "Components decode once, as UTF-8, into Unicode text (K1/K2).
Raw octets and their percent-encoded form decode alike.  CR and LF,
U+FEFF and a valid U+FFFD are kept as they are."
  (skip-unless (featurep 'clime-serve))
  (dolist (case '(("%C3%A9" . "\u00e9") ("\303\251" . "\u00e9")
                  ("%F0%9F%98%80" . "\U0001F600") ("\360\237\230\200" . "\U0001F600")
                  ("%E6%BC%A2" . "\u6f22") ("caf%C3%A9" . "caf\u00e9")
                  ("%0D%0A" . "\r\n") ("%0D" . "\r") ("%EF%BB%BF" . "\ufeff")
                  ("%EF%BF%BD" . "\ufffd") ("plain" . "plain")))
    (should (equal (cdr case) (clime-serve--decode-component (car case))))))

(ert-deftest clime-test-serve/url-codec-refusals ()
  "Malformed escapes and invalid UTF-8 are refused with their reason (K3)."
  (skip-unless (featurep 'clime-serve))
  (dolist (case '(("%E" . malformed-escape) ("%GZ" . malformed-escape)
                  ("a%" . malformed-escape) ("%4" . malformed-escape)
                  ("%FF" . invalid-utf8) ("%C3" . invalid-utf8)
                  ("%C0%80" . invalid-utf8) ("%ED%A0%80" . invalid-utf8)
                  ("%F4%90%80%80" . invalid-utf8) ("\377" . invalid-utf8)
                  ("\303" . invalid-utf8)))
    (should (equal (list (cdr case))
                   (clime-test-serve--url-refusal
                    (lambda () (clime-serve--decode-component (car case))))))))

(ert-deftest clime-test-serve/url-codec-query-grammar ()
  "Raw delimiters split first; each field splits at its first \"=\" (K4).
Empty sequences are skipped, a bare key is a flag, the empty name is
kept, and an encoded delimiter stays inside its value, decoded once."
  (skip-unless (featurep 'clime-serve))
  (should (equal '(("a" . "b=c") ("e" . "") ("f" . t) ("" . "x")
                   ("d" . "&=%") ("p" . "%26"))
                 (clime-serve--parse-query-string
                  "&a=b=c&&e=&f&=x&d=%26%3D%25&p=%2526&")))
  (should (equal '(("a" . "1") ("a" . "2"))
                 (clime-serve--parse-query-string "a=1&a=2"))))

(ert-deftest clime-test-serve/url-codec-plus-and-slash ()
  "\"+\" is a space only in the query; %2F stays inside its segment (K6)."
  (skip-unless (featurep 'clime-serve))
  (should (equal '(("a b" . "c d") ("e" . "+"))
                 (clime-serve--parse-query-string "a+b=c+d&e=%2B")))
  (should (equal '(("x+y" "a/b" "+") nil nil)
                 (clime-test-serve--url-parts
                  (clime-serve--decode-url "/x+y/a%2Fb/%2B" nil)))))

(ert-deftest clime-test-serve/url-codec-result-atomic ()
  "A failure anywhere in the URL leaves no segments and no query.
The valid empty root stays distinct from an invalid URL."
  (skip-unless (featurep 'clime-serve))
  (should (equal '(nil nil nil)
                 (clime-test-serve--url-parts (clime-serve--decode-url "/" nil))))
  (should (equal '(("a") (("q" . "1")) nil)
                 (clime-test-serve--url-parts (clime-serve--decode-url "/a" "q=1"))))
  (should (equal '(nil nil invalid-utf8)
                 (clime-test-serve--url-parts (clime-serve--decode-url "/a/%FF" "q=1"))))
  (should (equal '(nil nil malformed-escape)
                 (clime-test-serve--url-parts (clime-serve--decode-url "/a" "q=%E")))))

;; A live listener for the codec at the real web-server boundary.  Auth sees
;; every request; the normalizer wrapper records the inputs each dispatch
;; request carries; the handlers count their effects.

(defconst clime-test-serve--url-port 9917
  "Port of the URL-codec listener.")

(defvar clime-test-serve--url-calls 0
  "Handler effects observed on the URL-codec app.")

(defvar clime-test-serve--url-auth nil
  "Request-info plists the URL-codec auth predicate saw, newest first.")

(defvar clime-test-serve--url-inputs nil
  "Inputs of each normalized request as (NAME VALUE SOURCE), newest first.")

(eval `(clime-app clime-test--serve-url-app
         :version "1.0"
         (clime-command echo
           (clime-option a ("--a"))
           (clime-option b ("--b"))
           (clime-option c ("--c"))
           (clime-option q ("--q"))
           (clime-option flag ("--flag"))
           (clime-handler (ctx)
             (cl-incf clime-test-serve--url-calls)
             (format "echo:%S" (mapcar (lambda (name) (clime-ctx-get ctx name))
                                       '(a b c q flag)))))
         (clime-group item
           (clime-arg id :required t)
           (clime-command show
             (clime-handler (ctx)
               (cl-incf clime-test-serve--url-calls)
               (format "item:%S" (clime-ctx-get ctx 'id)))))
         ;; Non-ASCII path argument and option name; the handler reports
         ;; code points, so the assertion does not depend on body encoding.
         (clime-group uni
           (clime-arg id :required t)
           (clime-command show
             (clime-option ,(intern "kéy") ("--kéy"))
             (clime-handler (ctx)
               (cl-incf clime-test-serve--url-calls)
               (format "uni:%S"
                       (list (string-to-list (clime-ctx-get ctx 'id))
                             (string-to-list
                              (or (clime-ctx-get ctx ',(intern "kéy")) "")))))))
         (clime-command open
           (clime-handler (_ctx)
             (cl-incf clime-test-serve--url-calls)
             "open")))
      t)

(defmacro clime-test-serve--with-url-server (auth events &rest body)
  "Run BODY against a live URL-codec listener whose auth predicate is AUTH.
EVENTS is bound to the invocation events, newest first.  Counters and
records start empty and the listener always stops."
  (declare (indent 2))
  `(progn
     (skip-unless (featurep 'clime-serve))
     (clime-test-serve--require-web-server)
     (let ((server nil)
           (,events nil)
           (saved (clime-app-on-invocation clime-test--serve-url-app))
           (normalize (symbol-function 'clime-serve--request-from-web-server))
           (predicate ,auth)
           (debug-on-error nil))
       (setq clime-test-serve--url-calls 0
             clime-test-serve--url-auth nil
             clime-test-serve--url-inputs nil)
       (unwind-protect
           (cl-letf (((symbol-function 'clime-serve--request-from-web-server)
                      (lambda (&rest arguments)
                        (let ((request (apply normalize arguments)))
                          (push (mapcar (lambda (input)
                                          (list (plist-get input :name)
                                                (plist-get input :value)
                                                (plist-get input :source)))
                                        (clime-serve--invocation-raw request))
                                clime-test-serve--url-inputs)
                          request))))
             (setf (clime-app-on-invocation clime-test--serve-url-app)
                   (list (lambda (e) (push e ,events))))
             (setq server (clime-serve clime-test--serve-url-app
                                       :port clime-test-serve--url-port
                                       :auth (lambda (info)
                                               (push info clime-test-serve--url-auth)
                                               (funcall predicate info))))
             ,@body)
         (setf (clime-app-on-invocation clime-test--serve-url-app) saved)
         (when server (clime-serve-stop server))))))

(defun clime-test-serve--url-request (target &optional method headers body)
  "Send METHOD (default GET) of raw TARGET to the URL-codec listener."
  (clime-test-serve--raw-request clime-test-serve--url-port (or method "GET")
                                 target headers body))

(defun clime-test-serve--url-send (text)
  "Send raw request TEXT to the URL-codec listener; return (STATUS HEAD BODY)."
  (let* ((deadline (+ (float-time) 5))
         (out "")
         (proc (open-network-stream "clime-test-serve-url" nil "127.0.0.1"
                                    clime-test-serve--url-port)))
    (unwind-protect
        (progn
          (set-process-coding-system proc 'binary 'binary)
          (set-process-filter proc (lambda (_p s) (setq out (concat out s))))
          (process-send-string proc text)
          (while (and (< (float-time) deadline)
                      (process-live-p proc)
                      (not (clime-test-serve--response-complete-p out)))
            (accept-process-output proc 0.05)))
      (ignore-errors (delete-process proc)))
    (let ((sep (string-match "\r\n\r\n" out)))
      (unless (and sep (string-match "\\`HTTP/[0-9.]+ \\([0-9]+\\)" out))
        (error "No HTTP response on port %d before the deadline"
               clime-test-serve--url-port))
      (list (string-to-number (match-string 1 out))
            (substring out 0 sep)
            (substring out (+ sep 4))))))

(defun clime-test-serve--url-auth-view ()
  "Return (PATH SEGMENTS URL-ERROR) for each auth call, oldest first."
  (mapcar (lambda (info)
            (list (plist-get info :path) (plist-get info :segments)
                  (plist-get info :url-error)))
          (reverse clime-test-serve--url-auth)))

(ert-deftest clime-test-serve/url-wire-non-ascii-decoded ()
  "Non-ASCII URL query and path text reaches dispatch decoded (K1/K2).
Percent-encoded and raw octets decode alike."
  (clime-test-serve--with-url-server #'always _events
    (should (equal 200 (car (clime-test-serve--url-request
                             "/echo?a=%C3%A9&b=\303\251&q=%F0%9F%98%80"))))
    (should (equal '(("a" "\u00e9" query) ("b" "\u00e9" query) ("q" "\U0001F600" query))
                   (car clime-test-serve--url-inputs)))
    (should (equal 200 (car (clime-test-serve--url-request "/item/caf%C3%A9/show"))))
    (should (equal '("item" "caf\u00e9" "show")
                   (plist-get (car clime-test-serve--url-auth) :segments)))
    (should (= 2 clime-test-serve--url-calls))))

(ert-deftest clime-test-serve/url-wire-malformed-400 ()
  "A malformed URL is a typed 400 after auth, before any dispatch (K3, d).
The message names only the reason; one rejected event, no handler."
  (dolist (case '(("/echo?a=%FF" . invalid-utf8) ("/echo?a=%C3" . invalid-utf8)
                  ("/echo?a=\377" . invalid-utf8) ("/echo?a=%E" . malformed-escape)
                  ("/%FF/echo" . invalid-utf8)))
    (clime-test-serve--with-url-server #'always events
      (let ((response (clime-test-serve--url-request (car case)))
            (message (format "Malformed request URL: %s" (cdr case))))
        (should (equal 400 (car response)))
        (should (equal (concat message "\n") (nth 2 response)))
        (should (= 0 clime-test-serve--url-calls))
        (should-not clime-test-serve--url-inputs)
        (should (equal `((rejected 400 clime-serve-malformed-url ,message))
                       (mapcar (lambda (e)
                                 (list (clime-invocation-event-phase e)
                                       (clime-invocation-event-response-status e)
                                       (clime-invocation-event-error-type e)
                                       (clime-invocation-event-error-message e)))
                               events)))
        (should (equal (list (cdr case))
                       (mapcar (lambda (i) (plist-get i :url-error))
                               clime-test-serve--url-auth)))))))

(ert-deftest clime-test-serve/url-wire-unauthorized-before-malformed ()
  "An unauthenticated malformed URL gets 401, not 400 (R2)."
  (clime-test-serve--with-url-server #'ignore events
    (should (equal 401 (car (clime-test-serve--url-request "/echo?a=%FF"))))
    (should (= 0 clime-test-serve--url-calls))
    (should-not clime-test-serve--url-inputs)
    (should (equal '(("/echo" nil invalid-utf8)) (clime-test-serve--url-auth-view)))
    (should (equal '(rejected) (mapcar #'clime-invocation-event-phase events)))))

(ert-deftest clime-test-serve/url-wire-auth-inputs ()
  "Auth sees the raw :path plus the decoded :segments and any :url-error.
A logical path compares through :segments; the root dispatches."
  (clime-test-serve--with-url-server #'always _events
    (dolist (target '("/" "/admin" "/%61dmin" "/a%2Fb" "/a/%FF?q=1" "/a?q=%E"))
      (clime-test-serve--url-request target))
    (should (equal '(("/" nil nil) ("/admin" ("admin") nil) ("/%61dmin" ("admin") nil)
                     ("/a%2Fb" ("a/b") nil) ("/a/%FF" nil invalid-utf8)
                     ("/a" nil malformed-escape))
                   (clime-test-serve--url-auth-view)))
    (should (= 4 (length clime-test-serve--url-inputs)))))

(ert-deftest clime-test-serve/url-wire-raw-allowlist ()
  "A raw :path allowlist admits only the exact raw path.
This is Organa's bootstrap shape: GET /app.html without a token."
  (clime-test-serve--with-url-server
      (lambda (info)
        (or (and (eq (plist-get info :method) 'GET)
                 (equal (plist-get info :path) "/app.html"))
            (assq :X-TOKEN (plist-get info :headers))))
      _events
    (should-not (equal 401 (car (clime-test-serve--url-request "/app.html"))))
    (dolist (target '("/%61pp.html" "//app.html" "/app.html/"))
      (should (equal 401 (car (clime-test-serve--url-request target))))
      (should-not (equal 401 (car (clime-test-serve--url-request
                                   target "GET" '(("X-Token" . "t")))))))))

(ert-deftest clime-test-serve/url-wire-absolute-form ()
  "An absolute-form target: the raw query is still decoded once (c).
Auth's :path stays the raw method-entry path; routing is not claimed."
  (clime-test-serve--with-url-server #'always _events
    (let ((origin (format "http://127.0.0.1:%d" clime-test-serve--url-port)))
      (clime-test-serve--url-request (concat origin "/echo?a=%C3%A9&b=%2526"))
      (should (equal (concat origin "/echo")
                     (plist-get (car clime-test-serve--url-auth) :path)))
      (should (equal '(("a" "\u00e9" query) ("b" "%26" query))
                     (car clime-test-serve--url-inputs))))))

(ert-deftest clime-test-serve/url-wire-repeated-key-last-wins ()
  "Repeated query keys reach the handler last-wins, in wire order."
  (clime-test-serve--with-url-server #'always _events
    (let ((response (clime-test-serve--url-request "/echo?a=1&a=2")))
      (should (equal 200 (car response)))
      (should (string-match-p "echo:(\"2\" " (nth 2 response))))))

(ert-deftest clime-test-serve/url-wire-ascii-twin ()
  "Handler-visible ASCII values match the trunk characterization (K5)."
  (clime-test-serve--with-url-server #'always _events
    (dolist (case '(("/echo?a=1&b=two&flag" . "echo:(\"1\" \"two\" nil nil t)")
                    ("/echo?a=hello%20world&b=%2Ffoo" . "echo:(\"hello world\" \"/foo\" nil nil nil)")
                    ("/item/abc/show" . "item:\"abc\"")))
      (let ((response (clime-test-serve--url-request (car case))))
        (should (equal (list 200 (cdr case))
                       (list (car response) (string-trim-right (nth 2 response)))))))))

(ert-deftest clime-test-serve/url-wire-urlencoded-form-twin ()
  "Urlencoded body inputs are as at trunk: values, order and source.
The body's q follows the query's q, so the body wins the collision."
  (clime-test-serve--with-url-server #'always _events
    (let ((response (clime-test-serve--url-request
                     "/echo?q=1" "POST"
                     '(("Content-Type" . "application/x-www-form-urlencoded"))
                     "a=1&b=x+y&c=%2526&q=body")))
      (should (equal '(("q" "1" query) ("q" "body" query) ("c" "%26" query)
                       ("b" "x y" query) ("a" "1" query))
                     (car clime-test-serve--url-inputs)))
      (should (equal 200 (car response)))
      (should (string-match-p "echo:(\"1\" \"x y\" \"%26\" \"body\" nil)"
                              (nth 2 response))))))

(ert-deftest clime-test-serve/url-wire-multipart-form-twin ()
  "Multipart body inputs are as at trunk: the legacy part shape."
  (clime-test-serve--with-url-server #'always _events
    (clime-test-serve--url-request
     "/echo?q=1" "POST" '(("Content-Type" . "multipart/form-data; boundary=XyZ"))
     (concat "--XyZ\r\nContent-Disposition: form-data; name=\"a\"\r\n\r\nhello\r\n"
             "--XyZ\r\nContent-Disposition: form-data; name=\"q\"\r\n\r\nw\303\251\r\n"
             "--XyZ--\r\n"))
    (should (equal '(("q" "1" query)
                     ("a" ((content . "hello") (name . "a")) query)
                     ("q" ((content . "w\303\251") (name . "q")) query))
                   (car clime-test-serve--url-inputs)))))

(ert-deftest clime-test-serve/url-wire-query-isolated-from-forms ()
  "The query is decoded once and never mixed with form params.
An encoded delimiter stays inside its query value, and a request
without headers has no form inputs."
  (clime-test-serve--with-url-server #'always _events
    (clime-test-serve--url-request
     "/echo?a=x%26b%3Dy" "POST"
     '(("Content-Type" . "application/x-www-form-urlencoded")) "c=1")
    (should (equal '(("a" "x&b=y" query) ("c" "1" query))
                   (car clime-test-serve--url-inputs)))
    (let ((response (clime-test-serve--url-send "GET /echo?a=%2526 HTTP/1.0\r\n\r\n")))
      (should (equal 200 (car response)))
      (should (equal '(("a" "%26" query)) (car clime-test-serve--url-inputs))))))

(ert-deftest clime-test-serve/url-wire-handler-sees-unicode ()
  "The handler sees a non-ASCII query key, its value and a path argument
as Unicode text, whether the URL is percent-encoded or raw octets."
  (clime-test-serve--with-url-server #'always _events
    (dolist (target '("/uni/caf%C3%A9/show?k%C3%A9y=%F0%9F%98%80"
                      "/uni/caf\303\251/show?k\303\251y=\360\237\230\200"))
      (let ((response (clime-test-serve--url-request target)))
        (should (equal '(200 "uni:((99 97 102 233) (128512))")
                       (list (car response) (string-trim-right (nth 2 response)))))))
    (should (= 2 clime-test-serve--url-calls))))

(ert-deftest clime-test-serve/url-wire-logical-deny ()
  "A logical-path policy on :segments refuses every spelling of a path."
  (clime-test-serve--with-url-server
      (lambda (info) (not (equal '("admin") (plist-get info :segments))))
      _events
    (dolist (target '("/admin" "/%61dmin" "/admin/"))
      (should (equal 401 (car (clime-test-serve--url-request target)))))
    (should (= 0 clime-test-serve--url-calls))
    (should-not clime-test-serve--url-inputs)
    (should (equal 200 (car (clime-test-serve--url-request "/open"))))
    (should (= 1 clime-test-serve--url-calls))))

;;; JSON body text: the listener hands over raw octets; JSON is UTF-8.

(defconst clime-test-serve--json-literal
  (encode-coding-string "{\"a\":\"café — 🐕\",\"b\":\"caf\\u00e9 \\u2014 \\ud83d\\udc15\"}"
                        'utf-8-unix)
  "A JSON body as wire octets: A spells the text literally, B escapes it.")

(ert-deftest clime-test-serve/json-body-wire-unicode ()
  "Literal and escaped JSON text reach the inputs and the handler equal.
The body handed to the normalizer stays the octets that were sent."
  (clime-test-serve--with-url-server #'always _events
    (let* ((bodies nil)
           (normalize (symbol-function 'clime-serve--request-from-web-server))
           (response
            (cl-letf (((symbol-function 'clime-serve--request-from-web-server)
                       (lambda (&rest arguments)
                         (push (nth 3 arguments) bodies)
                         (apply normalize arguments))))
              (clime-test-serve--url-request
               "/echo" "POST" '(("Content-Type" . "application/json"))
               clime-test-serve--json-literal))))
      (should (equal '(("a" "café — 🐕" json-body) ("b" "café — 🐕" json-body))
                     (sort (copy-sequence (car clime-test-serve--url-inputs))
                           (lambda (x y) (string< (car x) (car y))))))
      (should (equal (list clime-test-serve--json-literal)
                     bodies))
      (should-not (multibyte-string-p (car bodies)))
      (should (equal 200 (car response))))
    ;; The handler reports code points, for a literal and an escaped key.
    (dolist (body '("{\"kéy\":\"café — 🐕\"}"
                    "{\"k\\u00e9y\":\"caf\\u00e9 \\u2014 \\ud83d\\udc15\"}"))
      (let ((response (clime-test-serve--url-request
                       "/uni/x/show" "POST" '(("Content-Type" . "application/json"))
                       (encode-coding-string body 'utf-8-unix))))
        (should (equal '(200 "uni:((120) (99 97 102 233 32 8212 32 128021))")
                       (list (car response) (string-trim-right (nth 2 response)))))))))

(ert-deftest clime-test-serve/json-body-wire-unicode-locales ()
  "The live JSON body test passes in a fresh Emacs under C and C.UTF-8.
Each child reports its `locale-coding-system', so the locale is known
to have taken effect."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (dolist (case '(("C" . "nil") ("C.UTF-8" . "utf-8-unix")))
    (let* ((process-environment
            (append (list (concat "LC_ALL=" (car case)) (concat "LANG=" (car case)))
                    process-environment))
           (result (clime-test-serve--fresh-emacs
                    (list clime-test-serve--root
                          (expand-file-name "tests" clime-test-serve--root)
                          (clime-serve--web-server-directory))
                    '(require 'clime-serve-tests)
                    '(princ (format "LOCALE-CODING=%S\n" locale-coding-system))
                    '(ert-run-tests-batch-and-exit
                      'clime-test-serve/json-body-wire-unicode))))
      (should (equal (list (car case) 0) (list (car case) (car result))))
      (should (string-search (format "LOCALE-CODING=%s\n" (cdr case)) (cdr result)))
      (should-not (string-search "cannot be used" (cdr result)))
      (should (string-match-p "Ran 1 tests, 1 results as expected" (cdr result))))))

(ert-deftest clime-test-serve/json-body-octets-and-text ()
  "Wire octets and text callers stage the same inputs and metadata.
Null, false, numbers, nesting and empty bodies are as for text."
  (skip-unless (featurep 'clime-serve))
  (let ((text "{\"a\":\"café — 🐕\",\"n\":null,\"f\":false,\"x\":1.5,\"o\":{\"k\":[1,\"é\"]}}"))
    (should (multibyte-string-p text))
    (should (equal (clime-serve--json-body-inputs text '(:m 1))
                   (clime-serve--json-body-inputs (encode-coding-string text 'utf-8-unix)
                                                  '(:m 1))))
    (should (equal "café — 🐕"
                   (plist-get (car (car (clime-serve--json-body-inputs text nil)))
                              :value))))
  (let ((ascii "{\"file\":\"data.sql\",\"count\":3}"))
    (should-not (multibyte-string-p ascii))
    (should (equal '(("file" . "data.sql") ("count" . 3))
                   (mapcar (lambda (input)
                             (cons (plist-get input :name) (plist-get input :value)))
                           (car (clime-serve--json-body-inputs ascii nil))))))
  (dolist (empty (list nil "" (string-to-multibyte "")))
    (should (equal '(nil :m 1) (clime-serve--json-body-inputs empty (list :m 1))))))

(ert-deftest clime-test-serve/json-body-invalid-utf8-malformed ()
  "Body octets that are not UTF-8 text are a malformed JSON body.
Neither the octets nor the request's raw body are changed."
  (skip-unless (featurep 'clime-serve))
  (dolist (octets '("{\"a\":\"\377\"}"          ; never valid
                    "{\"a\":\"caf\303\"}"       ; truncated sequence
                    "{\"a\":\"\355\240\200\"}"  ; encoded surrogate
                    "{\"a\":\"\300\257\"}"))    ; overlong "/"
    (let* ((copy (copy-sequence octets))
           (parsed (clime-serve--json-body-inputs octets nil)))
      (should (equal '(nil :json-error "Malformed JSON body") parsed))
      (should (equal copy octets))))
  (let* ((octets clime-test-serve--json-literal)
         (request (clime-serve--request-from-web-server
                   'POST '("echo") '((:CONTENT-TYPE . "application/json"))
                   octets "127.0.0.1" 8080 nil)))
    (should (= (length octets)
               (plist-get (clime-dispatch-request-metadata
                           (clime-test-serve--request-record request))
                          :body-bytes)))))

(ert-deftest clime-test-serve/web-server-accessors-required ()
  "A loaded web-server lacking a required accessor is refused by name.
The check also covers a web-server loaded before Clime, and it runs
before any listener is started."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (clime-serve--ensure-web-server)
  (dolist (accessor clime-serve--web-server-accessors)
    (let ((starts 0) (clime-serve--servers nil))
      (cl-letf (((symbol-function accessor) nil)
                ((symbol-function 'ws-start)
                 (lambda (&rest _) (cl-incf starts) nil)))
        (let ((message (error-message-string
                        (should-error (clime-serve clime-test--serve-url-app
                                                   :port clime-test-serve--url-port)))))
          (should (string-search (symbol-name accessor) message))
          (should (string-search "make submodules" message))
          (should (= 0 starts)))))))

;;; Parameter-name admission: raw strings become declared symbols only.

(defun clime-test-serve--fresh-param ()
  "Return an absent input name without creating a symbol."
  (let ((name (make-temp-name "nv2u-input-")))
    (should-not (intern-soft name))
    name))

(defun clime-test-serve--symbol-count (table)
  "Count symbols in TABLE with the supported obarray iterator."
  (let ((count 0))
    (mapatoms (lambda (_symbol) (cl-incf count)) table)
    count))

(ert-deftest clime-test-serve/param-names-conversion-no-intern ()
  "Converting raw names retains strings and creates no input symbol."
  (let* ((name (clime-test-serve--fresh-param))
         (inputs (clime-serve--alist-inputs (list (cons name "CANARY")) 'query)))
    (should-not (intern-soft name))
    (should (equal (list (list :name name :value "CANARY" :source 'query)) inputs))))

(ert-deftest clime-test-serve/param-names-census ()
  "A warmed converter and resolver do not grow an isolated symbol table."
  (let ((node (clime-make-command
               :name "run" :handler #'ignore
               :options (list (clime-make-option :name 'known :flags '("--known"))))))
    (let ((obarray (obarray-make)))
      (clime-serve--resolve-inputs
       node (clime-serve--alist-inputs '(("known" . "warm")) 'query))
      (let ((before (clime-test-serve--symbol-count obarray)) names)
        (dotimes (_ 100)
          (let ((name (clime-test-serve--fresh-param)))
            (push name names)
            (should-error
             (clime-serve--resolve-inputs node (clime-serve--alist-inputs (list (cons name "value")) 'query))
             :type 'clime-usage-error)))
        (should (= before (clime-test-serve--symbol-count obarray)))
        (dolist (name names) (should-not (intern-soft name obarray)))))))

(ert-deftest clime-test-serve/param-names-unknown-rejected ()
  "Fresh and globally existing undeclared names are rejected without seeding."
  (dolist (name (list (clime-test-serve--fresh-param) "clime-test--serve-app"))
    (dolist (format (list nil clime-serve--default-json-format))
      (let ((calls 0) (events nil)
            (seed (symbol-function 'clime-dispatch-seed-inputs))
            (saved (clime-app-on-invocation clime-test--serve-app)))
        (unwind-protect
            (cl-letf (((symbol-function 'clime-dispatch-seed-inputs)
                       (lambda (&rest arguments) (cl-incf calls) (apply seed arguments))))
              (setf (clime-app-on-invocation clime-test--serve-app)
                    (list (lambda (event) (push event events))))
              (let ((result (clime-serve--dispatch clime-test--serve-app '("health")
                                                   (list (cons name "VALUE-CANARY")) format)))
                (should (= 400 (plist-get result :status)))
                (should (string-match-p "Unknown request parameter" (plist-get result :body)))
                (should-not (string-match-p (regexp-quote name) (plist-get result :body)))
                (should-not (string-match-p "VALUE-CANARY" (plist-get result :body))))
              (should (= calls 0))
              (should (equal '(rejected) (mapcar #'clime-invocation-event-phase events)))
              (should (eq 'clime-serve-unknown-parameter
                          (clime-invocation-event-error-type (car events)))))
          (setf (clime-app-on-invocation clime-test--serve-app) saved))))))

(ert-deftest clime-test-serve/param-names-seed-no-context ()
  "The compatibility seeder cannot infer declarations from a global symbol."
  (let ((name (clime-test-serve--fresh-param)))
    (should-error (clime-serve--seed-values nil (list (cons name "CANARY")))
                  :type 'clime-usage-error)
    (should-not (intern-soft name)))
  (should-error (clime-serve--seed-values nil '(("car" . "CANARY"))) :type 'clime-usage-error)
  (let ((values (clime-values-set nil 'id "walk" 'user)))
    (should (eq values (clime-serve--seed-values values nil)))))

(ert-deftest clime-test-serve/param-names-canonical-request-owned ()
  "Successful canonical dispatch leaves caller records and metadata unchanged."
  (let* ((input (clime-test-serve--query-input 'name "Ada"))
         (request (clime-test-serve--request :path '("legacy") :inputs (list input)
                                            :metadata '(:http-input-sources (query))))
         (inputs (clime-dispatch-request-inputs request))
         (metadata (clime-dispatch-request-metadata request))
         (snapshot (copy-tree metadata))
         (result (clime-serve--dispatch-request clime-test--serve-policy-app request)))
    (should (= 200 (plist-get result :status)))
    (should (string-match-p "legacy:Ada" (plist-get result :body)))
    (should (eq inputs (clime-dispatch-request-inputs request)))
    (should (eq input (car (clime-dispatch-request-inputs request))))
    (should (eq metadata (clime-dispatch-request-metadata request)))
    (should (equal snapshot metadata))
    (should (eq 'name (clime-dispatch-input-name input)))
    (should (equal "Ada" (clime-dispatch-input-value input)))
    (should (eq 'query (clime-dispatch-input-source input)))
    (should-not (clime-dispatch-input-metadata input))))

(ert-deftest clime-test-serve/param-names-staging-cleared ()
  "The handler sees canonical identities and no staged raw names."
  (let* ((observed nil)
         (app (clime-make-app
               :name "nv2u"
               :children
               (list (cons "run" (clime-make-command
                                  :name "run"
                                  :options (list (clime-make-option :name 'name :flags '("--name")))
                                  :handler (lambda (ctx)
                                             (setq observed (clime-context-request ctx))
                                             (clime-ctx-get ctx 'name)))))))
         (request (clime-serve--request-from-web-server
                   'GET '("run") nil nil "localhost" 9918 '(("name" . "changed"))))
         (metadata (clime-dispatch-request-metadata (clime-test-serve--request-record request)))
         (snapshot (copy-tree metadata))
         (result (clime-serve--dispatch-request app request)))
    (should (= 200 (plist-get result :status)))
    (should (eq (clime-serve--invocation-request request) observed))
    (should (string-match-p "changed" (plist-get result :body)))
    (should-not (plist-member (clime-dispatch-request-metadata observed) :http-inputs))
    (should-not (plist-member (clime-dispatch-request-metadata observed) :http-input-sources))
    (should (eq metadata (clime-dispatch-request-metadata observed)))
    (should (equal snapshot metadata))
    (should-not (plist-member metadata :http-inputs))
    (should-not (plist-member metadata :http-input-sources))
    (should (eq 'name (clime-dispatch-input-name
                       (car (clime-dispatch-request-inputs observed)))))))

(ert-deftest clime-test-serve/param-names-nearest-scope ()
  "Nearest declaration wins even when two symbols have the same print name."
  (let* ((near (make-symbol "shared-name")) (far (make-symbol "shared-name"))
         (node (clime-make-command :name "run" :handler #'ignore
                                   :options (list (clime-make-option :name near :flags '("--near")))))
         (parent (clime-make-app :name "nv2u"
                                 :options (list (clime-make-option :name far :flags '("--far"))))))
    (setf (clime-node-parent node) parent)
    (let ((inputs (clime-serve--resolve-inputs
                   node (clime-serve--alist-inputs '(("shared-name" . "changed")) 'query))))
      (should (= 1 (length inputs)))
      (should (eq near (clime-dispatch-input-name (car inputs))))
      (should-not (eq far (clime-dispatch-input-name (car inputs)))))
    (dolist (name '("--near" "Shared-name" "undeclared"))
      (should-error (clime-serve--resolve-inputs
                     node (clime-serve--alist-inputs (list (cons name "value")) 'query))
                    :type 'clime-usage-error))))

(ert-deftest clime-test-serve/param-names-compatibility-seed ()
  "Compatibility seeding resolves declarations atomically and retains sources."
  (let* ((tree (clime--prepare-tree clime-test--serve-pathparam-app))
         (node (plist-get (clime-dispatch-walk-path tree '("agent" "abc" "stop")) :node))
         (walk (clime-values-set nil 'id "abc" 'user))
         (values (clime-serve--seed-values walk '(("force" . "") ("id" . "override")) node))
         (name (clime-test-serve--fresh-param)))
    (should (eq t (clime-values-value values 'force)))
    (should (equal "override" (clime-values-value values 'id)))
    (should (eq 'user (clime-values-source values 'force)))
    (should-error (clime-serve--seed-values walk (list '("force" . "true") (cons name "CANARY")) node)
                  :type 'clime-usage-error)
    (should-not (intern-soft name))))

(ert-deftest clime-test-serve/param-names-policy-before-unknown ()
  "Route and HTTP policy rejection precede name resolution."
  (let ((name (clime-test-serve--fresh-param)))
    (dolist (case '(("missing" GET "application/json" nil 404)
                    ("submit" GET "application/json" nil 405)
                    ("submit" POST "application/json" nil 400)
                    ("submit" POST "text/plain" nil 415)
                    ("submit" POST "application/json" nil 413 65)
                    ("legacy" POST "application/json" "https://outside.invalid" 403)))
      (let* ((request (clime-serve--request-from-web-server
                       (nth 1 case) (list (car case))
                       (list (cons :CONTENT-TYPE (nth 2 case)) (cons :ORIGIN (nth 3 case)))
                       (when (nth 5 case) (make-string (nth 5 case) ?x))
                       "127.0.0.1" 8080 (list (cons name "CANARY"))))
             (result (clime-serve--dispatch-request clime-test--serve-policy-app request)))
        (should (= (nth 4 case) (plist-get result :status)))
        (should-not (string-match-p "Unknown request parameter" (plist-get result :body)))))
    (should-not (intern-soft name))))

(ert-deftest clime-test-serve/param-names-wire-unknown ()
  "Real query, form and JSON keys never create symbols or run handlers."
  (clime-test-serve--with-url-server #'always events
                                     (dolist (source '(query form json))
                                       (let* ((name (clime-test-serve--fresh-param))
                                              (response
                                               (pcase source
                                                 ('query (clime-test-serve--url-request (concat "/echo?" name "=CANARY")))
                                                 ('form (clime-test-serve--url-request
                                                         "/echo" "POST" '(("Content-Type" . "application/x-www-form-urlencoded"))
                                                         (concat name "=CANARY")))
                                                 ('json (clime-test-serve--url-request
                                                         "/echo" "POST" '(("Content-Type" . "application/json"))
                                                         (concat "{\"" name "\":\"CANARY\"}"))))))
                                         (should (= 400 (car response)))
                                         (should-not (string-match-p "CANARY" (nth 2 response)))
                                         (should-not (string-match-p name (nth 2 response)))
                                         (should-not (intern-soft name))))
                                     (should (= 0 clime-test-serve--url-calls))
                                     (should (= 3 (length events)))
                                     (should (cl-every (lambda (event) (eq 'rejected (clime-invocation-event-phase event))) events))))


(ert-deftest clime-test-serve/param-names-known-scope-and-order ()
  "Declared ancestor, inline, alias, Unicode and duplicate values reach handlers."
  (let ((seen nil))
    (eval '(clime-app clime-test--serve-param-app
                      (clime-option global ("--global"))
                      (clime-group inline :inline t
                                   (clime-option promoted ("--promoted")))
                      (clime-command target
                                     (clime-option kéy ("--kéy"))
                                     (clime-handler (ctx)
                                                    (format "%S" (mapcar (lambda (name) (clime-ctx-get ctx name)) '(global promoted kéy)))))
                      (clime-alias-for alias (target))
                      (clime-command other
                                     (clime-option sibling-only ("--sibling-only"))
                                     (clime-handler (_ctx) "other"))
                      (clime-command unavailable :surfaces '(cli)
                                     (clime-handler (_ctx) "unavailable"))) t)
    (dolist (route '("target" "alias"))
      (let ((response (clime-serve--dispatch
                       clime-test--serve-param-app (list route)
                       '(("global" . "first") ("global" . "last")
                         ("promoted" . "inline") ("kéy" . "unicode")))))
        (push (plist-get response :status) seen)
        (should (= 200 (plist-get response :status)))
        (should (equal "(\"last\" \"inline\" \"unicode\")" (string-trim-right (plist-get response :body))))))
    (should (equal '(200 200) seen))
    (dolist (name '("sibling-only" "--global" "Global"))
      (should (= 400 (plist-get (clime-serve--dispatch clime-test--serve-param-app '("target")
                                                       (list (cons name "no"))) :status))))
    (should (= 404 (plist-get (clime-serve--dispatch clime-test--serve-param-app '("unavailable")
                                                     '(("unknown" . "no"))) :status)))))

(ert-deftest clime-test-serve/param-names-auth-before-normalization ()
  "Denied requests reject before parsing, name lookup or handler effects."
  (clime-test-serve--with-url-server (lambda (_info) nil) events
                                     (let ((name (clime-test-serve--fresh-param)))
                                       (dolist (source '(query form json))
                                         (let ((response
                                                (pcase source
                                                  ('query (clime-test-serve--url-request (concat "/echo?" name "=CANARY")))
                                                  ('form (clime-test-serve--url-request
                                                          "/echo" "POST" '(("Content-Type" . "application/x-www-form-urlencoded"))
                                                          (concat name "=CANARY")))
                                                  ('json (clime-test-serve--url-request
                                                          "/echo" "POST" '(("Content-Type" . "application/json"))
                                                          (concat "{\"" name "\":\"CANARY\"}"))))))
                                           (should (= 401 (car response)))))
                                       (should-not (intern-soft name)))
                                     (should-not clime-test-serve--url-inputs)
                                     (should (= 0 clime-test-serve--url-calls))
                                     (should (= 3 (length events)))))


(ert-deftest clime-test-serve/param-names-atomic-staging ()
  "A later unknown name leaves the request unpublished and seeds nothing."
  (let* ((name (clime-test-serve--fresh-param))
         (request (clime-serve--legacy-request
                   '("legacy") (list '("name" . "known") (cons name "CANARY"))))
         (metadata (clime-dispatch-request-metadata (clime-test-serve--request-record request)))
         (snapshot (copy-tree metadata)))
    (cl-letf (((symbol-function 'clime-dispatch-seed-inputs)
               (lambda (&rest _) (ert-fail "Rejected request reached value seeding"))))
      (should (= 400 (plist-get (clime-serve--dispatch-request clime-test--serve-policy-app request)
                                :status))))
    (should-not (clime-dispatch-request-inputs (clime-test-serve--request-record request)))
    (should (eq metadata (clime-dispatch-request-metadata (clime-test-serve--request-record request))))
    (should (equal snapshot metadata))
    (should-not (intern-soft name))))


;;; AUTH-CONSUMPTION-1: adapter fields never become domain inputs.

(defvar clime-test-serve--consumed-context nil
  "Last handler context from the transport-consumption fixture.")
(defvar clime-test-serve--consumed-calls 0
  "Handler effects in the current consumption test.")
(defvar clime-test-serve--consumed-requests nil
  "Owned pre-dispatch request projections, newest first.")

(defun clime-test-serve--consumed-handler (ctx)
  "Capture CTX and return the domain values, proving handler effects."
  (setq clime-test-serve--consumed-context ctx)
  (cl-incf clime-test-serve--consumed-calls)
  (format "name=%S token=%S" (clime-ctx-get ctx 'name) (clime-ctx-get ctx 'token)))

(eval '(clime-app clime-test--serve-consumption-app
                  (clime-command plain (clime-handler #'clime-test-serve--consumed-handler))
                  (clime-command echo
                                 (clime-option name ("--name"))
                                 (clime-option token ("--token"))
                                 (clime-option payload ("--payload"))
                                 (clime-handler #'clime-test-serve--consumed-handler))
                  (clime-command json-only
                                 :adapter-policies '((http . (:methods (POST) :param-sources (json-body)
                                                                       :content-types ("application/json"))))
                                 (clime-option name ("--name"))
                                 (clime-handler #'clime-test-serve--consumed-handler))
                  (clime-command typed
                                 :adapter-policies '((http . (:methods (POST) :param-sources (query)
                                                                       :content-types ("application/json") :max-body-bytes 64)))
                                 (clime-handler #'clime-test-serve--consumed-handler))
                  (clime-command origin
                                 :adapter-policies '((http . (:same-origin t)))
                                 (clime-handler #'clime-test-serve--consumed-handler))
                  (clime-group path
                               (clime-arg token :required t)
                               (clime-command show (clime-handler #'clime-test-serve--consumed-handler)))) t)

(defun clime-test-serve--consumed-request (method path &optional headers body)
  "Send METHOD/PATH/HEADERS/BODY to the consumption test listener."
  (clime-test-serve--raw-request 9918 method path headers body))

(defmacro clime-test-serve--with-consumption-server (config auth events &rest body)
  "Run BODY with CONFIG and AUTH on a real server; bind terminal EVENTS."
  (declare (indent 3))
  `(progn
     (clime-test-serve--require-web-server)
     (let ((server nil) (,events nil)
           (saved (clime-app-on-invocation clime-test--serve-consumption-app))
           (normalizer (symbol-function 'clime-serve--request-from-web-server)))
       (setq clime-test-serve--consumed-context nil
             clime-test-serve--consumed-calls 0
             clime-test-serve--consumed-requests nil)
       (unwind-protect
           (cl-letf (((symbol-function 'clime-serve--request-from-web-server)
                      (lambda (&rest args)
                        (let ((request (apply normalizer args)))
                          ;; Snapshot before dispatch mutates a staged request.
                          (push (copy-tree (list :inputs (clime-dispatch-request-inputs (clime-test-serve--request-record request))
                                                 :metadata (clime-dispatch-request-metadata (clime-test-serve--request-record request))))
                                clime-test-serve--consumed-requests)
                          request))))
             (setf (clime-app-on-invocation clime-test--serve-consumption-app)
                   (list (lambda (event) (push event ,events))))
             (setq server (clime-serve clime-test--serve-consumption-app :port 9918
                                       :auth ,auth :consumed-params ,config))
             ,@body)
         (setf (clime-app-on-invocation clime-test--serve-consumption-app) saved)
         (when server (clime-serve-stop server))))))

(defun clime-test-serve--consumption-clean (events &optional extra-canary)
  "Assert credential absence from real request/context and EVENTS payloads.
EXTRA-CANARY, when non-nil, is an additional consumed field-name canary."
  (require 'clime-telemetry)
  (let* ((ctx clime-test-serve--consumed-context)
         (payload (list clime-test-serve--consumed-requests
                        (and ctx (clime-context-params ctx))
                        (and ctx (clime-context-request ctx))
                        (mapcar (lambda (event)
                                  (list (clime-invocation-event-params event)
                                        (clime-invocation-event-provided-params event)
                                        (clime-invocation-event-error-message event)
                                        (clime-telemetry-invocation-record event))) events)))
         (printed (prin1-to-string payload)))
    (should-not (string-match-p clime-test-serve--credential printed))
    (when extra-canary (should-not (string-match-p extra-canary printed)))
    (when ctx
      (should-not (plist-member (clime-dispatch-request-metadata (clime-context-request ctx)) :http-inputs))
      (should-not (plist-member (clime-dispatch-request-metadata (clime-context-request ctx)) :http-input-sources)))))

(ert-deftest clime-test-serve/consumption-config-validation ()
  "Invalid config fails with existing error before any startup side effect."
  (let ((cycle (list "token")))
    (setcdr cycle cycle)
    (dolist (bad (list t "token" '("token" . tail) '(token) '(1) cycle))
      (let* ((app (clime-make-app :name "invalid-consumption"))
             (children (clime-group-children app))
             (clime-serve--servers nil) (ensures 0) (starts 0))
        (cl-letf (((symbol-function 'clime-serve--ensure-web-server)
                   (lambda () (cl-incf ensures)))
                  ((symbol-function 'ws-start)
                   (lambda (&rest _) (cl-incf starts) 'unexpected-listener)))
          (let ((failure (should-error (clime-serve app :consumed-params bad) :type 'error)))
            (should (equal "clime-serve: :consumed-params must be a proper list of strings"
                           (error-message-string failure)))))
        (should (= 0 ensures))
        (should (= 0 starts))
        (should-not clime-serve--servers)
        (should (eq children (clime-group-children app)))))))

(ert-deftest clime-test-serve/consumption-config-copy ()
  "Startup owns its string/list configuration despite later caller mutation."
  (let* ((key (copy-sequence "token")) (config (list key)))
    (clime-test-serve--with-consumption-server config #'always events
                                               (aset key 0 ?X)
                                               (setcar config "different")
                                               (let ((response (clime-test-serve--consumed-request "GET" (concat "/plain?token=" clime-test-serve--credential))))
                                                 (should (= 200 (car response)))
                                                 (should (= 1 clime-test-serve--consumed-calls))
                                                 (clime-test-serve--consumption-clean events)))))

(ert-deftest clime-test-serve/consumption-duplicates-and-collision ()
  "All query/form occurrences disappear even when the command declares token."
  (let ((auth-calls 0) (original-tokens nil) original-body)
    (clime-test-serve--with-consumption-server '("token" "token")
                                               (lambda (info)
                                                 (cl-incf auth-calls)
                                                 (setq original-body (plist-get info :body))
                                                 (setq original-tokens (cl-remove-if-not
                                                                        (lambda (pair) (equal "token" (car pair)))
                                                                        (plist-get info :headers)))
                                                 (equal clime-test-serve--credential (cdar original-tokens))) events
                                               (let ((response (clime-test-serve--consumed-request "POST"
                                                                                                   (concat "/echo?name=query&token=" clime-test-serve--credential
                                                                                                           "&token=" clime-test-serve--credential)
                                                                                                   '(("Content-Type" . "application/x-www-form-urlencoded"))
                                                                                                   (concat "token=" clime-test-serve--credential "&name=form&token="
                                                                                                           clime-test-serve--credential))))
                                                 (should (= 200 (car response)))
                                                 (should (string-match-p "name=\"form\" token=nil" (nth 2 response)))
                                                 (should (= 1 auth-calls))
                                                 ;; Query pairs are in headers; form fields remain in the raw body.
                                                 (should (= 2 (length original-tokens)))
                                                 (should (equal (concat "token=" clime-test-serve--credential "&name=form&token="
                                                                        clime-test-serve--credential) original-body))
                                                 (should (= 1 clime-test-serve--consumed-calls))
                                                 (should-not (plist-member (clime-context-params clime-test-serve--consumed-context) 'token))
                                                 (clime-test-serve--consumption-clean events)))))

(ert-deftest clime-test-serve/consumption-original-policy ()
  "Consumption retains original query/form source and other HTTP restrictions."
  (clime-test-serve--with-consumption-server '("token") #'always events
                                             (dolist (body '("{}" "{\"name\":\"body\"}"))
                                               (let ((response (clime-test-serve--consumed-request "POST" (concat "/json-only?token=" clime-test-serve--credential)
                                                                                                   '(("Content-Type" . "application/json")) body)))
                                                 (should (= 400 (car response)))
                                                 (should (string-match-p "Forbidden request parameter source" (nth 2 response)))))
                                             (dolist (case '((GET "application/json" "{}" 405)
                                                             (POST "text/plain" "" 415)
                                                             (POST "application/json" "xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx" 413)))
                                               (let ((response (clime-test-serve--consumed-request (symbol-name (car case))
                                                                                                   (concat "/typed?token=" clime-test-serve--credential)
                                                                                                   (list (cons "Content-Type" (nth 1 case))) (nth 2 case))))
                                                 (should (= (nth 3 case) (car response)))))
                                             (should (= 403 (car (clime-test-serve--consumed-request "GET" (concat "/origin?token=" clime-test-serve--credential)
                                                                                                     '(("Origin" . "https://outside.invalid"))))))
                                             (should (= 0 clime-test-serve--consumed-calls))
                                             (should (= 6 (length events)))
                                             (clime-test-serve--consumption-clean events)))

(ert-deftest clime-test-serve/consumption-default-and-extra-unknown ()
  "Default query auth and extra unconfigured names still get400 after auth."
  (dolist (config '(nil ("token")))
    (let ((calls 0) (unknown (clime-test-serve--fresh-param)))
      (clime-test-serve--with-consumption-server config
                                                 (lambda (info)
                                                   (cl-incf calls)
                                                   (equal clime-test-serve--credential (cdr (assoc "token" (plist-get info :headers))))) events
                                                 (let ((response (clime-test-serve--consumed-request "GET" (concat "/plain?token=" clime-test-serve--credential
                                                                                                                   (if config (concat "&" unknown "=no") "")))))
                                                   (should (= 400 (car response)))
                                                   (should (string-match-p "Unknown request parameter" (nth 2 response)))
                                                   (should-not (string-match-p clime-test-serve--credential (nth 2 response)))
                                                   (should (= 1 calls))
                                                   (should (= 0 clime-test-serve--consumed-calls))
                                                   (should (= 1 (length events)))
                                                   (should-not (intern-soft unknown)))))))

(ert-deftest clime-test-serve/consumption-denied-before-normalization ()
  "Configured consumption never precedes the original Boolean AUTH gate."
  (let ((calls 0))
    (clime-test-serve--with-consumption-server '("token")
                                               (lambda (info)
                                                 (cl-incf calls)
                                                 (should (equal clime-test-serve--credential (cdr (assoc "token" (plist-get info :headers)))))
                                                 nil) events
                                               (should (= 401 (car (clime-test-serve--consumed-request "GET" (concat "/plain?token=" clime-test-serve--credential)))))
                                               (should (= 1 calls))
                                               (should-not clime-test-serve--consumed-requests)
                                               (should (= 0 clime-test-serve--consumed-calls))
                                               (clime-test-serve--consumption-clean events))))

(ert-deftest clime-test-serve/consumption-namespaces-and-borrowing ()
  "Only exact query/form names are reserved; JSON, path and headers keep meaning."
  (let* ((pairs '(("token" . "private") ("name" . "domain")))
         (before (copy-tree pairs))
         (request (clime-serve--request-from-web-server
                   'GET '("echo") nil nil "localhost" 9918 pairs '("token"))))
    (should (equal before pairs))
    (should (equal '((:name "name" :value "domain" :source query))
                   (clime-serve--invocation-raw request))))
  (clime-test-serve--with-consumption-server '("token" "tökén") #'always events
                                             (let ((response (clime-test-serve--consumed-request "POST" "/echo" '(("Content-Type" . "application/json"))
                                                                                                 "{\"token\":\"domain\",\"payload\":{\"token\":\"nested\"}}")))
                                               (should (= 200 (car response)))
                                               (should (equal "domain" (clime-ctx-get clime-test-serve--consumed-context 'token)))
                                               (should (equal '(("token" . "nested")) (clime-ctx-get clime-test-serve--consumed-context 'payload))))
                                             (should (= 200 (car (clime-test-serve--consumed-request "GET" "/path/from-path/show"))))
                                             (should (equal "from-path" (clime-ctx-get clime-test-serve--consumed-context 'token)))
                                             (should (= 200 (car (clime-test-serve--consumed-request "GET" (concat "/plain?" (url-hexify-string "tökén") "=private")))))
                                             (should (= 400 (car (clime-test-serve--consumed-request "GET" "/plain?Token=private"))))
                                             (should (= 400 (car (clime-test-serve--consumed-request "POST" "/plain" '(("Content-Type" . "application/json")) "{\"token\":\"domain\"}"))))
                                             (should (= 5 (length events))))
  (clime-test-serve--with-consumption-server '("token")
                                             (lambda (info) (equal "header-value" (cdr (assq :X-TOKEN (plist-get info :headers))))) events
                                             (should (= 200 (car (clime-test-serve--consumed-request "GET" "/plain" '(("X-Token" . "header-value"))))))
                                             (should (= 1 clime-test-serve--consumed-calls))
                                             (should-not (clime-context-params clime-test-serve--consumed-context))
                                             (clime-test-serve--consumption-clean events)))

(ert-deftest clime-test-serve/consumption-parser-name-diagnostic ()
  "Incidental form JSON diagnostics never retain the leading raw name."
  (let* ((parsed (clime-serve--json-body-inputs "tokennamecanary=private" nil))
         (metadata (cdr parsed)))
    (should (equal "Malformed JSON body" (plist-get metadata :json-error)))
    (should-not (string-match-p "tokennamecanary" (prin1-to-string metadata))))
  (clime-test-serve--with-consumption-server '("tokennamecanary") #'always events
                                             (should (= 200 (car (clime-test-serve--consumed-request "POST" "/plain" '(("Content-Type" . "application/x-www-form-urlencoded"))
                                                                                                     (concat "tokennamecanary=" clime-test-serve--credential)))))
                                             (clime-test-serve--consumption-clean events "tokennamecanary")))


(ert-deftest clime-test-serve/param-names-private-source-authority ()
  "Client metadata cannot forge raw names or original source authority."
  (dolist (source '(json-body query))
    (let* ((input (clime-make-dispatch-input :name 'name :value "domain" :source source))
           (request (clime-test-serve--request
                     :path '("submit") :method 'POST :content-type "application/json"
                     :inputs (list input)
                     :metadata '(:http-inputs ((:name "poison" :value "CANARY" :source query))
                                 :http-input-sources (query))))
           (inputs (clime-dispatch-request-inputs request))
           (metadata (clime-dispatch-request-metadata request))
           (snapshot (copy-tree metadata))
           (result (clime-serve--dispatch-request clime-test--serve-policy-app request)))
      (should (= (if (eq source 'json-body) 200 400) (plist-get result :status)))
      (when (eq source 'query)
        (should (string-match-p "Forbidden request parameter source" (plist-get result :body))))
      (should-not (string-match-p "CANARY\\|poison" (plist-get result :body)))
      (should (eq inputs (clime-dispatch-request-inputs request)))
      (should (eq metadata (clime-dispatch-request-metadata request)))
      (should (equal snapshot metadata)))))

;;; ─── Top-level Dispatch (clime-nf7f) ───────────────────────────────────

;; A route marked :dispatch top-level is admitted in the filter, deferred and
;; queued; `clime-serve-run-pending' runs it from the top level, where its
;; handler may wait while other connections keep being served inline.  These
;; tests drive real sockets on an ephemeral port.  The top-level handler runs
;; a test script, which records what it observes instead of asserting: an
;; assertion failing inside a handler would be swallowed as a handler fault.

(defvar clime-test-serve--tl-latches nil
  "Hash table of latch ID -> non-nil once released.")

(defvar clime-test-serve--tl-scripts nil
  "Alist of request ID -> function of CTX run instead of the default body.")

(defvar clime-test-serve--tl-calls nil
  "Handler calls, newest first; each a plist (:kind :id :path ...).")

(defvar clime-test-serve--tl-clients nil
  "Client connections opened by the current test, for cleanup.")

(defvar clime-test-serve--tl-logs nil
  "Diagnostics logged by clime-serve during the current test, newest first.")

(defun clime-test-serve--tl-release (id)
  "Release latch ID."
  (puthash id t clime-test-serve--tl-latches))

(defun clime-test-serve--tl-wait (id)
  "Wait at most ten seconds, serving other input, until latch ID is released."
  (let ((deadline (+ (float-time) 10)))
    (while (and (not (gethash id clime-test-serve--tl-latches))
                (< (float-time) deadline))
      (accept-process-output nil 0.02))))

(defun clime-test-serve--tl-run (kind ctx)
  "Record a KIND handler call for CTX, then run its script or default body."
  (let* ((id (clime-ctx-get ctx 'id))
         (script (and id (cdr (assoc id clime-test-serve--tl-scripts)))))
    (push (list :kind kind :id id :ctx ctx
                :path (clime-context-path ctx)
                :parts (clime-ctx-get ctx 'parts)
                :deadline (clime-serve-request-deadline ctx)
                :remaining (clime-serve-request-remaining ctx)
                :now (float-time))
          clime-test-serve--tl-calls)
    (cond
     (script (funcall script ctx))
     ((memq kind '(ask brief hold long))
      (clime-test-serve--tl-wait id)
      (format "%s:%s" kind id))
     ((eq kind 'slow)
      (clime-test-serve--tl-wait "slow")
      "slow")
     ((eq kind 'fetch) (format "fetch:%s" (clime-ctx-get ctx 'parts)))
     (t (symbol-name kind)))))

(defun clime-test-serve--tl-finalize (items retval _errors result)
  "Result-aware finalizer: report ITEMS, RETVAL and RESULT's error type."
  `((tl . t)
    (items . ,(vconcat items))
    (retval . ,retval)
    (error . ,(and result (clime-dispatch-response-error-type result)
                   (symbol-name (clime-dispatch-response-error-type result))))))

(eval '(clime-app clime-test--serve-tl-app
         :version "1.0"
         (clime-output-format json ("--json"))
         (clime-output-format tl ("--tl")
           :finalize #'clime-test-serve--tl-finalize
           :encoder #'clime-json-encode)
         (clime-output-format finbad ("--finbad")
           :finalize (lambda (_items _retval _errors _result)
                       (error "finalizer boom")))
         (clime-output-format encbad ("--encbad")
           :finalize #'clime-test-serve--tl-finalize
           :encoder (lambda (_data) (error "encoder boom")))
         (clime-output-format finthrow ("--finthrow")
           :finalize (lambda (_items _retval _errors _result)
                       (throw 'clime-test-serve--tl-throw 'thrown)))
         (clime-command health
           (clime-handler (ctx) (clime-test-serve--tl-run 'health ctx)))
         (clime-command slow
           (clime-handler (ctx) (clime-test-serve--tl-run 'slow ctx)))
         (clime-group assistant
           :adapter-policies '((http . (:dispatch top-level :bound 5)))
           (clime-command ask
             :aliases ("query")
             :adapter-policies '((http . (:methods (POST)
                                          :content-types ("application/json"))))
             (clime-option id ("--id"))
             (clime-handler (ctx) (clime-test-serve--tl-run 'ask ctx)))
           (clime-command brief
             :adapter-policies '((http . (:bound 0.3)))
             (clime-option id ("--id"))
             (clime-handler (ctx) (clime-test-serve--tl-run 'brief ctx)))
           (clime-command hold
             :adapter-policies '((http . (:bound 0.6)))
             (clime-option id ("--id"))
             (clime-handler (ctx) (clime-test-serve--tl-run 'hold ctx)))
           (clime-command long
             :adapter-policies '((http . (:bound 30)))
             (clime-option id ("--id"))
             (clime-handler (ctx) (clime-test-serve--tl-run 'long ctx)))
           (clime-command fetch
             (clime-arg parts :nargs :rest :required nil)
             (clime-handler (ctx) (clime-test-serve--tl-run 'fetch ctx)))
           (clime-command ping
             :adapter-policies '((http . (:dispatch inline)))
             (clime-handler (ctx) (clime-test-serve--tl-run 'ping ctx)))))
      t)

(defun clime-test-serve--tl-auth (info)
  "Accept requests carrying the test token in a real X-Token header."
  (equal "t0k" (clime-serve--header-value (plist-get info :headers) "X-Token")))

(defmacro clime-test-serve--with-tl-server (spec &rest body)
  "Run BODY against a live top-level dispatch listener on an ephemeral port.
SPEC is (SERVER PORT EVENTS &rest SERVE-ARGS).  EVENTS holds the terminal
invocation events, newest first.  Diagnostics collect in
`clime-test-serve--tl-logs'.  Clients are closed and the server stopped."
  (declare (indent 1))
  (let ((server (nth 0 spec)) (port (nth 1 spec)) (events (nth 2 spec))
        (serve-args (nthcdr 3 spec)))
    `(progn
       ;; `skip-unless' exists only inside `ert-deftest'; helpers expand this too.
       (unless (featurep 'clime-serve) (ert-skip "clime-serve not loadable"))
       (clime-test-serve--require-web-server)
       (let ((,server nil)
             (,events nil)
             (saved (clime-app-on-invocation clime-test--serve-tl-app))
             (debug-on-error nil)
             (clime-test-serve--tl-latches (make-hash-table :test 'equal))
             (clime-test-serve--tl-scripts nil)
             (clime-test-serve--tl-calls nil)
             (clime-test-serve--tl-clients nil)
             (clime-test-serve--tl-logs nil))
         (unwind-protect
             (cl-letf (((symbol-function 'clime-serve--log)
                        (lambda (fmt &rest args)
                          (push (apply #'format fmt args) clime-test-serve--tl-logs))))
               (setf (clime-app-on-invocation clime-test--serve-tl-app)
                     (list (lambda (e) (push e ,events))))
               (setq ,server (clime-serve clime-test--serve-tl-app :port 0 ,@serve-args))
               (let ((,port (process-contact (ws-process ,server) :service)))
                 (ignore ,port)
                 ,@body))
           (setf (clime-app-on-invocation clime-test--serve-tl-app) saved)
           (dolist (client clime-test-serve--tl-clients)
             (ignore-errors (delete-process (clime-test-serve--client-proc client))))
           (when ,server (clime-serve-stop ,server)))))))

(cl-defstruct (clime-test-serve--client (:constructor clime-test-serve--client-create)
                                        (:copier nil))
  "One test client connection and everything it has received."
  proc (out "") closed)

(defun clime-test-serve--send (port method target &optional headers body)
  "Send one request to 127.0.0.1:PORT without waiting; return its client.
The X-Token test credential is always sent, then HEADERS."
  (let* ((body (or body ""))
         (client (clime-test-serve--client-create))
         (proc (open-network-stream "clime-test-serve-tl" nil "127.0.0.1" port)))
    (setf (clime-test-serve--client-proc client) proc)
    (push client clime-test-serve--tl-clients)
    (set-process-coding-system proc 'binary 'binary)
    (set-process-filter proc (lambda (_p s)
                               (setf (clime-test-serve--client-out client)
                                     (concat (clime-test-serve--client-out client) s))))
    (set-process-sentinel proc (lambda (p _e)
                                 (unless (process-live-p p)
                                   (setf (clime-test-serve--client-closed client) t))))
    (process-send-string
     proc (concat (format "%s %s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nX-Token: t0k\r\n"
                          method target port)
                  (mapconcat (lambda (h) (format "%s: %s\r\n" (car h) (cdr h)))
                             headers "")
                  (format "Content-Length: %d\r\nConnection: close\r\n\r\n"
                          (string-bytes body))
                  body))
    client))

(defun clime-test-serve--ask (port id &optional target)
  "POST a JSON Ask for ID to TARGET (default /assistant/ask) on PORT."
  (clime-test-serve--send port "POST" (or target "/assistant/ask")
                          '(("Content-Type" . "application/json"))
                          (format "{\"id\":%S}" id)))

(defun clime-test-serve--client-done-p (client)
  "Return non-nil when CLIENT holds a complete response."
  (clime-test-serve--response-complete-p (clime-test-serve--client-out client)))

(defun clime-test-serve--client-response (client)
  "Return CLIENT's response as (STATUS HEAD BODY), or nil when incomplete."
  (let ((out (clime-test-serve--client-out client)))
    (when (clime-test-serve--response-complete-p out)
      (let ((sep (string-match "\r\n\r\n" out)))
        (string-match "\\`HTTP/[0-9.]+ \\([0-9]+\\)" out)
        (list (string-to-number (match-string 1 out))
              (substring out 0 sep)
              (decode-coding-string (substring out (+ sep 4)) 'utf-8))))))

(defun clime-test-serve--pump-until (pred &optional timeout)
  "Serve input until PRED returns non-nil or TIMEOUT seconds (default 5) pass.
Return PRED's last value."
  (let ((deadline (+ (float-time) (or timeout 5)))
        (value nil))
    (while (and (not (setq value (funcall pred)))
                (< (float-time) deadline))
      (accept-process-output nil 0.02))
    value))

(defun clime-test-serve--pump-for (seconds)
  "Serve input for SECONDS."
  (clime-test-serve--pump-until #'ignore seconds))

(defun clime-test-serve--tl-queue (server)
  "Return SERVER's queued top-level entries, oldest first; nil once stopped."
  (let ((state (clime-serve--state-for server)))
    (and state (clime-serve--dispatch-state-queue state))))

(defun clime-test-serve--tl-queued-p (server n)
  "Return a predicate true once SERVER holds N queued entries."
  (lambda () (= n (length (clime-test-serve--tl-queue server)))))

(defun clime-test-serve--tl-phases (events)
  "Return EVENTS' (PHASE . ERROR-TYPE) pairs, oldest first."
  (mapcar (lambda (e) (cons (clime-invocation-event-phase e)
                            (clime-invocation-event-error-type e)))
          (reverse events)))

(defun clime-test-serve--tl-kinds ()
  "Return the (KIND . ID) of every handler call, oldest first."
  (mapcar (lambda (c) (cons (plist-get c :kind) (plist-get c :id)))
          (reverse clime-test-serve--tl-calls)))

(defun clime-test-serve--tl-count (type events)
  "Return how many EVENTS carry error TYPE."
  (cl-count type events :key #'clime-invocation-event-error-type))

;;; C1, C2: the pending Ask and inline requests

(ert-deftest clime-test-serve/tl-success-through-deferred-reply ()
  "C1: a top-level handler waits on a latch released after 300 ms; the
client gets 200 through the deferred reply and one completed event."
  (clime-test-serve--with-tl-server (server port events)
    (let ((a (clime-test-serve--ask port "a")))
      (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
      (should-not (clime-test-serve--client-done-p a))
      (run-with-timer 0.3 nil #'clime-test-serve--tl-release "a")
      (should (clime-serve-run-pending server))
      (should (clime-test-serve--pump-until
               (lambda () (clime-test-serve--client-done-p a))))
      (let ((response (clime-test-serve--client-response a)))
        (should (= 200 (car response)))
        (should (string-match-p "ask:a" (nth 2 response))))
      (should (equal '((completed)) (clime-test-serve--tl-phases events))))))

(ert-deftest clime-test-serve/tl-loop-serves-until-stopped ()
  "C1 via `clime-serve-loop': the loop runs the marked request and returns
once the server is stopped."
  (clime-test-serve--with-tl-server (server port events)
    (clime-test-serve--tl-release "a")
    (let ((a (clime-test-serve--ask port "a")))
      (run-with-timer 1 nil (lambda () (clime-serve-stop server)))
      (clime-serve-loop server 0.05)
      (should-not (process-live-p (ws-process server)))
      (should (= 200 (car (clime-test-serve--client-response a))))
      (should (equal '((completed)) (clime-test-serve--tl-phases events))))))

(ert-deftest clime-test-serve/tl-inline-answers-while-ask-waits ()
  "C2a (frpa AC2): while an authenticated Ask is pending and unreleased, an
authenticated GET on an inline route on the same server completes 200; the
Ask then completes 200."
  (clime-test-serve--with-tl-server (server port events
                                     :auth #'clime-test-serve--tl-auth)
    (let* ((a (clime-test-serve--ask port "a"))
           (seen nil))
      (push (cons "a" (lambda (_ctx)
                        (let ((b (clime-test-serve--send port "GET" "/health")))
                          (clime-test-serve--pump-until
                           (lambda () (clime-test-serve--client-done-p b)))
                          (setq seen (clime-test-serve--client-response b))
                          "ask:a")))
            clime-test-serve--tl-scripts)
      (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
      (should (clime-serve-run-pending server))
      (should (equal 200 (car seen)))
      (should (string-match-p "health" (nth 2 seen)))
      (should (clime-test-serve--pump-until
               (lambda () (clime-test-serve--client-done-p a))))
      (should (= 200 (car (clime-test-serve--client-response a))))
      (should (equal '((ask . "a") (health)) (clime-test-serve--tl-kinds)))
      (should (equal '((completed) (completed)) (clime-test-serve--tl-phases events))))))

(ert-deftest clime-test-serve/tl-inline-waiter-not-preempted ()
  "C2b: inline B waits across running A's deadline; B keeps its result and
one event, A is not preempted, A's expiry timer does nothing for a running
entry, and A completes when released."
  (clime-test-serve--with-tl-server (server port events)
    (let* ((a (clime-test-serve--send port "GET" "/assistant/brief?id=a"))
           (seen nil))
      (push (cons "a" (lambda (_ctx)
                        (run-with-timer 0.8 nil #'clime-test-serve--tl-release "slow")
                        (let ((b (clime-test-serve--send port "GET" "/slow")))
                          (clime-test-serve--pump-until
                           (lambda () (clime-test-serve--client-done-p b)))
                          (setq seen (clime-test-serve--client-response b))
                          "brief:a")))
            clime-test-serve--tl-scripts)
      (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
      (should (clime-serve-run-pending server))
      (should (equal 200 (car seen)))
      (should (string-match-p "slow" (nth 2 seen)))
      (should (clime-test-serve--pump-until
               (lambda () (clime-test-serve--client-done-p a))))
      (should (equal 200 (car (clime-test-serve--client-response a))))
      (should (string-match-p "brief:a" (nth 2 (clime-test-serve--client-response a))))
      ;; A's deadline (0.3 s) passed while B waited (0.8 s).
      (let ((call (cl-find 'brief clime-test-serve--tl-calls :key (lambda (c) (plist-get c :kind)))))
        (should (< (plist-get call :deadline) (float-time))))
      (should (equal '((completed) (completed)) (clime-test-serve--tl-phases events))))))

;;; C3: queued expiry, overdue dequeue, isolation and render failure

(ert-deftest clime-test-serve/tl-queued-expiry-answers-504 ()
  "C3a: B queued behind running A expires while A runs; B's client gets 504
rendered by the custom result-aware format, B's handler never runs, A is
unaffected and B has exactly one rejected event."
  (clime-test-serve--with-tl-server (server port events)
    (let* ((a (clime-test-serve--ask port "a"))
           (seen nil))
      (push (cons "a" (lambda (_ctx)
                        (let ((b (clime-test-serve--send port "GET" "/assistant/brief.tl?id=b")))
                          (clime-test-serve--pump-until
                           (lambda () (clime-test-serve--client-done-p b)))
                          (setq seen (clime-test-serve--client-response b))
                          "ask:a")))
            clime-test-serve--tl-scripts)
      (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
      (should (clime-serve-run-pending server))
      (should (equal 504 (car seen)))
      (should (equal '((tl . t) (items . []) (retval) (error . "clime-dispatch-timeout"))
                     (let ((json-object-type 'alist) (json-array-type 'vector))
                       (json-read-from-string (nth 2 seen)))))
      (should (clime-test-serve--pump-until
               (lambda () (clime-test-serve--client-done-p a))))
      (should (= 200 (car (clime-test-serve--client-response a))))
      (should (equal '((ask . "a")) (clime-test-serve--tl-kinds)))
      (should (equal '((rejected . clime-dispatch-timeout) (completed))
                     (clime-test-serve--tl-phases events)))
      (should-not (clime-test-serve--tl-queue server)))))

(ert-deftest clime-test-serve/tl-overdue-entry-never-runs ()
  "C3b: an entry whose deadline passed before its timer could fire is
answered 504 at dequeue through the same path; its handler never runs."
  (clime-test-serve--with-tl-server (server port events)
    (clime-test-serve--tl-release "b")
    (let ((b (clime-test-serve--send port "GET" "/assistant/brief?id=b")))
      (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
      ;; Busy-wait past the deadline: no timer or filter runs meanwhile.
      (let ((until (+ (float-time) 0.45)))
        (while (< (float-time) until)))
      (should-not (clime-serve-run-pending server))
      (should (clime-test-serve--pump-until
               (lambda () (clime-test-serve--client-done-p b))))
      (should (= 504 (car (clime-test-serve--client-response b))))
      (should-not clime-test-serve--tl-calls)
      (should (equal '((rejected . clime-dispatch-timeout))
                     (clime-test-serve--tl-phases events)))
      (should-not (clime-test-serve--tl-queue server)))))

(ert-deftest clime-test-serve/tl-expiry-render-isolated-from-running-output ()
  "C3c: A emits a unique item before waiting; B's 504 under the custom format
carries no A item, A's response carries its item exactly once, and B
prints nothing into A's output."
  (clime-test-serve--with-tl-server (server port events)
    (let* ((a (clime-test-serve--ask port "a" "/assistant/ask.tl"))
           (seen nil))
      (push (cons "a" (lambda (_ctx)
                        (clime-out "A-ITEM-UNIQUE")
                        (let ((b (clime-test-serve--send port "GET" "/assistant/brief.tl?id=b")))
                          (clime-test-serve--pump-until
                           (lambda () (clime-test-serve--client-done-p b)))
                          (setq seen (clime-test-serve--client-response b))
                          nil)))
            clime-test-serve--tl-scripts)
      (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
      (should (clime-serve-run-pending server))
      (should (equal 504 (car seen)))
      (should (equal (clime-json-encode
                      '((tl . t) (items . []) (retval) (error . "clime-dispatch-timeout")))
                     (nth 2 seen)))
      (should (clime-test-serve--pump-until
               (lambda () (clime-test-serve--client-done-p a))))
      (let ((response (clime-test-serve--client-response a)))
        (should (= 200 (car response)))
        (should (equal (clime-json-encode
                        '((tl . t) (items . ["A-ITEM-UNIQUE"]) (retval) (error)))
                       (nth 2 response))))
      (should (equal '((rejected . clime-dispatch-timeout) (completed))
                     (clime-test-serve--tl-phases events))))))

(defun clime-test-serve--tl-render-failure (format-name &optional throw)
  "Expire a queued request whose FORMAT-NAME rendering fails.
With THROW the renderer exits nonlocally to the test.  Assert the
responder is aborted without a reply, one diagnostic and one rejected
event exist, and the next marked request is admitted and served."
  (clime-test-serve--with-tl-server (server port events)
    (let ((b (clime-test-serve--send port "GET"
                                     (format "/assistant/brief.%s?id=b" format-name)))
          (timer nil)
          (thrown nil))
      (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
      (setq timer (clime-serve--entry-timer (car (clime-test-serve--tl-queue server))))
      (if throw
          (setq thrown (catch 'clime-test-serve--tl-throw
                         (clime-test-serve--pump-until
                          (lambda () (clime-test-serve--client-closed b)) 3)))
        (clime-test-serve--pump-until (lambda () (clime-test-serve--client-closed b)) 3))
      (when throw (should (eq 'thrown thrown)))
      (should (clime-test-serve--pump-until (lambda () (clime-test-serve--client-closed b))))
      (should (equal "" (clime-test-serve--client-out b)))
      (should (= 1 (length clime-test-serve--tl-logs)))
      (should (equal '((rejected . clime-dispatch-timeout))
                     (clime-test-serve--tl-phases events)))
      (should-not (clime-test-serve--tl-queue server))
      (should-not (memq timer timer-list))
      (clime-test-serve--tl-release "c")
      (let ((c (clime-test-serve--send port "GET" "/assistant/brief?id=c")))
        (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
        (should (clime-serve-run-pending server))
        (should (clime-test-serve--pump-until
                 (lambda () (clime-test-serve--client-done-p c))))
        (should (= 200 (car (clime-test-serve--client-response c))))))))

(ert-deftest clime-test-serve/tl-expiry-finalizer-failure-aborts ()
  "C3d: a signalling finalizer on expiry aborts B without a reply."
  (clime-test-serve--tl-render-failure "finbad"))

(ert-deftest clime-test-serve/tl-expiry-encoder-failure-aborts ()
  "C3d: a signalling encoder on expiry aborts B without a reply."
  (clime-test-serve--tl-render-failure "encbad"))

(ert-deftest clime-test-serve/tl-expiry-finalizer-throw-aborts ()
  "C3d: a finalizer exiting nonlocally on expiry still aborts B."
  (clime-test-serve--tl-render-failure "finthrow" t))

;;; C4: queued and running close

(ert-deftest clime-test-serve/tl-queued-disconnect-frees-slot ()
  "C4a: a queued client that disconnects leaves the queue at the close
event: its slot is free for a new marked request while another runs, its
timer is cancelled, one 499 event is recorded and no later 504."
  (clime-test-serve--with-tl-server (server port events)
    (let* ((a (clime-test-serve--ask port "a"))
           (queued nil) (timer nil) (after-close nil) (admitted nil)
           (closed-events nil) (timeouts nil) (calls nil))
      (push (cons "a"
                  (lambda (_ctx)
                    (let ((clients (clime-test-serve--tl-fill
                                    server port "/assistant/hold?id=q%d")))
                      (setq queued (length (clime-test-serve--tl-queue server))
                            timer (clime-serve--entry-timer (nth 2 (clime-test-serve--tl-queue server))))
                      (delete-process (clime-test-serve--client-proc (nth 2 clients)))
                      (clime-test-serve--pump-until
                       (clime-test-serve--tl-queued-p server (1- clime-serve-pending-limit)))
                      (setq after-close (length (clime-test-serve--tl-queue server)))
                      (let ((q9 (clime-test-serve--send port "GET" "/assistant/hold?id=q9")))
                        (clime-test-serve--pump-until
                         (clime-test-serve--tl-queued-p server clime-serve-pending-limit))
                        (setq admitted (and (not (clime-test-serve--client-done-p q9))
                                            (length (clime-test-serve--tl-queue server)))))
                      ;; Every hold expires (0.6 s); q3 must not become a 504.
                      (clime-test-serve--pump-until
                       (lambda () (null (clime-test-serve--tl-queue server))) 3)
                      (setq closed-events (clime-test-serve--tl-count 'client-closed events)
                            timeouts (clime-test-serve--tl-count 'clime-dispatch-timeout events)
                            calls (clime-test-serve--tl-kinds))
                      "ask:a")))
            clime-test-serve--tl-scripts)
      (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
      (should (clime-serve-run-pending server))
      (should (= clime-serve-pending-limit queued))
      (should (= (1- clime-serve-pending-limit) after-close))
      (should (eql clime-serve-pending-limit admitted))
      (should-not (memq timer timer-list))
      (should (= 1 closed-events))
      (should (= clime-serve-pending-limit timeouts))
      (should (equal '((ask . "a")) calls))
      (should (clime-test-serve--pump-until
               (lambda () (clime-test-serve--client-done-p a))))
      (should (= 200 (car (clime-test-serve--client-response a)))))))

(ert-deftest clime-test-serve/tl-running-disconnect-calls-close-seam ()
  "C4b: a client disconnecting during the run calls the registered function
once with `disconnected' before the handler returns; the late reply is
dropped and logged; no second rejected invocation is minted."
  (clime-test-serve--with-tl-server (server port events)
    (let* ((a (clime-test-serve--ask port "a"))
           (closes nil) (seen nil))
      (push (cons "a" (lambda (ctx)
                        (should (clime-serve-request-on-close
                                 ctx (lambda (reason) (push reason closes))))
                        (delete-process (clime-test-serve--client-proc a))
                        (clime-test-serve--pump-until (lambda () closes) 2)
                        (setq seen (copy-sequence closes))
                        "ask:a"))
            clime-test-serve--tl-scripts)
      (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
      (should (clime-serve-run-pending server))
      (should (equal '(disconnected) seen))
      (should (equal '(disconnected) closes))
      (should (= 1 (length clime-test-serve--tl-logs)))
      (should (string-match-p "dropped" (car clime-test-serve--tl-logs)))
      (should (equal '((completed)) (clime-test-serve--tl-phases events)))
      (should-not clime-serve--running))))

(ert-deftest clime-test-serve/tl-stop-ends-queued-and-running ()
  "C4c: stopping with two queued entries and one running gives each queued
entry exactly one 499 rejection, cancels their timers and empties the
queue; the running entry's callback gets `stopped'; nothing runs after."
  (clime-test-serve--with-tl-server (server port events)
    (let* ((a (clime-test-serve--ask port "a"))
           (closes nil) (timers nil) (queue-after 'unset) (closes-at-stop nil))
      (ignore a)
      (push (cons "a" (lambda (ctx)
                        (clime-serve-request-on-close ctx (lambda (reason) (push reason closes)))
                        (clime-test-serve--ask port "q1")
                        (clime-test-serve--ask port "q2")
                        (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 2))
                        (setq timers (mapcar #'clime-serve--entry-timer
                                             (clime-test-serve--tl-queue server)))
                        (clime-serve-stop server)
                        (setq queue-after (clime-test-serve--tl-queue server)
                              closes-at-stop (copy-sequence closes))
                        "ask:a"))
            clime-test-serve--tl-scripts)
      (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
      (should (clime-serve-run-pending server))
      (should (= 2 (length timers)))
      (should-not (cl-intersection timers timer-list))
      (should-not queue-after)
      (should (equal '(stopped) closes-at-stop))
      (should (equal '(stopped) closes))
      (should (equal '((rejected . client-closed) (rejected . client-closed) (completed))
                     (clime-test-serve--tl-phases events)))
      (dolist (event events)
        (when (eq 'client-closed (clime-invocation-event-error-type event))
          (should (string-match-p "stopped" (clime-invocation-event-error-message event)))))
      (should-not (clime-serve-run-pending server))
      (should (equal '((ask . "a")) (clime-test-serve--tl-kinds))))))

(ert-deftest clime-test-serve/tl-close-seam-late-registration ()
  "C4d: registration after a non-completed close calls the function once,
immediately; registration after completion never calls it."
  (clime-test-serve--with-tl-server (server port events)
    (let* ((a (clime-test-serve--ask port "a"))
           (closes nil) (immediate nil) (b-ctx nil) (late 0))
      (push (cons "a" (lambda (ctx)
                        (delete-process (clime-test-serve--client-proc a))
                        (clime-test-serve--pump-for 0.3)
                        (clime-serve-request-on-close ctx (lambda (reason) (push reason closes)))
                        (setq immediate (copy-sequence closes))
                        "ask:a"))
            clime-test-serve--tl-scripts)
      (push (cons "b" (lambda (ctx) (setq b-ctx ctx) "ask:b"))
            clime-test-serve--tl-scripts)
      (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
      (should (clime-serve-run-pending server))
      (should (equal '(disconnected) immediate))
      (should (equal '(disconnected) closes))
      (let ((b (clime-test-serve--ask port "b")))
        (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
        (should (clime-serve-run-pending server))
        (should (clime-test-serve--pump-until
                 (lambda () (clime-test-serve--client-done-p b))))
        (should (= 200 (car (clime-test-serve--client-response b)))))
      (should-not (clime-serve-request-on-close b-ctx (lambda (_reason) (cl-incf late))))
      (clime-test-serve--pump-for 0.1)
      (should (= 0 late))
      (should (equal '((completed) (completed)) (clime-test-serve--tl-phases events))))))

(ert-deftest clime-test-serve/tl-close-seam-callback-error-isolated ()
  "C4e: a close callback that signals is logged and Clime's cleanup still
completes: the running flag is released and the next request is served."
  (clime-test-serve--with-tl-server (server port events)
    (let ((a (clime-test-serve--ask port "a")))
      (push (cons "a" (lambda (ctx)
                        (clime-serve-request-on-close ctx (lambda (_reason) (error "callback boom")))
                        (delete-process (clime-test-serve--client-proc a))
                        (clime-test-serve--pump-for 0.3)
                        "ask:a"))
            clime-test-serve--tl-scripts)
      (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
      (should (clime-serve-run-pending server))
      (should (cl-some (lambda (line) (string-match-p "callback boom" line))
                       clime-test-serve--tl-logs))
      (should-not clime-serve--running)
      (clime-test-serve--tl-release "c")
      (let ((c (clime-test-serve--ask port "c")))
        (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
        (should (clime-serve-run-pending server))
        (should (clime-test-serve--pump-until
                 (lambda () (clime-test-serve--client-done-p c))))
        (should (= 200 (car (clime-test-serve--client-response c)))))
      (should (equal '((completed) (completed)) (clime-test-serve--tl-phases events))))))

(ert-deftest clime-test-serve/tl-write-failure-reports-failed ()
  "C4f: a write failure in the deferred reply ends the responder `failed'
and the registered callback receives `failed'."
  (clime-test-serve--with-tl-server (server port events)
    (let ((a (clime-test-serve--ask port "a"))
          (closes nil))
      (ignore a)
      (push (cons "a" (lambda (ctx)
                        (clime-serve-request-on-close ctx (lambda (reason) (push reason closes)))
                        "ask:a"))
            clime-test-serve--tl-scripts)
      (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
      (cl-letf (((symbol-function 'ws-response-header)
                 (lambda (&rest _) (error "write boom"))))
        (should (clime-serve-run-pending server)))
      (should (equal '(failed) closes))
      (should (equal '((completed)) (clime-test-serve--tl-phases events))))))

;;; C5: cap and prequeue policy

(defun clime-test-serve--tl-fill (server port &optional target-format)
  "Queue `clime-serve-pending-limit' requests on SERVER at PORT; return clients.
Each is admitted before the next connects: the listener accepts only while
input is served, and a blocking connect beyond its backlog times out.
TARGET-FORMAT, a format string taking the index, defaults to JSON Asks."
  (cl-loop for i from 1 to clime-serve-pending-limit
           collect (prog1 (if target-format
                              (clime-test-serve--send port "GET" (format target-format i))
                            (clime-test-serve--ask port (format "q%d" i)))
                     (should (clime-test-serve--pump-until
                              (clime-test-serve--tl-queued-p server i))))))

(ert-deftest clime-test-serve/tl-cap-overload-is-inline-503 ()
  "C5: with the queue full, the next marked request gets 503 inline as one
rejected invocation and is not queued; inline routes are unaffected."
  (clime-test-serve--with-tl-server (server port events
                                     :auth #'clime-test-serve--tl-auth)
    (clime-test-serve--tl-fill server port)
    (let ((over (clime-test-serve--ask port "over"))
          (health (clime-test-serve--send port "GET" "/health")))
      (should (clime-test-serve--pump-until
               (lambda () (and (clime-test-serve--client-done-p over)
                               (clime-test-serve--client-done-p health)))))
      (should (= 503 (car (clime-test-serve--client-response over))))
      (should (= 200 (car (clime-test-serve--client-response health))))
      (should (= clime-serve-pending-limit (length (clime-test-serve--tl-queue server))))
      (should (equal '((rejected . clime-serve-overloaded) (completed))
                     (clime-test-serve--tl-phases events))))))

(ert-deftest clime-test-serve/tl-prequeue-policy-and-auth-precede-cap ()
  "C5: with the queue full, a wrong method gets 405 and a wrong media type
415 from the existing policy lifecycle, and a missing credential 401; none
becomes a 503 or 504 and none is queued."
  (clime-test-serve--with-tl-server (server port events
                                     :auth #'clime-test-serve--tl-auth)
    (clime-test-serve--tl-fill server port)
    (let* ((method (clime-test-serve--send port "GET" "/assistant/ask?id=m"))
           (media (clime-test-serve--send port "POST" "/assistant/ask"
                                          '(("Content-Type" . "text/plain")) "{\"id\":\"t\"}"))
           (clients (list method media)))
      (should (clime-test-serve--pump-until
               (lambda () (cl-every #'clime-test-serve--client-done-p clients))))
      (should (equal '(405 415) (mapcar (lambda (c) (car (clime-test-serve--client-response c)))
                                        clients)))
      (should (equal '((rejected . clime-serve-method-not-allowed)
                       (rejected . clime-serve-unsupported-media-type))
                     (clime-test-serve--tl-phases events))))
    (setq events nil)
    (let ((proc (open-network-stream "clime-test-serve-tl-anon" nil "127.0.0.1" port))
          (out ""))
      (unwind-protect
          (progn
            (set-process-filter proc (lambda (_p s) (setq out (concat out s))))
            (process-send-string
             proc "POST /assistant/ask HTTP/1.1\r\nContent-Type: application/json\r\nContent-Length: 2\r\nConnection: close\r\n\r\n{}")
            (should (clime-test-serve--pump-until
                     (lambda () (clime-test-serve--response-complete-p out))))
            (should (string-prefix-p "HTTP/1.1 401" out)))
        (ignore-errors (delete-process proc))))
    (should (equal '((rejected . clime-serve-unauthorized)) (clime-test-serve--tl-phases events)))
    (should (= clime-serve-pending-limit (length (clime-test-serve--tl-queue server))))))

(defun clime-test-serve--tl-overload-render-failure (format-name &optional throw)
  "Overflow the queue with a FORMAT-NAME request whose rendering fails.
With THROW the renderer exits nonlocally.  Assert the connection closes
without a reply, one diagnostic and one rejected event, and service goes on."
  (clime-test-serve--with-tl-server (server port events)
    (clime-test-serve--tl-fill server port)
    (let* ((over (clime-test-serve--ask port "over" (format "/assistant/ask.%s" format-name)))
           (closed (lambda () (clime-test-serve--client-closed over))))
      (if throw
          (should (eq 'thrown (catch 'clime-test-serve--tl-throw
                                (clime-test-serve--pump-until closed 3))))
        (clime-test-serve--pump-until closed 3))
      (should (clime-test-serve--pump-until closed))
      (should (equal "" (clime-test-serve--client-out over)))
      (should (= 1 (length clime-test-serve--tl-logs)))
      (should (equal '((rejected . clime-serve-overloaded))
                     (clime-test-serve--tl-phases events)))
      (should (= clime-serve-pending-limit (length (clime-test-serve--tl-queue server))))
      (let ((health (clime-test-serve--send port "GET" "/health")))
        (should (clime-test-serve--pump-until
                 (lambda () (clime-test-serve--client-done-p health))))
        (should (= 200 (car (clime-test-serve--client-response health))))))))

(ert-deftest clime-test-serve/tl-overload-finalizer-failure-closes ()
  "C5: a signalling finalizer on the 503 path closes without a reply."
  (clime-test-serve--tl-overload-render-failure "finbad"))

(ert-deftest clime-test-serve/tl-overload-encoder-failure-closes ()
  "C5: a signalling encoder on the 503 path closes without a reply."
  (clime-test-serve--tl-overload-render-failure "encbad"))

(ert-deftest clime-test-serve/tl-overload-finalizer-throw-closes ()
  "C5: a finalizer exiting nonlocally on the 503 path still closes."
  (clime-test-serve--tl-overload-render-failure "finthrow" t))

(ert-deftest clime-test-serve/tl-undeclared-parameter-refused-at-dequeue ()
  "C5 (ruling N3): a marked request with an undeclared parameter is queued
and refused at dequeue with the canonical 400; its handler never runs and
there is one terminal event."
  (clime-test-serve--with-tl-server (server port events)
    (let ((a (clime-test-serve--send port "POST" "/assistant/ask"
                                     '(("Content-Type" . "application/json"))
                                     "{\"id\":\"a\",\"bogus\":1}")))
      (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
      (should (clime-serve-run-pending server))
      (should (clime-test-serve--pump-until
               (lambda () (clime-test-serve--client-done-p a))))
      (let ((response (clime-test-serve--client-response a)))
        (should (= 400 (car response)))
        (should (string-match-p "Unknown request parameter" (nth 2 response))))
      (should-not clime-test-serve--tl-calls)
      (should (equal '((rejected . clime-serve-unknown-parameter))
                     (clime-test-serve--tl-phases events))))))

;;; C6: refusal and unwind

(ert-deftest clime-test-serve/tl-run-pending-refused-in-filter-and-timer ()
  "C6: `clime-serve-run-pending' from a process filter or a timer signals
and dequeues nothing."
  (clime-test-serve--with-tl-server (server port events)
    (clime-test-serve--ask port "a")
    (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
    (let ((filter-result 'unset)
          (timer-result 'unset)
          (probe (clime-test-serve--send port "GET" "/health")))
      (set-process-filter (clime-test-serve--client-proc probe)
                          (lambda (_p _s)
                            (when (eq filter-result 'unset)
                              (setq filter-result
                                    (condition-case err (clime-serve-run-pending server)
                                      (error (list 'refused (error-message-string err))))))))
      (run-with-timer 0 nil (lambda ()
                              (setq timer-result
                                    (condition-case err (clime-serve-run-pending server)
                                      (error (list 'refused (error-message-string err)))))))
      (should (clime-test-serve--pump-until
               (lambda () (not (or (eq filter-result 'unset) (eq timer-result 'unset))))))
      (should (eq 'refused (car-safe filter-result)))
      (should (eq 'refused (car-safe timer-result)))
      (should (= 1 (length (clime-test-serve--tl-queue server))))
      ;; Only the inline probe ran.
      (should (equal '((health)) (clime-test-serve--tl-kinds))))))

(ert-deftest clime-test-serve/tl-run-pending-refuses-reentry ()
  "C6: a call while an entry is running signals and dequeues nothing."
  (clime-test-serve--with-tl-server (server port events)
    (let ((reentry 'unset) (left nil))
      (push (cons "a" (lambda (_ctx)
                        (clime-test-serve--ask port "q1")
                        (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1))
                        (setq reentry (condition-case err (clime-serve-run-pending server)
                                        (error (list 'refused (error-message-string err))))
                              left (length (clime-test-serve--tl-queue server)))
                        "ask:a"))
            clime-test-serve--tl-scripts)
      (clime-test-serve--ask port "a")
      (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
      (should (clime-serve-run-pending server))
      (should (eq 'refused (car-safe reentry)))
      (should (eql 1 left))
      (should (equal '((ask . "a")) (clime-test-serve--tl-kinds))))))

(ert-deftest clime-test-serve/tl-handler-error-uses-fault-response ()
  "C6: a handler error yields the existing fault response through the
existing finalizer and releases the running flag."
  (clime-test-serve--with-tl-server (server port events)
    (push (cons "a" (lambda (_ctx) (error "handler boom"))) clime-test-serve--tl-scripts)
    (let ((a (clime-test-serve--ask port "a")))
      (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
      (should (clime-serve-run-pending server))
      (should (clime-test-serve--pump-until
               (lambda () (clime-test-serve--client-done-p a))))
      (should (= 500 (car (clime-test-serve--client-response a))))
      (should (equal '((runtime-error . error)) (clime-test-serve--tl-phases events)))
      (should (string-match-p "handler boom"
                              (clime-invocation-event-error-message (car events))))
      (should-not clime-serve--running))))

(ert-deftest clime-test-serve/tl-quit-releases-and-aborts ()
  "C6: a quit out of the run releases the running flag and aborts the
responder without a synthesized terminal event; the next run works."
  (clime-test-serve--with-tl-server (server port events)
    (push (cons "a" (lambda (_ctx) (signal 'quit nil))) clime-test-serve--tl-scripts)
    (let ((a (clime-test-serve--ask port "a")))
      (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
      (should (eq 'quit (condition-case nil (clime-serve-run-pending server)
                          (quit 'quit))))
      (should-not clime-serve--running)
      (should (clime-test-serve--pump-until (lambda () (clime-test-serve--client-closed a))))
      (should (equal "" (clime-test-serve--client-out a)))
      (should-not events)
      (clime-test-serve--tl-release "b")
      (let ((b (clime-test-serve--ask port "b")))
        (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
        (should (clime-serve-run-pending server))
        (should (clime-test-serve--pump-until
                 (lambda () (clime-test-serve--client-done-p b))))
        (should (= 200 (car (clime-test-serve--client-response b))))))))

;;; C7: policy validation and resolution parity

(defun clime-test-serve--tl-policy-app (group-policy command-policy)
  "Return an app whose group has GROUP-POLICY and command COMMAND-POLICY."
  (let* ((command (clime-make-command :name "leaf" :handler (lambda (_ctx) "leaf")
                                      :adapter-policies (and command-policy
                                                             `((http . ,command-policy)))))
         (group (clime-make-group :name "branch" :children (list (cons "leaf" command))
                                  :adapter-policies (and group-policy
                                                         `((http . ,group-policy))))))
    (clime-make-app :name "tl-policy" :children (list (cons "branch" group)))))

(ert-deftest clime-test-serve/tl-policy-validation-refuses-at-start ()
  "C7: top-level without :bound, a non-positive, non-finite or non-numeric
:bound, an unknown :dispatch, and a local inline with a local :bound each
refuse at start naming the node."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (dolist (case `((nil (:dispatch top-level) "leaf")
                  ((:dispatch top-level) nil "branch")
                  (nil (:dispatch top-level :bound 0) "leaf")
                  (nil (:dispatch top-level :bound -1) "leaf")
                  (nil (:dispatch top-level :bound ,(/ 1.0 0.0)) "leaf")
                  (nil (:dispatch top-level :bound ,(/ 0.0 0.0)) "leaf")
                  (nil (:dispatch top-level :bound "5") "leaf")
                  (nil (:dispatch sideways :bound 5) "leaf")
                  (nil (:dispatch inline :bound 5) "leaf")))
    (let ((err (should-error (clime-serve (clime-test-serve--tl-policy-app
                                           (nth 0 case) (nth 1 case))
                                          :port 0))))
      (should (string-match-p (regexp-quote (format-message "`%s'" (nth 2 case)))
                              (error-message-string err))))))

(ert-deftest clime-test-serve/tl-policy-inheritance-and-inert-bound ()
  "C7: a group's :dispatch applies to its commands unless overridden, and an
inherited :bound under a local inline override is accepted and inert."
  (skip-unless (featurep 'clime-serve))
  (let* ((app (clime-test-serve--tl-policy-app '(:dispatch top-level :bound 5)
                                               '(:dispatch inline)))
         (leaf (cdr (assoc "leaf" (clime-group-children
                                   (cdr (assoc "branch" (clime-group-children app))))))))
    (clime-serve--validate-http-policies app)
    (should (eq 'inline (clime-serve--dispatch-mode leaf))))
  (let* ((app (clime-test-serve--tl-policy-app '(:dispatch top-level :bound 5) nil))
         (leaf (cdr (assoc "leaf" (clime-group-children
                                   (cdr (assoc "branch" (clime-group-children app))))))))
    (clime-serve--validate-http-policies app)
    (should (eq 'top-level (clime-serve--dispatch-mode leaf)))))

(ert-deftest clime-test-serve/tl-resolution-parity-with-run-request ()
  "C7: for a suffixed path, a bare path, an alias, an unknown suffix, an
inline sibling, trailing rest segments and a non-resolving path, the
filter selects the node, args and format run-request uses, and the mode
follows that node; a non-resolving path takes the inline 404."
  (clime-test-serve--with-tl-server (server port events)
    (dolist (case '(("POST" "/assistant/ask.json" "a1" top-level 200 ("assistant" "ask") nil json)
                    ("POST" "/assistant/ask" "a2" top-level 200 ("assistant" "ask") nil nil)
                    ("POST" "/assistant/query" "a3" top-level 200 ("assistant" "ask") nil nil)
                    ("GET" "/assistant/fetch/x/y" nil top-level 200 ("assistant" "fetch") ("x" "y") nil)
                    ("GET" "/assistant/ping" nil inline 200 ("assistant" "ping") nil nil)
                    ("GET" "/assistant/ask.xyz" nil inline 404 nil nil nil)
                    ("GET" "/nope" nil inline 404 nil nil nil)))
      (cl-destructuring-bind (method target id mode status path parts fmt) case
        (setq clime-test-serve--tl-calls nil)
        (when id (clime-test-serve--tl-release id))
        (let ((client (if (equal method "POST")
                          (clime-test-serve--ask port id target)
                        (clime-test-serve--send port method target)))
              (entry nil))
          (if (eq mode 'top-level)
              (progn
                (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
                (setq entry (car (clime-test-serve--tl-queue server)))
                (should (clime-serve-run-pending server)))
            (should (clime-test-serve--pump-until
                     (lambda () (clime-test-serve--client-done-p client))))
            (should-not (clime-test-serve--tl-queue server)))
          (should (clime-test-serve--pump-until
                   (lambda () (clime-test-serve--client-done-p client))))
          (should (equal (list target status)
                         (list target (car (clime-test-serve--client-response client)))))
          (let ((call (car clime-test-serve--tl-calls)))
            (should (equal (list target path)
                           (list target (cdr (plist-get call :path)))))
            (should (equal parts (plist-get call :parts)))
            (should (eq (eq mode 'top-level) (and call (plist-get call :deadline) t)))
            (when entry
              (should (eq fmt (and (clime-serve--entry-format entry)
                                   (clime-output-format-name
                                    (clime-serve--entry-format entry))))))))))))

;; Ruling N6: the effective :bound is the minimum over the node and its
;; ancestors; observed through the deadline each request is admitted with.
(ert-deftest clime-test-serve/tl-bound-is-minimum-over-ancestors ()
  "C7 (ruling N6): a child :bound shorter than its group's wins, and a
longer one is capped by the group's, as seen in the frozen deadline."
  (clime-test-serve--with-tl-server (server port events)
    (dolist (case '(("/assistant/brief?id=s" "s" 0.3)
                    ("/assistant/long?id=l" "l" 5)))
      (cl-destructuring-bind (target id bound) case
        (clime-test-serve--tl-release id)
        (let* ((before (float-time))
               (client (clime-test-serve--send port "GET" target))
               (admitted nil))
          (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
          (setq admitted (float-time))
          (should (clime-serve-run-pending server))
          (should (clime-test-serve--pump-until
                   (lambda () (clime-test-serve--client-done-p client))))
          (should (= 200 (car (clime-test-serve--client-response client))))
          (let ((deadline (plist-get (car clime-test-serve--tl-calls) :deadline)))
            (should (<= (+ before bound) deadline (+ admitted bound)))))))))

;;; C10: the Futur leg (consumer-shaped, test-only)

(defconst clime-test-serve--futur-sha256
  "949a17f09cb21df42eb3585f6432041c0b1cb26f0f64b0de6715d096e159f2b6"
  "SHA-256 of the reviewed futur.el (Futur 2.1); any other file is refused.")

(defun clime-test-serve--file-sha256 (file)
  "Return the SHA-256 of FILE's bytes."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (secure-hash 'sha256 (current-buffer))))

(defun clime-test-serve--futur-file ()
  "Return the reviewed futur.el named by CLIME_TEST_FUTUR_FILE.
Skip when it is unset, unless CLIME_TEST_FUTUR_REQUIRED is set; fail when
the file is missing or its digest differs."
  (let ((file (getenv "CLIME_TEST_FUTUR_FILE")))
    (cond
     ((and file (not (string-empty-p file)))
      (unless (file-regular-p file)
        (ert-fail (format "CLIME_TEST_FUTUR_FILE is not a file: %s" file)))
      (unless (equal clime-test-serve--futur-sha256 (clime-test-serve--file-sha256 file))
        (ert-fail (format "CLIME_TEST_FUTUR_FILE is not the reviewed futur.el: %s" file)))
      file)
     ((getenv "CLIME_TEST_FUTUR_REQUIRED")
      (ert-fail "CLIME_TEST_FUTUR_REQUIRED is set but CLIME_TEST_FUTUR_FILE is not"))
     (t (ert-skip "CLIME_TEST_FUTUR_FILE unset: no reviewed futur.el for the C10 leg")))))

(ert-deftest clime-test-serve/tl-futur-wait-lawful-only-at-top-level ()
  "C10: in a fresh Emacs on Futur's timer backend, a marked handler waits
with `futur-blocking-wait-to-get-result' and completes 200 while an
inline request is answered during the wait; the same handler on an
inline route gets Futur's inhibit-quit refusal as the fault response."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (let* ((file (clime-test-serve--futur-file))
         (root clime-test-serve--root)
         ;; The same binary as this run, so a stock witness stays stock.
         (emacs (expand-file-name invocation-name invocation-directory))
         (forms
          `((run-with-timer 30 nil (lambda () (kill-emacs 3)))
            (setq futur-use-threads nil)
            (unless (equal ,clime-test-serve--futur-sha256
                           (with-temp-buffer
                             (set-buffer-multibyte nil)
                             (insert-file-contents-literally ,file)
                             (secure-hash 'sha256 (current-buffer))))
              (error "futur.el digest changed before load"))
            (load ,file nil t t)
            (require 'clime-serve-futur-leg)
            (clime-serve-futur-leg-main)))
         (output
          (with-temp-buffer
            (let ((rc (apply #'call-process emacs nil t nil "--batch" "-Q"
                             "-L" root "-L" (expand-file-name "lib/web-server" root)
                             "-L" (expand-file-name "tests" root)
                             (mapcan (lambda (f) (list "--eval" (prin1-to-string f)))
                                     forms))))
              (cons rc (buffer-string)))))
         (result (and (string-match "^CLIME-C10-RESULT: \\(.*\\)$" (cdr output))
                      (car (read-from-string (match-string 1 (cdr output)))))))
    (should (equal (list 0 t) (list (car output) (and result t))))
    (should (equal 200 (plist-get result :top-status)))
    (should (plist-get result :top-waited))
    (should (equal 200 (plist-get result :during-status)))
    (should (eq t (plist-get result :during-done-at-delivery)))
    (should (equal 500 (plist-get result :negative-status)))
    (should (string-match-p "Blocking/waiting within an asynchronous context"
                            (plist-get result :negative-error)))
    (should (equal '(completed completed runtime-error) (plist-get result :phases)))))

;;; C8: deadline surface

(ert-deftest clime-test-serve/tl-deadline-frozen-at-admission ()
  "C8: in a marked handler the deadline is the one frozen at admission, not
at run start, and the remaining time agrees with it; inline handlers see
nil for both."
  (clime-test-serve--with-tl-server (server port events)
    (clime-test-serve--tl-release "a")
    (let* ((before (float-time))
           (a (clime-test-serve--ask port "a"))
           (admitted nil))
      (should (clime-test-serve--pump-until (clime-test-serve--tl-queued-p server 1)))
      (setq admitted (float-time))
      (clime-test-serve--pump-for 0.3)
      (should (clime-serve-run-pending server))
      (should (clime-test-serve--pump-until
               (lambda () (clime-test-serve--client-done-p a))))
      (let* ((call (car clime-test-serve--tl-calls))
             (deadline (plist-get call :deadline)))
        (should (<= (+ before 5) deadline (+ admitted 5)))
        ;; The deadline lives in the admission record only (ruling N7).
        (should-not (plist-get (clime-dispatch-request-metadata
                                (clime-context-request (plist-get call :ctx)))
                               :deadline))
        (should (< (abs (- (plist-get call :remaining)
                           (- deadline (plist-get call :now))))
                   0.05))))
    (let ((health (clime-test-serve--send port "GET" "/health")))
      (should (clime-test-serve--pump-until
               (lambda () (clime-test-serve--client-done-p health))))
      (let ((call (car clime-test-serve--tl-calls)))
        (should (eq 'health (plist-get call :kind)))
        (should-not (plist-get call :deadline))
        (should-not (plist-get call :remaining))))))

(ert-deftest clime-test-serve/tl-deadline-not-forgeable-through-metadata ()
  "C8: a :deadline in request metadata grants no deadline.  Pipe and spool
frames carry client metadata into the dispatch request, and an inline
serve dispatch takes whatever request it is given; each ordinary handler
sees no deadline and no remaining time.  Only top-level admission sets one."
  (skip-unless (featurep 'clime-serve))
  (require 'clime-pipe)
  (require 'clime-spool)
  (let ((clime-test-serve--tl-calls nil)
        (forged '(:deadline 9.0e9)))
    (clime-pipe-dispatch-frame
     clime-test--serve-tl-app
     `(:clime/pipe-request 1 :id "forged-pipe" :path ("health") :inputs nil
                           :metadata ,forged))
    (clime-spool-dispatch-frame
     clime-test--serve-tl-app
     `(:clime/spool-request 1 :id "forged-spool" :path ("health") :inputs nil
                            :metadata ,forged :auth nil))
    (clime-serve--dispatch-request
     clime-test--serve-tl-app
     (clime-make-dispatch-request :surface 'serve :adapter 'http :path '("health")
                                  :metadata (append '(:method GET :body-bytes 0) forged)))
    (should (equal '((health) (health) (health)) (clime-test-serve--tl-kinds)))
    (should (equal '((nil nil) (nil nil) (nil nil))
                   (mapcar (lambda (call) (list (plist-get call :deadline)
                                                (plist-get call :remaining)))
                           (reverse clime-test-serve--tl-calls))))))

;;; ─── Source-sensitive seeding ───────────────────────────────────────────

(ert-deftest clime-test-serve/json-body-keeps-null-and-empty-query-keeps-bare-flags ()
  "JSON body values survive seeding as decoded; query/form bare flags seed t.
An empty JSON object member decodes to nil like null; this keeps that
representation rather than distinguishing it.  Typed strings still coerce."
  (skip-unless (featurep 'clime-serve))
  (let* ((params 'unset)
         (app (clime-make-app
               :name "seeding"
               :children
               (list (cons "probe"
                           (clime-make-command
                            :name "probe"
                            :options
                            (cons (clime-make-option :name 'count :flags '("--count")
                                                     :type 'integer)
                                  (mapcar (lambda (name)
                                            (clime-make-option
                                             :name name :flags (list (format "--%s" name))))
                                          '(bare empty absent blank missing hollow
                                                 off on zero items)))
                            :handler (lambda (ctx)
                                       (setq params (clime-context-params ctx))
                                       "ok"))))))
         (body (concat "{\"blank\":\"\",\"missing\":null,\"hollow\":{},"
                       "\"off\":false,\"on\":true,\"zero\":0,"
                       "\"items\":[1,\"two\"],\"count\":\"7\"}"))
         (request (clime-serve--request-from-web-server
                   'POST '("probe") '((:CONTENT-TYPE . "application/json")) body
                   "127.0.0.1" 8080 '(("bare" . t) ("empty" . "") ("absent"))))
         (result (clime-serve--dispatch-request app request)))
    (should (= 200 (plist-get result :status)))
    (dolist (name '(bare empty absent))
      (should (eq t (plist-get params name))))
    (should (equal "" (plist-get params 'blank)))
    (dolist (name '(missing hollow))
      (should (plist-member params name))
      (should (null (plist-get params name))))
    (should (eq :json-false (plist-get params 'off)))
    (should (eq t (plist-get params 'on)))
    (should (eql 0 (plist-get params 'zero)))
    (should (equal [1 "two"] (plist-get params 'items)))
    (should (eql 7 (plist-get params 'count)))))

;;; ─── Client disconnect mid-response ─────────────────────────────────────────
;;
;; A standalone server must outlive a client that closes before reading its
;; reply.  Two layers can kill it: SIGPIPE at its default disposition (exit
;; 141, any route), and, with SIGPIPE ignored, a write error escaping an
;; inline route's process filter (exit 255).  The witnesses run their
;; servers as child processes, never in the test Emacs, and close the client
;; with an ordinary FIN after sending, which reproduces both layers.

(defconst clime-test-serve--disconnect-forms
  '((require 'clime)
    (require 'clime-serve)
    (clime-app disconnect-fixture
      :version "1"
      (clime-command health
        :help "Health"
        (clime-handler (_ctx) "ok"))
      (clime-command pid
        :help "The serving Emacs process id"
        (clime-handler (_ctx) (number-to-string (emacs-pid))))
      (clime-command big
        :help "A reply far larger than the socket buffers"
        (clime-handler (_ctx) (make-string (* 4 1024 1024) ?x)))
      (clime-command busy
        :help "A top-level reply after a busy wait"
        :adapter-policies '((http . (:dispatch top-level :bound 30)))
        (clime-handler (_ctx)
          (princ "BUSY-START\n" #'external-debugging-output)
          ;; Spin without reading process input, so the server cannot
          ;; learn of the client's close before it writes the reply.
          (let ((end (+ (float-time) 1.5)))
            (while (< (float-time) end)))
          (make-string (* 4 1024 1024) ?x))))
    (if (equal (getenv "CLIME_DISCONNECT_MODE") "child")
        ;; How an application child dies when its pipe reader leaves.
        (with-temp-buffer
          (call-process "sh" nil t nil "-c"
                        "(yes; echo \"yes_rc=$?\" >&2) | head -n 1 >/dev/null")
          (princ (buffer-string)))
      (let ((server (clime-serve disconnect-fixture :port 0)))
        (princ (format "PID=%d\nPORT=%d\n" (emacs-pid)
                       (process-contact (ws-process server) :service))
               #'external-debugging-output)
        (clime-serve-loop server))))
  "Fixture program: a disconnect-test server, or the child-signal probe.")

(defun clime-test-serve--disconnect-file (dir launcher)
  "Write the fixture program in DIR and return its path.
With LAUNCHER non-nil, prefix the generated clime-make launcher and make
the file executable; otherwise it is a plain file for `emacs -l'."
  (let ((file (expand-file-name (if launcher "disconnect-fixture" "disconnect-fixture.el") dir)))
    (with-temp-file file
      (if launcher
          (insert (clime-make--make-shebang
                   nil (format " -L %s -L %s" clime-test-serve--root
                               (expand-file-name "lib/web-server"
                                                 clime-test-serve--root))
                   nil))
        (insert ";;; -*- lexical-binding: t; -*-\n"))
      (dolist (form clime-test-serve--disconnect-forms)
        (insert (prin1-to-string form) "\n")))
    (when launcher (set-file-modes file #o755))
    file))

(defun clime-test-serve--await (pred seconds)
  "Return PRED's first non-nil value, polling process output for SECONDS."
  (let ((deadline (+ (float-time) seconds))
        (value nil))
    (while (and (not (setq value (funcall pred)))
                (< (float-time) deadline))
      (accept-process-output nil 0.05))
    value))

(defun clime-test-serve--buffer-match (buffer regexp)
  "Return the first group of REGEXP in BUFFER as a number, or nil."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-min))
      (and (re-search-forward regexp nil t)
           (string-to-number (match-string 1))))))

(defun clime-test-serve--count-matches (buffer regexp)
  "Return how many lines of BUFFER match REGEXP."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-min))
      (how-many regexp))))

(defun clime-test-serve--exited (proc buffer)
  "Fail the test: fixture server PROC has exited; report it with BUFFER."
  (ert-fail (list 'server-exited
                  :status (process-status proc)
                  :exit (process-exit-status proc)
                  :output (with-current-buffer buffer
                            (let ((text (buffer-string)))
                              (substring text (max 0 (- (length text) 800))))))))

(defmacro clime-test-serve--with-disconnect-server (spec &rest body)
  "Run BODY against a fixture server started from COMMAND.
SPEC is (PROC PORT BUFFER COMMAND &optional SUPERVISED).  The server
prints its PID and PORT, and answers /pid with that PID.  The PID is the
spawned process itself or, when SUPERVISED (a timeout wrapper), that
process's child.  The server and its buffer are always reclaimed."
  (declare (indent 1))
  (let ((proc (nth 0 spec)) (port (nth 1 spec)) (buffer (nth 2 spec))
        (command (nth 3 spec)) (supervised (nth 4 spec)))
    `(let* ((,buffer (generate-new-buffer " *clime-disconnect-server*"))
            (,proc (make-process :name "clime-disconnect-server" :buffer ,buffer
                                 :command ,command :connection-type 'pipe
                                 :noquery t :sentinel #'ignore))
            (,port nil))
       (unwind-protect
           (progn
             (setq ,port (clime-test-serve--await
                          (lambda ()
                            (or (clime-test-serve--buffer-match
                                 ,buffer "^PORT=\\([0-9]+\\)\n")
                                (not (process-live-p ,proc))))
                          60))
             (unless (and (numberp ,port) (process-live-p ,proc))
               (clime-test-serve--exited ,proc ,buffer))
             (let ((pid (clime-test-serve--buffer-match ,buffer "^PID=\\([0-9]+\\)\n")))
               (should (equal (if ,supervised
                                  (alist-get 'ppid (process-attributes pid))
                                pid)
                              (process-id ,proc))))
             (should (equal '(200 "ok")
                            (let ((r (clime-test-serve--raw-request ,port "GET" "/health" nil)))
                              (list (nth 0 r) (string-trim-right (nth 2 r))))))
             (should (equal (clime-test-serve--served-pid ,port)
                            (clime-test-serve--buffer-match ,buffer "^PID=\\([0-9]+\\)\n")))
             ,@body)
         (when (process-live-p ,proc) (delete-process ,proc))
         (kill-buffer ,buffer)))))

(defun clime-test-serve--send-then-close (port path &optional before-close)
  "Send GET PATH to PORT, call BEFORE-CLOSE if non-nil, then close unread.
The client is closed even when BEFORE-CLOSE fails."
  (let ((client (open-network-stream "clime-disconnect-client" nil "127.0.0.1" port)))
    (set-process-query-on-exit-flag client nil)
    (unwind-protect
        (progn
          (process-send-string
           client (format "GET %s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\n\r\n" path port))
          (when before-close (funcall before-close)))
      (delete-process client))))

(defun clime-test-serve--served-pid (port)
  "Return the process id the fixture server on PORT reports at /pid."
  (let ((r (clime-test-serve--raw-request port "GET" "/pid" nil)))
    (should (= 200 (nth 0 r)))
    (string-to-number (nth 2 r))))

(defun clime-test-serve--assert-survived (proc port buffer drop-regexp)
  "Assert fixture server PROC on PORT outlived a disconnect.
Wait until BUFFER logs DROP-REGEXP or PROC exits.  Then PROC must still
be live, answer /health, and have logged DROP-REGEXP exactly once."
  (clime-test-serve--await
   (lambda () (or (> (clime-test-serve--count-matches buffer drop-regexp) 0)
                  (not (process-live-p proc))))
   30)
  (unless (process-live-p proc)
    (clime-test-serve--exited proc buffer))
  (should (equal '(200 "ok")
                 (let ((r (clime-test-serve--raw-request port "GET" "/health" nil)))
                   (list (nth 0 r) (string-trim-right (nth 2 r))))))
  (should (process-live-p proc))
  ;; The same server Emacs answers, not a restarted one.
  (should (equal (clime-test-serve--served-pid port)
                 (clime-test-serve--buffer-match buffer "^PID=\\([0-9]+\\)\n")))
  (should (= 1 (clime-test-serve--count-matches buffer drop-regexp))))

(defconst clime-test-serve--inline-drop-re
  "^clime-serve: response 200 dropped: "
  "The one diagnostic an inline reply to a closed client leaves.")

(ert-deftest clime-test-serve/disconnect-inline-reply-sigpipe-ignored-keeps-server ()
  "W1: with SIGPIPE ignored, an inline reply to a closed client spares the server.
Layer 2 alone: before the fix the write error escapes the process filter
and batch Emacs exits 255."
  (skip-unless clime-test-serve--vendored-p)
  (let ((dir (make-temp-file "clime-disconnect-" t)))
    (unwind-protect
        (let ((file (clime-test-serve--disconnect-file dir nil)))
          (clime-test-serve--with-disconnect-server
              (proc port buffer
                    (list "sh" "-c"
                          (format "trap '' PIPE; exec emacs --batch -Q -L %s -L %s -l %s"
                                  (shell-quote-argument clime-test-serve--root)
                                  (shell-quote-argument
                                   (expand-file-name "lib/web-server"
                                                     clime-test-serve--root))
                                  (shell-quote-argument file))))
            (clime-test-serve--send-then-close port "/big")
            (clime-test-serve--assert-survived
             proc port buffer clime-test-serve--inline-drop-re)))
      (delete-directory dir t))))

(ert-deftest clime-test-serve/disconnect-top-level-reply-launcher-keeps-server ()
  "W2: a generated launcher spares the server when a top-level reply hits a closed client.
Layer 1 alone: `ws-respond' already catches the write error, but with
SIGPIPE at its default disposition the write kills the server (exit 141)."
  (skip-unless clime-test-serve--vendored-p)
  (let ((dir (make-temp-file "clime-disconnect-" t)))
    (unwind-protect
        (let ((launcher (clime-test-serve--disconnect-file dir t)))
          (clime-test-serve--with-disconnect-server (proc port buffer (list launcher))
            (clime-test-serve--send-then-close
             port "/busy"
             (lambda ()
               ;; Close only once the handler runs, so the close cannot
               ;; be seen before the reply is written.
               (should (clime-test-serve--await
                        (lambda () (or (> (clime-test-serve--count-matches
                                           buffer "^BUSY-START$")
                                          0)
                                       (not (process-live-p proc))))
                        30))))
            (clime-test-serve--assert-survived
             proc port buffer "^clime-serve: reply for /busy dropped: ")))
      (delete-directory dir t))))

(ert-deftest clime-test-serve/disconnect-inline-reply-launcher-keeps-server ()
  "W3: a generated launcher spares the server when an inline reply hits a closed client.
Both layers: before the fix the server exits 141 at the first failed write."
  (skip-unless clime-test-serve--vendored-p)
  (let ((dir (make-temp-file "clime-disconnect-" t)))
    (unwind-protect
        (let ((launcher (clime-test-serve--disconnect-file dir t)))
          (clime-test-serve--with-disconnect-server (proc port buffer (list launcher))
            (clime-test-serve--send-then-close port "/big")
            (clime-test-serve--assert-survived
             proc port buffer clime-test-serve--inline-drop-re)))
      (delete-directory dir t))))

(ert-deftest clime-test-serve/disconnect-launcher-children-keep-default-sigpipe ()
  "W4: an application child of a generated launcher still dies by SIGPIPE.
Only the server Emacs may ignore SIGPIPE; its children get the default."
  (let ((dir (make-temp-file "clime-disconnect-" t)))
    (unwind-protect
        (let ((launcher (clime-test-serve--disconnect-file dir t))
              (process-environment (cons "CLIME_DISCONNECT_MODE=child" process-environment)))
          (with-temp-buffer
            (should (= 0 (call-process launcher nil t nil)))
            (should (string-match-p "^yes_rc=141$" (buffer-string)))))
      (delete-directory dir t))))

(defun clime-test-serve--gnu-timeout-p ()
  "Return non-nil when a GNU coreutils timeout is on PATH, as launchers require."
  (cl-some (lambda (name)
             (let ((path (executable-find name)))
               (and path
                    (string-match-p "GNU coreutils"
                                    (with-temp-buffer
                                      (call-process path nil t nil "--version")
                                      (buffer-string))))))
           '("gtimeout" "timeout")))

(ert-deftest clime-test-serve/disconnect-inline-reply-timeout-launcher-keeps-server ()
  "W5: under the launcher's timeout wrapper, the server Emacs outlives a closed client.
The supervisor is the spawned process; the server is its child, whose
own PID is compared before and after the disconnect."
  (skip-unless clime-test-serve--vendored-p)
  (skip-unless (clime-test-serve--gnu-timeout-p))
  (let ((dir (make-temp-file "clime-disconnect-" t)))
    (unwind-protect
        (let ((launcher (clime-test-serve--disconnect-file dir t)))
          (clime-test-serve--with-disconnect-server
              (proc port buffer (list launcher "--timeout" "300") t)
            (clime-test-serve--send-then-close port "/big")
            (clime-test-serve--assert-survived
             proc port buffer clime-test-serve--inline-drop-re)))
      (delete-directory dir t))))

(ert-deftest clime-test-serve/disconnect-timeout-launcher-children-keep-default-sigpipe ()
  "W6: under the timeout wrapper, an application child still dies by SIGPIPE."
  (skip-unless (clime-test-serve--gnu-timeout-p))
  (let ((dir (make-temp-file "clime-disconnect-" t)))
    (unwind-protect
        (let ((launcher (clime-test-serve--disconnect-file dir t))
              (process-environment (cons "CLIME_DISCONNECT_MODE=child" process-environment)))
          (with-temp-buffer
            (should (= 0 (call-process launcher nil t nil "--timeout" "60")))
            (should (string-match-p "^yes_rc=141$" (buffer-string)))))
      (delete-directory dir t))))

(ert-deftest clime-test-serve/make-shebang-ignores-sigpipe-before-exec ()
  "The generated launcher ignores SIGPIPE once on line 2, before the
variable assignments that prefix exec."
  (let* ((shebang (clime-make--make-shebang nil " -L /x" nil))
         (lines (split-string shebang "\n" t))
         (line2 (nth 1 lines)))
    (should (= 2 (length lines)))
    (should (= 1 (with-temp-buffer
                   (insert line2)
                   (how-many "trap '' PIPE; " (point-min) (point-max)))))
    (should (string-search "trap '' PIPE; CLIME_ARGV0=\"$0\" exec " line2))
    (should (string-match-p "# clime-sh!:v5 " line2))))

;; Unit level: `clime-serve--send-response' is total over transport failure.

(defmacro clime-test-serve--with-recorded-writes (spec &rest body)
  "Run BODY recording writes and serve diagnostics.
SPEC is (WRITES LOGS FAIL).  WRITES and LOGS collect, oldest first, each
`process-send-string' string and each `clime-serve--log' line.  FAIL,
when non-nil, is a function of the write count returning a condition to
signal instead of writing, or nil to record the write."
  (declare (indent 1))
  (let ((writes (nth 0 spec)) (logs (nth 1 spec)) (fail (nth 2 spec)))
    `(let ((,writes nil) (,logs nil))
       (cl-letf (((symbol-function 'process-send-string)
                  (lambda (_proc string)
                    (let ((condition (and ,fail (funcall ,fail (1+ (length ,writes))))))
                      (if condition
                          (signal (car condition) (cdr condition))
                        (setq ,writes (append ,writes (list string)))
                        nil))))
                 ((symbol-function 'clime-serve--log)
                  (lambda (fmt &rest args)
                    (setq ,logs (append ,logs (list (apply #'format fmt args)))))))
         ,@body))))

(defun clime-test-serve--pipe-process ()
  "Return a fresh live pipe process standing in for a client connection."
  (make-pipe-process :name "clime-disconnect-conn" :noquery t))

(ert-deftest clime-test-serve/send-response-dead-connection-writes-nothing ()
  "A reply to a connection that is no longer live is dropped without a write."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (let ((proc (clime-test-serve--pipe-process)))
    (delete-process proc)
    (clime-test-serve--with-recorded-writes (writes logs nil)
      (should-not (clime-serve--send-response proc '(:status 200 :body "ok")))
      (should-not writes)
      (should (= 1 (length logs)))
      (should (string-prefix-p "response 200 dropped: " (car logs))))))

(ert-deftest clime-test-serve/send-response-write-failure-closes-once ()
  "A transport error mid-reply closes the connection; nothing more is written."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (let ((proc (clime-test-serve--pipe-process)))
    (unwind-protect
        (clime-test-serve--with-recorded-writes
            (writes logs (lambda (n)
                           (and (= n 2)
                                '(file-error "Writing to process"
                                             "Connection reset by peer"))))
          (should-not (clime-serve--send-response proc '(:status 200 :body "ok")))
          ;; The header block went out; the body write failed; no 500 follows.
          (should (= 1 (length writes)))
          (should (string-prefix-p "HTTP/1.1 200" (car writes)))
          (should-not (process-live-p proc))
          (should (= 1 (length logs)))
          (should (string-prefix-p "response 200 dropped: " (car logs))))
      (when (process-live-p proc) (delete-process proc)))))

(ert-deftest clime-test-serve/send-response-live-programming-error-propagates ()
  "A non-transport error on a still-live connection is not swallowed."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (let ((proc (clime-test-serve--pipe-process)))
    (unwind-protect
        (clime-test-serve--with-recorded-writes
            (_writes logs (lambda (_n) '(wrong-type-argument stringp 42)))
          (should-error (clime-serve--send-response proc '(:status 200 :body "ok"))
                        :type 'wrong-type-argument)
          (should-not logs)
          (should (process-live-p proc)))
      (when (process-live-p proc) (delete-process proc)))))

(ert-deftest clime-test-serve/send-response-write-ending-connection-drops-once ()
  "A non-file error that leaves the connection dead is a transport drop too.
This is the classifier's second branch: the write ends the process, then
signals an ordinary error."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (let ((proc (clime-test-serve--pipe-process)))
    (unwind-protect
        (clime-test-serve--with-recorded-writes
            (writes logs (lambda (n)
                           (when (= n 2)
                             (delete-process proc)
                             '(error "Process clime-disconnect-conn not running"))))
          (should-not (clime-serve--send-response proc '(:status 200 :body "ok")))
          (should (= 1 (length writes)))
          (should (= 1 (length logs)))
          (should (string-prefix-p "response 200 dropped: " (car logs))))
      (when (process-live-p proc) (delete-process proc)))))

(ert-deftest clime-test-serve/send-response-success-returns-t ()
  "A fully written reply returns t, with the header block then the body."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (let ((proc (clime-test-serve--pipe-process)))
    (unwind-protect
        (clime-test-serve--with-recorded-writes (writes logs nil)
          (should (eq t (clime-serve--send-response
                         proc '(:status 200 :body "ok" :content-type "text/plain"))))
          (should (= 2 (length writes)))
          (should (string-prefix-p "HTTP/1.1 200" (nth 0 writes)))
          (should (string-match-p "^Content-Length: 2\r$" (nth 0 writes)))
          (should (equal "ok" (nth 1 writes)))
          (should-not logs))
      (when (process-live-p proc) (delete-process proc)))))

(ert-deftest clime-test-serve/handler-error-on-dead-connection-is-dropped ()
  "An error escaping the root handler for a dead connection is logged, not raised.
Raising it would make web-server write a 500 to the dead connection from
the process filter.  For a live connection the error still propagates."
  (skip-unless (featurep 'clime-serve))
  (clime-test-serve--require-web-server)
  (let ((handler (clime-serve--make-handler clime-test--serve-app)))
    (dolist (live '(nil t))
      (let ((proc (clime-test-serve--pipe-process)))
        (unwind-protect
            (let ((request (make-instance 'ws-request :process proc
                                          :headers (list '(:GET . "/health")))))
              (unless live (delete-process proc))
              (clime-test-serve--with-recorded-writes (writes logs nil)
                (cl-letf (((symbol-function 'clime-serve--resolve-route)
                           (lambda (&rest _) (error "disconnect-route-boom"))))
                  (if live
                      (should-error (funcall handler request))
                    (funcall handler request)
                    (should-not writes)
                    (should (= 1 (length logs)))
                    (should (string-match-p "disconnect-route-boom" (car logs)))))))
          (when (process-live-p proc) (delete-process proc)))))))

(provide 'clime-serve-tests)
;;; clime-serve-tests.el ends here
