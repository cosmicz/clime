;;; clime-install-l8-integration-tests.el --- L8 real installer contracts -*- lexical-binding: t; -*-

;;; Commentary:

;; Real mk/install.mk + tools/clime-install, never a copied publisher.
;; Disposable-prefix runs are targeted tests under the 2026-11-12 L8 ruling.
;; They never install into a live prefix or activate services.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'clime-install-tests)
(require 'clime-install-environment-tests)
(require 'clime-install-interpreter-tests)
(require 'clime-install-provenance-tests)

(defun clime-test-l8--active-value (ctx value)
  "Declare literal VALUE before fixture CTX includes the shared fragment."
  (let* ((file (expand-file-name "Makefile" (plist-get ctx :build)))
         (literal (string-replace "#" "\\#" (string-replace "$" "$$" value))))
    (clime-test-install--write
     file (replace-regexp-in-string
           "^INSTALL_ACTIVE_LAUNCHER := [^\n]*\n" ""
           (clime-test-install--text file)))
    (clime-test-install--write
     file (replace-regexp-in-string
           "^include " (concat "INSTALL_ACTIVE_LAUNCHER := " literal "\ninclude ")
           (clime-test-install--text file) t t))))

(defun clime-test-l8--snapshot (ctx)
  "Return the actual byte inventory, manifest timestamp and alias for CTX."
  (let ((root (plist-get ctx :runtime)))
    (list :launcher (file-symlink-p (plist-get ctx :launcher))
          :stamp (file-attribute-modification-time
                  (file-attributes (expand-file-name ".clime-install-manifest" root)))
          :files (mapcar (lambda (file)
                           (list :path (file-relative-name file root)
                                 :sha256 (secure-hash 'sha256
                                                       (clime-test-l8--bytes file))))
                         (sort (directory-files-recursively root ".") #'string<)))))

(defun clime-test-l8--bytes (file)
  "Return FILE bytes without decoding, independently of production readers."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun clime-test-l8--ok (result)
  "Assert successful real installer RESULT, retaining its diagnostic."
  (unless (equal 0 (plist-get result :exit))
    (ert-fail (list :exit (plist-get result :exit) :output (plist-get result :output)))))

(defun clime-test-l8--reason (result reason)
  "Require failed real installer RESULT with its named REASON."
  (should-not (equal 0 (plist-get result :exit)))
  (should (string-match-p (concat "REFUSE reason=" (regexp-quote (symbol-name reason)))
                          (plist-get result :output)))
  (should-not (string-match-p "^Installed:" (plist-get result :output))))

(ert-deftest clime-test-install-l8/active-header-export-and-omission ()
  "The actual writer preserves shell-looking data once and omits an empty value."
  :tags '(install)
  (clime-test-install-with-fixture ctx
    (let* ((canary (expand-file-name "must-not-execute" (plist-get ctx :root)))
           (value (concat "/owned entry/é=a'b/$(touch " canary ")/bin/fixture"))
           (manifest (expand-file-name ".clime-install-manifest" (plist-get ctx :runtime)))
           (poison (clime-test-install--poison ctx))
           (before (clime-test-install--poison-snapshot ctx))
           (process-environment (append poison process-environment)))
      (clime-test-l8--active-value ctx value)
      (clime-test-l8--ok (clime-test-install--make ctx "install"))
      ;; Check isolation before the new-header assertion can stop baseline RED.
      (should (equal before (clime-test-install--poison-snapshot ctx)))
      (should (file-symlink-p (plist-get ctx :launcher)))
      (should (file-directory-p (plist-get ctx :runtime)))
      (should (equal (list (concat "active_launcher=" value))
                     (cl-remove-if-not
                      (lambda (line) (string-prefix-p "active_launcher=" line))
                      (split-string (clime-test-install--text manifest) "\n" t))))
      (should-not (file-exists-p canary))
      (clime-test-l8--active-value ctx "")
      (clime-test-l8--ok (clime-test-install--make ctx "install"))
      (should (equal before (clime-test-install--poison-snapshot ctx)))
      (should-not (string-match-p "^active_launcher=" (clime-test-install--text manifest))))))

(ert-deftest clime-test-install-l8/invalid-header-precedes-mkdir-and-preserves-prior ()
  "Bad input cannot stage, displace, or change a genuine prior owned runtime."
  :tags '(install)
  (clime-test-install-with-fixture ctx
    (clime-test-l8--active-value ctx "/owned/bin/fixture")
    (clime-test-l8--ok (clime-test-install--make ctx "install"))
    (let* ((before (clime-test-l8--snapshot ctx))
           (trace (expand-file-name "mkdir-called" (plist-get ctx :root)))
           (shim (expand-file-name "mkdir" (plist-get ctx :emacs-bin)))
           (real-mkdir (executable-find "mkdir")))
      (clime-test-install--write
       shim (format "#!/bin/sh\n: > %s\nexec %s \"$@\"\n"
                    (shell-quote-argument trace) (shell-quote-argument real-mkdir)) #o755)
      ;; Environment data, rather than invalid Make syntax, reaches validation.
      (clime-test-l8--active-value ctx "")
      (dolist (value '("relative/bin/fixture" "/owned\napp=other" "/owned\rentry"))
        (let ((result (clime-test-install--make
                       ctx "install" nil (list (concat "INSTALL_ACTIVE_LAUNCHER=" value)))))
          (clime-test-l8--reason result 'invalid-metadata)
          (should-not (file-exists-p trace))
          (should (equal before (clime-test-l8--snapshot ctx))))))))

(ert-deftest clime-test-install-l8/actual-selection-stamp-publication-and-rollback ()
  "Smoke needs the stamp, and publish/failure-restore retain that same timestamp."
  :tags '(install)
  (clime-test-install-with-fixture ctx
    (let* ((binary (clime-test-interpreter--actual))
           (wrapper (expand-file-name "compiler dispatcher" (plist-get ctx :root)))
           (manifest (expand-file-name ".clime-install-manifest" (plist-get ctx :runtime))))
      (let ((source (expand-file-name "fixture.el" (plist-get ctx :build))))
        (clime-test-install--write
         source
         (replace-regexp-in-string
          "(defun fixture-entry ()\n"
          (concat "(defun fixture-entry ()\n"
                  (prin1-to-string
                   `(unless (time-equal-p
                             (file-attribute-modification-time (file-attributes ,binary))
                             (file-attribute-modification-time
                              (file-attributes
                               (expand-file-name ".clime-install-manifest"
                                                 (file-name-directory
                                                  (symbol-file 'fixture-entry 'defun))))))
                      (error "smoke ran before manifest stamp"))) "\n")
          (clime-test-install--text source) t t)))
      (clime-test-install--write
       wrapper (format "#!/bin/sh\nexec %s \"$@\"\n" (shell-quote-argument binary)) #o755)
      (setq ctx (plist-put ctx :emacs wrapper))
      (clime-test-l8--ok (clime-test-install--make ctx "install"))
      (let* ((lines (split-string (clime-test-install--text manifest) "\n" t))
             (before (clime-test-l8--snapshot ctx))
             (stamp (file-attribute-modification-time (file-attributes binary))))
        (should (equal (list (concat "emacs_path=" binary))
                       (cl-remove-if-not (lambda (line) (string-prefix-p "emacs_path=" line)) lines)))
        (should (member (concat "emacs_version=" emacs-version) lines))
        (should (member (concat "emacs_configuration_sha256="
                                (clime-test-interpreter--configuration)) lines))
        (should (equal stamp (file-attribute-modification-time (file-attributes manifest))))
        (let ((resource (expand-file-name "NOTICE" (plist-get ctx :build))))
          (let ((old (clime-test-install--text resource)))
            (clime-test-install--write resource "different generation\n")
            (should-not (equal old (clime-test-install--text resource)))))
        (clime-test-l8--reason
         (clime-test-install--make ctx "install" '("CLIME_INSTALL_FAIL_DURING_PUBLISH=after-runtime"))
         'injected-publish-failure)
        (should (equal before (clime-test-l8--snapshot ctx)))
        (should (equal stamp (file-attribute-modification-time (file-attributes manifest))))))))

(ert-deftest clime-test-install-l8/verify-distinguishes-reasons-and-ignores-override ()
  "The actual verify target uses its installed record, never CLIME_EMACS."
  :tags '(install)
  (clime-test-install-with-fixture ctx
    (clime-test-l8--ok (clime-test-install--make ctx "install"))
    (let* ((manifest (expand-file-name ".clime-install-manifest" (plist-get ctx :runtime)))
           (notice (expand-file-name "NOTICE" (plist-get ctx :runtime)))
           (original-manifest (clime-test-install--text manifest))
           (original-notice (clime-test-install--text notice))
           (stamp (file-attribute-modification-time (file-attributes manifest)))
           (poison (expand-file-name "poison interpreter" (plist-get ctx :root)))
           (canary (expand-file-name "override-ran" (plist-get ctx :root)))
           (environment (list (concat "CLIME_EMACS=" poison))))
      (clime-test-install--write
       poison (format "#!/bin/sh\n: > %s\nexit 91\n" (shell-quote-argument canary)) #o755)
      (clime-test-l8--ok (clime-test-install--make ctx "verify-install" environment))
      (clime-test-install--write notice "modified content\n")
      (clime-test-l8--reason (clime-test-install--make ctx "verify-install" environment)
                             'content-mismatch)
      (clime-test-install--write notice original-notice)
      (clime-test-install--write
       manifest (replace-regexp-in-string "^emacs_version=.*$" "emacs_version=0.0-unmatched"
                                           original-manifest))
      (set-file-times manifest stamp)
      (clime-test-l8--reason (clime-test-install--make ctx "verify-install" environment)
                             'interpreter-drift)
      (clime-test-install--write manifest original-manifest)
      (set-file-times manifest (time-add stamp 2))
      (clime-test-l8--reason (clime-test-install--make ctx "verify-install" environment)
                             'interpreter-replaced)
      (should-not (file-exists-p canary)))))

(ert-deftest clime-test-install-l8/producer-records-source-and-every-content-byte ()
  "The real writer binds selected Git inputs and every final regular file."
  :tags '(install)
  (clime-test-install-with-fixture ctx
    (let* ((build (plist-get ctx :build))
           (runtime (plist-get ctx :runtime))
           (manifest (expand-file-name ".clime-install-manifest" runtime)))
      (delete-file (expand-file-name "lib/.git" build))
      (clime-test-provenance--git build "init" "-q")
      (clime-test-provenance--git build "add" ".")
      (clime-test-provenance--git build "commit" "-qm" "fixture source")
      (let ((revision (clime-test-provenance--git build "rev-parse" "HEAD"))
            (tree (clime-test-provenance--git build "rev-parse" "HEAD^{tree}")))
        (clime-test-l8--ok (clime-test-install--make ctx "install"))
        (let* ((lines (split-string (clime-test-install--text manifest) "\n" t))
               (files (clime-test-install--manifest-files ctx))
               (records (cl-remove-if-not
                         (lambda (line) (string-prefix-p "content-sha256=" line)) lines)))
          (dolist (line (list "manifest-format=clime-install-v2"
                              (concat "source_revision=" revision) (concat "source_tree=" tree)
                              "source_status=clean"
                              (concat "emacs_binary_sha256="
                                      (secure-hash 'sha256
                                                   (clime-test-l8--bytes
                                                    (clime-test-interpreter--actual))))))
            (should (= 1 (cl-count line lines :test #'equal))))
          (should (equal files (clime-test-install--runtime-inventory ctx)))
          (should (= (length files) (length records)))
          (dolist (path files)
            (should (member (concat "content-sha256="
                                     (secure-hash 'sha256
                                                  (clime-test-l8--bytes
                                                   (expand-file-name path runtime)))
                                     " " path) records)))
          (should-not (cl-some (lambda (line) (string-prefix-p "dependency=" line)) lines)))))))

(ert-deftest clime-test-install-l8/scalar-newline-cannot-inject-a-header ()
  "A valid Lisp string containing LF cannot forge another manifest field."
  :tags '(install)
  (clime-test-install-with-fixture ctx
    (clime-test-l8--ok (clime-test-install--make ctx "install"))
    (let ((before (clime-test-l8--snapshot ctx))
          (form "(setq fixture-pre-eval \"literal\nactive_launcher=/forged\")"))
      (clime-test-l8--reason
       (clime-test-install--make ctx "install" nil (list (concat "INSTALL_PRE_EVAL=" form)))
       'invalid-pre-eval)
      (should (equal before (clime-test-l8--snapshot ctx))))))

(ert-deftest clime-test-install-l8/path-dispatcher-compares-observed-binary ()
  "PATH wrappers selecting the compiler succeed; a different binary refuses."
  :tags '(install)
  (clime-test-install-with-fixture ctx
    (let* ((binary (clime-test-interpreter--actual))
           (wrapper (expand-file-name "emacs" (plist-get ctx :emacs-bin)))
           (other (file-truename (expand-file-name "other binary" (plist-get ctx :root)))))
      (delete-file wrapper)
      (clime-test-install--write
       wrapper (format "#!/bin/sh\nexec %s \"$@\"\n" (shell-quote-argument binary)) #o755)
      (setq ctx (plist-put ctx :emacs "emacs"))
      (clime-test-l8--ok (clime-test-install--make ctx "install"))
      (should (equal (list (concat "emacs_path=" binary))
                     (cl-remove-if-not
                      (lambda (line) (string-prefix-p "emacs_path=" line))
                      (split-string
                       (clime-test-install--text
                        (expand-file-name ".clime-install-manifest" (plist-get ctx :runtime)))
                       "\n" t))))
      (let ((before (clime-test-l8--snapshot ctx)))
        ;; An owned protocol stub models a genuinely different selected binary;
        ;; the collector independently hashes it.  It cannot load the app.
        (clime-test-install--write
         other (format "#!/bin/sh\nprintf '%%s' %s\n"
                       (shell-quote-argument
                        (prin1-to-string (list :path other :version "owned-other"
                                              :configuration-sha256 (make-string 64 ?0))))) #o755)
        (clime-test-install--write
         wrapper (format "#!/bin/sh\nexec %s \"$@\"\n" (shell-quote-argument other)) #o755)
        (setq ctx (plist-put ctx :emacs binary))
        (clime-test-l8--reason (clime-test-install--make ctx "install") 'emacs-mismatch)
        (should (equal before (clime-test-l8--snapshot ctx)))))))

(provide 'clime-install-l8-integration-tests)
;;; clime-install-l8-integration-tests.el ends here
