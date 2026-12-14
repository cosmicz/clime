;;; clime-install-active-tests.el --- Declared active entry metadata -*- lexical-binding: t; -*-

;;; Commentary:

;; clime-9h1m L8 first slice.  Exercise literal header data in the existing
;; owned manifest.  These fixtures do not install or activate a runtime.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'clime-install-manifest nil t)

(defvar clime-test-install-active--evaluated nil
  "Dynamic canary; a manifest reader must never evaluate stored forms.")

(defun clime-test-install-active--write (file text)
  "Write TEXT to FILE as UTF-8 without invoking the installation writer."
  (let ((coding-system-for-write 'utf-8-unix))
    (with-temp-file file (insert text))))

(defmacro clime-test-install-active--with-runtime (header &rest body)
  "Create owned RUNTIME with literal HEADER and run BODY, without installation."
  (declare (indent 1) (debug t))
  `(let* ((runtime (make-temp-file "clime active " t))
          (manifest (expand-file-name ".clime-install-manifest" runtime)))
     (unwind-protect
         (progn
           (clime-test-install-active--write
            (expand-file-name ".clime-install" runtime) "clime-install-v1\n")
           (clime-test-install-active--write manifest ,header)
           ,@body)
       (delete-directory runtime t))))

(defun clime-test-install-active--require-api ()
  "Assert presence of the proposed port before testing behavior."
  (should (fboundp 'clime-install-manifest-active-launcher)))

(defun clime-test-install-active--refused (runtime app reason)
  "Assert header read from RUNTIME for APP refuses with typed REASON."
  (clime-test-install-active--require-api)
  (let ((condition
         (should-error (clime-install-manifest-active-launcher runtime app)
                       :type 'clime-install-manifest-error)))
    (should (eq reason (plist-get (cdr condition) :reason)))
    (should-not (plist-member (cdr condition) :bytes))))

(ert-deftest clime-test-install-active/literal-path-and-first-equals ()
  "Spaces, Unicode, apostrophes and equals round-trip as data, without eval."
  (clime-test-install-active--require-api)
  (let ((entry "/owned prefix/é=a'b/bin/meld")
        (clime-test-install-active--evaluated nil))
    (clime-test-install-active--with-runtime
        (concat "app=meld\nactive_launcher=" entry
                "\npre_eval=(setq clime-test-install-active--evaluated t)\nfile=NOTICE\n")
      (should (equal entry (clime-install-manifest-active-launcher runtime "meld")))
      (should-not clime-test-install-active--evaluated))))

(ert-deftest clime-test-install-active/missing-field-is-explicit ()
  "A legacy manifest cannot silently invent an active entry."
  (clime-test-install-active--with-runtime "app=meld\nfile=NOTICE\n"
    (clime-test-install-active--refused runtime "meld" 'missing-active-launcher)))

(ert-deftest clime-test-install-active/duplicate-fields-refuse ()
  "Duplicate app or active entry records are unavailable, even when equal."
  (dolist (extra '("app=meld\n" "active_launcher=/owned/bin/meld\n"))
    (clime-test-install-active--with-runtime
        (concat "app=meld\nactive_launcher=/owned/bin/meld\n" extra)
      (clime-test-install-active--refused runtime "meld" 'invalid-metadata))))

(ert-deftest clime-test-install-active/wrong-app-refuses ()
  "A valid owned header for another app is not a Meld entry declaration."
  (clime-test-install-active--with-runtime
      "app=embd\nactive_launcher=/owned/bin/meld\nfile=bin/meld\n"
    (clime-test-install-active--refused runtime "meld" 'app-mismatch)))

(ert-deftest clime-test-install-active/invalid-values-refuse ()
  "Relative, remote, tilde, control and oversized active paths are refused."
  (dolist (entry (list "" "../bin/meld" "~/.local/bin/meld"
                      "/ssh:invalid.example:/bin/meld" "/owned/bin/meld\r"
                      (concat "/owned/" (string 0) "meld")
                      (concat "/" (make-string 4096 ?a))))
    (clime-test-install-active--with-runtime
        (concat "app=meld\nactive_launcher=" entry "\n")
      (clime-test-install-active--refused runtime "meld" 'invalid-metadata))))

(ert-deftest clime-test-install-active/producer-validator-is-data-only ()
  "The shared input validator refuses newlines before they become manifest lines."
  (should (fboundp 'clime-install-manifest--active-launcher-value))
  (let ((entry "/owned prefix/a=b'c/bin/meld"))
    (should (equal entry (clime-install-manifest--active-launcher-value entry))))
  (should-not (clime-install-manifest--active-launcher-value nil))
  (should-not (clime-install-manifest--active-launcher-value ""))
  (dolist (entry '("/owned\napp=other" "/owned\rentry" "relative"))
    (should-error (clime-install-manifest--active-launcher-value entry)
                  :type 'clime-install-manifest-error)))

(ert-deftest clime-test-install-active/unicode-controls-and-line-separators-refuse ()
  "Cc, Zl and Zp characters cannot enter a pathname through either port."
  (dolist (code '(#x7f #x85 #x2028 #x2029))
    (ert-info ((format "code=U+%04X" code))
      (let ((entry (concat "/owned/" (string code) "/bin/meld")))
        (should-error (clime-install-manifest--active-launcher-value entry)
                      :type 'clime-install-manifest-error)
        (clime-test-install-active--with-runtime
            (concat "app=meld\nactive_launcher=" entry "\n")
          (clime-test-install-active--refused runtime "meld" 'invalid-metadata))))))

(ert-deftest clime-test-install-active/marker-remains-required ()
  "Missing, wrong and symlinked ownership never authorize a data-only header."
  (dolist (damage '(missing wrong symlink))
    (clime-test-install-active--with-runtime
        "app=meld\nactive_launcher=/owned/bin/meld\n"
      (let ((marker (expand-file-name ".clime-install" runtime)))
        (pcase damage
          ('missing (delete-file marker))
          ('wrong (clime-test-install-active--write marker "wrong\n"))
          ('symlink
           (rename-file marker (expand-file-name "marker-copy" runtime))
           (make-symbolic-link (expand-file-name "marker-copy" runtime) marker)))
        (clime-test-install-active--refused runtime "meld" 'invalid-runtime)))))

(ert-deftest clime-test-install-active/exact-byte-boundary-and-invalid-utf8 ()
  "Exactly4096 bytes succeed; invalid UTF-8 is not silently replaced."
  (clime-test-install-active--require-api)
  (let ((entry (concat "/" (make-string 4095 ?a))))
    (clime-test-install-active--with-runtime
        (concat "app=meld\nactive_launcher=" entry "\n")
      (should (equal entry (clime-install-manifest-active-launcher runtime "meld")))))
  (clime-test-install-active--with-runtime "app=meld\nactive_launcher=/owned/bin/meld\n"
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert "app=meld\nactive_launcher=/owned/" (unibyte-string 255) "/meld\n")
      (let ((coding-system-for-write 'no-conversion))
        (write-region (point-min) (point-max) manifest nil 'silent)))
    (clime-test-install-active--refused runtime "meld" 'invalid-metadata)))

(ert-deftest clime-test-install-active/header-does-not-need-resource-digests ()
  "The small header slice does not depend on the full provenance/resource format."
  (clime-test-install-active--require-api)
  (clime-test-install-active--with-runtime
      "app=meld\nactive_launcher=/owned/bin/meld\n"
    (should (equal "/owned/bin/meld"
                   (clime-install-manifest-active-launcher runtime "meld")))))

(provide 'clime-install-active-tests)
;;; clime-install-active-tests.el ends here
