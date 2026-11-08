;;; clime-test-gates-tests.el --- Tests for Clime test-target gates -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This file is not part of GNU Emacs.

;;; Commentary:

;; The default target is a named representative, while test-full remains the
;; exhaustive scheduling target.  These tests make that distinction structural.

;;; Code:

(require 'cl-lib)
(require 'ert)

(defconst clime-test-gates--representative-test-names
  '("clime-test-make-option/basic"
    "clime-test-parse/long-option-equals"
    "clime-test-dsl/parse-integration"
    "clime-test-run/success-returns-0"
    "clime-test-invoke/assign-keys-collision"
    "clime-test-contract/policy-is-mandatory-and-closed"
    "clime-test-mcp/initialize-negotiates-tools-only-session"
    "clime-test-telemetry/lifecycle-sink-persists-safe-correlated-pairs"
    "clime-test-spool/process-one-dispatches-and-writes-response"
    "clime-test-skill/render-deterministic"
    "clime-test-integration/init-adds-shebang"
    "clime-test-integration/quickstart-works-end-to-end"
    "clime-test-integration/bundle-basic"
    "clime-test-gates/make-default-and-full-are-pinned")
  "Exact deterministic representative test inventory for `make test'.")

(defconst clime-test-gates--representative-selector
  (concat "^" (regexp-opt clime-test-gates--representative-test-names t) "$")
  "Elisp regexp for the exact representative inventory.")

(defun clime-test-gates--make-dry-run (&rest args)
  "Return `make -n ARGS' output without parent selector state.

Explicit selector arguments in ARGS remain intact.  Nested metadata probes must
not inherit a parent Make invocation's selector through MAKEFLAGS."
  (let ((process-environment
         (cons "MAKEFLAGS="
               (cons "MFLAGS="
                     (cons "MAKEOVERRIDES="
                           (cl-remove-if
                            (lambda (entry)
                              (or (string-prefix-p "MAKEFLAGS=" entry)
                                  (string-prefix-p "MFLAGS=" entry)
                                  (string-prefix-p "MAKEOVERRIDES=" entry)
                                  (string-prefix-p "SEL=" entry)
                                  (string-prefix-p "SELECT=" entry)
                                  (string-prefix-p "SELECTOR=" entry)))
                            process-environment))))))
    (with-temp-buffer
      (let ((status (apply #'call-process "make" nil t nil
                           "--no-print-directory" "-n" args)))
        (unless (equal 0 status)
          (ert-fail (format "make -n failed: %s" (buffer-string))))
        (buffer-string)))))

(defun clime-test-gates--recipe-selector (&rest args)
  "Extract the ERT selector from dry-run Make ARGS output."
  (with-temp-buffer
    (insert (apply #'clime-test-gates--make-dry-run args))
    (goto-char (point-min))
    (unless (re-search-forward
             "clime-run-tests-batch \"\\([^\"]+\\)\"" nil t)
      (ert-fail "make recipe lacks a clime test selector"))
    (read (concat "\"" (match-string-no-properties 1) "\""))))

(defun clime-test-gates--project-test-p (test)
  "Return non-nil when TEST is defined under this checkout's tests directory."
  (let ((file (ert-test-file-name test))
        (tests-dir (expand-file-name "tests/" default-directory)))
    (and file (file-in-directory-p (file-truename file) tests-dir))))

(ert-deftest clime-test-gates/make-default-and-full-are-pinned ()
  "Default is exact, full is exhaustive, and explicit selectors stay focused."
  (let ((default (clime-test-gates--recipe-selector "test"))
        (full (clime-test-gates--recipe-selector "test-full"))
        (selected "clime-test-make-option/basic"))
    (should (= 14 (length clime-test-gates--representative-test-names)))
    (should (cl-every (lambda (name) (string-match-p default name))
                      clime-test-gates--representative-test-names))
    (should (string-match-p default selected))
    (should-not (string-match-p default (concat selected "-suffix")))
    (should (equal
             (sort (mapcar (lambda (test) (symbol-name (ert-test-name test)))
                           (ert-select-tests default t))
                   #'string<)
             (sort (copy-sequence clime-test-gates--representative-test-names)
                   #'string<)))
    (should (equal "^clime-test-" full)))
  (let ((process-environment (copy-sequence process-environment)))
    (setenv "MAKEFLAGS" " -- SELECT=^kepler-focused")
    (setenv "MAKEOVERRIDES" "SELECT=^kepler-focused")
    (let ((default (clime-test-gates--recipe-selector "test")))
      (should (cl-every (lambda (name) (string-match-p default name))
                        clime-test-gates--representative-test-names))
      (should-not (string-match-p
                   default "clime-test-make-option/basic-suffix"))))
  (dolist (argument '("SEL=^focused-sel"
                      "SELECT=^focused-select"
                      "SELECTOR=^focused-selector"))
    (should (string-match-p (regexp-quote (substring argument
                                                     (1+ (string-match-p "=" argument))))
                            (clime-test-gates--recipe-selector "test" argument))))
  (dolist (argument '("SEL=^must-not-propagate"
                      "SELECT=^must-not-propagate"
                      "SELECTOR=^must-not-propagate"))
    (should (equal "^clime-test-"
                   (clime-test-gates--recipe-selector "test-full" argument))))
  (with-temp-buffer
    (insert (clime-test-gates--make-dry-run "test"))
    (should (string-match-p "test -x bin/clime-make" (buffer-string))))
  (with-temp-buffer
    (insert-file-contents (expand-file-name "Makefile" default-directory))
    (should (re-search-forward
             "^test-full: bin/clime-make bin/clime bin/greeter bin/pkm clean-elc submodules$"
             nil t))
    (should (re-search-forward "^test-all: test-full$" nil t)))
  (with-temp-buffer
    (insert-file-contents (expand-file-name ".github/workflows/ci.yml"
                                            default-directory))
    (should (string-match-p "make bin/clime-make bin/clime bin/greeter bin/pkm"
                            (buffer-string)))
    (should (string-match-p "run: make test-full" (buffer-string)))))

(ert-deftest clime-test-gates/full-covers-registered-project-inventory ()
  "The exhaustive selector covers every loaded project-owned test definition."
  (let* ((inventory (cl-remove-if-not #'clime-test-gates--project-test-p
                                       (ert-select-tests t t)))
         (full (ert-select-tests "^clime-test-" t))
         (representative (ert-select-tests clime-test-gates--representative-selector t))
         (inventory-names (sort (mapcar (lambda (test) (symbol-name (ert-test-name test)))
                                        inventory)
                                #'string<))
         (full-names (sort (mapcar (lambda (test) (symbol-name (ert-test-name test))) full)
                           #'string<))
         (representative-names
          (sort (mapcar (lambda (test) (symbol-name (ert-test-name test))) representative)
                #'string<)))
    (should (equal inventory-names full-names))
    (should (= 14 (length representative-names)))
    (should (equal representative-names
                   (sort (copy-sequence clime-test-gates--representative-test-names)
                         #'string<)))
    (should (< (length representative-names) (length full-names)))))

(provide 'clime-test-gates-tests)
;;; clime-test-gates-tests.el ends here
