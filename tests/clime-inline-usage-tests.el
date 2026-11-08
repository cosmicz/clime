;;; clime-inline-usage-tests.el --- Help Usage paths under inline groups  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Help Usage lines must print a spelling the parser accepts, and the
;; shortest one: inline group names are optional on the command line,
;; so they are omitted from Usage, while every non-inline ancestor
;; (hidden or not) stays mandatory.  Inline groups still organize the
;; child listing under their category headings — only invocation
;; syntax drops them.  The canonical `:path' carried by
;; `clime-help-requested' keeps inline names (telemetry consumes it).
;;
;; Every case goes through `clime-run' or `clime-parse', never a
;; formatter handed an already-correct path.

;;; Code:

(require 'ert)
(require 'clime)
(require 'clime-test-helpers)

;;; ─── Fixture ──────────────────────────────────────────────────────────

(defvar clime-test-inline--ran nil
  "Handler names recorded by the inline-usage fixture, most recent first.")

(defun clime-test-inline--cmd (name &rest props)
  "Return command NAME whose handler records NAME; PROPS pass through."
  (apply #'clime-make-command
         :name name :help (format "%s help" name)
         :handler (lambda (_ctx) (push name clime-test-inline--ran) nil)
         props))

(defun clime-test-inline--app ()
  "Build the inline-usage fixture.

  demo
  ├─ tools    inline, category Tools
  │  ├─ run   :rest <xs>
  │  └─ extra inline, category Extra
  │     └─ deep
  ├─ ops      ordinary
  │  └─ admin inline
  │     └─ purge
  ├─ outer    inline
  │  └─ svc   ordinary
  │     └─ start
  ├─ secret   hidden, not inline
  │  └─ peek
  ├─ plain    ordinary
  │  └─ list
  ├─ r        alias → (tools run)   target spelled through inline group
  └─ r2       alias → (run)         target spelled inline-free"
  (let* ((extra (clime-make-group
                 :name "extra" :inline t :category "Extra"
                 :children (list (cons "deep" (clime-test-inline--cmd "deep")))))
         (tools (clime-make-group
                 :name "tools" :inline t :category "Tools"
                 :children (list (cons "run" (clime-test-inline--cmd
                                              "run"
                                              :args (list (clime-make-arg
                                                           :name 'xs :nargs :rest))))
                                 (cons "extra" extra))))
         (admin (clime-make-group
                 :name "admin" :inline t
                 :children (list (cons "purge" (clime-test-inline--cmd "purge")))))
         (ops (clime-make-group :name "ops" :help "Operations"
                                :children (list (cons "admin" admin))))
         (svc (clime-make-group :name "svc" :help "Services"
                                :children (list (cons "start" (clime-test-inline--cmd "start")))))
         (outer (clime-make-group :name "outer" :inline t
                                  :children (list (cons "svc" svc))))
         (secret (clime-make-group :name "secret" :hidden t
                                   :children (list (cons "peek" (clime-test-inline--cmd "peek")))))
         (plain (clime-make-group :name "plain" :help "Plain"
                                  :children (list (cons "list" (clime-test-inline--cmd "list")))))
         (r (clime-alias--create :name "r" :help "Alias through inline"
                                 :target '("tools" "run")))
         (r2 (clime-alias--create :name "r2" :help "Alias inline-free"
                                  :target '("run"))))
    (clime-make-app :name "demo" :version "1"
                    :children (list (cons "tools" tools)
                                    (cons "ops" ops)
                                    (cons "outer" outer)
                                    (cons "secret" secret)
                                    (cons "plain" plain)
                                    (cons "r" r)
                                    (cons "r2" r2)))))

(defun clime-test-inline--run (argv &optional app)
  "Run APP (default: fresh fixture) on ARGV; return (EXIT-CODE . OUTPUT)."
  (let* ((app (or app (clime-test-inline--app)))
         (code nil)
         (output (with-output-to-string
                   (setq code (clime-run app argv)))))
    (cons code output)))

(defun clime-test-inline--usage (argv &optional app)
  "Return the first output line of running APP on ARGV, asserting exit 0."
  (let ((result (clime-test-inline--run argv app)))
    (should (equal (car result) 0))
    (car (split-string (cdr result) "\n"))))

(defun clime-test-inline--help-signal (argv)
  "Return the `clime-help-requested' data `clime-parse' signals for ARGV."
  (condition-case err
      (progn (clime-parse (clime-test-inline--app) argv)
             (ert-fail (list "no help signal" argv)))
    (clime-help-requested (cdr err))))

;;; ─── Inline ancestors omitted ─────────────────────────────────────────

(ert-deftest clime-test-inline-usage/trailing-help-omits-inline-group ()
  "`demo run --help' prints the inline-free spelling."
  (should (equal (clime-test-inline--usage '("run" "--help"))
                 "Usage: demo run [<xs>...]"))
  (should (equal (clime-test-inline--usage '("run" "-h"))
                 "Usage: demo run [<xs>...]")))

(ert-deftest clime-test-inline-usage/leading-help-omits-inline-group ()
  "`demo --help run' resolves by lookahead and omits the inline group."
  (should (equal (clime-test-inline--usage '("--help" "run"))
                 "Usage: demo run [<xs>...]")))

(ert-deftest clime-test-inline-usage/explicit-inline-spelling-still-omitted ()
  "Spelling the optional inline group explicitly yields the same synopsis."
  (should (equal (clime-test-inline--usage '("tools" "run" "--help"))
                 "Usage: demo run [<xs>...]"))
  (should (equal (clime-test-inline--usage '("--help" "tools" "run"))
                 "Usage: demo run [<xs>...]"))
  (should (equal (clime-test-inline--usage '("tools" "--help" "run"))
                 "Usage: demo run [<xs>...]")))

(ert-deftest clime-test-inline-usage/nested-inline-ancestors-omitted ()
  "Two stacked inline groups are both omitted."
  (dolist (argv '(("deep" "--help")
                  ("--help" "deep")
                  ("tools" "extra" "deep" "--help")
                  ("--help" "tools" "extra" "deep")))
    (should (equal (cons argv (clime-test-inline--usage argv))
                   (cons argv "Usage: demo deep")))))

(ert-deftest clime-test-inline-usage/rest-argument-help-omits-inline-group ()
  "`--help' consumed by the :rest collector also omits inline ancestors."
  (should (equal (clime-test-inline--usage '("run" "a" "--help"))
                 "Usage: demo run [<xs>...]"))
  (should (equal (clime-test-inline--usage '("tools" "run" "a" "b" "--help"))
                 "Usage: demo run [<xs>...]")))

(ert-deftest clime-test-inline-usage/argv0-kept-with-inline-omitted ()
  "The app's argv0 replaces its name; inline omission is unaffected."
  (let ((app (clime-test-inline--app)))
    (setf (clime-app-argv0 app) "dm")
    (should (equal (clime-test-inline--usage '("run" "--help") app)
                   "Usage: dm run [<xs>...]"))))

;;; ─── Required non-inline segments kept ────────────────────────────────

(ert-deftest clime-test-inline-usage/non-inline-around-inline-kept ()
  "Non-inline ancestors above or below an inline group stay mandatory."
  (dolist (case '((("ops" "purge" "--help") . "Usage: demo ops purge")
                  (("ops" "admin" "purge" "--help") . "Usage: demo ops purge")
                  (("--help" "ops" "purge") . "Usage: demo ops purge")
                  (("svc" "start" "--help") . "Usage: demo svc start")
                  (("outer" "svc" "start" "--help") . "Usage: demo svc start")
                  (("--help" "svc" "start") . "Usage: demo svc start")))
    (should (equal (cons (car case) (clime-test-inline--usage (car case)))
                   case))))

(ert-deftest clime-test-inline-usage/hidden-non-inline-segment-kept ()
  "`:hidden' alone does not make a path segment optional."
  (should (equal (clime-test-inline--usage '("secret" "peek" "--help"))
                 "Usage: demo secret peek"))
  (should (equal (clime-test-inline--usage '("--help" "secret" "peek"))
                 "Usage: demo secret peek")))

(ert-deftest clime-test-inline-usage/ordinary-group-segment-kept ()
  "Ordinary groups keep their path segment."
  (should (equal (clime-test-inline--usage '("plain" "list" "--help"))
                 "Usage: demo plain list")))

;;; ─── Inline group as help subject ─────────────────────────────────────

(ert-deftest clime-test-inline-usage/inline-group-subject-omitted ()
  "Help about an inline group omits it too: its name is never mandatory.
The group's identity lives in the help body (its children and category
headings), not in invocation syntax.  Non-inline groups keep their name."
  (dolist (argv '(("tools" "--help") ("--help" "tools") ("tools")
                  ("extra" "--help") ("tools" "extra" "--help")))
    (should (equal (cons argv (clime-test-inline--usage argv))
                   (cons argv "Usage: demo COMMAND"))))
  (should (equal (clime-test-inline--usage '("svc" "--help"))
                 "Usage: demo svc COMMAND"))
  (should (equal (clime-test-inline--usage '("svc"))
                 "Usage: demo svc COMMAND")))

;;; ─── Aliases ──────────────────────────────────────────────────────────

(ert-deftest clime-test-inline-usage/alias-target-through-inline-omitted ()
  "Alias help shows its target without inline names, however spelled."
  (should (equal (clime-test-inline--usage '("r" "--help"))
                 "Usage: demo run [<xs>...]"))
  (should (equal (clime-test-inline--usage '("r2" "--help"))
                 "Usage: demo run [<xs>...]"))
  (should (equal (clime-test-inline--usage '("--help" "r"))
                 "Usage: demo run [<xs>...]")))

(ert-deftest clime-test-inline-usage/alias-help-signal-keeps-invocation-path ()
  "Alias help: `:path' stays the alias invocation, only display normalizes."
  (dolist (argv '(("r" "--help") ("--help" "r")))
    (let ((data (clime-test-inline--help-signal argv)))
      (should (equal (list argv (plist-get data :path))
                     (list argv '("demo" "r"))))
      (should (equal (list argv (plist-get data :display-path))
                     (list argv '("demo" "run")))))))

(ert-deftest clime-test-inline-usage/alias-help-path-field-unchanged ()
  "The alias `help-path' contract field keeps the literal target."
  (let* ((app (clime-test-inline--app))
         (r (cdr (assoc "r" (clime-group-children app))))
         (r2 (cdr (assoc "r2" (clime-group-children app)))))
    (should (equal (clime-node-help-path r) '("tools" "run")))
    (should (equal (clime-node-help-path r2) '("run")))))

;;; ─── Canonical path and grouping preserved ────────────────────────────

(ert-deftest clime-test-inline-usage/help-signal-path-stays-canonical ()
  "`:path' keeps inline names; only `:display-path' omits them."
  (let ((data (clime-test-inline--help-signal '("run" "--help"))))
    (should (equal (plist-get data :path) '("demo" "tools" "run")))
    (should (equal (plist-get data :display-path) '("demo" "run"))))
  (let ((data (clime-test-inline--help-signal '("--help" "deep"))))
    (should (equal (plist-get data :path) '("demo" "tools" "extra" "deep")))
    (should (equal (plist-get data :display-path) '("demo" "deep"))))
  (let ((data (clime-test-inline--help-signal '("run" "a" "--help"))))
    (should (equal (plist-get data :path) '("demo" "tools" "run")))
    (should (equal (plist-get data :display-path) '("demo" "run")))))

(ert-deftest clime-test-inline-usage/root-help-keeps-inline-categories ()
  "Root help still lists inline children under their category headings."
  (let* ((output (cdr (clime-test-inline--run '("--help"))))
         (lines (split-string output "\n")))
    (should (equal (car lines) "Usage: demo COMMAND"))
    ;; Tools heading with its command, and the nested Extra sub-heading.
    (should (string-match-p
             "^Tools:\n  run +run help\n\n  Extra:\n    deep +deep help$"
             output))
    ;; Inline group names never appear as commands of their own.
    (should-not (cl-find-if (lambda (l) (string-match-p "^  \\(tools\\|extra\\|admin\\|outer\\) " l))
                            lines))
    ;; Ordinary groups remain plain command rows; hidden stays hidden.
    (should (cl-find-if (lambda (l) (string-match-p "^  plain +Plain$" l)) lines))
    (should-not (string-match-p "secret" output))))

(ert-deftest clime-test-inline-usage/inline-subject-help-keeps-categories ()
  "Inline group help still groups nested inline children by category."
  (let ((output (cdr (clime-test-inline--run '("tools" "--help")))))
    (should (string-match-p "^Extra:\n  deep +deep help$" output))
    (should (string-match-p "^Run \"demo COMMAND --help\"" output))))

;;; ─── Omitted spellings execute ────────────────────────────────────────

(ert-deftest clime-test-inline-usage/shortened-spellings-execute ()
  "Every Usage spelling asserted above dispatches to its handler."
  (dolist (case '((("run" "a") . "run")
                  (("deep") . "deep")
                  (("ops" "purge") . "purge")
                  (("svc" "start") . "start")
                  (("secret" "peek") . "peek")
                  (("plain" "list") . "list")
                  (("r" "a") . "run")))
    (let ((clime-test-inline--ran nil))
      (should (equal (cons (car case) (car (clime-test-inline--run (car case))))
                     (cons (car case) 0)))
      (should (equal clime-test-inline--ran (list (cdr case)))))))

(provide 'clime-inline-usage-tests)

;;; clime-inline-usage-tests.el ends here
