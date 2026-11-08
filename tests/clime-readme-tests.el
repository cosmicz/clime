;;; clime-readme-tests.el --- Structural checks for README.org  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This file is not part of GNU Emacs.

;;; Commentary:

;; The README opens with an overview that routes readers to every
;; invocation surface, projection and engine.  These
;; tests keep that map honest: each entry links to a real heading, and
;; no internal heading link in the README is broken.

;;; Code:

(require 'ert)
(require 'cl-lib)

(defconst clime-test-readme--file
  (expand-file-name "README.org"
                    (file-name-directory
                     (directory-file-name
                      (file-name-directory
                       (or load-file-name buffer-file-name)))))
  "The project README.")

(defun clime-test-readme--text ()
  "Return README.org contents."
  (with-temp-buffer
    (insert-file-contents clime-test-readme--file)
    (buffer-string)))

(defun clime-test-readme--headings (text)
  "Return the heading titles in Org TEXT."
  (let ((pos 0) out)
    (while (string-match "^\\*+ \\(.+?\\)[ \t]*$" text pos)
      (push (match-string 1 text) out)
      (setq pos (match-end 0)))
    (nreverse out)))

(defun clime-test-readme--links (text)
  "Return internal heading-link targets ([[*Heading]]) in Org TEXT."
  (let ((pos 0) out)
    (while (string-match "\\[\\[\\*\\([^]]+\\)\\]" text pos)
      (push (match-string 1 text) out)
      (setq pos (match-end 0)))
    (nreverse out)))

(defun clime-test-readme--section (text heading)
  "Return the body of top-level HEADING in TEXT, up to the next top heading."
  (let ((start (string-match (concat "^\\* " (regexp-quote heading) "[ \t]*$")
                             text)))
    (when start
      (substring text start
                 (or (string-match "^\\* " text (1+ start)) (length text))))))

(defun clime-test-readme--subsection (text heading)
  "Return the body of second-level HEADING in TEXT, up to the next heading."
  (let ((start (string-match (concat "^\\*\\* " (regexp-quote heading) "[ \t]*$")
                             text)))
    (when start
      (substring text start
                 (or (string-match "^\\*\\{1,2\\} " text (1+ start))
                     (length text))))))

(ert-deftest clime-test-readme/heading-links-resolve ()
  "Every [[*Heading]] link in the README names an existing heading."
  (let* ((text (clime-test-readme--text))
         (headings (clime-test-readme--headings text)))
    (dolist (target (clime-test-readme--links text))
      (should (equal (list target t)
                     (list target (and (member target headings) t)))))))

(ert-deftest clime-test-readme/overview-routes-every-surface ()
  "An overview before Getting Started links each surface, projection, engine."
  (let* ((text (clime-test-readme--text))
         (overview (clime-test-readme--section text "At a glance"))
         (links (and overview (clime-test-readme--links overview))))
    (should overview)
    (should (< (string-search "\n* At a glance" text)
               (string-search "\n* Getting Started" text)))
    (dolist (target '("CLI (~clime-run-batch~)"
                      "Interactive (~clime-invoke~)"
                      "Server (~clime-serve~)"
                      "Local RPC: dispatch, pipe and file spool"
                      "Help"
                      "Introspection"
                      "Exporting an Agent Skill (~skill~)"
                      "Correlated lifecycle telemetry"
                      "MCP protocol engine (~clime-mcp~)"))
      (should (equal (list target t)
                     (list target (and (member target links) t)))))))

(defun clime-test-readme--row (overview needle)
  "Return the OVERVIEW table row mentioning NEEDLE, or nil."
  (cl-find-if (lambda (line)
                (and (string-prefix-p "|" line) (string-search needle line)))
              (split-string overview "\n")))

(ert-deftest clime-test-readme/overview-states-each-limit ()
  "Overview rows carry their limits: dependency, bundling, MCP scope."
  (let* ((overview (or (clime-test-readme--section
                        (clime-test-readme--text) "At a glance")
                       ""))
         (serve (clime-test-readme--row overview "clime-serve"))
         (spool (clime-test-readme--row overview "clime-spool"))
         (mcp (clime-test-readme--row overview "clime-mcp")))
    (should (and serve (string-search "web-server" serve)))
    (should (and spool (string-match-p "source" spool)
                 (string-match-p "single-file bundle" spool)))
    (should (and mcp (string-search "not a server" mcp)
                 (string-search "no transport" mcp)
                 (string-search "no command projection" mcp)))))

(ert-deftest clime-test-readme/hot-reload-does-not-enumerate-modules ()
  "Hot-reload text names no fixed optional-module list (it went stale)."
  (let ((section (clime-test-readme--subsection
                  (clime-test-readme--text) "Hot-reload (~clime-reload~)")))
    (should section)
    (should-not (string-match-p "(~clime-invoke~" section))
    (should (string-match-p "every optional clime module" section))))

;;; ─── Public text hygiene ──────────────────────────────────────────────

(defconst clime-test-readme--root
  (file-name-directory clime-test-readme--file)
  "Project root (README.org lives there).")

(defconst clime-test-readme--internal-ref-re
  (concat "\\_<" "bd" ":[[:alnum:]]")
  "Internal tracker reference; built so this file does not match itself.")

(defun clime-test-readme--project-el-files ()
  "Return every .el file of the project, recursively, excluding vendored
libraries under lib/, build outputs and VCS/tool directories."
  (cl-remove-if
   (lambda (file)
     (string-match-p "/\\(?:lib\\|dist\\|bin\\|\\.[^/]+\\)/"
                     (substring file (1- (length clime-test-readme--root)))))
   (directory-files-recursively clime-test-readme--root "\\.el\\'")))

(ert-deftest clime-test-readme/no-internal-tracker-references ()
  "The public README names no internal tracker item, as a link or text."
  (should-not (string-match-p clime-test-readme--internal-ref-re
                              (clime-test-readme--text))))

(ert-deftest clime-test-readme/sources-carry-no-internal-tracker-ids ()
  "No project source, test or example (any depth) names an internal item."
  (let ((files (clime-test-readme--project-el-files))
        (offenders '()))
    ;; Non-vacuity: the scan reaches nested test and example files.
    (should (cl-some (lambda (f) (string-match-p "/tests/clime-readme-tests\\.el\\'" f))
                     files))
    (should (cl-some (lambda (f) (string-match-p "/examples/" f)) files))
    (dolist (file files)
      (with-temp-buffer
        (insert-file-contents file)
        (when (re-search-forward clime-test-readme--internal-ref-re nil t)
          (push (file-relative-name file clime-test-readme--root) offenders))))
    (should (equal (sort offenders #'string<) nil))))

;;; ─── Release identity ─────────────────────────────────────────────────

(defun clime-test-readme--changelog ()
  "Return CHANGELOG.md contents."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "CHANGELOG.md" clime-test-readme--root))
    (buffer-string)))

(ert-deftest clime-test-readme/version-matches-changelog ()
  "`clime-version' is the newest released CHANGELOG version."
  (require 'clime)
  (let ((changelog (clime-test-readme--changelog)))
    (should (string-match "^## \\([0-9]+\\.[0-9]+\\.[0-9]+\\) " changelog))
    (should (equal (match-string 1 changelog) clime-version))))

(ert-deftest clime-test-readme/release-0.9.0-identity ()
  "Package header, constant and CHANGELOG all name the dated 0.9.0 release.
The CHANGELOG opens with an empty Unreleased section, and 0.9.0 is the
first release below it.  The 0.8.1 candidate was never published, so its
section is folded into 0.9.0 rather than kept as a release of its own.
The date is the release-cut date, so only its form is pinned here."
  (require 'clime)
  (should (equal clime-version "0.9.0"))
  (with-temp-buffer
    (insert-file-contents (expand-file-name "clime.el" clime-test-readme--root))
    (should (re-search-forward "^;; Version: \\(.+\\)$" nil t))
    (should (equal (match-string 1) "0.9.0")))
  (let ((changelog (clime-test-readme--changelog)))
    (should (string-prefix-p "# Changelog\n\n## Unreleased\n\n## 0.9.0 — " changelog))
    (should (string-match "^## [0-9]" changelog))
    (should (string-match-p "\\`## 0\\.9\\.0 — [0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\n"
                            (substring changelog (match-beginning 0))))
    (should-not (string-match-p "^## 0\\.8\\.1 " changelog))))

(ert-deftest clime-test-readme/changelog-has-no-internal-tracker-references ()
  "The public CHANGELOG names no internal tracker item."
  (should-not (string-match-p clime-test-readme--internal-ref-re
                              (clime-test-readme--changelog))))

;;; ─── Landed behaviour is documented ───────────────────────────────────

(defun clime-test-readme--heading-body (heading)
  "Return the body under the README heading titled HEADING (any level),
up to the next heading of the same or higher level."
  (let* ((text (clime-test-readme--text))
         (start (string-match (concat "^\\(\\*+\\) " (regexp-quote heading) "[ \t]*$")
                              text))
         (stars (and start (match-string 1 text))))
    (when start
      (let ((next (string-match (format "^\\*\\{1,%d\\} " (length stars))
                                text (1+ start))))
        (substring text start (or next (length text)))))))

(ert-deftest clime-test-readme/documents-landed-behaviour ()
  "Each behaviour change from the folded 0.8.1 candidate is documented."
  (let ((inline (clime-test-readme--heading-body "Inline groups"))
        (invoke (clime-test-readme--heading-body "Interactive (~clime-invoke~)"))
        (skill (clime-test-readme--heading-body "Exporting an Agent Skill (~skill~)"))
        (rpc (clime-test-readme--heading-body "Local RPC: dispatch, pipe and file spool")))
    ;; Help Usage omits inline group names.
    (should (and inline (string-search "Usage: myapp add <name>" inline)))
    ;; Invoke groups commands under their :category headings.
    (should (and invoke (string-search ":category" invoke)
                 (string-match-p "heading" invoke)))
    ;; Skill export documents negations and mutex/zip constraints.
    (should (and skill (string-search "--no-" skill)
                 (string-search "Mutually exclusive" skill)
                 (string-search "Use together" skill)))
    ;; Local RPC: filename id is the spool's correlation identity; plain data.
    (should (and rpc (string-match-p "request filename" rpc)
                 (string-search "plain data" rpc)))))

(provide 'clime-readme-tests)

;;; clime-readme-tests.el ends here
