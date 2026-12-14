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

(declare-function clime-test-readme--first-release-version "clime-readme-tests" (text))

(ert-deftest clime-test-readme/version-matches-changelog ()
  "`clime-version' is the newest released CHANGELOG version.
The newest release is the first real level-2 version heading; fenced
content under Unreleased is not a heading."
  (require 'clime)
  (should (equal clime-version
                 (clime-test-readme--first-release-version
                  (clime-test-readme--changelog)))))

(defun clime-test-readme--atx-2-content (line)
  "Return the content of LINE when it is a level-2 ATX heading, else nil.
Per CommonMark 4.2: up to three spaces of indentation, then \"##\" followed
by a space, a tab or the end of the line; an optional closing run of #
preceded by whitespace is not content.  An empty heading gives \"\"."
  (when (string-match "\\` \\{0,3\\}##\\(?:[ \t]+\\(.*\\)\\)?\\'" line)
    (let ((content (or (match-string 1 line) "")))
      (string-trim
       (replace-regexp-in-string "\\(?:\\`\\|[ \t]+\\)#+[ \t]*\\'" "" content)))))

(defun clime-test-readme--fence-opener (line)
  "Return the fence run opening a fenced code block at LINE, else nil.
Per CommonMark 4.5: up to three spaces, then three or more backticks whose
info string has no backtick, or three or more tildes."
  (cond ((string-match "\\` \\{0,3\\}\\(`\\{3,\\}\\)[^`]*\\'" line) (match-string 1 line))
        ((string-match "\\` \\{0,3\\}\\(~\\{3,\\}\\)" line) (match-string 1 line))))

(defun clime-test-readme--level-2-headings (text)
  "Return (START CONTENT END) for each real level-2 heading in Markdown TEXT.
START is the heading's first character and END the position after its last
line.  Recognizes ATX headings; lines inside fenced code blocks are
content.  This is a bounded line scan for the
release-identity rules, not a Markdown parser."
  (let ((pos 0) (fence nil) (headings nil))
    (while (< pos (length text))
      (let* ((eol (or (string-search "\n" text pos) (length text)))
             (line (substring text pos eol))
             (next (min (1+ eol) (length text)))
             (content nil))
        (cond
         (fence
          (when (string-match (format "\\` \\{0,3\\}%s\\{%d,\\}[ \t]*\\'"
                                      (regexp-quote (substring fence 0 1)) (length fence))
                              line)
            (setq fence nil)))
         ((setq fence (clime-test-readme--fence-opener line)))
         ((setq content (clime-test-readme--atx-2-content line))
          (push (list pos content next) headings)))
        (setq pos (if (= eol (length text)) (length text) next))))
    (nreverse headings)))

(defun clime-test-readme--first-release-version (text)
  "Return the version of the first real level-2 version heading in TEXT."
  (cl-some (lambda (heading)
             (and (string-match "\\`\\([0-9]+\\.[0-9]+\\.[0-9]+\\) " (nth 1 heading))
                  (match-string 1 (nth 1 heading))))
           (clime-test-readme--level-2-headings text)))

(defun clime-test-readme--changelog-identity-errors (text version &optional release-cut)
  "Return the release-identity rules CHANGELOG TEXT violates for VERSION.
`header': TEXT opens with the title and the Unreleased heading.
`first-release': the real level-2 heading after Unreleased, the release
boundary, is exactly VERSION with an ISO date; a competing or reordered
section, in any heading form, is never skipped over.  `folded-0.8.1': no
real 0.8.1 heading.  With RELEASE-CUT, `unreleased-not-empty': Unreleased
holds anything but blank lines.  Ordinary Markdown under Unreleased is
otherwise allowed, including heading-like lines inside fenced code."
  (let* ((errors nil)
         (headings (clime-test-readme--level-2-headings text))
         (unreleased (cl-member "Unreleased" headings
                                :key (lambda (heading) (nth 1 heading)) :test #'equal))
         (boundary (cadr unreleased)))
    (unless (string-prefix-p "# Changelog\n\n## Unreleased\n" text)
      (push 'header errors))
    (unless (and boundary
                 (string-match-p
                  (concat "\\`" (regexp-quote version)
                          " — [0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\'")
                  (nth 1 boundary)))
      (push 'first-release errors))
    (when (cl-some (lambda (heading) (string-match-p "\\`0\\.8\\.1\\_>" (nth 1 heading)))
                   headings)
      (push 'folded-0.8.1 errors))
    (when (and release-cut unreleased
               (string-match-p "[^[:space:]]"
                               (substring text (nth 2 (car unreleased))
                                          (if boundary (car boundary) (length text)))))
      (push 'unreleased-not-empty errors))
    (nreverse errors)))

(ert-deftest clime-test-readme/release-0.10.0-identity ()
  "Package header, constant and CHANGELOG all name the dated 0.10.0 release.
On development trunk Unreleased may hold entries; 0.10.0 must be the first
release heading below it.  The never-published 0.8.1 stays folded into
0.9.0 rather than reappearing as a release of its own.
The date is the release-cut date, so only its form is pinned here.

At the release cut, Unreleased must also be empty.  The release checklist
runs this same test with that assertion added and confirms it ran and
passed on the exact candidate:
  CLIME_RELEASE_CUT=1 make test SELECTOR='^clime-test-readme/release-0[.]10[.]0-identity$'"
  (require 'clime)
  (should (equal clime-version "0.10.0"))
  (with-temp-buffer
    (insert-file-contents (expand-file-name "clime.el" clime-test-readme--root))
    (should (re-search-forward "^;; Version: \\(.+\\)$" nil t))
    (should (equal (match-string 1) "0.10.0")))
  (let ((release-cut (not (member (getenv "CLIME_RELEASE_CUT") '(nil "")))))
    (should (null (clime-test-readme--changelog-identity-errors
                   (clime-test-readme--changelog) "0.10.0" release-cut)))))

(defun clime-test-readme--mutate (text from to)
  "Return TEXT with its first FROM replaced by TO; FROM must occur in TEXT."
  (let ((start (string-search from text)))
    (should start)
    (concat (substring text 0 start) to (substring text (+ start (length from))))))

(defconst clime-test-readme--competing-headings
  '("  ## 0.10.1 — 2026-11-09" "##\t0.10.1 — 2026-11-09" "##"
    "```not`a-fence\n## 0.10.1 — 2026-11-09\n```")
  "Real level-2 headings a scan must not skip: indented ATX, tab after the
marker, empty ATX, and ATX after a backtick line that is not a fence (a
backtick info string).")

(ert-deftest clime-test-readme/changelog-identity-rejects-mutants ()
  "Each identity rule rejects its mutation of the real CHANGELOG.
Ordinary Markdown under Unreleased is allowed; the release cut alone
requires Unreleased to be empty."
  (let* ((real (clime-test-readme--changelog))
         (boundary (progn (string-match "^## 0\\.10\\.0 — [0-9-]+\n" real)
                          (match-string 0 real)))
         (empty (concat "# Changelog\n\n## Unreleased\n\n"
                        (substring real (string-search boundary real))))
         ;; Built from EMPTY, not REAL: at a release cut the real Unreleased
         ;; is itself empty.
         (pending (clime-test-readme--mutate
                   empty "## Unreleased\n" "## Unreleased\n\n- Pending entry.\n")))
    (dolist (case
             `((nil ,real nil)
               (nil ,empty nil)
               (nil ,pending nil)
               (t ,empty nil)
               (t ,pending (unreleased-not-empty))
               (nil ,(clime-test-readme--mutate
                      real "## Unreleased\n"
                      "## Unreleased\n\nSome prose.\n\n### Added\n\n```elisp\n(x)\n```\n")
                    nil)
               ;; Heading-like lines inside a fence are content, not headings.
               (nil ,(clime-test-readme--mutate
                      real "## Unreleased\n"
                      (concat "## Unreleased\n\n```markdown\n## Notes are literal here\n"
                              boundary "## 0.8.1 — 2026-10-01\n```\n\n~~~~\n## x\n```\n~~~~\n"))
                    nil)
               (nil ,(clime-test-readme--mutate
                      (clime-test-readme--mutate real boundary "## 0.10.1 — 2026-11-09\n")
                      "## Unreleased\n"
                      (concat "## Unreleased\n\n```markdown\n" boundary "```\n"))
                    (first-release))
               ;; Real competing level-2 headings in every CommonMark form.
               ,@(mapcar (lambda (competing)
                           (list nil (clime-test-readme--mutate
                                      real "## Unreleased\n"
                                      (concat "## Unreleased\n\n" competing "\n"))
                                 '(first-release)))
                         clime-test-readme--competing-headings)
               ;; More valid literal fences: indented, tilde info with backticks.
               (nil ,(clime-test-readme--mutate
                      real "## Unreleased\n"
                      "## Unreleased\n\n   ```\n## x\n   ````\n\n~~~ `info`\n## y\n~~~\n")
                    nil)
               (nil ,(clime-test-readme--mutate real boundary "## 0.10.1 — 2026-11-08\n")
                    (first-release))
               (nil ,(clime-test-readme--mutate real boundary "## 0.10.0\n") (first-release))
               (nil ,(clime-test-readme--mutate real boundary "") (first-release))
               (nil ,(clime-test-readme--mutate real "# Changelog\n\n" "") (header))
               (nil ,(clime-test-readme--mutate real boundary (concat "## Notes\n\n" boundary))
                    (first-release))
               (nil ,(clime-test-readme--mutate real "## 0.8.0 " "## 0.8.1 — 2026-10-01\n\n## 0.8.0 ")
                    (folded-0.8.1))))
      (ert-info ((format "release-cut %s expect %S" (car case) (nth 2 case)))
        (should (equal (nth 2 case)
                       (clime-test-readme--changelog-identity-errors
                        (nth 1 case) "0.10.0" (car case))))))
    ;; `version-matches-changelog' selects the same real first release.
    (should (equal "0.10.0" (clime-test-readme--first-release-version real)))
    (should (equal "0.10.1"
                   (clime-test-readme--first-release-version
                    (clime-test-readme--mutate
                     (clime-test-readme--mutate real boundary "## 0.10.1 — 2026-11-09\n")
                     "## Unreleased\n"
                     (concat "## Unreleased\n\n```markdown\n" boundary "```\n")))))))

(defun clime-test-readme--run-with-changelog (test text)
  "Run the registered ERT TEST with the CHANGELOG reading as TEXT.
Return t when it passed and nil when it failed."
  (let ((result
         (cl-letf (((symbol-function 'clime-test-readme--changelog) (lambda () text)))
           (let ((process-environment (cons "CLIME_RELEASE_CUT" process-environment)))
             (ert-run-test (ert-get-test test))))))
    (cond ((ert-test-passed-p result) t)
          ((ert-test-failed-p result) nil)
          (t (error "Unexpected result %S" result)))))

(ert-deftest clime-test-readme/identity-tests-see-only-real-headings ()
  "The registered identity tests judge real headings, not fenced content.
A wrong actual first release disguised by a fenced copy of the right one is
rejected by both; valid heading-like fenced content passes both."
  (let* ((real (clime-test-readme--changelog))
         (boundary (progn (string-match "^## 0\\.10\\.0 — [0-9-]+\n" real)
                          (match-string 0 real)))
         (spoof (clime-test-readme--mutate
                 (clime-test-readme--mutate real boundary "## 0.10.1 — 2026-11-09\n")
                 "## Unreleased\n"
                 (concat "## Unreleased\n\n```markdown\n" boundary "```\n")))
         (literal (clime-test-readme--mutate
                   real "## Unreleased\n"
                   (concat "## Unreleased\n\n```markdown\n## Notes are literal here\n"
                           boundary "```\n"))))
    (dolist (test '(clime-test-readme/release-0.10.0-identity
                    clime-test-readme/version-matches-changelog))
      (ert-info ((format "%s" test))
        (should (eq t (clime-test-readme--run-with-changelog test real)))
        (should (eq t (clime-test-readme--run-with-changelog test literal)))
        (should (eq nil (clime-test-readme--run-with-changelog test spoof)))))
    ;; Each competing real heading under Unreleased fails the identity test;
    ;; a versioned one also fails version selection, an empty one does not
    ;; (0.10.0 is still the newest version heading).
    (dolist (competing clime-test-readme--competing-headings)
      (let ((text (clime-test-readme--mutate
                   real "## Unreleased\n" (concat "## Unreleased\n\n" competing "\n"))))
        (ert-info ((format "competing %S" competing))
          (should (eq nil (clime-test-readme--run-with-changelog
                           'clime-test-readme/release-0.10.0-identity text)))
          (should (eq (equal competing "##")
                      (clime-test-readme--run-with-changelog
                       'clime-test-readme/version-matches-changelog text))))))))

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

(defun clime-test-readme--cited-functions (body)
  "Return the ~clime-...~ names cited in BODY that are not variables."
  (let ((pos 0) names)
    (while (string-match "~\\(clime-[a-z-]+\\)~" body pos)
      (let ((name (intern (match-string 1 body))))
        (unless (boundp name) (push name names)))
      (setq pos (match-end 0)))
    (delete-dups (nreverse names))))

(ert-deftest clime-test-readme/documents-0.10.0-topics ()
  "Top-level dispatch, the host journal and the batch policy are documented
with the names, limits and statuses the code uses."
  (require 'clime-serve)
  (let ((dispatch (clime-test-readme--heading-body "Top-level dispatch"))
        (journal (clime-test-readme--heading-body "Host invocation journal"))
        (batch (clime-test-readme--heading-body
                "Short-lived batch policy (~--batch-hygiene~)")))
    (should dispatch)
    (dolist (needle '(":dispatch top-level" ":bound" "~clime-serve-loop~"
                      "~clime-serve-run-pending~" "~clime-serve-request-deadline~"
                      "~clime-serve-request-remaining~" "~clime-serve-request-on-close~"
                      "| 503 " "| 504" "499" "~clime-make serve~"))
      (should (equal (list needle t) (list needle (and (string-search needle dispatch) t)))))
    (should (string-search (format "~clime-serve-pending-limit~, %d,"
                                   (symbol-value 'clime-serve-pending-limit))
                           dispatch))
    ;; Every function the section names exists.
    (let ((cited (clime-test-readme--cited-functions dispatch)))
      (should (<= 5 (length cited)))
      (should (equal nil (cl-remove-if #'fboundp cited))))
    (should journal)
    (dolist (needle '("clime/invocations" "~events.jsonl~" "inhibit-host-log" "0600"))
      (should (equal (list needle t) (list needle (and (string-search needle journal) t)))))
    (should batch)
    (dolist (needle '("~--batch-hygiene~" "=INSTALL_PRE_EVAL=" "~--standalone~"
                      "~kill-emacs-hook~"))
      (should (equal (list needle t) (list needle (and (string-search needle batch) t)))))))

(defconst clime-test-readme--support-policy
  "Clime 0.10.0 is the last release that supports Emacs 29; 0.11.0 will require Emacs 30.1 or later."
  "The support-policy sentence the README and the CHANGELOG both carry.")

(defun clime-test-readme--squeeze (text)
  "Return TEXT with each whitespace run turned into one space."
  (replace-regexp-in-string "[ \t\n]+" " " text))

(ert-deftest clime-test-readme/emacs-support-policy-matches-changelog ()
  "Installation states the package's Emacs floor and the same support
policy as the 0.10.0 CHANGELOG introduction."
  (let ((install (clime-test-readme--squeeze
                  (or (clime-test-readme--heading-body "Installation") "")))
        (changelog (clime-test-readme--changelog))
        floor)
    (with-temp-buffer
      (insert-file-contents (expand-file-name "clime.el" clime-test-readme--root))
      (should (re-search-forward "^;; Package-Requires: ((emacs \"\\([0-9.]+\\)\"))" nil t))
      (setq floor (match-string 1)))
    (should (string-search (format "Clime requires Emacs %s or later." floor) install))
    (should (string-search clime-test-readme--support-policy install))
    (should (string-match "^## 0\\.10\\.0 .*\n\n\\(\\(?:.+\n\\)+\\)" changelog))
    (should (string-search clime-test-readme--support-policy
                           (clime-test-readme--squeeze (match-string 1 changelog))))))

(defconst clime-test-readme--serve-image ".github/assets/serve-http.jpg"
  "The operator's clime-serve screenshot, kept as the exact supplied bytes.")

(defconst clime-test-readme--serve-image-sha256
  "8734a7fc04f296154eaaa6a823beecb4ebeaa06587379b880596693ebb8ccc38"
  "SHA-256 of the supplied screenshot.")

(defun clime-test-readme--greeter-app-form ()
  "Return the `clime-app' form of examples/greeter.el as written."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "examples/greeter.el" clime-test-readme--root))
    (goto-char (point-min))
    (re-search-forward "^(clime-app greeter")
    (let ((start (match-beginning 0)))
      (goto-char start)
      (forward-sexp)
      (buffer-substring-no-properties start (point)))))

(ert-deftest clime-test-readme/serve-screenshot-shows-greeter ()
  "The README shows the greeter's definition, then its captioned serve
screenshot, which is the supplied image byte for byte."
  (let* ((text (clime-test-readme--text))
         (link (format "[[file:%s]]" clime-test-readme--serve-image))
         (block (concat "#+begin_src emacs-lisp\n"
                        (clime-test-readme--greeter-app-form)
                        "\n#+end_src\n"))
         (block-at (string-search block text))
         (link-at (string-search link text))
         (file (expand-file-name clime-test-readme--serve-image clime-test-readme--root)))
    (should block-at)
    (should link-at)
    (should (< block-at link-at (string-search "\n* At a glance" text)))
    ;; The caption is the line right before the link.
    (should (string-match-p "\n#\\+caption: .*clime-make serve examples/greeter\\.el.*\n\\'"
                            (substring text 0 link-at)))
    (should (equal clime-test-readme--serve-image-sha256
                   (with-temp-buffer
                     (set-buffer-multibyte nil)
                     (insert-file-contents-literally file)
                     (secure-hash 'sha256 (current-buffer)))))))

(declare-function clime-make--make-shebang "clime-make"
                  (env-vars load-paths resolve &optional pre-evals default-policy
                            post-path-evals))

(ert-deftest clime-test-readme/shebang-schematic-matches-generator ()
  "The shebang schematic shows the generator's current version and order:
the SIGPIPE trap, then the variables that prefix exec."
  (require 'clime-make)
  (let ((body (clime-test-readme--heading-body "How the shebang works"))
        (line2 (nth 1 (split-string (clime-make--make-shebang nil "" nil) "\n"))))
    (should body)
    (should (string-search "trap '' PIPE; CLIME_ARGV0=\"$0\" exec " line2))
    (should (string-search "\":\"; trap '' PIPE; CLIME_ARGV0=\"$0\" exec " body))
    (should (string-search (format "# clime-sh!:v%s " (symbol-value 'clime-make--shebang-version))
                           body))))

(defun clime-test-readme--shell-blocks (text)
  "Return the bodies of the bash, sh and makefile source blocks in TEXT."
  (let ((pos 0) out)
    (while (string-match "^#\\+begin_src \\(?:bash\\|sh\\|makefile\\)\\b.*\n\\(\\(?:.*\n\\)*?\\)#\\+end_src"
                         text pos)
      (push (match-string 1 text) out)
      (setq pos (match-end 0)))
    (nreverse out)))

(defconst clime-test-readme--library-as-command-re
  "^[ \t]*\\(?:[A-Z_]+[ \t]*:?=[ \t]*\\)?[^ \t#]*clime-make\\.el\\(?:[ \t]\\|$\\)"
  "A line that runs clime-make.el, or makes it a Makefile's command.
The file is a library without an executable bit, so such a line fails.")

(ert-deftest clime-test-readme/source-entry-is-built-launcher ()
  "Shell and Makefile examples run the built bin/clime-make, never the
clime-make.el library, and show the make step that builds it."
  (let* ((text (clime-test-readme--text))
         (offending (cl-loop for block in (clime-test-readme--shell-blocks text)
                             append (cl-remove-if-not
                                     (lambda (line)
                                       (string-match-p clime-test-readme--library-as-command-re line))
                                     (split-string block "\n"))))
         (makefile (with-temp-buffer
                     (insert-file-contents (expand-file-name "Makefile" clime-test-readme--root))
                     (buffer-string))))
    (should (equal offending nil))
    (should (string-search "make -C path/to/clime bin/clime-make\npath/to/clime/bin/clime-make quickstart greet.el\n"
                           (clime-test-readme--heading-body "Getting Started")))
    (should (string-search "make -C lib/clime bin/clime-make\nlib/clime/bin/clime-make quickstart myapp.el\n"
                           (clime-test-readme--heading-body "Git clone / submodule")))
    (should (string-search "CLIME := lib/clime/bin/clime-make\n" text))
    (should (string-search "$(CLIME):\n\t$(MAKE) -C lib/clime bin/clime-make\n" text))
    (should (string-match-p "^bin/clime-make:" makefile))))

(provide 'clime-readme-tests)

;;; clime-readme-tests.el ends here
