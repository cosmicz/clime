;;; clime-make.el --- CLI tool for the clime framework  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cosmin Octavian

;; Author: Cosmin Octavian <cosmicz@protonmail.com>

;; SPDX-License-Identifier: MIT
;; This file is not part of GNU Emacs.

;;; Commentary:

;; Command-line interface for clime itself.  Provides:
;;   `init'       — add shebang to an Elisp file
;;   `bundle'     — concatenate multiple source files into a single distributable
;;   `scaffold'   — insert ;;; Entrypoint: boilerplate into an Elisp file
;;   `quickstart' — scaffold + init in one shot (auto CLIME_MAIN_APP)
;;   `strip'      — remove the clime shebang from an Elisp file
;;   `serve'      — expose a clime app over HTTP
;;
;; Usage:
;;   ./clime-make.el init myapp.el
;;   ./clime-make.el init myapp.el -L ./lib
;;   ./clime-make.el scaffold myapp.el
;;   ./clime-make.el quickstart myapp.el --self-dir
;;   ./clime-make.el bundle -o bundle.el --provide mylib src/*.el
;;   ./clime-make.el serve myapp.el --port 8080
;;   ./clime-make.el --help

;;; Code:

(require 'clime)
(require 'clime-batch-hygiene)
(declare-function clime-serve "clime-serve" (app &rest args))
(declare-function clime-skill-export "clime-skill" (app &rest keys))

;;; ─── Helpers ────────────────────────────────────────────────────────────

(defconst clime-make--env-var-re
  "\\`[A-Za-z_][A-Za-z0-9_]*=[-./:@A-Za-z0-9_]*\\'"
  "Regexp matching safe NAME=VALUE env var assignments for shebang.")

(defun clime-make--validate-env-vars (env-vars)
  "Validate each entry in ENV-VARS matches safe NAME=VALUE format.
Signals `clime-usage-error' on the first invalid entry."
  (dolist (e env-vars)
    (unless (string-match-p clime-make--env-var-re e)
      (signal 'clime-usage-error
              (list (format "invalid --env value %S (expected NAME=VALUE with safe characters)" e))))))


(defconst clime-make--shebang-version "5"
  "Shebang format version, independent of `clime-version'.
Bumped when the polyglot launcher structure changes.")

(defconst clime-make--shebang-tag-re
  "# clime\\(?:-sh!:v[0-9]+\\|:[0-9]+\\.[0-9]+\\.[0-9]+\\)"
  "Regexp matching a clime shebang tag (old or new format) in line 2.
Matches both the legacy `# clime:X.Y.Z' and current `# clime-sh!:vN'.")

(defun clime-make--clime-shebang-p (file)
  "Return non-nil for a clime-tagged shebang in FILE.
Read the full file rather than a fixed prefix: injected `--eval'
forms can push the tag (at the end of line 2) past any byte cap."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (and (looking-at "#!")
         (forward-line 1)
         (let ((line2 (buffer-substring (point) (line-end-position))))
           (string-match-p clime-make--shebang-tag-re line2)))))

(defun clime-make--shebang-file-version (file)
  "Return the shebang format version from FILE, or nil.
Returns an integer for `clime-sh!:vN' tags, 0 for legacy `clime:X.Y.Z' tags,
or nil if FILE has no clime shebang.
Reads the full file: injected `--eval' forms can push the tag past a
fixed prefix."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (when (looking-at "#!")
      (forward-line 1)
      (let ((line2 (buffer-substring (point) (line-end-position))))
        (cond
         ((string-match "# clime-sh!:v\\([0-9]+\\)" line2)
          (string-to-number (match-string 1 line2)))
         ((string-match-p "# clime:[0-9]+\\.[0-9]+\\.[0-9]+" line2)
          0))))))

(defconst clime-make--no-jit-eval "(setq native-comp-jit-compilation nil)"
  "Pre-load eval form that disables native-comp JIT for the run.
Must execute before the app's own source is loaded/compiled, so the
shebang launcher is its only valid home.  Enabled by the `--no-jit' flag.")

(defun clime-make--shell-dquote (form)
  "Escape elisp FORM string for a shell double-quoted `--eval' slot.
Backslash, double-quote, dollar, and backtick each get a leading
backslash (in that order) so the shell passes FORM verbatim to Emacs.
The built-in `clime-make--no-jit-eval' contains none of these and so
passes through unchanged; this protects arbitrary user-supplied forms."
  (let ((s form))
    (setq s (replace-regexp-in-string "\\\\" "\\\\" s t t))
    (setq s (replace-regexp-in-string "\"" "\\\"" s t t))
    (setq s (replace-regexp-in-string "\\$" "\\$" s t t))
    (setq s (replace-regexp-in-string "`" "\\`" s t t))
    s))

(defun clime-make--collect-pre-evals (eval-forms no-jit)
  "Assemble the ordered pre-load eval list from EVAL-FORMS and NO-JIT.
EVAL-FORMS is a list of raw elisp form strings from `--eval'.  Each is
validated and a `clime-usage-error' is signaled on the first form that
is unreadable or that contains a newline/carriage return.  The latter is
rejected because the launcher is a two-physical-line construct: an
embedded newline would split line 2 and orphan the `clime-sh!:vN' tag,
breaking tag detection, `update', and `strip'.  Write multi-form logic on
a single line (e.g. `(progn ...)') instead.  When NO-JIT is non-nil,
`clime-make--no-jit-eval' is prepended so it runs first.  Returns the
combined list (may be nil)."
  (dolist (form eval-forms)
    (when (string-match-p "[\n\r]" form)
      (signal 'clime-usage-error
              (list (format "--eval form must be a single line (no newlines): %s"
                            form))))
    (condition-case _
        (read form)
      (error
       (signal 'clime-usage-error
               (list (format "invalid --eval form: %s" form))))))
  (append (when no-jit (list clime-make--no-jit-eval))
          eval-forms))

(defun clime-make--batch-hygiene-form (spec-text)
  "Return the launcher form that activates `clime-batch-hygiene'.
SPEC-TEXT is the raw `--batch-hygiene-spec' value, or nil for no service
declaration.  It must read as exactly one valid spec on a single line;
otherwise signal a `clime-usage-error' that names the option.  The form is
emitted after the launcher's -L paths, so its `require' resolves through
the same Clime load path (or bundle preload) the app itself uses."
  (if (null spec-text)
      "(progn (require 'clime-batch-hygiene) (clime-batch-hygiene))"
    (let* ((parsed (and (not (string-match-p "[\n\r]" spec-text))
                        (condition-case nil
                            (let ((read (read-from-string spec-text)))
                              (and (string-blank-p (substring spec-text (cdr read)))
                                   (list (car read))))
                          (error nil))))
           (reason (if parsed
                       (clime-batch-hygiene-spec-error (car parsed))
                     "not exactly one readable single-line form")))
      (when reason
        (signal 'clime-usage-error
                (list (format "invalid --batch-hygiene-spec %S: %s" spec-text reason))))
      (format "(progn (require 'clime-batch-hygiene) (clime-batch-hygiene '%S))"
              (car parsed)))))

(defun clime-make--batch-hygiene-evals (standalone batch-hygiene spec-text)
  "Validate the `--batch-hygiene' flags and return the post-path eval list.
STANDALONE, BATCH-HYGIENE and SPEC-TEXT are the parsed option values.  Every
caller runs this before touching any file, so a refusal writes nothing.  A
standalone app carries Clime inside its own not-yet-loaded file, so nothing
can provide the helper before the app-load eval: that combination is a
usage error."
  (when (and standalone batch-hygiene)
    (signal 'clime-usage-error
            (list (concat "--batch-hygiene cannot be combined with --standalone: "
                          "the helper is not loadable before the app; use "
                          "INSTALL_PRE_EVAL or a non-standalone launcher"))))
  (when batch-hygiene
    (list (clime-make--batch-hygiene-form spec-text))))

(defun clime-make--launcher-duration (value)
  "Return VALUE as positive decimal seconds for a baked launcher policy.
VALUE may be a number or a decimal string.  Signal `clime-usage-error'
instead of interpolating unsupported duration syntax into a shell header."
  (let ((text (if (numberp value) (number-to-string value) value)))
    (unless (and (stringp text)
                 (string-match-p "\\`[0-9]+\\(?:\\.[0-9]+\\)?\\'" text)
                 (string-match-p "[1-9]" text))
      (signal 'clime-usage-error (list "launcher timeout must be positive decimal seconds")))
    (let* ((parts (split-string text "\\."))
           (whole (replace-regexp-in-string "\\`0+" "" (car parts)))
           (limit (number-to-string clime-cli-timeout-max-seconds)))
      (unless (and (<= (length whole) (length limit))
                   (<= (string-to-number whole) clime-cli-timeout-max-seconds)
                   (or (< (string-to-number whole) clime-cli-timeout-max-seconds)
                       (not (string-match-p "[1-9]" (or (cadr parts) "")))))
        (signal 'clime-usage-error
                (list (format "launcher timeout must be at most %s seconds" limit)))))
    text))

(defun clime-make--timeout-shell (default-policy)
  "Return the shared shell prefix for optional DEFAULT-POLICY.
DEFAULT-POLICY is nil or a plist with :timeout and optional :kill-after.
Current CLI and installer callers pass nil.  The data seam lets a future
app policy feed this same enforcer without another parser or supervisor.
The result has no physical newlines or `load-path' tokens: line-2 readers
must continue seeing exactly one Emacs command and its original metadata."
  (when default-policy
    (unless (and (proper-list-p default-policy)
                 (zerop (% (length default-policy) 2))
                 (plist-member default-policy :timeout)
                 (cl-loop for (key _value) on default-policy by #'cddr
                          always (memq key '(:timeout :kill-after))))
      (signal 'clime-usage-error (list "invalid launcher default policy"))))
  (let ((bound (if default-policy
                   (clime-make--launcher-duration (plist-get default-policy :timeout))
                 ""))
        (grace (if (plist-member default-policy :kill-after)
                   (clime-make--launcher-duration (plist-get default-policy :kill-after))
                 "5")))
    (concat
     "_clime_timeout_tool=; _clime_timeout_bound='" bound "'; "
     "_clime_timeout_grace='" grace "s'; "
     (format "_clime_timeout_usage() { printf '%%s\\n' 'Usage error: --timeout requires 0 < SECONDS <= %d, only before application arguments (see --help)' >&2; exit 2; }; " clime-cli-timeout-max-seconds)
     "case ${1-} in "
     "--timeout) test \"$#\" -ge 2 || _clime_timeout_usage; _clime_timeout_bound=$2; test -n \"$_clime_timeout_bound\" || _clime_timeout_usage; shift 2;; "
     "--timeout=*) _clime_timeout_bound=${1#--timeout=}; test -n \"$_clime_timeout_bound\" || _clime_timeout_usage; shift;; "
     "esac; "
     "if test -n \"$_clime_timeout_bound\"; then "
     "case ${1-} in --timeout|--timeout=*) _clime_timeout_usage;; esac; "
     "case $_clime_timeout_bound in "
     "*[!0-9.]*|.*|*.|*.*.*) _clime_timeout_usage;; "
     "esac; "
     "case $_clime_timeout_bound in *[1-9]*) ;; *) _clime_timeout_usage;; esac; "
     "_clime_timeout_whole=${_clime_timeout_bound%%.*}; "
     "_clime_timeout_whole=${_clime_timeout_whole#\"${_clime_timeout_whole%%[!0]*}\"}; "
     (format "test \"${#_clime_timeout_whole}\" -le %d && test \"${_clime_timeout_whole:-0}\" -le %d || _clime_timeout_usage; "
             (length (number-to-string clime-cli-timeout-max-seconds)) clime-cli-timeout-max-seconds)
     (format "if test \"$_clime_timeout_whole\" = %d; then case $_clime_timeout_bound in *.*) case ${_clime_timeout_bound#*.} in *[1-9]*) _clime_timeout_usage;; esac;; esac; fi; " clime-cli-timeout-max-seconds)
     "for _clime_timeout_name in gtimeout timeout; do "
     "_clime_timeout_candidate=$(command -v \"$_clime_timeout_name\") || continue; "
     "case $(\"$_clime_timeout_candidate\" --version 2>/dev/null) in "
     "*'GNU coreutils'*) _clime_timeout_tool=$_clime_timeout_candidate; break;; esac; done; "
     "if test -z \"$_clime_timeout_tool\"; then "
     "printf '%s\\n' 'clime launcher: --timeout requires GNU coreutils gtimeout or timeout on PATH (see --help)' >&2; exit 125; fi; "
     "fi; ")))

(defun clime-make--make-shebang (env-vars load-paths resolve &optional pre-evals default-policy
                                           post-path-evals)
  "Build a two-line polyglot shebang string.
ENV-VARS is a list of \"NAME=VALUE\" strings.
LOAD-PATHS is a string of formatted -L flags (may be empty).
PRE-EVALS is a list of raw elisp form strings injected as `--eval'
tokens immediately after `-Q' and before the load paths / lexical-load
loop, so they run before the app's first source load.
POST-PATH-EVALS is a list of raw elisp form strings injected after the load
paths and before the lexical-load loop: forms that `require' Clime
libraries, such as the `--batch-hygiene' activation, belong here.
DEFAULT-POLICY is an optional (:timeout SECONDS :kill-after SECONDS) plist
for the shared enforcer; nil leaves the launcher unbounded unless the
caller supplies leading --timeout SECONDS or --timeout=SECONDS.
When RESOLVE is non-nil, prepend symlink resolution via `realpath'
so relative load paths work through symlink chains.  In this mode,
load paths should use \"$D\" (resolved dirname) instead of
\"$(dirname \"$0\")\".
Always includes CLIME_ARGV0=\"$0\" so usage output shows the
executable name rather than the DSL symbol.
Embeds a clime-sh!:vN tag for detection and update support.

The shell part ignores SIGPIPE before the variable assignments that
prefix `exec': assignments prefixed to `trap', a special builtin, do
not reach a later `exec' in every shell (dash drops them).  Batch Emacs
keeps a SIGPIPE it inherits as ignored, so a write to a closed socket
or pipe becomes a Lisp error instead of killing the process (a server
must outlive a client that disconnects mid-reply).  Emacs restores the
default disposition in the processes it starts.

Uses --eval with a read/eval loop instead of -l to force
`lexical-binding' to t.  The standard polyglot (\":\" on line 2)
prevents Emacs from recognizing the -*-cookie, so we read forms
from a temp buffer with lexical-binding set and eval each with
the lexical flag."
  (let* ((all-vars (cons "CLIME_ARGV0=\"$0\"" (or env-vars '())))
         (env-prefix (concat (mapconcat #'identity all-vars " ") " "))
         (resolve-prefix (if resolve
                             "S=\"$(realpath \"$0\")\";D=\"$(dirname \"$S\")\"; "
                           ""))
         (load-file-expr (if resolve
                             "\\\"$S\\\""
                           "\\\"$0\\\""))
         (eval-form (concat
                     "--eval \"(setq load-file-name " load-file-expr ")\""
                     " --eval \"(with-temp-buffer"
                     "(insert-file-contents load-file-name)"
                     "(setq lexical-binding t)"
                     "(goto-char(point-min))"
                     "(condition-case err"
                     "(while t(eval(read(current-buffer))t))"
                     "(end-of-file nil)"
                     "(error(princ(format \\\"clime-sh!: load error: %S\\\\n\\\" err)"
                     " #'external-debugging-output)(kill-emacs 1))))\""))
         (pre-eval-form
          (concat
           " --eval \"(setq clime-run--launcher-timeout t)\""
           (mapconcat (lambda (form)
                        (format " --eval \"%s\"" (clime-make--shell-dquote form)))
                      pre-evals "")))
         (post-path-form
          (mapconcat (lambda (form)
                       (format " --eval \"%s\"" (clime-make--shell-dquote form)))
                     post-path-evals "")))
    (format "#!/bin/sh\n\":\"; %s%strap '' PIPE; %sexec ${_clime_timeout_tool:+\"$_clime_timeout_tool\" --verbose \"--kill-after=$_clime_timeout_grace\" \"$_clime_timeout_bound\"} emacs --batch -Q%s%s%s %s -- \"$@\" # clime-sh!:v%s -*- mode: emacs-lisp; lexical-binding: t; -*-\n"
            (clime-make--timeout-shell default-policy) resolve-prefix env-prefix
            pre-eval-form load-paths post-path-form eval-form clime-make--shebang-version)))

(defun clime-make--write-shebang (target env-vars load-paths force &optional resolve pre-evals default-policy
                                            post-path-evals)
  "Write a shebang to TARGET file, handling existing headers.
ENV-VARS, LOAD-PATHS, RESOLVE, PRE-EVALS, DEFAULT-POLICY and POST-PATH-EVALS
are passed to
`clime-make--make-shebang'.
If TARGET has a clime-tagged shebang with a newer format version,
signal an error (use FORCE to override).
If TARGET has a clime-tagged shebang at same or older version,
replace it (return \"updated\").
If TARGET has a non-clime shebang and FORCE is non-nil, replace it.
If TARGET has a non-clime shebang and FORCE is nil, signal an error.
If TARGET has no shebang, prepend one (return \"done\")."
  (let ((shebang (clime-make--make-shebang env-vars load-paths resolve pre-evals default-policy
                                           post-path-evals))
        (action nil))
    (with-temp-buffer
      (insert-file-contents target)
      (goto-char (point-min))
      (cond
       ;; Existing shebang
       ((looking-at "#!")
        (let ((file-ver (clime-make--shebang-file-version target))
              (our-ver (string-to-number clime-make--shebang-version)))
          (cond
           ;; Newer clime shebang — refuse unless forced
           ((and file-ver (> file-ver our-ver) (not force))
            (signal 'clime-usage-error
                    (list (format "%s has a newer shebang format (v%d > v%d); use --force to downgrade"
                                  (file-name-nondirectory target) file-ver our-ver))))
           ;; Clime shebang (same, older, or forced newer) — replace 2 lines
           (file-ver
            (forward-line 2)
            (delete-region (point-min) (point))
            (goto-char (point-min))
            (insert shebang)
            (setq action "updated"))
           ;; Non-clime shebang with force — replace only the #! line
           (force
            (forward-line 1)
            (delete-region (point-min) (point))
            (goto-char (point-min))
            (insert shebang)
            (setq action "updated"))
           ;; Non-clime shebang, no force
           (t
            (signal 'clime-usage-error
                    (list (format "%s already has a shebang line (use --force to replace)"
                                  (file-name-nondirectory target))))))))
       ;; No shebang: prepend
       (t
        (insert shebang)
        (setq action "done")))
      (write-region nil nil target))
    (set-file-modes target #o755)
    action))

;;; ─── Client Wrapper (emacsclient) ───────────────────────────────────

(defconst clime-make--client-wrapper-template "\
#!/usr/bin/env bash
set -euo pipefail
DIR=$(mktemp -d)
trap 'rm -rf \"$DIR\"' EXIT

# Parse emacsclient connection flags
EC_ARGS=()
APP_ARGS=()
while [[ $# -gt 0 ]]; do
  case \"$1\" in
    --socket-name) EC_ARGS+=(--socket-name \"$2\"); shift 2 ;;
    --server-file) EC_ARGS+=(--server-file \"$2\"); shift 2 ;;
    *) APP_ARGS+=(\"$1\"); shift ;;
  esac
done

# Env fallback for connection flags
[[ -n \"${EMACS_SOCKET_NAME:-}\" && ! \" ${EC_ARGS[*]:-} \" =~ \" --socket-name \" ]] && \\
  EC_ARGS+=(--socket-name \"$EMACS_SOCKET_NAME\")
[[ -n \"${EMACS_SERVER_FILE:-}\" && ! \" ${EC_ARGS[*]:-} \" =~ \" --server-file \" ]] && \\
  EC_ARGS+=(--server-file \"$EMACS_SERVER_FILE\")

# Write null-delimited args
printf '%%s\\0' ${APP_ARGS[@]+\"${APP_ARGS[@]}\"} > \"$DIR/argv\"

# Buffer stdin for the `-' sentinel: read to EOF when stdin is not a
# terminal and an argument is \"-\" or \"--NAME=-\"
WANT_STDIN=
for a in ${APP_ARGS[@]+\"${APP_ARGS[@]}\"}; do
  case \"$a\" in
    -) WANT_STDIN=1 ;;
    --*=*) if [[ \"${a#*=}\" == - ]]; then WANT_STDIN=1; fi ;;
  esac
done
if [[ -n \"$WANT_STDIN\" && ! -t 0 ]]; then
  cat > \"$DIR/in\"
fi

# Dispatch via emacsclient
EC_OUT=$(emacsclient ${EC_ARGS[@]+\"${EC_ARGS[@]}\"} --eval \\
  \"(progn (dolist (p %s) (add-to-list 'load-path p)) (require 'clime-run) (clime-run-client '%s \\\"$DIR\\\" :load-path %s :file %s))\" \\
  2>&1) || {
  if [[ \"$EC_OUT\" == *\"connect\"* || \"$EC_OUT\" == *\"server file\"* || \"$EC_OUT\" == *\"No such file\"* ]]; then
    echo \"Error: Cannot connect to Emacs server\" >&2
    echo \"  Start a daemon with: emacs --daemon\" >&2
  else
    echo \"Error: $EC_OUT\" >&2
  fi
  exit 1
}

# Output results
[[ -s \"$DIR/out\" ]] && cat \"$DIR/out\"
[[ -s \"$DIR/err\" ]] && cat \"$DIR/err\" >&2
exit \"$(cat \"$DIR/exit\" 2>/dev/null || echo 1)\"
"
  "Template for the emacsclient bash wrapper.
Format args: LOAD-PATHS APP-SYM LOAD-PATHS APP-FILE.
Array expansions read ${A[@]+\"${A[@]}\"}: under `set -u', bash before
4.4, including macOS /bin/bash 3.2, treats an empty array as unbound.

Emacs cannot read the wrapper's stdin, so the wrapper buffers it into
DIR/in before dispatch.  It does so when stdin is not a terminal and an
application argument is exactly \"-\" or is \"--NAME=-\" (the value after
the first \"=\" is exactly \"-\").  It then reads stdin to EOF, so dispatch
waits for the writer to finish, and waits indefinitely on a pipe that
never closes.  The rule is a superset of the parser's stdin sentinel:
it also fires for tokens the parser takes literally, such as \"-\" after
--help, \"--NAME=-\" after \"--\", or an unknown \"--NAME=-\" option.
Without such an argument stdin is not read.  The rule does not poll for
available input, which bash 3.2's `read -t 0' never reports.")

(defun clime-make--bash-escape-quotes (str)
  "Escape double quotes in STR for embedding in a bash double-quoted string."
  (replace-regexp-in-string "\"" "\\\\\"" str))

(defun clime-make--make-client-wrapper (app-sym load-paths app-file)
  "Build a bash wrapper script for emacsclient invocation.
APP-SYM is the clime-app symbol name (a symbol).
LOAD-PATHS is a list of absolute directory path strings.
APP-FILE is the absolute path to the .el file defining the app.
Paths are escaped for embedding inside a bash double-quoted string."
  (let ((lp-form (clime-make--bash-escape-quotes
                  (if load-paths
                      (concat "'("
                              (mapconcat (lambda (p) (format "%S" p))
                                         load-paths " ")
                              ")")
                    "nil")))
        (file-form (clime-make--bash-escape-quotes
                    (format "%S" app-file))))
    (format clime-make--client-wrapper-template
            lp-form (symbol-name app-sym) lp-form file-form)))

(defun clime-make--write-client-wrapper (target app-sym load-paths app-file force)
  "Write an emacsclient wrapper to TARGET.
APP-SYM, LOAD-PATHS, APP-FILE are passed to `clime-make--make-client-wrapper'.
If TARGET exists and FORCE is nil, signal an error."
  (when (and (file-exists-p target) (not force))
    (signal 'clime-usage-error
            (list (format "%s already exists (use --force to replace)"
                          (file-name-nondirectory target)))))
  (let ((wrapper (clime-make--make-client-wrapper app-sym load-paths app-file)))
    (with-temp-file target
      (insert wrapper)))
  (set-file-modes target #o755)
  "done")

;;; ─── Code Extraction ────────────────────────────────────────────────

(defun clime-make--extract-code (file)
  "Extract library code from FILE using GNU-style section markers.
Returns text between `;;; Code:' and `;;; Entrypoint:' (or
`;;; ... ends here' if no entrypoint marker).  The entrypoint
section, if present, is excluded."
  (with-temp-buffer
    (insert-file-contents file)
    (let* ((start (and (re-search-forward "^;;; Code:" nil t)
                       (forward-line 1)
                       (point)))
           (end (when start
                  (if (re-search-forward "^;;; Entrypoint:" nil t)
                      (line-beginning-position)
                    (goto-char start)
                    (and (re-search-forward "^;;; .* ends here" nil t)
                         (line-beginning-position))))))
      (unless (and start end)
        (signal 'clime-usage-error
                (list (format "%s: missing ;;; Code: or ;;; ... ends here markers"
                              (file-name-nondirectory file)))))
      (buffer-substring start end))))

(defun clime-make--extract-entry (file)
  "Extract entrypoint code from FILE.
Returns text between `;;; Entrypoint:' and `;;; ... ends here',
or nil if FILE has no `;;; Entrypoint:' marker."
  (with-temp-buffer
    (insert-file-contents file)
    (when (re-search-forward "^;;; Entrypoint:" nil t)
      (forward-line 1)
      (let ((start (point))
            (end (and (re-search-forward "^;;; .* ends here" nil t)
                      (line-beginning-position))))
        (unless end
          (signal 'clime-usage-error
                  (list (format "%s: missing ;;; ... ends here after ;;; Entrypoint:"
                                (file-name-nondirectory file)))))
        (buffer-substring start end)))))

(defun clime-make--detect-app (file-path)
  "Detect the clime-app symbol in FILE-PATH.
Reads the file and finds the first `(clime-app SYMBOL ...)' form.
Returns SYMBOL as a symbol, or nil if not found."
  (with-temp-buffer
    (insert-file-contents file-path)
    (goto-char (point-min))
    (when (re-search-forward "^(clime-app[[:space:]]+\\([^ \t\n)]+\\)" nil t)
      (intern (match-string 1)))))

(defun clime-make--detect-feature (file-path)
  "Detect the provide feature symbol in FILE-PATH.
Reads the file and finds the first `(provide \\='FEATURE)' form.
Returns FEATURE as a symbol, or nil if not found."
  (with-temp-buffer
    (insert-file-contents file-path)
    (goto-char (point-min))
    (when (re-search-forward "^(provide '\\([^ \t\n)]+\\))" nil t)
      (intern (match-string 1)))))

(defun clime-make--shebang-line2 (file)
  "Return line 2 of FILE, or nil if FILE has fewer than two lines.
Reads the full file: injected `--eval' forms can make line 2 exceed
any fixed prefix."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (when (zerop (forward-line 1))
      (buffer-substring (point) (line-end-position)))))

(defun clime-make--shebang-subst-path (path file)
  "Expand shell variables in PATH string to absolute paths.
FILE is the shebang-tagged source file whose location anchors
`$D' (dirname), `$S' (self/realpath), and `$(dirname \"$0\")'.
Returns an absolute path, or nil if PATH still contains an
unresolved `$' after substitution (e.g. an env var)."
  (let* ((dir (file-name-directory (file-truename file)))
         (self (file-truename file))
         (replaced path))
    (setq replaced (replace-regexp-in-string
                    "\\$(dirname \"\\$0\")" dir replaced t t))
    (setq replaced (replace-regexp-in-string
                    "\\$D\\b" (directory-file-name dir) replaced t t))
    (setq replaced (replace-regexp-in-string
                    "\\$S\\b" self replaced t t))
    (unless (string-match-p "\\$" replaced)
      (expand-file-name replaced))))

(defun clime-make--parse-shebang-loadpaths (file)
  "Extract absolute `-L' load paths from the clime shebang of FILE.
Substitutes `$D', `$S', and `$(dirname \"$0\")' against FILE's
location.  Skips any entry containing an unresolved `$' (likely
an env var).  Returns nil for files without a clime shebang."
  (when (clime-make--clime-shebang-p file)
    (let ((line (or (clime-make--shebang-line2 file) ""))
          (paths nil)
          (start 0))
      (while (string-match "-L[[:space:]]+\\(\"\\([^\"]+\\)\"\\|\\([^[:space:]]+\\)\\)"
                           line start)
        (let* ((raw (or (match-string 2 line) (match-string 3 line)))
               (resolved (clime-make--shebang-subst-path raw file)))
          (when resolved
            (push resolved paths)))
        (setq start (match-end 0)))
      (nreverse paths))))

(defun clime-make--parse-shebang-main-app (file)
  "Return the `CLIME_MAIN_APP' symbol from the shebang of FILE, or nil."
  (when (clime-make--clime-shebang-p file)
    (let ((line (or (clime-make--shebang-line2 file) "")))
      (when (string-match "CLIME_MAIN_APP=\\([A-Za-z0-9_-]+\\)" line)
        (intern (match-string 1 line))))))

;;; ─── Handlers ──────────────────────────────────────────────────────────

(defun clime-make--clime-loadable-dir-p (dir)
  "Return non-nil when DIR has a `require'-able Clime library.
That is, a `clime.el' or `clime.elc' that `(require \\='clime)' would find
once DIR is on `load-path'.  A directory holding only an extensionless
bundle executable named `clime' does not qualify."
  (or (file-exists-p (expand-file-name "clime.elc" dir))
      (file-exists-p (expand-file-name "clime.el" dir))))

(defun clime-make--resolve-clime-source (standalone)
  "Resolve how to make the Clime library available to a generated app.
Return nil when STANDALONE is non-nil — no Clime load path is needed, so
`load-path' is left untouched.  Otherwise return a cons cell describing
the injection the generated launcher needs:

  (dir . DIRECTORY)  Emit `-L DIRECTORY'; the app's `(require \\='clime)'
                     resolves `clime.el' there.  Used for source trees and
                     for `dist/clime.el', whose directory holds a
                     require-able `clime.el'.

  (load . FILE)      Emit a pre-load `(load \"FILE\" nil t t)'; used when
                     Clime is only available as a bundled executable whose
                     basename is not `clime.el' (e.g. `bin/clime'), so
                     `require' cannot find it on `load-path' but `load' can
                     read it by absolute path (extension-agnostic).

Resolution order: prefer `locate-library' (Clime already on `load-path');
otherwise fall back to the executing file (`load-file-name') for a Clime
loaded from a bundled/standalone executable.  In the fallback, use `-L'
when the file's directory is require-able, else load the executable itself
by absolute path.  Signal a `clime-usage-error' when neither can be
determined."
  (unless standalone
    (let ((lib (locate-library "clime")))
      (cond
       (lib (cons 'dir (file-name-directory lib)))
       (load-file-name
        (let* ((self (file-truename (expand-file-name load-file-name)))
               (dir (file-name-directory self)))
          (if (clime-make--clime-loadable-dir-p dir)
              (cons 'dir dir)
            (cons 'load self))))
       (t (signal 'clime-usage-error
                  (list (concat "cannot determine Clime library; "
                                "pass --standalone for a bundled executable "
                                "or put Clime source on `load-path'"))))))))

(defun clime-make--init-handler (ctx)
  "Handle the `init' command: add a polyglot shebang to an Elisp file.
When --client is set, generate an emacsclient wrapper instead.
CTX is the clime context."
  (clime-let ctx (file output (extras extra-load-path)
                       (rels rel-load-path) self-dir standalone force env
                       client (eval-forms eval) no-jit batch-hygiene
                       (hygiene-spec batch-hygiene-spec))
    (let* ((post-path-evals
            (clime-make--batch-hygiene-evals standalone batch-hygiene hygiene-spec))
           (clime-src (clime-make--resolve-clime-source standalone))
           ;; Directory form for the emacsclient wrapper (unchanged behavior):
           ;; a `load' bundle has no require-able dir, so pass its containing
           ;; directory as before.
           (clime-dir (pcase clime-src
                        (`(dir . ,d) d)
                        (`(load . ,f) (file-name-directory f))))
           (source file)
           (target (or output source))
           (pre-evals
            (let ((base (clime-make--collect-pre-evals eval-forms no-jit)))
              ;; Bundled Clime not require-able on `load-path': make it
              ;; available by loading the executable itself by absolute path
              ;; before the app body runs, so its `(require 'clime)' is a
              ;; no-op.  `-L' would point at a directory without `clime.el'.
              (if (eq (car clime-src) 'load)
                  (cons (format "(load %S nil t t)" (cdr clime-src)) base)
                base))))
      (let ((result
             (if client
                 ;; ── emacsclient wrapper ──
                 (clime-make--init-client source target clime-dir
                                          extras rels self-dir standalone force)
               ;; ── batch shebang (original path) ──
               (let* ((resolve (or self-dir rels))
                      (self-dir-flag (if self-dir " -L \"$D\"" ""))
                      (rel-flags
                       (if rels
                           (mapconcat (lambda (p) (format " -L \"$D/%s\"" p))
                                      rels "")
                         ""))
                      (extra-flags
                       (if extras
                           (mapconcat (lambda (p) (format " -L %S" (expand-file-name p)))
                                      extras "")
                         ""))
                      (clime-flag (if (eq (car clime-src) 'dir)
                                      (format " -L %S" (cdr clime-src))
                                    ""))
                      (load-paths (concat self-dir-flag rel-flags clime-flag extra-flags)))
                 (when output
                   (let ((dir (file-name-directory target)))
                     (when (and dir (not (file-directory-p dir)))
                       (make-directory dir t)))
                   (copy-file source target t))
                 (let ((action (clime-make--write-shebang target env load-paths force
                                                          resolve pre-evals nil
                                                          post-path-evals)))
                   (format "%s: %s is now executable" action target))))))
        (when (and output (not (string= source target)))
          (setq result (format "%s\n  output: %s" result target)))
        result))))

(defun clime-make--init-client (source target clime-dir
                                       extras rels self-dir standalone force)
  "Generate an emacsclient wrapper for SOURCE at TARGET.
CLIME-DIR, EXTRAS, RELS, SELF-DIR, STANDALONE, FORCE mirror the
init handler's resolved values."
  (let* ((app-sym (clime-make--detect-app source))
         (source-dir (file-name-directory source))
         (load-paths
          (append (when self-dir (list source-dir))
                  (mapcar (lambda (p) (expand-file-name p source-dir)) (or rels '()))
                  (unless standalone (list clime-dir))
                  (mapcar #'expand-file-name (or extras '())))))
    (unless app-sym
      (signal 'clime-usage-error
              (list (format "%s: no (clime-app SYMBOL ...) form found"
                            (file-name-nondirectory source)))))
    (let ((action (clime-make--write-client-wrapper target app-sym load-paths source force)))
      (format "%s: %s is now an emacsclient wrapper" action target))))

(defun clime-make--bundle-handler (ctx)
  "Handle the `bundle' command: concatenate source files into one.
CTX is the clime context."
  (clime-let ctx (files output provide main description)
    (let* ((out output)
           (feature (or provide
                        (file-name-sans-extension
                         (file-name-nondirectory out))))
           (desc (or description "Bundled Elisp distribution"))
           (out-name (file-name-nondirectory out)))
      ;; Validate inputs
      (when main
        (when (clime-make--extract-entry main)
          (signal 'clime-usage-error
                  (list (format "%s: --main file must not contain ;;; Entrypoint: marker"
                                (file-name-nondirectory main))))))
      ;; Build the bundle
      (with-temp-buffer
        ;; Header
        (insert (format ";;; %s --- %s  -*- lexical-binding: t; -*-\n"
                        out-name desc))
        (insert "\n;;; Code:\n\n")
        ;; Extract and concatenate source files
        (dolist (f files)
          (let ((code (clime-make--extract-code f)))
            (when (string-match-p "^(clime-run-batch " code)
              (signal 'clime-usage-error
                      (list (format "%s: (clime-run-batch ...) in library section; move it below ;;; Entrypoint:"
                                    (file-name-nondirectory f)))))
            (insert (format ";; --- %s ---\n" (file-name-nondirectory f)))
            (insert code)
            (insert "\n")))
        ;; Provide
        (insert (format "(provide '%s)\n" feature))
        ;; Guarded entry point from --main file
        (when main
          (let ((entry-code (clime-make--extract-code main)))
            (insert ";;; Entrypoint:\n")
            (insert (format "(when (clime-main-script-p '%s)\n" feature))
            (insert entry-code)
            (insert ")\n")))
        ;; Footer
        (insert (format ";;; %s ends here\n" out-name))
        ;; Write output
        (let ((dir (file-name-directory out)))
          (when (and dir (not (file-directory-p dir)))
            (make-directory dir t)))
        (write-region nil nil out))
      (format "Wrote %s" out))))

(defun clime-make--scaffold-handler (ctx)
  "Handle the `scaffold' command: insert entrypoint boilerplate.
CTX is the clime context."
  (clime-let ctx (file)
    (let* ((target file))
      (let* ((app-sym (clime-make--detect-app target))
             (feature (or (clime-make--detect-feature target) app-sym)))
        (unless app-sym
          (signal 'clime-usage-error
                  (list (format "no clime-app form found in %s"
                                (file-name-nondirectory file)))))
        ;; Check for existing entrypoint
        (with-temp-buffer
          (insert-file-contents target)
          (goto-char (point-min))
          (if (re-search-forward "^;;; Entrypoint:" nil t)
              (format "skipped: %s already has ;;; Entrypoint: section" target)
            ;; Check for unguarded clime-run-batch in the file
            (goto-char (point-min))
            (let ((has-bare-run-batch
                   (re-search-forward "^(clime-run-batch " nil t)))
              ;; Build entrypoint text
              (let ((entry (format ";;; Entrypoint:\n(when (clime-main-script-p '%s)\n  (clime-run-batch %s))\n"
                                   feature app-sym)))
                (goto-char (point-max))
                (if (re-search-backward "^;;; .* ends here" nil t)
                    (progn
                      (goto-char (line-beginning-position))
                      (insert entry))
                  (goto-char (point-max))
                  (unless (bolp) (insert "\n"))
                  (insert entry))
                (write-region nil nil target))
              (let ((msg (format "done: added entrypoint to %s" target)))
                (if has-bare-run-batch
                    (format "%s\nwarning: %s has (clime-run-batch ...) outside ;;; Entrypoint: section — it will run unconditionally alongside the guarded entrypoint"
                            msg (file-name-nondirectory file))
                  msg)))))))))

(defun clime-make--quickstart-handler (ctx)
  "Handle the `quickstart' command: scaffold + init with auto CLIME_MAIN_APP.
CTX is the clime context."
  (clime-let ctx (file output env standalone batch-hygiene
                       (hygiene-spec batch-hygiene-spec))
    ;; Refuse bad --batch-hygiene flags before the copy or scaffold below.
    (clime-make--batch-hygiene-evals standalone batch-hygiene hygiene-spec)
    (let* ((source file)
           (target (or output source))
           (app-sym (clime-make--detect-app source)))
      ;; When -o is set, copy source to output first, then redirect
      ;; scaffold and init to operate on the copy
      (when output
        (let ((dir (file-name-directory target)))
          (when (and dir (not (file-directory-p dir)))
            (make-directory dir t)))
        (copy-file source target t)
        (setf (clime-context-params ctx)
              (plist-put (clime-context-params ctx) 'file target))
        ;; Clear output so init handler doesn't copy again
        (setf (clime-context-params ctx)
              (plist-put (clime-context-params ctx) 'output nil)))
      ;; Scaffold first
      (let ((scaffold-result (clime-make--scaffold-handler ctx)))
        ;; Auto-inject CLIME_MAIN_APP unless user already passed it
        (when (and app-sym
                   (not (cl-some (lambda (e) (string-prefix-p "CLIME_MAIN_APP=" e))
                                 (or env '()))))
          (let ((new-env (cons (format "CLIME_MAIN_APP=%s" app-sym)
                               (or env '()))))
            (setf (clime-context-params ctx)
                  (plist-put (clime-context-params ctx) 'env new-env))))
        ;; Delegate to init
        (let ((init-result (clime-make--init-handler ctx)))
          (format "%s\n%s" scaffold-result init-result))))))

(defun clime-make--load-app (file app extras auto-paths)
  "Load FILE and return its resolved, bound `clime-app' symbol.
Extends `load-path' with shebang-detected paths (when AUTO-PATHS) and
EXTRAS, loads FILE, then resolves the app symbol: APP (explicit) >
shebang `CLIME_MAIN_APP' > first detected `(clime-app SYMBOL ...)'.
Signals `clime-usage-error' on load failure or an unresolved/unbound
symbol.  Shared by the `serve' and `skill' commands so both honor one
app-loading contract."
  (let* ((target (expand-file-name file))
         (shebang-paths (when auto-paths
                          (clime-make--parse-shebang-loadpaths target)))
         (shebang-app (when auto-paths
                        (clime-make--parse-shebang-main-app target)))
         (all-paths (append shebang-paths
                            (mapcar #'expand-file-name (or extras '())))))
    ;; Extend load-path before loading the app file
    (dolist (p all-paths)
      (add-to-list 'load-path p))
    ;; Load the app file to make its symbols available
    (condition-case err
        (load target nil t t)
      (error
       (signal 'clime-usage-error
               (list (format "failed to load %s: %s"
                             (file-name-nondirectory file)
                             (error-message-string err))))))
    ;; Resolve the app symbol: explicit > shebang > detected
    (let ((app-sym (or (and app (intern app))
                       shebang-app
                       (clime-make--detect-app target))))
      (unless app-sym
        (signal 'clime-usage-error
                (list (format "%s: no (clime-app SYMBOL ...) form found; pass --app"
                              (file-name-nondirectory file)))))
      (unless (boundp app-sym)
        (signal 'clime-usage-error
                (list (format "%s: %s is not bound after load"
                              (file-name-nondirectory file) app-sym))))
      app-sym)))

(defun clime-make--serve-handler (ctx)
  "Handle the `serve' command: expose a clime app over HTTP.
CTX is the clime context."
  (clime-let ctx (file port host app
                       (extras extra-load-path) auto-paths)
    (let ((app-sym (clime-make--load-app file app extras auto-paths)))
      ;; Start the server
      (require 'clime-serve)
      (clime-serve (symbol-value app-sym) :port port :host host)
      ;; Block until interrupted.  In batch mode SIGINT signals
      ;; `quit', which propagates out cleanly.
      (while t (sleep-for 3600)))))

(defun clime-make--skill-handler (ctx)
  "Handle the `skill' command: export a clime app as an Agent Skill.
CTX is the clime context.  Uses the shared `clime-make--load-app'
contract to obtain the app, then delegates to `clime-skill-export'."
  (clime-let ctx (file command target output force app
                       (extras extra-load-path) auto-paths)
    (let ((app-sym (clime-make--load-app file app extras auto-paths)))
      (require 'clime-skill)
      (format "done: wrote skill to %s"
              (clime-skill-export
               (symbol-value app-sym)
               :command command
               :target (intern (or target "portable"))
               :output output
               :force force)))))

(defun clime-make--strip-handler (ctx)
  "Handle the `strip' command: remove a clime shebang from an Elisp file.
CTX is the clime context."
  (clime-let ctx (file)
    (let ((target file))
      (unless (clime-make--clime-shebang-p target)
        (signal 'clime-usage-error
                (list (format "%s has no clime shebang to strip"
                              (file-name-nondirectory file)))))
      (with-temp-buffer
        (insert-file-contents target)
        (goto-char (point-min))
        (forward-line 2)
        (delete-region (point-min) (point))
        (write-region nil nil target))
      (set-file-modes target (logand (file-modes target) #o666))
      (format "done: stripped shebang from %s" target))))

;;; ─── Option Templates ──────────────────────────────────────────────────

(clime-defopt make-self-dir
  :bool :help "Add script's own directory to load path (uses $(dirname \"$0\") at runtime)")

(clime-defopt make-standalone
  :bool :help "Skip the automatic clime load path (for vendored/bundled setups)")

(clime-defopt make-force
  :bool :help "Replace an existing non-clime shebang")

(clime-defopt make-env
  :type '(string :match "\\`[A-Za-z_][A-Za-z0-9_]*=[-./:@A-Za-z0-9_]*\\'")
  :multiple :help "Set environment variable in shebang (NAME=VALUE)")

(clime-defopt make-load-path
  :env "CLIME_LOAD_PATH"
  :multiple :help "Additional load paths to include in the shebang")

(clime-defopt make-rel-load-path
  :env "CLIME_REL_LOAD_PATH"
  :multiple :help "Load path relative to script dir")

(clime-defopt make-output
  :type 'file
  :help "Write to OUTPUT instead of modifying the source file")

(clime-defopt make-eval
  :multiple
  :help "Inject a pre-load --eval form (after -Q, before app load); repeatable")

(clime-defopt make-no-jit
  :bool :help "Disable native-comp JIT in the launcher (native-comp-jit-compilation nil)")

(clime-defopt make-batch-hygiene
  :bool :help "Apply the shared short-lived batch policy before the app loads")

(clime-defopt make-batch-hygiene-spec
  :requires '(batch-hygiene)
  :help "Service declaration for --batch-hygiene, e.g. (:services ((\"serve\" \"start\")))")

;;; ─── App Definition ─────────────────────────────────────────────────────

(clime-app clime-make
  :version clime-version
  :help "clime — declarative CLI framework for Emacs Lisp."

  ;; ── init ─────────────────────────────────────────────────────────────
  (clime-command init
    :help "Add a polyglot shebang header to an Emacs Lisp file"

    (clime-arg file
      :type '(file :must-exist t)
      :help "The .el file to initialize")

    (clime-opt self-dir ("--self-dir") :from make-self-dir)

    (clime-opt extra-load-path ("--load-path" "-L") :from make-load-path :type 'path)
    (clime-opt rel-load-path ("--rel-load-path" "-R") :from make-rel-load-path)
    (clime-opt standalone ("--standalone") :from make-standalone)
    (clime-opt force ("--force" "-f") :from make-force)
    (clime-opt env ("--env" "-e") :from make-env)
    (clime-opt output ("--output" "-o") :from make-output)
    (clime-opt eval ("--eval") :from make-eval)
    (clime-opt no-jit ("--no-jit") :from make-no-jit)
    (clime-opt batch-hygiene ("--batch-hygiene") :from make-batch-hygiene)
    (clime-opt batch-hygiene-spec ("--batch-hygiene-spec") :from make-batch-hygiene-spec)

    (clime-opt client ("--client")
      :bool :requires '(output)
      :help "Generate an emacsclient wrapper instead of a shebang")

    (clime-handler (ctx) (clime-make--init-handler ctx)))

  ;; ── bundle ──────────────────────────────────────────────────────────
  (clime-command bundle
    :help "Concatenate multiple Elisp source files into a single file"

    (clime-arg files :nargs :rest :type '(file :must-exist t)
               :help "Source files in dependency order")

    (clime-opt output ("--output" "-o")
      :type 'file
      :required :help "Output file path")

    (clime-opt provide ("--provide" "-p")
      :help "Feature name for (provide 'FEATURE) (default: output filename)")

    (clime-opt main ("--main" "-m")
      :type '(file :must-exist t)
      :help "Entrypoint file whose code is appended with a clime-main-script-p guard")

    (clime-opt description ("--description" "-d")
      :help "One-line description for the file header")

    (clime-handler (ctx) (clime-make--bundle-handler ctx)))

  ;; ── scaffold ───────────────────────────────────────────────────────
  (clime-command scaffold
    :help "Insert ;;; Entrypoint: boilerplate into an Elisp file"

    (clime-arg file :type '(file :must-exist t)
               :help "The .el file to scaffold")

    (clime-handler (ctx) (clime-make--scaffold-handler ctx)))

  ;; ── quickstart ──────────────────────────────────────────────────────
  (clime-command quickstart
    :help "Scaffold entrypoint + add shebang (scaffold + init)"

    (clime-arg file :type '(file :must-exist t)
               :help "The .el file to set up")

    (clime-opt self-dir ("--self-dir") :from make-self-dir)

    (clime-opt extra-load-path ("--load-path" "-L") :from make-load-path :type 'dir)
    (clime-opt rel-load-path ("--rel-load-path" "-R") :from make-rel-load-path)
    (clime-opt standalone ("--standalone") :from make-standalone)
    (clime-opt force ("--force" "-f") :from make-force)
    (clime-opt env ("--env" "-e") :from make-env)
    (clime-opt output ("--output" "-o") :from make-output)
    (clime-opt eval ("--eval") :from make-eval)
    (clime-opt no-jit ("--no-jit") :from make-no-jit)
    (clime-opt batch-hygiene ("--batch-hygiene") :from make-batch-hygiene)
    (clime-opt batch-hygiene-spec ("--batch-hygiene-spec") :from make-batch-hygiene-spec)

    (clime-handler (ctx) (clime-make--quickstart-handler ctx)))

  ;; ── strip ────────────────────────────────────────────────────────
  (clime-command strip
    :help "Remove the clime shebang header from an Elisp file"

    (clime-arg file :type '(file :must-exist t)
               :help "The .el file to strip")

    (clime-handler (ctx) (clime-make--strip-handler ctx)))

  ;; ── serve ────────────────────────────────────────────────────────
  (clime-command serve
    :help "Expose a clime app over HTTP"

    (clime-arg file :type '(file :must-exist t)
               :help "The .el file defining the clime-app")

    (clime-opt port ("--port" "-p") :type 'integer :default 8080
      :help "TCP port to listen on")

    (clime-opt host ("--host" "-H") :default "127.0.0.1"
      :help "Network interface to bind")

    (clime-opt app ("--app" "-a")
      :help "App symbol to serve (overrides shebang/auto-detect)")

    (clime-opt extra-load-path ("--load-path" "-L")
      :from make-load-path :type 'path
      :help "Additional load paths for the app's dependencies")

    (clime-opt auto-paths ("--auto-paths") :negatable :default t
      :help "Detect load paths and app symbol from the file's shebang")

    (clime-handler (ctx) (clime-make--serve-handler ctx)))

  ;; ── skill ────────────────────────────────────────────────────────
  (clime-command skill
    :help "Export a clime app as a portable Agent Skill"

    (clime-arg file :type '(file :must-exist t)
               :help "The .el file defining the clime-app")

    (clime-opt command ("--command" "-c")
      :help "Executable spelling agents should invoke (required when it cannot be derived)")

    (clime-opt target ("--target" "-T")
      :choices '("portable" "codex" "claude") :default "portable"
      :help "Output/install layout")

    (clime-opt output ("--output" "-o") :type 'path
      :help "Destination: the skill dir for portable; the layout base for codex/claude")

    (clime-opt app ("--app" "-a")
      :help "App symbol to export (overrides shebang/auto-detect)")

    (clime-opt extra-load-path ("--load-path" "-L")
      :from make-load-path :type 'path
      :help "Additional load paths for the app's dependencies")

    (clime-opt auto-paths ("--auto-paths") :negatable :default t
      :help "Detect load paths and app symbol from the file's shebang")

    (clime-opt force ("--force" "-f") :from make-force)

    (clime-handler (ctx) (clime-make--skill-handler ctx))))

(defun clime-make-main ()
  "Run the Clime CLI once in batch mode.
Loading this library only defines the application; launchers own dispatch."
  (clime-run-batch clime-make))

(provide 'clime-make)
;;; clime-make.el ends here
