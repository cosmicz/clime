;;; clime-invoke.el --- Interactive menu for clime apps  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cosmin Octavian

;; Author: Cosmin Octavian <cosmicz@protonmail.com>

;; SPDX-License-Identifier: MIT
;; This file is not part of GNU Emacs.

;;; Commentary:

;; Lightweight interactive menu driven by `clime-app' structs.
;; The app tree IS the menu — no separate menu definition needed.
;; A `read-key' loop renders the current node and dispatches input.

;;; Code:

(require 'cl-lib)
(require 'clime-core)
(require 'clime-parse)
(require 'clime-help)
(require 'clime-run)

;;; ─── Faces ───────────────────────────────────────────────────────────

(defface clime-invoke-option-key
  '((t :inherit font-lock-variable-name-face :weight bold))
  "Face for option key bindings (-X)."
  :group 'clime)

(defface clime-invoke-command-key
  '((t :inherit font-lock-type-face))
  "Face for command key bindings."
  :group 'clime)

(defface clime-invoke-arg-key
  '((t :inherit font-lock-constant-face))
  "Face for argument key bindings."
  :group 'clime)

(defface clime-invoke-action-key
  '((t :inherit font-lock-builtin-face))
  "Face for action key bindings (RET, q)."
  :group 'clime)

(defface clime-invoke-active
  '((t :inherit font-lock-string-face :weight bold))
  "Face for actively set values."
  :group 'clime)

(defface clime-invoke-value
  '((t :inherit font-lock-string-face))
  "Face for set option values."
  :group 'clime)

(defface clime-invoke-default
  '((t :inherit shadow :slant italic))
  "Face for default (non-active) values."
  :group 'clime)

(defface clime-invoke-unset
  '((t :inherit shadow))
  "Face for unset option values."
  :group 'clime)

(defface clime-invoke-heading
  '((t :weight bold))
  "Face for section headings."
  :group 'clime)

(defface clime-invoke-error
  '((t :inherit error))
  "Face for error messages."
  :group 'clime)

(defface clime-invoke-invalid
  '((t :inherit error))
  "Face for inline validation error text."
  :group 'clime)

(defface clime-invoke-locked
  '((t :inherit warning))
  "Face for locked option values (from alias :vals)."
  :group 'clime)

(defface clime-invoke-dimmed
  '((t :inherit shadow))
  "Face for inactive elements during prefix key input."
  :group 'clime)

(defface clime-invoke-hidden
  '((t :inherit (shadow italic)))
  "Face for hidden items when revealed via visibility toggle."
  :group 'clime)

;;; ─── Customization ──────────────────────────────────────────────────

(defcustom clime-invoke-display-buffer-action
  '(display-buffer-in-side-window
    (side . bottom)
    (slot . 0)
    (dedicated . t)
    (inhibit-same-window . t)
    (preserve-size . (nil . t)))
  "Display buffer action for the menu window."
  :type '(choice (const :tag "Default" nil)
                 (sexp :tag "Custom display-buffer action"))
  :group 'clime)

(defcustom clime-invoke-output-display-action nil
  "Display buffer action for the command output window.
When nil, use default `display-buffer' behavior.
See Info node `(elisp)Choosing Window' for action format."
  :type '(choice (const :tag "Default" nil)
                 (sexp :tag "Custom display-buffer action"))
  :group 'clime)

;;; ─── Internal State ─────────────────────────────────────────────────

(defvar clime-invoke--values nil
  "Values map for the current invoke session.
Alist of (NAME . (:value V :source S)) entries.  Dynamically bound
in `clime-invoke' and used as the single source of truth for param
values during the interactive session.")

(defvar clime-invoke--show-mode 'normal
  "Visibility mode for the invoke menu.
One of `normal' (default), `all' (show hidden), or `clean' (hide deprecated).")

(defvar clime-invoke--registry (make-hash-table :test #'equal)
  "Registry of named clime apps, keyed by name string.")

(defvar clime-invoke--stale nil
  "Non-nil when registry entries may be stale after `clime-reload'.")

(defconst clime-invoke--buffer-name " *clime-menu*"
  "Buffer name for the menu display.")

;;; ─── Registry ───────────────────────────────────────────────────────

(defun clime-register-app (name app)
  "Register APP under NAME for interactive discovery.
NAME is a string.  APP is a `clime-app' struct."
  (puthash name app clime-invoke--registry))

(defun clime-invoke--registry-keys ()
  "Return a list of registered app name strings."
  (let ((keys '()))
    (maphash (lambda (k _v) (push k keys)) clime-invoke--registry)
    (sort keys #'string<)))

(defun clime-invoke--refresh-registry ()
  "Refresh stale registry entries from their symbol values.
For each registered name, if a symbol with that name is bound to a
`clime-app' struct, replace the cached entry.  Clears `clime-invoke--stale'."
  (when clime-invoke--stale
    (maphash (lambda (name _app)
               (let ((sym (intern-soft name)))
                 (when (and sym (boundp sym))
                   (let ((val (symbol-value sym)))
                     (when (clime-app-p val)
                       (puthash name val clime-invoke--registry))))))
             clime-invoke--registry)
    (setq clime-invoke--stale nil)))

;;; ─── Pure Helpers: Key Assignment ───────────────────────────────────

(defun clime-invoke--preferred-key (option)
  "Return the preferred single-char key string for OPTION.
Prefers the short flag letter (e.g. \"-v\" → \"v\"), falls back to
the first letter of the long flag (e.g. \"--output\" → \"o\")."
  (let ((flags (clime-option-flags option)))
    (or (cl-loop for flag in flags
                 when (and (= (length flag) 2)
                           (string-prefix-p "-" flag)
                           (not (string-prefix-p "--" flag)))
                 return (substring flag 1 2))
        (let ((long (cl-find-if (lambda (f) (string-prefix-p "--" f)) flags)))
          (when long
            (substring long 2 3))))))

(defun clime-invoke--normalize-key (key)
  "Normalize KEY to a single-char string or nil.
KEY may be a character, a string, or nil."
  (cond
   ((null key) nil)
   ((characterp key) (char-to-string key))
   ((stringp key) (substring key 0 1))
   (t nil)))

(defun clime-invoke--option-key-item (option)
  "Build an assign-keys item for OPTION.
Returns (NAME PREFERRED FALLBACK-STRING).
Preferred key is :key slot, then short flag letter (e.g. \"v\" from \"-v\")."
  (let* ((explicit (clime-invoke--normalize-key (clime-param-key option)))
         (short-letter (cl-loop for flag in (clime-option-flags option)
                                when (and (= (length flag) 2)
                                          (string-prefix-p "-" flag)
                                          (not (string-prefix-p "--" flag)))
                                return (substring flag 1 2)))
         (long-flag (cl-find-if (lambda (f) (string-prefix-p "--" f))
                                (clime-option-flags option)))
         (fallback (and long-flag (substring long-flag 2))))
    (list (clime-option-name option) (or explicit short-letter) fallback)))

(defun clime-invoke--assign-keys (items &optional used)
  "Assign unique keys to ITEMS.
Each element of ITEMS is (NAME PREFERRED FALLBACK-STRING &optional PREFIX)
where:
  NAME identifies the item (symbol or string),
  PREFERRED is the preferred key string (or nil),
  FALLBACK-STRING is a string whose characters are tried in order,
  PREFIX is prepended to each fallback candidate (default \"\").
USED, when non-nil, is a pre-populated hash table of taken keys.
Return an alist of (NAME . KEY-STRING)."
  (let ((used (or used (make-hash-table :test #'equal)))
        (result '()))
    (dolist (item items)
      (let* ((name (nth 0 item))
             (preferred (nth 1 item))
             (fallback (nth 2 item))
             (prefix (or (nth 3 item) ""))
             (key nil))
        (when (and preferred (not (gethash preferred used)))
          (setq key preferred))
        (unless key
          (when fallback
            (cl-loop for i from 0 below (length fallback)
                     for ch = (substring fallback i (1+ i))
                     for candidate = (concat prefix ch)
                     when (and (string-match-p "[a-z]" ch)
                               (not (gethash candidate used)))
                     return (setq key candidate))))
        (unless key
          (cl-loop for code from ?a to ?z
                   for ch = (char-to-string code)
                   for candidate = (concat prefix ch)
                   when (not (gethash candidate used))
                   return (setq key candidate)))
        (when key
          (puthash key t used)
          (push (cons name key) result))))
    (nreverse result)))

;;; ─── Pure Helpers: Option Cycling ───────────────────────────────────

(defun clime-invoke--cycle-choice (current choices)
  "Return the next choice after CURRENT in CHOICES, cycling to nil after last.
Returns the first choice when CURRENT is nil or not in CHOICES."
  (let ((tail (and current (cdr (member current choices)))))
    (cond
     (tail (car tail))
     ((and current (member current choices)) nil)
     (t (car choices)))))

(defun clime-invoke--cycle-choice-backward (current choices)
  "Return the previous choice before CURRENT in CHOICES.
Cycles: nil → last, first → nil."
  (cond
   ((null current) (car (last choices)))
   (t (let ((pos (cl-position current choices :test #'equal)))
        (cond
         ((or (null pos) (= pos 0)) nil)
         (t (nth (1- pos) choices)))))))

(defun clime-invoke--cycle-ternary (current pos-flag neg-flag)
  "Cycle CURRENT ternary state: nil → POS-FLAG → NEG-FLAG → nil."
  (cond
   ((null current) pos-flag)
   ((equal current pos-flag) neg-flag)
   (t nil)))

(defun clime-invoke--read-count (n pfx)
  "Compute next count value from current N and PFX (prefix arg).
nil → increment (wraps at 5).  Integer → set directly.  Other → decrement."
  (cond
   ((integerp pfx) (max 0 pfx))
   (pfx (max 0 (1- n)))
   (t (if (>= n 5) 0 (1+ n)))))

;;; ─── Tree Helpers ───────────────────────────────────────────────────

(defun clime-invoke--visible-children (group)
  "Return visible children of GROUP as an alist.
Filters based on `clime-invoke--show-mode':
  normal — excludes hidden, shows deprecated
  all    — shows everything including hidden
  clean  — excludes hidden and deprecated
Promotes inline group children."
  (let ((result '()))
    (dolist (entry (clime-group-children group))
      (let ((name (car entry))
            (child (cdr entry)))
        (cond
         ((not (clime-node-surface-eligible-p child 'invoke))
          nil)
         ((and (clime-group-p child) (clime-node-inline child))
          (dolist (sub-entry (clime-invoke--visible-children child))
            (push sub-entry result)))
         ((and (not (eq clime-invoke--show-mode 'all))
               (clime-node-hidden child))
          nil)
         ((and (eq clime-invoke--show-mode 'clean)
               (clime-node-deprecated child))
          nil)
         (t (push (cons name child) result)))))
    (nreverse result)))

;;; ─── Key Map Building ───────────────────────────────────────────────

(defun clime-invoke--build-child-actions (node shared-used)
  "Build (:child NAME NODE) actions for visible children of NODE.
SHARED-USED is a hash table of taken keys.  Returns alist of (KEY . ACTION)."
  (when (clime-branch-p node)
    (let* ((children (clime-invoke--visible-children node))
           (child-keys (clime-invoke--assign-keys
                        (mapcar (lambda (entry)
                                  (let* ((name (car entry))
                                         (child (cdr entry))
                                         (explicit (clime-invoke--normalize-key
                                                    (clime-node-key child))))
                                    (list name (or explicit (substring name 0 1)) name)))
                                children)
                        shared-used))
           (actions '()))
      (dolist (entry children)
        (let* ((name (car entry))
               (child (cdr entry))
               (key (cdr (assoc name child-keys))))
          (when key
            (push (cons key (list :child name child)) actions))))
      (nreverse actions))))

(defun clime-invoke--build-arg-actions (node shared-used)
  "Build (:arg ARG) actions for positional args of NODE.
SHARED-USED is a hash table of taken keys.  Returns alist of (KEY . ACTION)."
  (let* ((args (clime-node-args node))
         (arg-keys (clime-invoke--assign-keys
                    (mapcar (lambda (a)
                              (let ((name (symbol-name (clime-arg-name a)))
                                    (explicit (clime-invoke--normalize-key
                                               (clime-param-key a))))
                                (list (clime-arg-name a) explicit name)))
                            args)
                    shared-used))
         (actions '()))
    (dolist (arg args)
      (let ((key (cdr (assq (clime-arg-name arg) arg-keys))))
        (when key
          (push (cons key (list :arg arg)) actions))))
    (nreverse actions)))

(defun clime-invoke--build-option-actions (node)
  "Build (:option OPTION) actions for own + ancestor options of NODE.
Options use the \"- X\" two-key namespace.  Returns alist of (KEY . ACTION)."
  (let* ((own (cl-remove-if (lambda (o) (or (and (clime-option-hidden o)
                                                (not (eq clime-invoke--show-mode 'all)))
                                            (clime-option-locked o)
                                            (and (eq clime-invoke--show-mode 'clean)
                                                 (clime-option-deprecated o))))
                            (clime-node-all-options node)))
         (ancestor (clime-help--collect-ancestor-options node))
         (opts (append own ancestor))
         (opt-used (make-hash-table :test #'equal))
         (key-map (clime-invoke--assign-keys
                   (mapcar #'clime-invoke--option-key-item opts)
                   opt-used))
         (actions '()))
    (dolist (opt opts)
      (let ((letter (cdr (assq (clime-option-name opt) key-map))))
        (when letter
          (push (cons (concat "- " letter) (list :option opt)) actions))))
    (nreverse actions)))

(defun clime-invoke--build-key-map (node)
  "Build a key dispatch map for NODE.
Returns an alist of (KEY . ACTION) where ACTION is one of:
  (:option OPTION)   — toggle/cycle/prompt for option
  (:arg ARG)         — prompt for positional arg value
  (:child NAME NODE) — enter child node
  (:run NODE)        — run handler"
  (let ((shared-used (make-hash-table :test #'equal)))
    (puthash "?" t shared-used)
    (append (clime-invoke--build-child-actions node shared-used)
            (clime-invoke--build-arg-actions node shared-used)
            (clime-invoke--build-option-actions node)
            (when (and (clime-node-handler node)
                       (clime-node-surface-eligible-p node 'invoke))
              (list (cons "RET" (list :run node)))))))

;;; ─── Value Formatting ───────────────────────────────────────────────

(defun clime-invoke--format-choices (choices selected default &optional env-val)
  "Format CHOICES list compactly with SELECTED highlighted, DEFAULT in parens.
Uses compact `a|b|c' format.  Inactive choices are in shadow face,
the active/selected choice is in active face, and unselected defaults
show as `(d)'.  When ENV-VAL is non-nil and nothing is selected, a
choice matching ENV-VAL shows as `($=v)'; if ENV-VAL is not in the
choices list, it is appended as `($=v)' in error face.
When more than 5 choices, truncate around the active choice with ellipsis."
  (let* ((active (or selected env-val default))
         (idx (and active (cl-position active choices :test #'equal)))
         (max-visible 5)
         (truncate-p (> (length choices) max-visible))
         (visible choices)
         (prefix-dots nil)
         (suffix-dots nil)
         ;; env-val is only relevant when nothing is explicitly selected
         (show-env (and env-val (null selected))))
    (when truncate-p
      (let* ((center (or idx 0))
             (half (/ (1- max-visible) 2))
             (start (max 0 (- center half)))
             (end (min (length choices) (+ start max-visible))))
        (when (< (- end start) max-visible)
          (setq start (max 0 (- end max-visible))))
        (setq visible (cl-subseq choices start end)
              prefix-dots (> start 0)
              suffix-dots (< end (length choices)))))
    (let* ((sep (propertize "|" 'face 'shadow))
           (env-in-list (and show-env (member env-val choices)))
           (parts (mapcar
                   (lambda (c)
                     (cond
                      ((and selected (equal c selected))
                       (propertize (format "%s" c) 'face 'clime-invoke-active))
                      ((and show-env env-in-list (equal c env-val))
                       (concat (propertize "($=" 'face 'shadow)
                               (propertize (format "%s" c) 'face 'clime-invoke-default)
                               (propertize ")" 'face 'shadow)))
                      ((and (null selected) (not show-env) default (equal c default))
                       (propertize (format "(%s)" c) 'face 'clime-invoke-default))
                      (t (propertize (format "%s" c) 'face 'shadow))))
                   visible))
           ;; Append invalid env val if not in choices list
           (suffix (cond
                    ((and show-env (not env-in-list))
                     (concat sep
                             (propertize "($=" 'face 'shadow)
                             (propertize (format "%s" env-val) 'face 'clime-invoke-error)
                             (propertize ")" 'face 'shadow)))
                    ;; Append free-form value not in choices (e.g. integer from choice type)
                    ((and selected (not (member selected choices)))
                     (concat sep
                             (propertize (format "%s" selected)
                                         'face 'clime-invoke-active))))))
      (concat (if prefix-dots (concat (propertize "..." 'face 'shadow) sep) "")
              (string-join parts sep)
              (or suffix "")
              (if suffix-dots (concat sep (propertize "..." 'face 'shadow)) "")))))

(defun clime-invoke--format-value (option &optional _app)
  "Format the display value for OPTION from the values map."
  (let* ((name (clime-option-name option))
         (val (clime-values-value clime-invoke--values name))
         (source (clime-values-source clime-invoke--values name)))
    (cond
     ;; Count option
     ((clime-option-count option)
      (let ((n (or val 0)))
        (if (> n 0)
            (propertize (format "×%d" n) 'face 'clime-invoke-active)
          (propertize "off" 'face 'clime-invoke-unset))))
     ;; Negatable (ternary)
     ((clime-option-negatable option)
      (let* ((long (cl-find-if (lambda (f) (string-prefix-p "--" f))
                               (clime-option-flags option)))
             (neg-flag (and long (concat "--no-" (substring long 2)))))
        (cond
         ((equal val long)
          (propertize "on" 'face 'clime-invoke-active))
         ((equal val neg-flag)
          (propertize "off" 'face 'clime-invoke-active))
         (t (propertize "auto" 'face 'clime-invoke-unset)))))
     ;; Boolean flag
     ((clime-option-boolean-p option)
      (if val
          (propertize "on" 'face 'clime-invoke-active)
        (propertize "off" 'face 'clime-invoke-unset)))
     ;; Choices — show all inline
     ((clime--effective-choices option)
      (let* ((choices (clime--effective-choices option))
             (user-val (and (eq source 'user) val))
             (default-val (and (memq source '(default app)) val))
             (env-val (and (eq source 'env) val)))
        (clime-invoke--format-choices choices user-val default-val
                                      (and env-val (format "%s" env-val)))))
     ;; Multiple
     ((clime-option-multiple option)
      (cond
       ((and (eq source 'user) val (listp val))
        (string-join (mapcar (lambda (v) (propertize (format "%s" v) 'face 'clime-invoke-active)) val)
                     ", "))
       ((and (memq source '(env default)) val)
        (let* ((vals (if (listp val) val (list val)))
               (face (if (eq source 'env) 'clime-invoke-default 'clime-invoke-default))
               (prefix (if (eq source 'env) "($=" "("))
               (suffix (if (eq source 'env) ")" ")")))
          (concat (propertize prefix 'face 'shadow)
                  (string-join (mapcar (lambda (v) (propertize (format "%s" v) 'face face)) vals)
                               ", ")
                  (propertize suffix 'face 'shadow))))
       (t (propertize "(unset)" 'face 'clime-invoke-unset))))
     ;; Plain value
     (t
      (cond
       ((eq source 'user)
        (propertize (format "%s" val) 'face 'clime-invoke-active))
       ((eq source 'env)
        (concat (propertize "($=" 'face 'shadow)
                (propertize (format "%s" val) 'face 'clime-invoke-default)
                (propertize ")" 'face 'shadow)))
       ((memq source '(default app))
        (propertize (format "(%s)" val) 'face 'clime-invoke-default))
       (t (propertize "(unset)" 'face 'clime-invoke-unset)))))))

(defun clime-invoke--format-desc (option-or-arg &optional app)
  "Format the desc column for OPTION-OR-ARG.
Returns help text with long flag in parens, annotations, and env info.
APP is the root app (for env var resolution on options)."
  (let* ((help (clime-param-help option-or-arg))
         (parts '()))
    ;; Front annotations — pushed in reverse display order (nreverse later)
    ;; Required — always show, dimmed when satisfied
    (when (and (clime-param-required option-or-arg)
               (not (clime-param-default option-or-arg)))
      (if (clime-values-source clime-invoke--values (clime-param-name option-or-arg))
          (push (propertize "(required)" 'face 'shadow) parts)
        (push (propertize "(required)" 'face 'warning) parts)))
    ;; Multiple hint
    (when (and (clime-option-p option-or-arg)
               (clime-option-multiple option-or-arg))
      (push (propertize "(multi)" 'face 'shadow) parts))
    ;; Type hint — uses compact describe: collapses member/const to "choice"
    (let* ((type (if (clime-option-p option-or-arg)
                     (clime-option-type option-or-arg)
                   (clime-arg-type option-or-arg)))
           (desc (clime--type-describe-compact type)))
      (when desc
        (push (propertize (format "(%s)" desc) 'face 'shadow) parts)))
    ;; Help text or long flag as fallback
    (when help
      (push help parts))
    ;; Long flag in parens (options only)
    (when (clime-option-p option-or-arg)
      (let ((long (cl-find-if (lambda (f) (string-prefix-p "--" f))
                              (clime-option-flags option-or-arg))))
        (when long
          (push (propertize (format "(%s)" long) 'face 'shadow) parts))))
    ;; When no help and no long flag pushed, use name
    (unless parts
      (push (symbol-name (clime-param-name option-or-arg)) parts))
    ;; Tail annotations (appended after help text)
    (let ((annotations '()))
      ;; Deprecated
      (when (and (clime-option-p option-or-arg)
                 (clime-option-deprecated option-or-arg))
        (push (propertize "(deprecated)" 'face 'warning) annotations))
      ;; Hidden (only visible in all mode)
      (when (and (clime-option-p option-or-arg)
                 (clime-option-hidden option-or-arg))
        (push (propertize "(hidden)" 'face 'clime-invoke-hidden) annotations))
      ;; Env var info (options only)
      (when (clime-option-p option-or-arg)
        (let ((env-str (clime-invoke--format-env option-or-arg app)))
          (when env-str
            (push env-str annotations))))
      (when annotations
        (setq parts (nconc (nreverse annotations) parts))))
    (string-join (nreverse parts) " ")))

(defun clime-invoke--format-env (option &optional app)
  "Format the env annotation for OPTION, or return nil.
APP is the root app (for :env-prefix resolution).
Shows [$VAR] in shadow face when an env var is configured."
  (when (clime-option-p option)
    (let ((env-name (clime--env-var-for-option option app)))
      (when env-name
        (propertize (format "[$%s]" env-name) 'face 'shadow)))))

;;; ─── Validation ─────────────────────────────────────────────────────

(defun clime-invoke--validate-param (param)
  "Validate a single PARAM against `clime-invoke--values'.
Delegates to `clime--validate-param-value'."
  (clime--validate-param-value param clime-invoke--values))

(defun clime-invoke--run-conformer-checks (node)
  "Run NODE's conformers using `clime-invoke--values', returning attributed errors.
Also walks inline group children (postorder) to collect their errors.
Returns a list of (MESSAGE . PARAM-NAMES) cons cells, where PARAM-NAMES
is a list of symbols or nil if the conformer didn't attribute params."
  (let ((errors nil))
    ;; Walk inline group children first (postorder)
    (when (clime-group-p node)
      (dolist (entry (clime-group-children node))
        (let ((child (cdr entry)))
          (when (and (clime-group-p child) (clime-node-inline child))
            (setq errors (nconc errors
                                (clime-invoke--run-conformer-checks child)))))))
    ;; Then this node's own conformers
    (let ((fns (clime-node-conform node)))
      (when (functionp fns) (setq fns (list fns)))
      (dolist (conform fns)
        (condition-case err
            (funcall conform (copy-sequence clime-invoke--values) node)
          (clime-usage-error
           (let* ((data (cdr err))
                  (msg (car data))
                  (plist (cdr data))
                  (params-attr (plist-get plist :params)))
             (push (cons msg params-attr) errors))))))
    (nreverse errors)))

(defun clime-invoke--validate-all (node)
  "Validate NODE's params, returning (PARAM-ERRORS . GENERAL-ERRORS).
PARAM-ERRORS is an alist of (NAME . error-string) for per-param issues.
GENERAL-ERRORS is a list of strings from conformers and requires checks.
Reads from `clime-invoke--values' for all value lookups."
  (let ((param-errors nil)
        (general-errors nil))
    ;; Per-param validation: own options (including inline groups) + ancestor options + args
    ;; Skip locked options — their values are not user-settable
    (dolist (opt (clime-node-all-options node))
      (unless (clime-option-locked opt)
        (when-let ((err (clime-invoke--validate-param opt)))
          (push (cons (clime-option-name opt) err) param-errors))))
    (dolist (opt (clime-help--collect-ancestor-options node))
      (when-let ((err (clime-invoke--validate-param opt)))
        (push (cons (clime-option-name opt) err) param-errors)))
    (dolist (arg (clime-node-args node))
      (when-let ((err (clime-invoke--validate-param arg)))
        (push (cons (clime-arg-name arg) err) param-errors)))
    ;; Requires checks — values map already has all entries
    (let* ((scope (cons node (clime-node-ancestors node))))
      (dolist (err (clime--find-unsatisfied-requires scope clime-invoke--values))
        (push err general-errors)))
    ;; Conformer checks — values map already has locked vals
    (dolist (entry (clime-invoke--run-conformer-checks node))
      (let ((msg (car entry))
            (attr-params (cdr entry)))
        (if attr-params
            ;; Attributed: inline only (like type errors)
            (dolist (name attr-params)
              (push (cons name msg) param-errors))
          ;; Unattributed: header
          (push msg general-errors))))
    (cons (nreverse param-errors) (nreverse general-errors))))

;;; ─── Value Column Width ─────────────────────────────────────────

(defconst clime-invoke--max-value-width 20
  "Maximum width for the value column in the 3-column layout.")

(defun clime-invoke--compute-value-width (options args &optional app)
  "Compute the value column width from OPTIONS and ARGS.
APP is the root app (for env var resolution in format-value).
Returns the max string-length of formatted values, capped at
`clime-invoke--max-value-width'.  Minimum width is 5 (for \"(unset)\"-ish)."
  (let ((max-w 5))
    (dolist (opt options)
      (let ((w (length (clime-invoke--format-value opt app))))
        (when (> w max-w) (setq max-w w))))
    (dolist (arg args)
      (let* ((val (clime-values-value clime-invoke--values (clime-arg-name arg)))
             (w (length (if val (format "%s" val) "(unset)"))))
        (when (> w max-w) (setq max-w w))))
    (min max-w clime-invoke--max-value-width)))

;;; ─── Rendering ──────────────────────────────────────────────────────

(defun clime-invoke--find-root (node)
  "Walk up NODE's parent chain to find the root app."
  (let ((n node))
    (while (clime-node-parent n)
      (setq n (clime-node-parent n)))
    n))

(defun clime-invoke--format-header (node)
  "Format a breadcrumb header for NODE.
Shows appname > group > command — Help text.
At root, shows appname vVERSION."
  (let* ((root (clime-invoke--find-root node))
         (root-name (clime-node-name root))
         (parts '()))
    ;; Build breadcrumb path from root to node
    (let ((chain '())
          (n node))
      (while (and n (not (eq n root)))
        (push (clime-node-name n) chain)
        (setq n (clime-node-parent n)))
      (if chain
          ;; Nested: appname > path > segments
          (let ((sep (propertize " > " 'face 'shadow)))
            (push (concat (propertize root-name 'face 'clime-invoke-heading)
                          sep
                          (propertize (string-join chain (concat sep))
                                      'face 'clime-invoke-heading))
                  parts))
        ;; Root: appname vVERSION
        (let ((version (and (clime-app-p root) (clime-app-version root))))
          (push (concat (propertize root-name 'face 'clime-invoke-heading)
                        (if version
                            (propertize (format " v%s" version) 'face 'shadow)
                          ""))
                parts))))
    ;; Help text after separator
    (when-let ((help (clime-node-help node)))
      (push (concat (propertize " — " 'face 'shadow) help) parts))
    ;; Examples on subsequent lines
    (when-let ((examples (clime-node-examples node)))
      (push "\n" parts)
      (dolist (ex examples)
        (cond
         ((and (consp ex) (cdr ex))
          (push (format "\n  $ %s  — %s" (car ex) (cdr ex)) parts))
         ((consp ex)
          (push (format "\n  $ %s" (car ex)) parts))
         ((stringp ex)
          (push (format "\n  $ %s" ex) parts)))))
    (string-join (nreverse parts))))

(defun clime-invoke--render-options (grouped key-map val-width root
                                            param-errors prefix-state)
  "Render option groups GROUPED into a list of propertized lines.
GROUPED is a list of (CATEGORY . OPTIONS) pairs.
KEY-MAP, VAL-WIDTH, ROOT, PARAM-ERRORS, and PREFIX-STATE are passed
through from the orchestrator."
  (let ((lines '()))
    (dolist (cat-entry grouped)
      (let ((cat (or (car cat-entry) "Options"))
            (opts (cdr cat-entry)))
        (push (propertize cat 'face 'clime-invoke-heading) lines)
        (dolist (opt opts)
          (if (clime-option-locked opt)
              (let* ((desc (clime-invoke--format-desc opt root))
                     (locked-val (clime-values-value clime-invoke--values
                                                     (clime-option-name opt)))
                     (has-val (not (null locked-val)))
                     (val-str (if has-val
                                  (propertize (format "%s" locked-val)
                                              'face 'clime-invoke-locked)
                                (propertize "(excluded)" 'face 'clime-invoke-dimmed)))
                     (lock-ann (if has-val
                                   (propertize "(locked)" 'face 'clime-invoke-dimmed)
                                 "")))
                (push (format "      %s  %s %s"
                              (clime-invoke--pad-to val-str val-width)
                              (propertize desc 'face 'clime-invoke-dimmed)
                              lock-ann)
                      lines))
            (let* ((name (clime-option-name opt))
                   (key (car (cl-find-if
                              (lambda (entry)
                                (and (eq (cadr entry) :option)
                                     (eq (clime-option-name (caddr entry)) name)))
                              key-map)))
                   (val-str (clime-invoke--format-value opt root))
                   (desc (clime-invoke--format-desc opt root))
                   (param-err (cdr (assq name param-errors))))
              (when key
                (let ((display-key (if prefix-state
                                       (clime-invoke--prefix-display-key key prefix-state)
                                     (clime-invoke--display-key key))))
                  (push (concat
                         (format " %s %s  %s"
                                 (propertize (format "%3s" display-key)
                                             'face 'clime-invoke-option-key)
                                 (clime-invoke--pad-to val-str val-width)
                                 desc)
                         (when param-err
                           (concat "  " (propertize (concat "← " param-err)
                                                    'face 'clime-invoke-invalid))))
                        lines))))))))
    (nreverse lines)))

(defun clime-invoke--render-args (args key-map val-width param-errors dimmed)
  "Render positional ARGS into a list of propertized lines.
KEY-MAP, VAL-WIDTH, PARAM-ERRORS, and DIMMED are passed through
from the orchestrator."
  (let ((lines '()))
    (push (propertize "Arguments" 'face (if dimmed 'clime-invoke-dimmed
                                           'clime-invoke-heading))
          lines)
    (dolist (arg args)
      (let* ((name (clime-arg-name arg))
             (key (car (cl-find-if
                        (lambda (entry)
                          (and (eq (cadr entry) :arg)
                               (eq (clime-arg-name (caddr entry)) name)))
                        key-map)))
             (val (clime-values-value clime-invoke--values name))
             (val-str (if val
                          (propertize (format "%s" val) 'face 'clime-invoke-active)
                        (propertize "(unset)" 'face 'clime-invoke-unset)))
             (desc (clime-invoke--format-desc arg))
             (param-err (cdr (assq name param-errors))))
        (when key
          (push (concat
                 (format " %s %s  %s"
                         (propertize (format "%3s" key)
                                     'face (if dimmed 'clime-invoke-dimmed
                                             'clime-invoke-arg-key))
                         (clime-invoke--pad-to val-str val-width)
                         desc)
                 (when param-err
                   (concat "  " (propertize (concat "← " param-err)
                                            'face 'clime-invoke-invalid))))
                lines))))
    (nreverse lines)))

(defun clime-invoke--render-child-row (entry key-map dimmed)
  "Render child ENTRY (NAME . NODE) as a menu row, or nil if it has no key.
KEY-MAP and DIMMED are passed through from the orchestrator."
  (let* ((name (car entry))
         (child (cdr entry))
         (key (car (cl-find-if
                    (lambda (e)
                      (and (eq (cadr e) :child)
                           (equal (caddr e) name)))
                    key-map)))
         (help (or (clime-node-help child) name))
         (ann (concat
               (if (clime-node-hidden child)
                   (concat " " (propertize "(hidden)"
                                           'face 'clime-invoke-hidden))
                 "")
               (if (clime-node-deprecated child)
                   (concat " " (propertize "(deprecated)"
                                           'face 'warning))
                 ""))))
    (when key
      (format " %s %s%s"
              (propertize (format "%3s" key)
                          'face (if dimmed 'clime-invoke-dimmed
                                  'clime-invoke-command-key))
              help ann))))

(defun clime-invoke--child-category-items (node children)
  "Return help-style (CATEGORY-PATH :command ENTRY nil) items for CHILDREN.
CHILDREN is the (NAME . NODE) alist from `clime-invoke--visible-children'
of NODE.  The category path is CLI help's: the categories of the inline
groups between NODE and the child, then the child's own `:category'."
  (mapcar (lambda (entry)
            (let* ((child (cdr entry))
                   (path (clime-help--category-path (clime-node-parent child)
                                                    node))
                   (own (clime-node-category child)))
              (list (if own (append path (list own)) path)
                    :command entry nil)))
          children))

(defun clime-invoke--render-children (node key-map dimmed)
  "Render child commands of NODE into a list of propertized lines.
Children are grouped under their `:category' headings exactly as CLI help
groups them (`clime-help--partition-items'); uncategorized children fall
under \"Commands\".  Headings are presentation only: keys come from
KEY-MAP, which is built from the ungrouped child order.  KEY-MAP and
DIMMED are passed through from the orchestrator."
  (let* ((children (clime-invoke--visible-children node))
         (heading-face (if dimmed 'clime-invoke-dimmed 'clime-invoke-heading))
         (sections (clime-help--partition-items
                    (clime-invoke--child-category-items node children)))
         (lines '()))
    (dolist (section sections)
      (when lines (push "" lines))
      (push (propertize (if (eq (car section) :commands)
                            "Commands"
                          (car section))
                        'face heading-face)
            lines)
      (dolist (sub (cdr section))
        (let ((sub-key (car sub))
              (entries (nth 3 sub)))
          (when sub-key
            (push "" lines)
            (push (concat "  " (propertize sub-key 'face heading-face)) lines))
          (dolist (entry entries)
            (when-let ((line (clime-invoke--render-child-row
                              entry key-map dimmed)))
              (push (if sub-key (concat "  " line) line) lines))))))
    (nreverse lines)))

(defun clime-invoke--render-actions (node at-root dimmed)
  "Render the actions footer for NODE into a list of propertized lines.
AT-ROOT non-nil means q exits entirely.  DIMMED dims all keys."
  (let ((actions '())
        (act-face (if dimmed 'clime-invoke-dimmed 'clime-invoke-action-key)))
    (push (propertize "Actions" 'face (if dimmed 'clime-invoke-dimmed
                                          'clime-invoke-heading))
          actions)
    (let ((items '()))
      (when (and (clime-node-handler node)
                 (clime-node-surface-eligible-p node 'invoke))
        (push (format "%s %s"
                      (propertize "RET" 'face act-face)
                      "Run")
              items))
      (unless at-root
        (push (format "%s %s"
                      (propertize "DEL" 'face act-face)
                      "Back")
              items))
      (push (format "%s %s"
                    (propertize "ESC" 'face act-face)
                    "Quit")
            items)
      (push (format "%s %s"
                    (propertize "?" 'face act-face)
                    (symbol-name clime-invoke--show-mode))
            items)
      (push (concat " " (string-join (nreverse items) "    ")) actions))
    (nreverse actions)))

(defun clime-invoke--render-to-string (node key-map error-msg
                                            &optional at-root validation-result
                                            prefix-state)
  "Render the menu for NODE with KEY-MAP and ERROR-MSG.
When KEY-MAP is nil, builds one automatically from NODE.
AT-ROOT non-nil means this is the entry-point node (q exits entirely).
VALIDATION-RESULT is the result from `clime-invoke--validate-all'.
PREFIX-STATE is nil, \"-\", or \"=\" when a prefix key is active.
Uses 3-column layout: Key | Value | Desc."
  (unless key-map
    (setq key-map (clime-invoke--build-key-map node)))
  (let* ((param-errors (car validation-result))
         (general-errors (cdr validation-result))
         (dimmed prefix-state)
         (root (let ((n node)) (while (clime-node-parent n) (setq n (clime-node-parent n))) n))
         (own (cl-remove-if (lambda (o)
                              (or (and (clime-option-hidden o)
                                       (not (eq clime-invoke--show-mode 'all)))
                                  (and (eq clime-invoke--show-mode 'clean)
                                       (clime-option-deprecated o))))
                            (clime-node-all-options node)))
         (ancestor (clime-help--collect-ancestor-options node))
         (args (clime-node-args node))
         (val-width (clime-invoke--compute-value-width (append own ancestor) args root))
         (grouped (append
                   (when own (list (cons nil own)))
                   (when ancestor (list (cons "Global Options" ancestor)))))
         (sections '()))
    ;; Header
    (let ((header (clime-invoke--format-header node)))
      (unless (string-empty-p header)
        (push (list header) sections)))
    ;; Errors
    (let ((all-errors (append (when error-msg (list error-msg))
                              general-errors)))
      (when all-errors
        (push (list (propertize (string-join all-errors "; ")
                                'face 'clime-invoke-error))
              sections)))
    ;; Options
    (when grouped
      (push (clime-invoke--render-options grouped key-map val-width root
                                          param-errors prefix-state)
            sections))
    ;; Args
    (when args
      (push (clime-invoke--render-args args key-map val-width param-errors dimmed)
            sections))
    ;; Children
    (when (clime-branch-p node)
      (let ((child-lines (clime-invoke--render-children node key-map dimmed)))
        (when child-lines
          (push child-lines sections))))
    ;; Actions
    (push (clime-invoke--render-actions node at-root dimmed) sections)
    ;; Join sections with blank-line separators
    (mapconcat (lambda (sec) (string-join sec "\n"))
               (nreverse sections) "\n\n")))


(defun clime-invoke--display-key (key)
  "Format KEY for display.
Convert \"- v\" to \"-v\"."
  (if (string-match "\\`- \\(.\\)\\'" key)
      (concat "-" (match-string 1 key))
    key))

(defun clime-invoke--prefix-display-key (key prefix)
  "Format option KEY with PREFIX for display during prefix state.
Extracts the letter from \"- v\" and prepends PREFIX (e.g. \"=v\")."
  (if (string-match "\\`- \\(.\\)\\'" key)
      (concat prefix (match-string 1 key))
    key))

(defun clime-invoke--pad-to (str width)
  "Center STR within WIDTH characters, padding with spaces."
  (let ((len (length str)))
    (if (>= len width)
        str
      (let* ((total-pad (- width len))
             (left-pad (/ total-pad 2))
             (right-pad (- total-pad left-pad)))
        (concat (make-string left-pad ?\s)
                str
                (make-string right-pad ?\s))))))

(defun clime-invoke--render (node key-map error-msg buffer
                                  &optional at-root validation-result
                                  prefix-state)
  "Render menu for NODE into BUFFER.
KEY-MAP is the active key map.  ERROR-MSG is shown inline.
VALIDATION-RESULT is (PARAM-ERRORS . GENERAL-ERRORS) or nil.
PREFIX-STATE is nil, \"-\", or \"=\" when a prefix key is active."
  (with-current-buffer buffer
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (clime-invoke--render-to-string
               node key-map error-msg at-root validation-result
               prefix-state))
      (goto-char (point-min))))
  ;; Fit window to content
  (let ((win (get-buffer-window buffer)))
    (when win
      (fit-window-to-buffer win))))

;;; ─── Option Interaction ─────────────────────────────────────────────

(defun clime-invoke--seed-values (tree params &optional app)
  "Build initial values map from TREE's value-entries and PARAMS plist.
Walks all nodes collecting value-entries (alias :vals with source `app'),
then merges user-provided PARAMS on top, then applies env vars and
defaults via `clime--apply-env' and `clime--apply-defaults'.
APP is the root app (for :env-prefix resolution).
Sets `clime-invoke--values'."
  (let ((values '())
        (all-nodes '())
        (work (list tree)))
    ;; Collect value-entries from all nodes (locked alias vals)
    (while work
      (let ((node (pop work)))
        (push node all-nodes)
        (dolist (entry (clime-node-value-entries node))
          (setq values (clime-values-set values (car entry)
                                         (plist-get (cdr entry) :value)
                                         (plist-get (cdr entry) :source))))
        (when (clime-group-p node)
          (dolist (child-entry (clime-group-children node))
            (push (cdr child-entry) work)))))
    ;; Merge user-provided params on top
    (cl-loop for (k v) on params by #'cddr
             do (setq values (clime-values-set values k v 'user)))
    ;; Apply env vars and defaults (same as parser).  Wrap in
    ;; `clime-dotenv-with-app-env' so :dotenv values feed the env layer.
    (when app
      (clime-dotenv-with-app-env app
        (setq values (clime--apply-env all-nodes values app))))
    (setq values (clime--apply-defaults all-nodes values))
    (setq clime-invoke--values values)))

(defun clime-invoke--param-satisfied-p (param app)
  "Return non-nil if PARAM already has a value from user or environment.
Checks `clime-invoke--values' for a user-sourced value, then falls
back to checking the environment variable (if PARAM is an option
with :env configured under APP).  The env check honors APP's :dotenv."
  (or (eq 'user (clime-values-source clime-invoke--values
                                     (clime-param-name param)))
      (and (clime-option-p param)
           (when-let ((env-name (clime--env-var-for-option param app)))
             (clime-dotenv-with-app-env app
               (getenv env-name))))))

(defun clime-invoke--collect-ask-params (node ask &optional app)
  "Return list of param structs to prompt for based on ASK.
NODE provides the available params.
ASK is t (all required), a list of symbols (specific params), or nil.
APP is the root app (for env var resolution).
Skips params already satisfied by user-provided values or
environment variables."
  (when ask
    (let ((params nil))
      (if (eq ask t)
          ;; Collect all required params: own options (non-locked),
          ;; ancestor options, and args
          (progn
            (dolist (opt (clime-node-all-options node))
              (when (and (clime-param-required opt)
                         (not (clime-option-locked opt)))
                (push opt params)))
            (dolist (opt (clime-help--collect-ancestor-options node))
              (when (clime-param-required opt)
                (push opt params)))
            (dolist (arg (clime-node-args node))
              (when (clime-param-required arg)
                (push arg params))))
        ;; Specific param names: look up each by symbol
        (let ((all-opts (append (clime-node-all-options node)
                                (clime-help--collect-ancestor-options node)))
              (all-args (clime-node-args node)))
          (dolist (name ask)
            (let ((found (or (cl-find name all-opts
                                      :key #'clime-param-name)
                             (cl-find name all-args
                                      :key #'clime-param-name))))
              (when found (push found params))))))
      ;; Filter out params already satisfied (user value or env)
      (setq params (nreverse params))
      (cl-remove-if
       (lambda (p) (clime-invoke--param-satisfied-p p app))
       params))))

(defun clime-invoke--prompt-params (params &optional node buf)
  "Prompt user for each param in PARAMS via minibuffer.
When NODE and BUF are provided, re-renders the menu after each
prompt so the user sees values update live.
Returns t if all prompts completed, nil if user quit."
  (condition-case nil
      (progn
        (dolist (p params)
          (if (clime-option-p p)
              (clime-invoke--handle-option-direct p)
            (clime-invoke--handle-arg p))
          ;; Re-render menu to show updated value
          (when (and node buf (buffer-live-p buf))
            (clime-invoke--render node
                                  (clime-invoke--build-key-map node)
                                  nil buf t nil)))
        t)
    (quit nil)))

(defun clime-invoke--all-required-satisfied-p (node &optional app)
  "Return non-nil if all required params of NODE have values.
Checks own options (non-locked), ancestor options, and args.
APP is the root app (for env var resolution)."
  (let ((satisfied t))
    (dolist (opt (clime-node-all-options node))
      (when (and (clime-param-required opt)
                 (not (clime-option-locked opt))
                 (not (or (clime-values-value
                           clime-invoke--values (clime-param-name opt))
                          (clime-invoke--param-satisfied-p opt app))))
        (setq satisfied nil)))
    (dolist (opt (clime-help--collect-ancestor-options node))
      (when (and (clime-param-required opt)
                 (not (or (clime-values-value
                           clime-invoke--values (clime-param-name opt))
                          (clime-invoke--param-satisfied-p opt app))))
        (setq satisfied nil)))
    (dolist (arg (clime-node-args node))
      (when (and (clime-param-required arg)
                 (not (clime-values-value
                       clime-invoke--values (clime-param-name arg))))
        (setq satisfied nil)))
    satisfied))

(defun clime-invoke--set-param (param value)
  "Set PARAM's value to VALUE with source `user' in the values map."
  (setq clime-invoke--values
        (clime-values-set clime-invoke--values
                          (clime-param-name param) value 'user)))

(defun clime-invoke--clear-param (param)
  "Remove PARAM's entry from the values map (unset)."
  (setq clime-invoke--values
        (assq-delete-all (clime-param-name param)
                         clime-invoke--values)))

(defun clime-invoke--handle-option (option)
  "Handle user interaction for OPTION, updating the values map."
  (let ((current (clime-values-value clime-invoke--values (clime-option-name option))))
    (cond
     ;; Count
     ((clime-option-count option)
      (let ((n (clime-invoke--read-count (or current 0) nil)))
        (if (zerop n)
            (clime-invoke--clear-param option)
          (clime-invoke--set-param option n))))
     ;; Negatable (ternary)
     ((clime-option-negatable option)
      (let* ((pos-flag (cl-find-if (lambda (f) (string-prefix-p "--" f))
                                   (clime-option-flags option)))
             (neg-flag (and pos-flag (concat "--no-" (substring pos-flag 2))))
             (next (clime-invoke--cycle-ternary current pos-flag neg-flag)))
        (if next
            (clime-invoke--set-param option next)
          (clime-invoke--clear-param option))))
     ;; Boolean flag
     ((clime-option-boolean-p option)
      (if current
          (clime-invoke--clear-param option)
        (clime-invoke--set-param option t)))
     ;; Choices
     ((clime--effective-choices option)
      (let* ((choices (clime--effective-choices option))
             (type (clime-option-type option))
             (is-choice (and (consp type) (eq (car type) 'choice)))
             (next (clime-invoke--cycle-choice current choices)))
        (cond
         (next (clime-invoke--set-param option next))
         ;; choice type: prompt for free-form input after exhausting members
         (is-choice
          (let ((val (read-string
                      (format "%s: " (or (clime-option-help option)
                                         (symbol-name (clime-option-name option))))
                      (and current (not (member current choices))
                           (format "%s" current)))))
            (if (string-empty-p val)
                (clime-invoke--clear-param option)
              (clime-invoke--set-param option val))))
         (t (clime-invoke--clear-param option)))))
     ;; Multiple
     ((clime-option-multiple option)
      (let* ((choices (clime--effective-choices option))
             (val (if choices
                      (completing-read "Add value: " choices nil t)
                    (read-string "Add value (empty to clear): "))))
        (if (string-empty-p val)
            (clime-invoke--clear-param option)
          (clime-invoke--set-param option (append (or current '()) (list val))))))
     ;; Plain value
     (t
      (let ((val (read-string (format "%s: " (or (clime-option-help option)
                                                 (symbol-name (clime-option-name option))))
                              (and current (format "%s" current)))))
        (if (string-empty-p val)
            (clime-invoke--clear-param option)
          (clime-invoke--set-param option val)))))))


(defun clime-invoke--handle-arg (arg)
  "Handle user interaction for positional ARG, updating the values map."
  (let* ((name (clime-arg-name arg))
         (current (clime-values-value clime-invoke--values name))
         (choices (clime--effective-choices arg))
         (type (clime-arg-type arg))
         (strict (not (and (consp type) (eq (car type) 'choice))))
         (val (if choices
                  (completing-read
                   (format "%s: " (or (clime-arg-help arg) (symbol-name name)))
                   choices nil strict current)
                (read-string
                 (format "%s: " (or (clime-arg-help arg) (symbol-name name)))
                 current))))
    (if (string-empty-p val)
        (clime-invoke--clear-param arg)
      (clime-invoke--set-param arg val))))

(defun clime-invoke--handle-option-direct (option)
  "Handle direct-input interaction for OPTION, updating the values map.
Unlike cycling, this prompts the user for an explicit value."
  (let* ((name (clime-option-name option))
         (current (clime-values-value clime-invoke--values name)))
    (cond
     ;; Choices: completing-read (strict unless type allows free input)
     ((clime--effective-choices option)
      (let* ((choices (clime--effective-choices option))
             (type (clime-option-type option))
             (strict (not (and (consp type) (eq (car type) 'choice))))
             (val (completing-read
                   (format "%s: " (or (clime-option-help option) (symbol-name name)))
                   choices nil strict (and current (format "%s" current)))))
        (if (string-empty-p val)
            (clime-invoke--clear-param option)
          (clime-invoke--set-param option val))))
     ;; Count: prompt for number
     ((clime-option-count option)
      (let* ((prompt (format "%s (0-5, current %s): "
                             (or (clime-option-help option) (symbol-name name))
                             (or current 0)))
             (input (read-string prompt))
             (n (and (string-match-p "\\`[0-9]+\\'" input)
                     (string-to-number input))))
        (unless (and n (<= 0 n) (<= n 5))
          (error "Invalid count: %s (expected 0-5)" input))
        (if (zerop n)
            (clime-invoke--clear-param option)
          (clime-invoke--set-param option n))))
     ;; Boolean/negatable/plain: delegate to cycling handler
     (t (clime-invoke--handle-option option)))))

;;; ─── Run Handler ────────────────────────────────────────────────────
;;;

(defun clime-invoke--run-handler (app node path)
  "Run NODE's handler using `clime-invoke--values' and return the canonical result.
APP is the root app.  PATH is the command path list.  Delegates to
`clime-run-result-from-values'; the result's body is the captured output."
  (let ((clime--invocation-surface 'invoke))
    (clime-run-result-from-values app node path clime-invoke--values)))

(defun clime-invoke--result-plist (result)
  "Return the programmatic invoke keys derived from canonical RESULT.
RESULT may be nil when no handler ran."
  (list :result result
        :outcome (and result (clime-dispatch-response-outcome result))
        :value (and result (clime-dispatch-response-value result))
        :value-p (and result (clime-dispatch-response-value-p result))
        :error (and result (clime-dispatch-response-error result))))

;;; ─── Output Display ─────────────────────────────────────────────────

(defun clime-invoke--display-output (output &optional exit-code display)
  "Display OUTPUT string in the *clime-output* buffer.
EXIT-CODE is shown in the mode-line.

DISPLAY controls how the output is shown:
  t (default)  — short output (≤3 lines) is shown via `message' only;
                  longer output opens a window via `display-buffer'.
  `message'    — always use `message', never open a window.
  `silent'     — suppress all display (buffer is still populated)."
  (let ((code (or exit-code 0))
        (display (or display t))
        (buf (get-buffer-create "*clime-output*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (if (string-empty-p output)
            (insert (format "Command completed (exit %d)\n" code))
          (insert output))
        (goto-char (point-min)))
      (special-mode)
      (setq-local mode-line-process (format " [exit %s]" code)))
    (unless (eq display 'silent)
      (let ((short (and (not (string-empty-p output))
                        (with-current-buffer buf
                          (<= (count-lines (point-min) (point-max)) 3)))))
        (when (and (eq display t) (not short))
          (display-buffer buf clime-invoke-output-display-action))
        (when (and (not (string-empty-p output))
                   (or short (eq display 'message)))
          (message "%s" (string-trim output)))))))

;;; ─── Event Loop ─────────────────────────────────────────────────────

(defvar clime-invoke-prefix-timeout 5
  "Seconds to wait for second key after a prefix key (- or =).")

(defun clime-invoke--read-prefixed-key (prefix)
  "Read one more key after PREFIX with timeout.
Returns the full key string (e.g. \"- v\") or nil on timeout or quit."
  (let ((ch (read-event (format "%s " prefix) nil clime-invoke-prefix-timeout)))
    (message nil)
    (cond
     ((null ch) nil)
     ((memq ch '(?\C-g 7)) nil)
     (t (concat prefix " " (key-description (vector ch)))))))

(defun clime-invoke--loop (app node path &optional at-root)
  "Run the menu event loop for NODE.
APP is the root app.  PATH is the current command path.
AT-ROOT non-nil means this is the entry-point node.
Returns (LAST-OUTPUT QUIT-ALL LAST-RESULT) where LAST-OUTPUT is
\(EXIT-CODE . STRING) or nil, QUIT-ALL non-nil means ESC was pressed, and
LAST-RESULT is the canonical result behind LAST-OUTPUT, or nil."
  (let ((buf (get-buffer-create clime-invoke--buffer-name))
        (key-map (clime-invoke--build-key-map node))
        (error-msg nil)
        (last-output nil)
        (last-result nil)
        (validation-result nil)
        (quit-all nil)
        (running t))
    (display-buffer buf clime-invoke-display-buffer-action)
    ;; Initial validation
    (setq validation-result (clime-invoke--validate-all node))
    (while running
      (clime-invoke--render node key-map error-msg buf
                            at-root validation-result)
      (let* ((ch (read-key))
             (key (key-description (vector ch)))
             (key (if (member key '("-" "="))
                      (progn
                        ;; Re-render with prefix state visible, show hint in echo area
                        (clime-invoke--render node key-map error-msg buf
                                              at-root validation-result key)
                        (message (if (equal key "-") "- cycle" "= direct"))
                        (let ((ch2 (read-event nil nil clime-invoke-prefix-timeout)))
                          (message nil)
                          (cond
                           ((null ch2) :prefix-cancelled)
                           ((memq ch2 '(?\C-g 7)) :prefix-cancelled)
                           (t (concat key " " (key-description (vector ch2)))))))
                    key)))
        (setq error-msg nil)
        (when (eq key :prefix-cancelled)
          (setq key nil))
        (cond
         ;; Prefix cancelled (timeout or C-g during prefix read)
         ((null key) nil)
         ;; Quit (ESC = quit all, DEL/C-g = back one level)
         ((equal key "ESC")
          (setq running nil quit-all t))
         ((or (equal key "DEL") (equal key "C-g"))
          (setq running nil))
         ;; Visibility toggle
         ((equal key "?")
          (setq clime-invoke--show-mode
                (pcase clime-invoke--show-mode
                  ('normal 'all)
                  ('all 'clean)
                  (_ 'normal)))
          (setq key-map (clime-invoke--build-key-map node)))
         ;; Dispatch from key-map
         (t
          (let ((action (cdr (assoc key key-map))))
            ;; "= X" direct-input: look up corresponding "- X" option
            (when (and (null action) (string-prefix-p "= " key))
              (let* ((opt-key (concat "- " (substring key 2)))
                     (opt-action (cdr (assoc opt-key key-map))))
                (when (and opt-action (eq (car opt-action) :option))
                  (setq action (list :option-direct (cadr opt-action))))))
            (if (null action)
                (setq error-msg (format "Unknown key: %s" key))
              (pcase (car action)
                ((or :option :option-direct :arg)
                 (let ((handler (pcase (car action)
                                  (:option #'clime-invoke--handle-option)
                                  (:option-direct #'clime-invoke--handle-option-direct)
                                  (:arg #'clime-invoke--handle-arg))))
                   (condition-case err
                       (progn
                         (funcall handler (cadr action))
                         (setq validation-result
                               (clime-invoke--validate-all node)))
                     (quit nil)
                     (error
                      (setq error-msg (error-message-string err))))))
                (:child
                 (let* ((child-name (cadr action))
                        (child-node (caddr action))
                        (child-path (append path (list child-name))))
                   (let ((child-result
                          (clime-invoke--loop app child-node child-path)))
                     (setq validation-result
                           (clime-invoke--validate-all node))
                     (when (cadr child-result)
                       ;; Propagate quit-all from child
                       (setq running nil quit-all t))
                     (when-let ((child-output (car child-result)))
                       ;; Propagate: close parent loop too, show output
                       (setq last-output child-output
                             last-result (nth 2 child-result)
                             running nil)))))
                (:run
                 (let* ((result (clime-invoke--run-handler app node path))
                        (exit-code (clime-result-exit-code result))
                        (cmd-output (clime-dispatch-response-body result)))
                   (if (memq (clime-dispatch-response-outcome result)
                             clime-dispatch-success-outcomes)
                       (setq running nil
                             last-output (cons exit-code cmd-output)
                             last-result result)
                     (setq error-msg
                           (format "%s: %s"
                                   (clime-dispatch-response-outcome result)
                                   (or (clime-dispatch-response-error-message result)
                                       (string-trim cmd-output)))))))
                (_
                 (setq error-msg (format "Unknown action: %s" (car action)))))))))))
    ;; Re-display parent after returning from child
    (when (buffer-live-p buf)
      (display-buffer buf clime-invoke-display-buffer-action))
    (list last-output quit-all last-result)))

;;; ─── Public API ─────────────────────────────────────────────────────

;;;###autoload
(cl-defun clime-invoke (app &optional path params &key display ask immediate)
  "Open an interactive menu for clime APP.
APP is a `clime-app' struct, or nil to select from registered apps.
PATH is an optional list of strings naming a node to navigate to.
PARAMS is an optional plist of initial param values.

DISPLAY controls how command output is shown (see
`clime-invoke--display-output' for values).  Default is t.

ASK controls which params to prompt for via minibuffer before
showing the menu.  t means all required params; a list of symbols
means those specific params; nil (default) means no pre-prompting.

IMMEDIATE when non-nil runs the handler directly after the ask
phase if all required params are satisfied, without showing the
menu.  Implies ASK t when ASK is not explicitly provided.  If no
params needed prompting, confirms via `y-or-n-p'.  The symbol
`no-confirm' skips the `y-or-n-p' confirmation and runs the
handler directly.

Return a plist (:params PLIST :exit EXIT :output OUTPUT :result RESULT
:outcome OUTCOME :value VALUE :value-p VALUE-P :error ERROR) where:
  :params  — final parameter values
  :exit    — handler exit code (integer), or nil if user quit
  :output  — handler output (string), or nil if user quit
  :result  — the canonical `clime-dispatch-response', or nil if no handler ran
  :outcome, :value, :value-p, :error — derived from :result; :value-p
             distinguishes an absent value from a nil one"
  (interactive (list nil))
  (clime-invoke--refresh-registry)
  (when app
    (clime-register-app (clime-node-name app) app))
  (unless app
    (let ((keys (clime-invoke--registry-keys)))
      (unless keys
        (user-error "No apps registered; pass an app struct directly"))
      (let ((name (completing-read "App: " keys nil t)))
        (setq app (gethash name clime-invoke--registry)))))
  ;; Run setup hook once
  (let ((setup (clime-app-setup app)))
    (when setup
      (let ((result (clime-parse app '() t)))
        (funcall setup app result)
        (clime-parse-finalize result))))
  ;; Prepare tree: parent refs, alias resolution, deep copy
  (let ((tree (clime--prepare-tree app)))
    (unless (clime-node-surface-eligible-p tree 'invoke)
      (user-error "Application %s is unavailable on invoke"
                  (clime-node-name tree)))
    ;; Build initial values map from tree value-entries and user params
    (let ((clime-invoke--values nil))
      (clime-invoke--seed-values tree params app)
      ;; Navigate to starting node
      (let ((node tree)
            (nav-path '()))
        (when path
          (dolist (step path)
            (let ((match (and (clime-group-p node)
                              (clime-group-find-child-path-on-surface
                               node step 'invoke))))
              (unless match
                (user-error "Command not found: %s" step))
              (unless (eq (plist-get match :status) 'eligible)
                (user-error "Command unavailable on invoke: %s" step))
              (setq node (car (last (plist-get match :path))))
              (push step nav-path)))
          (setq nav-path (nreverse nav-path)))
        ;; Ask phase: prompt for params before showing menu
        (let ((effective-ask (if (and immediate (not ask)) t ask))
              (ask-params nil)
              (ask-completed t)
              (immediate-result nil)
              (ask-buf nil))
          (when effective-ask
            (setq ask-params
                  (clime-invoke--collect-ask-params node effective-ask tree))
            (when ask-params
              ;; Show menu while prompting so user sees current state
              (let ((clime-invoke--show-mode 'normal))
                (setq ask-buf (get-buffer-create clime-invoke--buffer-name))
                (display-buffer ask-buf clime-invoke-display-buffer-action)
                (clime-invoke--render node
                                      (clime-invoke--build-key-map node)
                                      nil ask-buf t nil)
                (setq ask-completed
                      (clime-invoke--prompt-params
                       ask-params node ask-buf)))))
          ;; Immediate mode: run without menu if possible
          (when (and immediate ask-completed (clime-node-handler node)
                     (clime-node-surface-eligible-p node 'invoke))
            (let ((valid (clime-invoke--validate-all node)))
              (when (and (null (car valid)) (null (cdr valid))
                         (clime-invoke--all-required-satisfied-p node tree))
                ;; All valid — run immediately (with y-or-n-p if nothing was asked)
                ;; Show menu so user sees what they're confirming
                (when (and (not (eq immediate 'no-confirm)) (not ask-buf))
                  (setq ask-buf (get-buffer-create clime-invoke--buffer-name))
                  (display-buffer ask-buf clime-invoke-display-buffer-action)
                  (clime-invoke--render node
                                        (clime-invoke--build-key-map node)
                                        nil ask-buf t nil))
                (if (or ask-params
                        (eq immediate 'no-confirm)
                        (y-or-n-p
                         (format "Run %s? "
                                 (string-join
                                  (cons (clime-node-name tree)
                                        (or nav-path
                                            (list (clime-node-name node))))
                                  " "))))
                    (let* ((result
                            (clime-invoke--run-handler
                             tree node (or nav-path '())))
                           (exit (clime-result-exit-code result))
                           (output (clime-dispatch-response-body result)))
                      (setq immediate-result
                            (append (list :params (clime-values-plist
                                                   clime-invoke--values)
                                          :exit exit :output output)
                                    (clime-invoke--result-plist result)))
                      (clime-invoke--display-output output exit display))
                  ;; y-or-n-p declined
                  (setq immediate-result
                        (append (list :params (clime-values-plist
                                               clime-invoke--values)
                                      :exit nil :output nil)
                                (clime-invoke--result-plist nil)))))))
          ;; Clean up ask-phase buffer when not entering the loop
          (when (and ask-buf (or immediate-result (not ask-completed)))
            (when-let ((win (get-buffer-window ask-buf)))
              (delete-window win))
            (when (buffer-live-p ask-buf)
              (kill-buffer ask-buf)))
          (cond
           ;; Immediate mode handled it
           (immediate-result immediate-result)
           ;; Ask phase quit (C-g)
           ((not ask-completed)
            (append (list :params (clime-values-plist clime-invoke--values)
                          :exit nil :output nil)
                    (clime-invoke--result-plist nil)))
           ;; Normal: enter the menu loop
           (t
            (let ((clime-invoke--show-mode 'normal)
                  loop-result)
              (unwind-protect
                  (setq loop-result
                        (clime-invoke--loop
                         tree node (or nav-path '()) t))
                ;; Clean up invoke buffer regardless of how we exit
                (when-let ((buf (get-buffer clime-invoke--buffer-name)))
                  (let ((win (get-buffer-window buf)))
                    (when win (delete-window win)))
                  (kill-buffer buf)))
              ;; Show output after invoke buffer is gone
              (let ((last-output (car loop-result)))
                (when last-output
                  (clime-invoke--display-output
                   (cdr last-output) (car last-output) display))
                (append (list :params (clime-values-plist clime-invoke--values)
                              :exit (and last-output (car last-output))
                              :output (and last-output
                                           (cdr last-output)))
                        (clime-invoke--result-plist (nth 2 loop-result))))))))))))


;;;###autoload
(defun clime-invoke-command (app command-path)
  "Open an interactive menu for a specific command in APP.
COMMAND-PATH is a list of strings naming the path to the command.
Deprecated: use `clime-invoke' with PATH instead."
  (declare (obsolete clime-invoke "0.3.0"))
  (clime-invoke app command-path))

(provide 'clime-invoke)
;;; clime-invoke.el ends here
