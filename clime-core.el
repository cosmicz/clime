;;; clime-core.el --- Command tree data model for clime  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cosmin Octavian

;; Author: Cosmin Octavian <cosmicz@protonmail.com>

;; SPDX-License-Identifier: MIT
;; This file is not part of GNU Emacs.

;;; Commentary:

;; Core data structures for the CLI command tree: options, arguments,
;; commands, groups, and the app root.  Provides constructors with
;; validation, predicates, and tree-query functions.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(declare-function json-encode "json")
(declare-function clime-resolve-type "clime-param-type")

;;; ─── Param (abstract base) ──────────────────────────────────────────────

(cl-defstruct (clime-param (:constructor nil)
                            (:copier nil))
  "Abstract base for anything that produces a value in params/ctx."
  (name nil :type symbol :documentation "Canonical param name.")
  (help nil :type (or string null) :documentation "One-line help text.")
  (required nil :type boolean)
  (default nil :documentation "Default value, or a function for lazy defaults.")
  (key nil :type (or character string null) :documentation "Preferred invoke menu key (single char)."))

;;; ─── Option ─────────────────────────────────────────────────────────────

(cl-defstruct (clime-option (:include clime-param)
                            (:constructor clime-option--create)
                            (:copier nil))
  "A CLI option (flag) specification."
  (flags nil :type list :documentation "List of flag strings, e.g. (\"--verbose\" \"-v\").")
  (type 'string :type (or symbol list) :documentation "Type spec: symbol (`string', `integer', `number') or list (`(integer :min 1 :max 100)').")
  (nargs nil :type (or integer null) :documentation "Arg count: nil=1, 0=boolean, N=fixed.")
  (env nil :type (or string boolean null) :documentation "Env var name: string suffix (prefixed by app :env-prefix), t for auto-derive, or nil.")
  (count nil :type boolean :documentation "If non-nil, flag is a counter (-vvv = 3).")
  (multiple nil :type boolean :documentation "If non-nil, repeated flags collect into a list.  Also accepts space-separated values (--opt a b c) where unambiguous: at a node with no positional args and no subcommands.")
  (choices nil :documentation "Allowed values, or a function returning them (resolved at parse time).")
  (coerce nil :type list :documentation "List of transform functions applied after type coercion (in order).  Errors are wrapped as `clime-usage-error'.")
  (conform nil :type list :documentation "List of pass-2 conformer functions; each receives value (and optionally param), returns conformed value or signals error.")
  (separator nil :type (or string null) :documentation "Split each value by this string; implies :multiple t.")
  (category nil :type (or string null) :documentation "Help display category label.")
  (hidden nil :type boolean :documentation "If non-nil, omit from help.")
  (deprecated nil :documentation "Deprecation notice: string (migration hint) or t (generic warning).")
  (negatable nil :type boolean :documentation "If non-nil, auto-generate --no-X variant. Implies boolean (nargs 0).")
  (requires nil :type list :documentation "List of option name symbols that must also be set when this option is used.")
  (locked nil :type boolean :documentation "When non-nil, option is locked (from alias :vals).  Locked options are hidden from CLI/help and rendered as read-only in invoke."))

(defun clime-make-option (&rest args)
  "Create a `clime-option' with validation.
Required keyword args: :name (symbol), :flags (non-empty list of strings).
ARGS is a plist of slot values."
  (let ((name (plist-get args :name))
        (flags (plist-get args :flags)))
    (unless name
      (error "clime-make-option: :name is required"))
    (unless (and flags (listp flags) (> (length flags) 0))
      (error "clime-make-option: :flags must be a non-empty list of strings"))
    (when (plist-get args :negatable)
      (let ((nargs (plist-get args :nargs)))
        (when (and nargs (> nargs 0))
          (error "clime-make-option: :negatable is incompatible with :nargs %d" nargs)))
      (when (plist-get args :count)
        (error "clime-make-option: :negatable is incompatible with :count")))
    (clime--check-required-default "Option" args)
    (setq args (clime--normalize-fn-lists args))
    (apply #'clime-option--create args)))

(defun clime--normalize-fn-lists (args)
  "Normalize :conform and :coerce in ARGS plist to lists.
A bare function is wrapped in a one-element list."
  (dolist (key '(:conform :coerce))
    (let ((val (plist-get args key)))
      (when val
        (setq args (plist-put args key (clime--ensure-list val))))))
  args)

(defun clime--check-required-default (kind args)
  "Warn if ARGS plist has both :required and :default.
KIND is a string like \"Option\" or \"Arg\" for the warning message."
  (when (and (plist-get args :required) (plist-get args :default))
    (display-warning 'clime
      (format "%s `%s': :required is vacuous when :default is set"
              kind (plist-get args :name)))))

(defun clime--conform-call (cfn val param)
  "Call conform function CFN with VAL and optionally PARAM.
If CFN accepts exactly 1 argument, call (CFN VAL).
Otherwise call (CFN VAL PARAM)."
  (let ((max-args (cdr (func-arity cfn))))
    (if (and (numberp max-args) (= max-args 1))
        (funcall cfn val)
      (funcall cfn val param))))

(defun clime--ensure-list (val)
  "Return VAL as a list.  If VAL is a function, wrap it."
  (cond ((null val) nil)
        ((and (listp val) (not (functionp val))) val)
        (t (list val))))

(defun clime--merge-template (template &rest overrides)
  "Merge option TEMPLATE plist with OVERRIDES plist.
OVERRIDES take precedence over TEMPLATE values.  For :conform and
:coerce, when both template and override provide a value, they are
concatenated (template fns first, override fns after)."
  (let ((result (copy-sequence template)))
    (cl-loop for (key val) on overrides by #'cddr
             do (setq result (plist-put result key val)))
    ;; Concatenate :conform lists when both sides provide one
    (let ((tmpl-conform (plist-get template :conform))
          (over-conform (plist-get overrides :conform)))
      (when (and tmpl-conform over-conform)
        (setq result
              (plist-put result :conform
                         (append (clime--ensure-list tmpl-conform)
                                 (clime--ensure-list over-conform))))))
    ;; Concatenate :coerce lists when both sides provide one
    (let ((tmpl-coerce (plist-get template :coerce))
          (over-coerce (plist-get overrides :coerce)))
      (when (and tmpl-coerce over-coerce)
        (setq result
              (plist-put result :coerce
                         (append (clime--ensure-list tmpl-coerce)
                                 (clime--ensure-list over-coerce))))))
    result))

(defun clime-option-boolean-p (option)
  "Return non-nil if OPTION is a boolean/count flag (consumes no value)."
  (or (clime-option-count option)
      (clime-option-negatable option)
      (eq (clime-option-type option) 'boolean)
      (eql (clime-option-nargs option) 0)))

(defun clime-option-negation-flags (option)
  "Return the --no-X spellings the parser accepts for OPTION, or nil.
Only negatable options have them: one per long flag --X, except a flag
that already starts with --no- (the parser never accepts --no-no-X).
Mirrors `clime--negated-flag-p', which decides what is typeable."
  (when (clime-option-negatable option)
    (delq nil
          (mapcar (lambda (flag)
                    (when (and (string-prefix-p "--" flag)
                               (> (length flag) 2)
                               (not (string-prefix-p "--no-" flag)))
                      (concat "--no-" (substring flag 2))))
                  (clime-option-flags option)))))

(defun clime--resolve-value (value)
  "Resolve VALUE, calling it if it is a function.
Used for lazy slots like :choices and :default."
  (if (functionp value) (funcall value) value))

(defun clime--type-describe (type)
  "Return resolved :describe for TYPE spec, or nil for plain/nil types.
Returns nil for nil and \"string\" types (no annotation needed)."
  (when type
    (condition-case nil
        (let ((desc (plist-get (clime-resolve-type type) :describe)))
          (unless (equal desc "string") desc))
      (clime-type-error nil))))

(defun clime--type-describe-compact (type)
  "Return a compact :describe for TYPE, collapsing choices branches.
For choice types, member/const branches are collapsed to \"choice\"
and non-choice branches keep their :describe.  Returns nil when fully
redundant (pure member/const) or for nil/string types.
Examples:
  (choice (member ...) (integer :min 1)) → \"choice|integer ≥1\"
  (choice (number :min 0) (const \"off\")) → \"number ≥0|choice\"
  (member \"a\" \"b\") → nil  (pure choices, redundant)
  (integer :min 1) → \"integer ≥1\"  (no change)"
  (if (and type (consp type) (eq (car type) 'choice))
      (let ((has-choices nil)
            (others '()))
        (dolist (spec (cdr type))
          (let ((head (and (consp spec) (car spec))))
            (if (memq head '(member const))
                (setq has-choices t)
              ;; Resolve the sub-type to get its :describe
              (condition-case nil
                  (let ((desc (plist-get (clime-resolve-type spec) :describe)))
                    (when (and desc (not (equal desc "string")))
                      (push desc others)))
                (clime-type-error nil)))))
        (let ((parts (nreverse others)))
          (when has-choices
            (push "choice" parts))
          ;; Pure member/const with no other branches → redundant
          (unless (and (= (length parts) 1) (equal (car parts) "choice"))
            (mapconcat #'identity parts "|"))))
    ;; Non-choice: delegate to standard describe, but suppress
    ;; pure member/const (redundant with choices display)
    (if (and (consp type) (memq (car type) '(member const)))
        nil
      (clime--type-describe type))))

(defun clime--type-describe-redundant-p (type effective-choices)
  "Return non-nil if TYPE :describe is redundant with EFFECTIVE-CHOICES.
True when the type's own :choices match EFFECTIVE-CHOICES and
:describe is just those choices joined with \" | \"."
  (when (and type effective-choices)
    (condition-case nil
        (let* ((resolved (clime-resolve-type type))
               (desc (plist-get resolved :describe))
               (type-choices (plist-get resolved :choices)))
          (and desc type-choices
               (equal type-choices effective-choices)
               (equal desc (mapconcat (lambda (v) (format "%s" v))
                                      type-choices "|"))))
      (clime-type-error nil))))

(defun clime--effective-choices (param)
  "Return effective choices for PARAM (option or arg).
Explicit :choices slot wins.  Falls back to type-provided :choices."
  (or (clime--resolve-value
       (if (clime-option-p param)
           (clime-option-choices param)
         (clime-arg-choices param)))
      (let ((type (if (clime-option-p param)
                      (clime-option-type param)
                    (clime-arg-type param))))
        (condition-case nil
            (plist-get (clime-resolve-type type) :choices)
          (clime-type-error nil)))))

;;; ─── Arg ────────────────────────────────────────────────────────────────

(cl-defstruct (clime-arg (:include clime-param)
                         (:constructor clime-arg--create)
                         (:copier nil))
  "A CLI positional argument specification."
  (type 'string :type (or symbol list) :documentation "Type spec: symbol (`string', `integer', `number') or list (`(integer :min 1 :max 100)').")
  (nargs nil :documentation "Arg count: nil=1, integer N, or :rest.")
  (choices nil :documentation "Allowed values, or a function returning them (resolved at parse time).")
  (coerce nil :type list :documentation "List of transform functions applied after type coercion (in order).  Errors are wrapped as `clime-usage-error'.")
  (conform nil :type list :documentation "List of pass-2 conformer functions; each receives value (and optionally param), returns conformed value or signals error.")
  (deprecated nil :documentation "Deprecation notice: string (migration hint) or t (generic warning)."))

(defun clime-make-arg (&rest args)
  "Create a `clime-arg' with validation.
Required keyword arg: :name (symbol).
ARGS is a plist of slot values.
Defaults :required to t (unlike options which default to nil)."
  (unless (plist-get args :name)
    (error "clime-make-arg: :name is required"))
  ;; Args default to required (unlike options/params)
  (unless (plist-member args :required)
    (setq args (plist-put (cl-copy-list args) :required t)))
  (clime--check-required-default "Arg" args)
  (setq args (clime--normalize-fn-lists args))
  (apply #'clime-arg--create args))

;;; ─── Conform Helpers ────────────────────────────────────────────────────

(defun clime-conform-append (existing fn)
  "Append conformer FN to EXISTING conform slot value.
EXISTING may be nil or a list of functions.
Always returns a list."
  (cond
   ((null existing) (list fn))
   ((functionp existing) (list existing fn))
   (t (append existing (list fn)))))

;;; ─── Values Map API ─────────────────────────────────────────────────────
;;
;; A values map is an alist of (NAME . PLIST) entries.
;; NAME is a symbol (param name).  PLIST has keys:
;;   :value  — the resolved value (absent when no value set)
;;   :source — provenance symbol: user, app, env, default, conform
;;   :error  — error string (optional, present when validation failed)
;;
;; Source precedence (highest first): user > app > env > config > default > conform.
;; `clime-values-merge' respects this ordering.

(defconst clime--source-precedence '(user app env config default conform)
  "Source precedence order, highest first.")

(defconst clime--config-false (make-symbol "clime-config-false")
  "Provider sentinel: config key present with an explicit false/nil value.
Config providers return this (instead of bare nil, which is
indistinguishable from an absent key) so `clime--apply-config-node'
can disable a negatable boolean while leaving unmentioned keys to
their defaults.")

(defun clime-values-get (values name)
  "Return the plist for NAME in VALUES, or nil."
  (cdr (assq name values)))

(defun clime-values-value (values name)
  "Return the resolved value for NAME in VALUES."
  (plist-get (clime-values-get values name) :value))

(defun clime-values-source (values name)
  "Return the source symbol for NAME in VALUES."
  (plist-get (clime-values-get values name) :source))

(defun clime-values-error (values name)
  "Return the error string for NAME in VALUES, or nil."
  (plist-get (clime-values-get values name) :error))

(defun clime-values-set (values name value source)
  "Set NAME to (:value VALUE :source SOURCE) in VALUES, unconditionally.
Returns the updated alist."
  (cons (cons name (list :value value :source source))
        (assq-delete-all name values)))

(defun clime-values-set-error (values name error)
  "Set :error on NAME's entry in VALUES.
If NAME exists, add/replace :error while preserving other keys.
If NAME is absent, create an error-only entry with :error and :source nil.
Returns the updated alist."
  (let ((existing (clime-values-get values name)))
    (if existing
        (cons (cons name (plist-put (copy-sequence existing) :error error))
              (assq-delete-all name values))
      (cons (cons name (list :error error))
            values))))

(defun clime-values-errors (values)
  "Return error entries from VALUES as (NAME . ERROR-STRING)."
  (cl-loop for (name . plist) in values
           when (plist-get plist :error)
           collect (cons name (plist-get plist :error))))

(defun clime-values-merge (values name value source)
  "Merge NAME into VALUES, respecting source precedence.
Insert if NAME is absent.  If present, overwrite only when SOURCE
has strictly higher precedence than the existing entry's source.
Returns the updated alist."
  (let ((existing (assq name values)))
    (if (not existing)
        (cons (cons name (list :value value :source source)) values)
      (let* ((existing-source (plist-get (cdr existing) :source))
             (new-rank (cl-position source clime--source-precedence))
             (old-rank (cl-position existing-source clime--source-precedence)))
        (if (and new-rank old-rank (< new-rank old-rank))
            (cons (cons name (list :value value :source source))
                  (assq-delete-all name values))
          values)))))

(defun clime-values-plist (values)
  "Derive a flat plist (NAME VALUE ...) from VALUES for backward compat.
Skips entries that have :error but no :value."
  (mapcan (lambda (entry)
            (let ((plist (cdr entry)))
              (when (plist-member plist :value)
                (list (car entry) (plist-get plist :value)))))
          values))

;;; ─── Node-Level Conform Checks ──────────────────────────────────────────

(defun clime-check-exclusive (group-name member-names &optional default required)
  "Return a node conformer that enforces at-most-one exclusivity.
GROUP-NAME is a symbol for the derived value key.  MEMBER-NAMES is a list
of param name symbols (e.g. \\='(json csv)).  DEFAULT, when non-nil, is
injected under GROUP-NAME when no member is set.  REQUIRED, when non-nil,
signals an error if no member is set.  The returned callable takes
\(values, node) and returns updated VALUES with the winner's name
injected under GROUP-NAME.

The returned symbol is a named function for debugging convenience."
  (let* ((fn (lambda (values _node)
    (let ((set-names (cl-remove-if-not
                      (lambda (k) (assq k values))
                      member-names)))
      (when (> (length set-names) 1)
        (signal 'clime-usage-error
                (list (format "Options %s are mutually exclusive"
                              (mapconcat (lambda (k) (format "%s" k))
                                         set-names ", "))
                      :params set-names)))
      (cond
       ((= (length set-names) 1)
        (let ((winner (car set-names)))
          (if (clime-values-value values winner)
              ;; Truthy winner: suppress defaults on siblings, set derived key
              (progn
                (dolist (k member-names)
                  (unless (or (eq k winner) (assq k values))
                    (setq values (clime-values-set values k nil 'conform))))
                (clime-values-set values group-name winner 'conform))
            ;; Falsy (e.g. negated flag): explicitly set but not a winner —
            ;; don't suppress siblings or inject derived key
            values)))
       (required
        (signal 'clime-usage-error
                (list (format "One of %s is required"
                              (mapconcat (lambda (k) (format "%s" k))
                                         member-names ", "))
                      :params member-names)))
       (default
        (clime-values-set values group-name default 'conform))
       (t values)))))
         (sym (make-symbol (format "clime-exclusive-%s" group-name))))
    (fset sym fn)
    (put sym 'clime-conform-spec
         (list :kind 'exclusive :group group-name
               :members member-names :required (and required t)))
    sym))

(defun clime-check-paired (group-name member-names &optional required)
  "Return a node conformer that enforces all-or-none with equal cardinality.
GROUP-NAME is a symbol for the zipped value key.  MEMBER-NAMES is a list
of param name symbols (e.g. \\='(skip reason)).  REQUIRED, when non-nil,
signals an error if no members are set.  The returned function takes
\(values, node) and returns updated VALUES with a zipped alist injected
under GROUP-NAME.

The returned symbol is a named function carrying its declarative
`clime-conform-spec', like `clime-check-exclusive'."
  (let* ((fn (lambda (values _node)
               (let* ((set-names (cl-remove-if-not
                                  (lambda (k) (assq k values))
                                  member-names))
                      (any-set (> (length set-names) 0))
                      (all-set (= (length set-names) (length member-names))))
                 ;; Required check
                 (when (and required (not any-set))
                   (signal 'clime-usage-error
                           (list (format "Options %s are required"
                                         (mapconcat (lambda (k) (format "%s" k))
                                                    member-names ", "))
                                 :params member-names)))
                 ;; Partial presence check
                 (when (and any-set (not all-set))
                   (let ((missing (cl-remove-if
                                   (lambda (k) (assq k values))
                                   member-names)))
                     (signal 'clime-usage-error
                             (list (format "%s requires %s"
                                           (car set-names)
                                           (mapconcat (lambda (k) (format "%s" k))
                                                      missing ", "))
                                   :params member-names))))
                 ;; Cardinality check
                 (when all-set
                   (let ((counts (mapcar (lambda (k)
                                           (let ((val (clime-values-value values k)))
                                             (if (listp val) (length val) 0)))
                                         member-names)))
                     (unless (apply #'= counts)
                       (let ((parts (mapcar (lambda (k)
                                              (format "%s (%d)" k
                                                      (let ((val (clime-values-value values k)))
                                                        (if (listp val) (length val) 0))))
                                            member-names)))
                         (signal 'clime-usage-error
                                 (list (format "Paired options must be used the same number of times: %s"
                                               (mapconcat #'identity parts ", "))
                                       :params member-names))))
                     ;; Build zipped alist
                     (let* ((n (car counts))
                            (zipped '()))
                       (dotimes (i n)
                         (let ((row '()))
                           (dolist (k member-names)
                             (let ((vals (clime-values-value values k)))
                               (push (cons k (nth i vals)) row)))
                           (push (nreverse row) zipped)))
                       (setq values (clime-values-set values group-name (nreverse zipped) 'conform)))))
                 values)))
         (sym (make-symbol (format "clime-paired-%s" group-name))))
    (fset sym fn)
    (put sym 'clime-conform-spec
         (list :kind 'paired :group group-name
               :members member-names :required (and required t)))
    sym))

;;; ─── Node (base) ────────────────────────────────────────────────────────

(cl-defstruct (clime-node (:constructor nil)
                          (:copier nil))
  "Abstract base for CLI tree nodes (commands, groups, apps)."
  (name nil :type string :documentation "Node name as typed by user.")
  (aliases nil :type list :documentation "Alternative names for this node.")
  (key nil :type (or character string null) :documentation "Preferred invoke menu key (single char).")
  (help nil :type (or string null) :documentation "One-line description.")
  (options nil :type list :documentation "List of `clime-option' structs.")
  (args nil :type list :documentation "Ordered list of `clime-arg' structs.")
  (parent nil :documentation "Parent node ref, or nil for root.")
  (hidden nil :type boolean :documentation "If non-nil, omit from help.")
  (category nil :type (or string null) :documentation "Help display category label.")
  (inline nil :type boolean :documentation "If non-nil, promote children to parent level for dispatch and help.")
  (handler nil :type (or function null) :documentation "Handler function, called with context.")
  (epilog nil :type (or string null) :documentation "Free-form text appended after auto-generated help.")
  (examples nil :type list :documentation "List of example invocations for help output.
Each element is (INVOCATION . DESCRIPTION), (INVOCATION), or a bare INVOCATION string.")
  (deprecated nil :documentation "Deprecation notice: string (migration hint) or t (generic warning).")
  (help-path nil :type list :documentation "Optional user-facing path for help usage lines.")
  (surfaces nil :type list :documentation "Explicit eligible invocation surfaces, or nil when neutral.")
  (adapter-policies nil :type list :documentation "Opaque adapter policy map keyed by adapter symbol.")
  (value-entries nil :type list :documentation "Alist of (NAME . PLIST) entries.
Declarative values a node contributes to the values map during finalize.
Each PLIST has :value and :source keys.  Alias vals have source `app'.")
  (conform nil :type (or function list null)
           :documentation "Transform/validate hook (run during finalization).
Single function or list of functions, each: (values, node) → values.
For lists, functions are called in sequence, threading params."))

(defconst clime-surface-symbols '(cli invoke serve mcp)
  "Invocation surfaces accepted by node availability declarations.")

(defconst clime--default-open-surfaces '(cli invoke serve)
  "Established surfaces left open by an omitted availability declaration.")

(defun clime--validate-node-surfaces (args caller)
  "Validate the optional :surfaces declaration in ARGS for CALLER.
A declaration must be a nonempty proper list of distinct symbols from
`clime-surface-symbols'.  An absent declaration is deliberately neutral."
  (when (plist-member args :surfaces)
    (let ((surfaces (plist-get args :surfaces)))
      (unless (and (proper-list-p surfaces) surfaces
                   (cl-every (lambda (surface)
                               (memq surface clime-surface-symbols))
                             surfaces)
                   (= (length surfaces)
                      (length (cl-remove-duplicates surfaces :test #'eq))))
        (error "%s: :surfaces must be a nonempty list of distinct known surfaces"
               caller))))
  args)

;;; ─── Alias ──────────────────────────────────────────────────────────────

(cl-defstruct (clime-alias (:include clime-node)
                           (:constructor clime-alias--create)
                           (:copier nil))
  "Alias reference to another node in the CLI tree.
Lives in `children' before resolution.  During `clime--resolve-aliases',
each alias is replaced with a copy of its target command (or group)."
  (target nil :type list :documentation "Path to target command, e.g. (\"agents\" \"start\").")
  (defaults nil :type list :documentation "Alist of (name . value) to override defaults on copied options.")
  (vals nil :type list :documentation "Alist of (name . value) for locked params, hidden from CLI and help."))

;;; ─── Group ──────────────────────────────────────────────────────────────

(cl-defstruct (clime-group (:include clime-node)
                           (:constructor clime-group--create)
                           (:copier nil))
  "A branch node (subcommand group) in the CLI tree."
  (children nil :type list :documentation "Alist of (name . node) for subcommands/subgroups.")
  (output-formats nil :type list :documentation "List of `clime-output-format' structs declared on this group.
Apps and commands inherit this slot; the app's formats are the root set,
while a group's formats scope to its subtree."))

;; The slot lives on `clime-group' so any branch (app, group, command) may
;; declare output formats.  `cl-defstruct' auto-generates child-prefixed
;; accessors for inherited slots, so `clime-app-output-formats' (and
;; `clime-command-output-formats') keep working without an explicit alias.

;;; ─── Command ────────────────────────────────────────────────────────────

(cl-defstruct (clime-command (:include clime-group)
                             (:constructor clime-command--create)
                             (:copier nil))
  "A leaf command in the CLI tree.
Inherits :children from `clime-group' to host inline conformer groups
\(e.g. from `clime-mutex'/`clime-zip'), but is not a branch node.")

(defun clime-make-command (&rest args)
  "Create a `clime-command' with validation.
Required keyword args: :name (string), :handler (function).
ARGS is a plist of slot values."
  (unless (plist-get args :name)
    (error "clime-make-command: :name is required"))
  (unless (plist-get args :handler)
    (error "clime-make-command: :handler is required"))
  (clime--validate-node-surfaces args "clime-make-command")
  (apply #'clime-command--create args))

(defun clime--prepare-tree (app)
  "Return a deep copy of APP ready for parsing or invoke.
Set parent refs, resolve aliases (idempotent), then deep-copy.
Mutations on the returned tree do not affect APP."
  (clime--set-parent-refs app)
  (clime--resolve-aliases app)
  (clime--deep-copy-tree app))

(defun clime--deep-copy-tree (node)
  "Return a deep copy of NODE and its descendants.
Options, args, and child nodes are copied; parent refs are fixed up.
Shared immutable data (handlers, help strings, functions) is not copied."
  (let ((copy (copy-sequence node)))
    ;; Copy options list and each option struct
    (when (clime-node-options copy)
      (setf (clime-node-options copy)
            (mapcar #'copy-sequence (clime-node-options copy))))
    ;; Copy args list and each arg struct
    (when (clime-node-args copy)
      (setf (clime-node-args copy)
            (mapcar #'copy-sequence (clime-node-args copy))))
    ;; Recurse into children for groups/commands/apps
    (when (clime-group-p copy)
      (setf (clime-group-children copy)
            (mapcar (lambda (entry)
                      (let ((child-copy (clime--deep-copy-tree (cdr entry))))
                        (setf (clime-node-parent child-copy) copy)
                        (cons (car entry) child-copy)))
                    (clime-group-children copy))))
    copy))

(defun clime--set-direct-parents (node)
  "Set the :parent of each direct child in NODE's children alist to NODE."
  (when (clime-group-p node)
    (dolist (entry (clime-group-children node))
      (setf (clime-node-parent (cdr entry)) node))))

(defun clime--set-parent-refs-1 (node)
  "Recursively set parent refs for children of NODE."
  (when (clime-group-p node)
    (dolist (entry (clime-group-children node))
      (let ((child (cdr entry)))
        (setf (clime-node-parent child) node)
        (clime--set-parent-refs-1 child)))))

(defun clime--set-parent-refs (node)
  "Recursively set parent refs for children of NODE.
Also runs ancestor collision checks after parent refs are established."
  (clime--set-parent-refs-1 node)
  (clime-check-ancestor-collisions node))

;;; ─── Dispatch Port Records ──────────────────────────────────────────────

(defconst clime-dispatch-surfaces '(cli invoke serve mcp)
  "Known invocation surfaces accepted by `clime-make-dispatch-request'.")

(defconst clime-dispatch-adapters '(http pipe spool mcp)
  "Known concrete adapters accepted by `clime-make-dispatch-request'.")

(defconst clime-dispatch-outcomes
  '(completed partial help version no-handler
    usage-error not-found rejected runtime-error indeterminate)
  "Canonical command outcomes accepted by `clime-make-dispatch-response'.
Terminal invocation-event phases use exactly this vocabulary.")

(defconst clime-dispatch-success-outcomes '(completed help version no-handler)
  "Outcomes that carry no error.  All other outcomes are failure classes.")

(defconst clime-dispatch--forbidden-metadata-keys
  '(:raw-request :raw-body :raw-socket :raw-process :socket :process)
  "Metadata keys that must not cross the dispatch port.")

(defconst clime-dispatch--data-hash-tests '(eq eql equal)
  "Hash-table tests allowed in wire data.
A custom `define-hash-table-test' registers callbacks that run on
`gethash', so a table using one is not inert data.")

(defun clime-dispatch--wire-data-violation (value)
  "Return why VALUE is not plain wire data, or nil when it is.
Wire data is a tree of conses, plain vectors and hash-tables (with a
test in `clime-dispatch--data-hash-tests') whose leaves are numbers,
strings without text properties, non-callable symbols and bool-vectors.
Everything else is rejected: callables, records (`read' can forge any
struct, including clime's own), char-tables, propertized strings, live
objects such as buffers and markers, and containers reached twice
\(shared or circular structure), except childless empty plain vectors.
The walk is iterative, so neither list length nor nesting depth is bounded
by `max-lisp-eval-depth'."
  (let ((seen (make-hash-table :test #'eq))
        (stack (list value))
        (reason nil))
    (while (and stack (not reason))
      (let ((item (pop stack)))
        (cond
         ((functionp item) (setq reason "callable value"))
         ((or (numberp item) (symbolp item) (bool-vector-p item)))
         ((stringp item)
          (when (object-intervals item)
            (setq reason "propertized string")))
         ((recordp item) (setq reason "record"))
         ((and (vectorp item) (zerop (length item))))
         ((or (consp item) (vectorp item) (hash-table-p item))
          (cond
           ((gethash item seen)
            (setq reason "shared or circular structure"))
           ((and (hash-table-p item)
                 (not (memq (hash-table-test item)
                            clime-dispatch--data-hash-tests)))
            (setq reason (format "hash-table with custom test %s"
                                 (hash-table-test item))))
           (t
            (puthash item t seen)
            (cond
             ((consp item)
              (push (cdr item) stack)
              (push (car item) stack))
             ((vectorp item)
              (dotimes (i (length item))
                (push (aref item i) stack)))
             (t
              (maphash (lambda (key val)
                         (push key stack)
                         (push val stack))
                       item))))))
         (t (setq reason (format "non-data object %s" (type-of item)))))))
    reason))

(defun clime-dispatch--check-wire-data (value field)
  "Signal unless VALUE under FIELD is plain wire data; return VALUE.
See `clime-dispatch--wire-data-violation'."
  (when-let* ((reason (clime-dispatch--wire-data-violation value)))
    (if (equal reason "callable value")
        (error "clime-dispatch: %s must not contain callable values" field)
      (error "clime-dispatch: %s must be plain data (%s)" field reason)))
  value)

(defun clime-dispatch--check-plist (value field)
  "Signal unless VALUE is nil or a plist for FIELD."
  (unless (or (null value)
              (and (listp value)
                   (cl-evenp (length value))
                   (cl-loop for (key _val) on value by #'cddr
                            always (keywordp key))))
    (error "clime-dispatch: %s must be a plist" field))
  value)

(defun clime-dispatch--check-metadata (metadata field)
  "Validate sanitized request/response METADATA for FIELD."
  (clime-dispatch--check-plist metadata field)
  (let ((tail metadata))
    (while tail
      (when (memq (car tail) clime-dispatch--forbidden-metadata-keys)
        (error "clime-dispatch: %s contains forbidden key %S"
               field (car tail)))
      (setq tail (cddr tail))))
  (clime-dispatch--check-wire-data metadata field))

(cl-defstruct (clime-dispatch-input (:constructor clime-dispatch-input--create)
                                    (:copier nil))
  "One unmerged named adapter input with source provenance."
  (name nil :type symbol :documentation "Canonical input name.")
  (value nil :documentation "Input value, not yet merged into params.")
  (source nil :type symbol :documentation "Input provenance, e.g. query or json-body.")
  (metadata nil :type list :documentation "Sanitized adapter-owned input metadata."))

(defun clime-dispatch--check-input-fields (caller name source value metadata)
  "Validate one dispatch input's NAME, SOURCE, VALUE and METADATA.
CALLER prefixes error messages.  Shared by `clime-make-dispatch-input'
and `clime-make-dispatch-request', so an input record built without the
input constructor (`record', `read') is held to the same rules."
  (unless (symbolp name)
    (error "%s: :name must be a symbol" caller))
  (unless (symbolp source)
    (error "%s: :source must be a symbol" caller))
  (clime-dispatch--check-wire-data value ":value")
  (when metadata
    (clime-dispatch--check-metadata metadata ":metadata")))

(defun clime-make-dispatch-input (&rest args)
  "Create a validated `clime-dispatch-input' from ARGS."
  (clime-dispatch--check-input-fields
   "clime-make-dispatch-input"
   (plist-get args :name) (plist-get args :source)
   (plist-get args :value) (plist-get args :metadata))
  (apply #'clime-dispatch-input--create args))

(cl-defstruct (clime-dispatch-request (:constructor clime-dispatch-request--create)
                                      (:copier nil))
  "Transport-neutral request envelope produced by concrete adapters."
  (surface nil :type symbol :documentation "Invocation surface, e.g. serve.")
  (adapter nil :type symbol :documentation "Concrete adapter, e.g. http.")
  (path nil :type list :documentation "Normalized command path segments.")
  (format nil :documentation "Requested/default output format, when known.")
  (inputs nil :type list :documentation "Ordered `clime-dispatch-input' records.")
  (metadata nil :type list :documentation "Sanitized request metadata.")
  (auth-context nil :documentation "Optional sanitized authentication context.")
  (correlation-id nil :documentation "Optional adapter/request correlation id.")
  (start-time nil :type (or float null) :documentation "Optional request start time."))

(defun clime-make-dispatch-request (&rest args)
  "Create a validated `clime-dispatch-request' from ARGS."
  (let ((surface (plist-get args :surface))
        (adapter (plist-get args :adapter))
        (path (plist-get args :path))
        (inputs (plist-get args :inputs))
        (metadata (plist-get args :metadata))
        (auth-context (plist-get args :auth-context)))
    (unless (memq surface clime-dispatch-surfaces)
      (error "clime-make-dispatch-request: unknown :surface %S" surface))
    (unless (memq adapter clime-dispatch-adapters)
      (error "clime-make-dispatch-request: unknown :adapter %S" adapter))
    (unless (and (listp path)
                 (cl-every #'stringp path))
      (error "clime-make-dispatch-request: :path must be a list of strings"))
    (unless (or (null inputs)
                (and (listp inputs)
                     (cl-every #'clime-dispatch-input-p inputs)))
      (error "clime-make-dispatch-request: :inputs must be dispatch inputs"))
    ;; `clime-dispatch-input-p' only checks the record tag, which `record'
    ;; and `read' can forge; revalidate every field.
    (dolist (input inputs)
      (clime-dispatch--check-input-fields
       "clime-make-dispatch-request: :inputs"
       (clime-dispatch-input-name input) (clime-dispatch-input-source input)
       (clime-dispatch-input-value input) (clime-dispatch-input-metadata input)))
    (when metadata
      (clime-dispatch--check-metadata metadata ":metadata"))
    (when auth-context
      (clime-dispatch--check-metadata auth-context ":auth-context"))
    (apply #'clime-dispatch-request--create args)))

(cl-defstruct (clime-dispatch-response (:constructor clime-dispatch-response--create)
                                       (:copier nil))
  "The canonical command result.
Every runner returns one; the CLI exit code and the HTTP status are
independent projections of its outcome (`clime-result-exit-code',
`clime-dispatch-response-status').  `error' is the typed-error authority;
`error-type' and `error-message' are read-only mirrors of it."
  (outcome nil :type symbol :documentation "Canonical outcome, a member of `clime-dispatch-outcomes'.")
  (exit-code nil :type (or integer null) :documentation "Optional CLI exit hint reserved for a later contract; not populated or honoured by Clime runners.")
  (body nil :documentation "Rendered body or structured output.")
  (format nil :documentation "Active output format, when known.")
  (content-type nil :type (or string null) :documentation "Rendered content type, when known.")
  (error-type nil :read-only t :documentation "Mirror of the typed error's :type.")
  (error-message nil :read-only t :type (or string null) :documentation "Mirror of the typed error's :message.")
  (metadata nil :type list :documentation "Sanitized response metadata.")
  (adapter-data nil :type list :documentation "Adapter-owned wire response data.")
  (value nil :documentation "Semantic payload, meaningful when `value-p' is non-nil.")
  (value-p nil :documentation "Non-nil when a value was supplied, even a nil one.")
  (error nil :read-only t :documentation "Typed error plist (:type :reason :message [:details]) or nil."))

(defun clime-dispatch--check-error (typed-error)
  "Validate TYPED-ERROR and return it with :reason defaulted."
  (clime-dispatch--check-plist typed-error ":error")
  (let ((type (plist-get typed-error :type))
        (message (plist-get typed-error :message))
        (reason (plist-get typed-error :reason)))
    (unless (and type (symbolp type))
      (error "clime-make-dispatch-response: :error :type must be a symbol"))
    (unless (stringp message)
      (error "clime-make-dispatch-response: :error :message must be a string"))
    (unless (symbolp reason)
      (error "clime-make-dispatch-response: :error :reason must be a symbol"))
    (when (plist-member typed-error :details)
      (clime-dispatch--check-wire-data (plist-get typed-error :details) ":error :details"))
    (append (list :type type :reason (or reason type) :message message)
            (and (plist-member typed-error :details)
                 (list :details (plist-get typed-error :details))))))

(defun clime-dispatch--normalize-error (args)
  "Return the typed error described by response constructor ARGS, or nil.
Legacy :error-type / :error-message are folded into :error; when both forms
are given they must agree."
  (let ((typed-error (plist-get args :error))
        (type-p (plist-get args :error-type))
        (message-p (plist-get args :error-message)))
    (cond
     (typed-error
      (let ((typed-error (clime-dispatch--check-error typed-error)))
        (when (or (and type-p (not (eq type-p (plist-get typed-error :type))))
                  (and message-p (not (equal message-p (plist-get typed-error :message)))))
          (error "clime-make-dispatch-response: :error-type/:error-message conflict with :error"))
        typed-error))
     ((or type-p message-p)
      (clime-dispatch--check-error
       (list :type (or type-p 'clime-dispatch-error)
             :message (or message-p "")))))))

(defun clime-make-dispatch-response (&rest args)
  "Create a validated `clime-dispatch-response' from ARGS.
ARGS may give the typed error as :error, or with the legacy :error-type and
:error-message keys.  :value-p is derived from the presence of :value.
This constructor is the single validity authority: a success outcome carries
no error, a failure outcome carries a typed error, and partial carries a
value.  The one legacy normalization is an adapter-rendered failure with a
:body and no error, whose body becomes the message of a
`clime-dispatch-error'."
  (unless (memq (plist-get args :outcome) clime-dispatch-outcomes)
    (error "clime-make-dispatch-response: unknown :outcome %S"
           (plist-get args :outcome)))
  (let* ((outcome (plist-get args :outcome))
         (metadata (plist-get args :metadata))
         (adapter-data (plist-get args :adapter-data))
         (value-p (and (plist-member args :value) t))
         (failure (not (memq outcome clime-dispatch-success-outcomes)))
         (typed-error (or (clime-dispatch--normalize-error args)
                          (and failure (stringp (plist-get args :body))
                               (list :type 'clime-dispatch-error
                                     :reason 'clime-dispatch-error
                                     :message (string-trim-right
                                               (plist-get args :body)))))))
    (when (and typed-error (not failure))
      (error "clime-make-dispatch-response: outcome %s cannot carry an error" outcome))
    (when (and failure (not typed-error))
      (error "clime-make-dispatch-response: outcome %s requires a typed :error" outcome))
    (when (and (eq outcome 'partial) (not value-p))
      (error "clime-make-dispatch-response: partial outcome requires a :value"))
    (when metadata
      (clime-dispatch--check-metadata metadata ":metadata"))
    (when adapter-data
      (clime-dispatch--check-plist adapter-data ":adapter-data")
      (clime-dispatch--check-wire-data adapter-data ":adapter-data"))
    (let ((fields (cl-loop for (key val) on args by #'cddr
                           unless (memq key '(:error :error-type :error-message :value-p))
                           append (list key val))))
      (apply #'clime-dispatch-response--create
             :error typed-error
             :error-type (plist-get typed-error :type)
             :error-message (plist-get typed-error :message)
             :value-p value-p
             fields))))

;;; ─── Command Result Conditions ──────────────────────────────────────────

(define-error 'clime-command-error "Clime command error")
(define-error 'clime-not-found "Not found" 'clime-command-error)
(define-error 'clime-rejected "Rejected" 'clime-command-error)
(define-error 'clime-indeterminate "Outcome indeterminate" 'clime-command-error)

(defconst clime-result--error-types
  '((usage-error . clime-usage-error)
    (not-found . clime-not-found)
    (rejected . clime-rejected)
    (runtime-error . error)
    (indeterminate . clime-indeterminate)
    (partial . clime-partial))
  "Typed-error :type for each failure outcome built by `clime-result'.
`clime-partial' is a documented type symbol, not a signalable condition.")

(defun clime-result (outcome &rest keys)
  "Return a semantic command result for OUTCOME, for a handler to return.
KEYS may contain :value, and :message with optional :reason and :details for
the typed error.  Failure outcomes require :message; success outcomes forbid
it.  Rendering, format, status and exit code stay runner- and adapter-owned,
so no other keys are accepted."
  (let ((unknown (cl-loop for (key _val) on keys by #'cddr
                          unless (memq key '(:value :reason :message :details))
                          collect key)))
    (when unknown
      (error "clime-result: unsupported keys %S" unknown)))
  (let* ((message (plist-get keys :message))
         (failure (not (memq outcome clime-dispatch-success-outcomes)))
         (typed-error (when (or message (plist-member keys :reason)
                          (plist-member keys :details))
                  (append (list :type (or (cdr (assq outcome clime-result--error-types))
                                          'clime-result-invalid)
                                :reason (plist-get keys :reason)
                                :message message)
                          (and (plist-member keys :details)
                               (list :details (plist-get keys :details)))))))
    (when (and failure (not (stringp message)))
      (error "clime-result: outcome %s requires a :message string" outcome))
    (apply #'clime-make-dispatch-response
           :outcome outcome
           :error typed-error
           (and (plist-member keys :value)
                (list :value (plist-get keys :value))))))

;;; ─── Alias Resolution ───────────────────────────────────────────────────

(defun clime--resolve-alias-1 (alias app visited)
  "Resolve a single ALIAS node against APP root.
VISITED is a list of already-visited node names for cycle detection.
Returns the resolved target command (not an alias)."
  (let ((target-path (clime-alias-target alias)))
    (unless target-path
      (error "clime--resolve-alias-1: alias %s has no target" (clime-node-name alias)))
    (when (member (clime-node-name alias) visited)
      (error "Circular alias chain: %s" (string-join (append visited (list (clime-node-name alias))) " → ")))
    ;; Walk the path from root
    (let ((node app))
      (dolist (step target-path)
        (let ((child (and (clime-group-p node)
                          (clime-group-find-child node step))))
          (unless child
            (error "Alias %s: target path %s not found at step \"%s\""
                   (clime-node-name alias)
                   (mapconcat #'identity target-path " → ")
                   step))
          (setq node child)))
      ;; Must resolve to a command, not a group
      (unless (clime-command-p node)
        (error "Alias %s: target %s is not a command"
               (clime-node-name alias)
               (mapconcat #'identity target-path " → ")))
      ;; If target is itself an alias, resolve transitively
      (if (clime-alias-p node)
          (clime--resolve-alias-1 node app (cons (clime-node-name alias) visited))
        node))))

(defun clime--resolve-aliases (app)
  "Resolve all alias commands in APP's tree.
Walk the tree, find commands with non-nil `alias', resolve them
by copying args, options, and handler from the target.  Idempotent."
  (clime--resolve-aliases-walk app app))

(defun clime--deep-copy-inline-children (children)
  "Deep-copy CHILDREN alist for alias resolution.
Copies inline group structs and their option structs to avoid
mutating the original target command."
  (mapcar (lambda (entry)
            (let ((child (cdr entry)))
              (if (and (clime-group-p child) (clime-node-inline child))
                  (let ((copy (copy-sequence child)))
                    (setf (clime-node-options copy)
                          (mapcar #'copy-sequence (clime-node-options child)))
                    (when (clime-group-children child)
                      (setf (clime-group-children copy)
                            (clime--deep-copy-inline-children
                             (clime-group-children child))))
                    (cons (car entry) copy))
                entry)))
          children))

(defun clime--resolve-aliases-walk (node app)
  "Walk NODE's subtree resolving aliases against APP root.
Alias nodes are replaced in-place in the children alist with
resolved command copies."
  (when (clime-group-p node)
    (dolist (entry (clime-group-children node))
      (let ((child (cdr entry)))
        (cond
         ;; Alias node: resolve and replace
         ((clime-alias-p child)
          (let* ((target (clime--resolve-alias-1 child app nil))
                 (defaults (clime-alias-defaults child))
                 (vals (clime-alias-vals child))
                 ;; Build resolved command with alias's metadata overlay
                 (resolved (clime-command--create
                            :name (clime-node-name child)
                            :handler (clime-node-handler target)
                            :args (clime-node-args target)
                            :options (mapcar #'copy-sequence
                                            (clime-node-options target))
                            :children (clime--deep-copy-inline-children
                                       (clime-group-children target))
                            :help (or (clime-node-help child)
                                      (clime-node-help target))
                            :epilog (or (clime-node-epilog child)
                                        (clime-node-epilog target))
                            :category (clime-node-category child)
                            :hidden (clime-node-hidden child)
                            :aliases (clime-node-aliases child)
                            :adapter-policies (clime-node-adapter-policies target)
                            :deprecated (clime-node-deprecated child))))
            (setf (clime-node-help-path resolved)
                  (copy-sequence (clime-alias-target child)))
            ;; Apply :defaults — patch :default on deep-copied options
            (dolist (dfl defaults)
              (let* ((name (car dfl))
                     (val (cdr dfl))
                     (opt (cl-find-if (lambda (o) (eq (clime-option-name o) name))
                                      (clime-node-all-options resolved))))
                (unless opt
                  (error "Alias %s: :defaults names unknown option `%s'"
                         (clime-node-name child) name))
                (setf (clime-option-default opt) val)))
            ;; Apply :vals — lock options with their values
            (dolist (val-entry vals)
              (let* ((name (car val-entry))
                     (opt (cl-find-if (lambda (o) (eq (clime-option-name o) name))
                                      (clime-node-all-options resolved))))
                (unless opt
                  (error "Alias %s: :vals names unknown option `%s'"
                         (clime-node-name child) name))
                (setf (clime-option-locked opt) t)))
            ;; Store vals for injection during finalize
            (when vals
              (setf (clime-node-value-entries resolved)
                    (mapcar (lambda (e) (cons (car e) (list :value (cdr e) :source 'app)))
                            vals)))
            ;; Replace alias with resolved command in children
            (setcdr entry resolved)
            ;; Set parent ref (set-parent-refs ran before resolution)
            (setf (clime-node-parent resolved) node)))
         ;; Group: recurse
         ((clime-group-p child)
          (clime--resolve-aliases-walk child app)))))))

(defun clime--propagate-group-locks (node)
  "Walk NODE's tree propagating locks through conformer groups.
When an option inside an inline group with a :conform list is locked,
lock all non-locked siblings in that group.  This prevents users from
interacting with siblings that would always violate group constraints."
  (when (clime-group-p node)
    (dolist (entry (clime-group-children node))
      (let ((child (cdr entry)))
        (when (and (clime-group-p child) (clime-node-inline child)
                   (clime-node-conform child))
          ;; Inline conformer group — check for locked members
          (let ((opts (clime-node-options child))
                (has-locked nil))
            (dolist (o opts)
              (when (clime-option-locked o)
                (setq has-locked t)))
            (when has-locked
              (dolist (o opts)
                (unless (clime-option-locked o)
                  (setf (clime-option-locked o) t))))))
        ;; Recurse into all group children
        (when (clime-group-p child)
          (clime--propagate-group-locks child))))))

(defun clime--register-output-formats (args)
  "Register ARGS' :output-formats as options and exclusivity conform.
ARGS is a constructor plist; returns it updated.  Output formats ARE
options, so each is appended to :options (deduped by flags).  When two or
more formats are present, a mutual-exclusivity conform is appended.
Shared by `clime-make-app' and `clime-make-group'."
  (let ((output-formats (plist-get args :output-formats)))
    (when output-formats
      (let* ((existing-options (plist-get args :options))
             (new-opts (cl-remove-if
                        (lambda (fmt)
                          (cl-some (lambda (opt)
                                     (equal (clime-option-flags opt)
                                            (clime-option-flags fmt)))
                                   existing-options))
                        output-formats)))
        (setq args (plist-put args :options
                              (append existing-options new-opts))))
      ;; Auto-exclusivity: 2+ output formats get clime-check-exclusive
      (when (>= (length output-formats) 2)
        (let* ((member-names (mapcar #'clime-option-name output-formats))
               (exclusive-fn (clime-check-exclusive 'clime--output-format member-names)))
          (setq args (plist-put args :conform
                                (clime-conform-append
                                 (plist-get args :conform)
                                 exclusive-fn))))))
    args))

(defun clime-make-group (&rest args)
  "Create a `clime-group' with validation.
Required keyword arg: :name (string).
ARGS is a plist of slot values.  Any :output-formats are registered as
options on the group (see `clime--register-output-formats')."
  (unless (plist-get args :name)
    (error "clime-make-group: :name is required"))
  (clime--validate-node-surfaces args "clime-make-group")
  (setq args (clime--register-output-formats args))
  (let ((group (apply #'clime-group--create args)))
    (clime--set-direct-parents group)
    group))

(defun clime-branch-p (node)
  "Return non-nil if NODE is a branch (group or app, not a command)."
  (and (clime-group-p node)
       (not (clime-command-p node))))

(define-obsolete-function-alias 'clime-group-only-p #'clime-branch-p "0.3.0")

;;; ─── Output Format ──────────────────────────────────────────────────────

(cl-defstruct (clime-output-format (:include clime-option)
                                    (:constructor clime-output-format--create)
                                    (:copier nil))
  "Output format option.  Inherits all `clime-option' slots.
Declares an output mode (e.g. JSON, YAML) as a CLI flag with
per-format finalize and streaming behavior."
  (finalize nil :type (or function null) :documentation "Envelope function: (items retval errors [result]) → data | nil.  Nil selects the default ok/data/error envelope.")
  (streaming nil :type boolean :documentation "When non-nil, `clime-out' emits immediately (no accumulator).")
  (encoder nil :type (or function null) :documentation "Encoder function: data → string.")
  (response-contract nil :documentation "Optional static documentation plist: :summary, :success-example, :failure-example.  Does not change output behavior.")
  (error-handler nil :type (or function null) :documentation "Error handler: (msg) → side effect.  Called by `clime-out-error'."))

(defun clime--default-output-encode (data)
  "Encode DATA as one newline-terminated JSON value."
  (concat (json-encode data) "\n"))

(defun clime-output-validate-response-contract (contract)
  "Validate bounded static response CONTRACT, returning it unchanged.
Nil means unspecified.  Other values must contain exactly three strings:
:summary (512 UTF-8 bytes), :success-example and :failure-example (384
bytes each).  Each field must be one line; examples cannot use backticks."
  (when contract
    (unless (and (proper-list-p contract) (= (length contract) 6))
      (error "Response contract must contain exactly three string fields"))
    (let (seen)
      (cl-loop for (key value) on contract by #'cddr do
               (unless (and (memq key '(:summary :success-example :failure-example))
                            (not (memq key seen)) (stringp value)
                            (not (string-blank-p value))
                            (not (string-match-p "[\n\r\u0085\u2028\u2029]" value))
                            (or (eq key :summary)
                                (not (string-match-p "`" value)))
                            (<= (string-bytes (encode-coding-string value 'utf-8))
                                (if (eq key :summary) 512 384)))
                 (error "Invalid or oversized response contract field: %S" key))
               (push key seen))))
  contract)

(defun clime--default-output-error (msg)
  "Emit MSG through the default immediate JSON error callback.
Streaming formats use this callback directly.  Buffered runner failures
use their canonical result through the default finalizer instead."
  (princ (concat (json-encode `((error . ,msg))) "\n")))

(defun clime-make-output-format (&rest args)
  "Create a `clime-output-format' with defaults.
Sets :nargs 0 (boolean) and :category \"Output\" unless overridden.
Defaults :encoder to JSON encoder and :error-handler to JSON error
emitter when not provided.
ARGS is a plist of slot values."
  (unless (plist-member args :nargs)
    (setq args (plist-put args :nargs 0)))
  (unless (plist-member args :category)
    (setq args (plist-put args :category "Output")))
  (unless (plist-member args :encoder)
    (setq args (plist-put args :encoder #'clime--default-output-encode)))
  (unless (plist-member args :error-handler)
    (setq args (plist-put args :error-handler #'clime--default-output-error)))
  (clime-output-validate-response-contract (plist-get args :response-contract))
  (apply #'clime-output-format--create args))

;;; ─── App ────────────────────────────────────────────────────────────────

(defconst clime-cli-timeout-max-seconds 31536000
  "Largest supported CLI timeout or kill-after duration in seconds.
Larger values can make GNU timeout's setitimer backend warn but continue
without a timer.  Keep declarations and generated launchers within this
shared ceiling instead of depending on host-specific timer saturation.")

(cl-defstruct (clime-app (:include clime-group)
                         (:constructor clime-app--create)
                         (:copier nil))
  "Root application node.  Extends `clime-group' with app-level metadata."
  (version nil :type (or string null) :documentation "Application version string.")
  (env-prefix nil :type (or string null) :documentation "Prefix for auto-derived env var names.")
  (json-mode nil :type boolean :documentation "Whether --json is a built-in root option.  Deprecated: use `clime-output-format'.")
  (argv0 nil :type (or string null) :documentation "Program name for usage output (set from CLIME_ARGV0).")
  (setup nil :type (or function null) :documentation "Hook called after pass-1 parse, before dynamic validation and handler.")
  (config nil :type (or function null) :documentation "Config factory: (app result) → provider or nil.
Called between pass-1 and pass-2, after :setup.  The returned provider
is a function (command-path param-name) → value, used during finalize.")
  (on-invocation nil :type (or function list null) :documentation "Unified invocation hook(s).
Fired once per Emacs invocation across all exit paths — including parse/usage
failures, help, and version requests that occur before a context exists.
Generated-launcher refusals before Emacs starts (invalid --timeout or
missing GNU timeout) are outside this boundary and emit no hook events.
Each function receives a single `clime-invocation-event' struct.  A bare
function is normalized to a one-element list at creation time.  Errors in
hooks are caught and reported via `message', never propagated.  The finalized
event is borrowed read-only state shared by hooks in registration order.")
  (around nil :type (or function null) :documentation "Optional wrapper of one thunk around a CLI run.
`clime-run' calls it once with a thunk that parses, dispatches and delivers
the terminal lifecycle and invocation events, so the wrapper's dynamic
bindings cover all of them and its unwind forms run after the terminal
event and before `clime-run' returns.  The exit code comes from the thunk,
not the wrapper's value.  Calling the thunk a second time, or never, signals
an error; an error the wrapper signals itself propagates.")
  (on-lifecycle nil :type (or function list null) :documentation "Opt-in lifecycle hook(s).
Each hook receives a safe-to-project start event before surface setup or
parsing, followed by a terminal event when this process observes completion.
Unlike `on-invocation', this list deliberately receives the start event.
Launcher refusals before Emacs starts emit no lifecycle events.")
  (dotenv nil :documentation "Dotenv spec: nil, t (load `.env' from CWD),
path string, or list of path strings.  Loaded values populate
`process-environment' during parse/execute so existing :env / :env-prefix
machinery picks them up.  See `clime-dotenv-with-app-env'."))

(defun clime-make-app (&rest args)
  "Create a `clime-app' with validation.
Required keyword arg: :name (string).
When :json-mode is non-nil, a default JSON `clime-output-format' is
synthesized (deprecated; prefer `clime-output-format' DSL form).
Output formats are added to both :output-formats and :options.
ARGS is a plist of slot values."
  (unless (plist-get args :name)
    (error "clime-make-app: :name is required"))
  (clime--validate-node-surfaces args "clime-make-app")
  (let ((output-formats (plist-get args :output-formats))
        (json-mode (plist-get args :json-mode)))
    ;; Error if both :json-mode and an explicit json output-format
    (when (and json-mode
               (cl-some (lambda (fmt) (eq (clime-output-format-name fmt) 'json))
                        output-formats))
      (error "clime-make-app: cannot use both :json-mode and clime-output-format for json"))
    ;; :json-mode t → synthesize default json output-format
    (when (and json-mode
               (not (cl-some (lambda (fmt) (eq (clime-output-format-name fmt) 'json))
                             output-formats)))
      (push (clime-make-output-format :name 'json
                                       :flags '("--json")
                                       :help "Output as JSON")
            output-formats)
      (setq args (plist-put args :output-formats output-formats)))
    ;; Register output-formats as options + auto-exclusivity (shared with groups)
    (setq args (clime--register-output-formats args)))
  ;; Normalize :on-invocation — bare function → one-element list
  (let ((oi (plist-get args :on-invocation)))
    (when (and oi (functionp oi))
      (setq args (plist-put args :on-invocation (list oi)))))
  ;; Normalize :on-lifecycle — bare function → one-element list
  (let ((ol (plist-get args :on-lifecycle)))
    (when (and ol (functionp ol))
      (setq args (plist-put args :on-lifecycle (list ol)))))
  (let ((app (apply #'clime-app--create args)))
    (clime--set-direct-parents app)
    (clime--resolve-aliases app)
    (clime--propagate-group-locks app)
    (clime--validate-tree app)
    app))

;;; ─── Context ────────────────────────────────────────────────────────────

(cl-defstruct (clime-context (:constructor clime-context--create)
                             (:copier nil))
  "Runtime context passed to command handlers."
  (app nil :documentation "The root `clime-app'.")
  (command nil :documentation "The resolved `clime-command'.")
  (path nil :type list :documentation "List of node names from root to command.")
  (params nil :type list :documentation "Plist of parsed param values.")
  (request nil :documentation "Sanitized dispatch request metadata, or nil outside request adapters.")
  (start-time nil :type (or float null) :documentation "Time handler execution started (`float-time')."))

;;; ─── Invocation Event ───────────────────────────────────────────────────

(cl-defstruct (clime-invocation-event (:constructor clime-invocation-event--create)
                                      (:copier nil))
  "A unified invocation lifecycle event.
Passed to terminal `:on-invocation' hooks and opt-in lifecycle hooks.  Start
events intentionally leave context-dependent fields nil; terminal events keep
the established completion-hook shape."
  (app nil :documentation "The root `clime-app'.")
  (invocation-id nil :type (or string null) :documentation "Opaque ID shared by lifecycle start and terminal events.")
  (surface nil :documentation "Entry surface: `cli', `serve', `invoke', or `run-from-values'.")
  (phase nil :documentation "Lifecycle phase: `started' or a terminal outcome.")
  (observer 'self :documentation "Who observed this event: `self' or `parent'.")
  (argv nil :type list :documentation "Raw argv list (cli surface; nil elsewhere).")
  (path nil :type list :documentation "Node-name path from root to command, when known.  For serve `not-found' events, the requested URL segments.")
  (display-path nil :type list :documentation "User-facing path excluding inline groups, when known.")
  (params nil :type list :documentation "Resolved params plist, when a context was built.")
  (provided-params nil :type list :documentation "Direct user-provided params plist, filtered by values-map provenance.")
  (command nil :documentation "Resolved `clime-command' node, when known.")
  (context nil :documentation "The `clime-context', when one was built (nil for pre-context failures).")
  (handler-invoked-p nil :documentation "Non-nil when handler execution began, including signalled-error paths.")
  (execution-duration nil :type (or float null) :documentation "Handler and output execution duration, or nil when no handler ran.")
  (returned-p nil :documentation "Non-nil when the handler returned normally, including a nil return.")
  (return-value nil :documentation "Raw final handler return value before output formatting.")
  (adapter nil :documentation "Dispatch adapter symbol (`http', `pipe', `spool', or `mcp'), or nil.")
  (response-status nil :documentation "Final adapter response status, or nil when no adapter response exists.")
  (exit-code nil :type (or integer null) :documentation "Exit code: 0 success, 1 runtime error, 2 usage error.")
  (error-type nil :documentation "Error signal symbol, when the invocation failed.")
  (error-message nil :type (or string null) :documentation "Error message string, when the invocation failed.")
  (start-time nil :type (or float null) :documentation "Invocation start time (`float-time').")
  (duration nil :type (or float null) :documentation "Whole-invocation duration in seconds (parse → done).")
  (format nil :documentation "Active `clime-output-format', or nil for text mode.")
  (result nil :documentation "The canonical `clime-dispatch-response' for this invocation (borrowed, read-only), when one was produced.")
  (inhibit-host-log nil :documentation "Non-nil when an `:on-invocation' hook withholds this event from the host invocation journal."))

(defun clime-ctx-get (ctx name)
  "Get the value of param NAME from context CTX."
  (plist-get (clime-context-params ctx) name))

(defun clime-param (ctx name &optional default)
  "Get param NAME from CTX, returning DEFAULT if not set.
Unlike `clime-ctx-get', distinguishes between explicitly nil and
absent — returns DEFAULT only when NAME is not in the params plist.
Useful for negatable flags where nil means explicitly disabled."
  (let ((params (clime-context-params ctx)))
    (if (plist-member params name)
        (plist-get params name)
      default)))

(defmacro clime-let (ctx bindings &rest body)
  "Destructure context CTX into BINDINGS and evaluate BODY.
Each element of BINDINGS is either:
  SYMBOL          — binds SYMBOL to (clime-ctx-get CTX \\='SYMBOL)
  (VAR PARAM)     — binds VAR to (clime-ctx-get CTX \\='PARAM)

Example:
  (clime-let ctx (package force (tags tag))
    (message \"%s %s %s\" package force tags))"
  (declare (indent 2))
  (let ((ctx-sym (if (symbolp ctx) ctx (gensym "ctx"))))
    `(let ,(mapcar (lambda (binding)
                     (if (consp binding)
                         `(,(car binding) (clime-ctx-get ,ctx-sym ',(cadr binding)))
                       `(,binding (clime-ctx-get ,ctx-sym ',binding))))
                   bindings)
       ,@body)))

(defun clime-params-plist (ctx &rest names)
  "Return keyword plist from CTX params.
With NAMES, include only those params (omitting nil values);
otherwise include all params as-is."
  (let ((params (clime-context-params ctx))
        (result '()))
    (if names
        (dolist (name names)
          (let ((val (plist-get params name)))
            (when val
              (push (intern (format ":%s" name)) result)
              (push val result))))
      (cl-loop for (key val) on params by #'cddr
               do (push (intern (format ":%s" key)) result)
                  (push val result)))
    (nreverse result)))

;;; ─── Tree Queries ───────────────────────────────────────────────────────

(defun clime-node-all-options (node)
  "Return all options for NODE, including those from inline group children.
Recurses into inline group children to collect promoted options."
  (let ((opts (copy-sequence (clime-node-options node))))
    (when (clime-group-p node)
      (dolist (entry (clime-group-children node))
        (let ((child (cdr entry)))
          (when (and (clime-group-p child) (clime-node-inline child))
            (setq opts (append opts (clime-node-all-options child)))))))
    opts))

(defun clime-node-find-option (node flag)
  "Find the `clime-option' in NODE whose flags contain FLAG string.
Searches NODE's own options, then recurses into inline group children.
Return the option struct, or nil if not found."
  (cl-find-if (lambda (opt)
                (member flag (clime-option-flags opt)))
              (clime-node-all-options node)))

(defun clime-group-find-child (group name)
  "Find a child node in GROUP by NAME or alias.
If not found directly, falls through to the default group's children.
Return the child node, or nil if not found."
  (let ((children (clime-group-children group)))
    (or (cdr (assoc name children))
        (cl-some (lambda (entry)
                   (let ((child (cdr entry)))
                     (when (member name (clime-node-aliases child))
                       child)))
                 children)
        ;; Fall through to default group's children
        (cl-some (lambda (entry)
                   (let ((child (cdr entry)))
                     (when (and (clime-group-p child)
                                (clime-node-inline child))
                       (clime-group-find-child child name))))
                 children))))

(defun clime-group-find-child-path (group name)
  "Find a child node in GROUP by NAME, returning the full descent path.
Like `clime-group-find-child', but returns a list of all nodes traversed
when descending through inline groups.  Returns nil if not found.
For direct children, returns a single-element list.
For inline group lookups, includes the inline group(s) and the leaf."
  (let ((children (clime-group-children group)))
    (or
     ;; Direct match by name
     (let ((entry (assoc name children)))
       (when entry (list (cdr entry))))
     ;; Match by alias
     (cl-some (lambda (entry)
                (let ((child (cdr entry)))
                  (when (member name (clime-node-aliases child))
                    (list child))))
              children)
     ;; Fall through to inline group's children
     (cl-some (lambda (entry)
                (let ((child (cdr entry)))
                  (when (and (clime-group-p child)
                             (clime-node-inline child))
                    (let ((sub-path (clime-group-find-child-path child name)))
                      (when sub-path
                        (cons child sub-path))))))
             children))))

(defun clime-group-find-child-path-on-surface (group name surface)
  "Find NAME below GROUP for SURFACE, preserving denied-match information.
Return nil when NAME has no matching child.  Otherwise return a plist with
:status either `eligible' or `ineligible' and the unfiltered descent :path.
Callers must treat an ineligible match as a failure before positional-arg
fallback so unavailable command spellings cannot reach another handler."
  (when-let ((path (clime-group-find-child-path group name)))
    (list :status (if (cl-every (lambda (node)
                                  (clime-node-surface-eligible-p node surface))
                                path)
                      'eligible
                    'ineligible)
          :path path)))

(defun clime-node-collect (node &rest args)
  "Collect items from NODE's subtree into a flat list.
Each item is (TYPE ITEM ...) where TYPE is :option, :command, or :group.
For :option items, the owning node is included: (:option OPT OWNER-NODE).

Keyword ARGS:
  :recurse-p — predicate on child node; which groups to descend into.
               Default: `clime-node-inline'.
  :match-p   — predicate on (TYPE ITEM); which items to include.
               Default: include all non-hidden.
  :max-depth — integer recursion limit, nil for unlimited."
  (let ((recurse-p (or (plist-get args :recurse-p) #'clime-node-inline))
        (match-p (plist-get args :match-p))
        (max-depth (plist-get args :max-depth)))
    (clime-node-collect--1 node recurse-p match-p max-depth 0)))

(defun clime-node-collect--1 (node recurse-p match-p max-depth depth)
  "Internal recursive collector for `clime-node-collect'.
NODE is the current group, RECURSE-P decides descent, MATCH-P filters
items, MAX-DEPTH limits recursion, and DEPTH tracks recursion level."
  (let ((items '())
        (at-depth-limit (and max-depth (>= depth max-depth))))
    ;; Collect options from this node (with owning node ref)
    (dolist (opt (clime-node-options node))
      (unless (clime-option-hidden opt)
        (when (or (null match-p) (funcall match-p :option opt))
          (push (list :option opt node) items))))
    ;; Walk children
    (when (clime-branch-p node)
      (dolist (entry (clime-group-children node))
        (let ((child (cdr entry)))
          (cond
           ;; Recurse into matching groups (unless at depth limit)
           ((and (not at-depth-limit)
                 (clime-group-p child)
                 (funcall recurse-p child))
            (when (or (null match-p) (funcall match-p :group child))
              (push (list :group child) items))
            (let ((sub (clime-node-collect--1 child recurse-p match-p
                                              max-depth (1+ depth))))
              (setq items (nconc (nreverse items) sub))
              (setq items (nreverse items))))
           ;; Non-inline group or command child
           (t
            (unless (clime-node-hidden child)
              (when (or (null match-p) (funcall match-p :command child))
                (push (list :command child) items))))))))
    (nreverse items)))

(defun clime-node-ancestors (node)
  "Return list of ancestor nodes from NODE's parent to root."
  (let ((parent (clime-node-parent node))
        (ancestors '()))
    (while parent
      (push parent ancestors)
      (setq parent (clime-node-parent parent)))
    (nreverse ancestors)))

(defun clime-node-surface-eligible-p (node surface)
  "Return non-nil when NODE may be discovered or run on SURFACE.
Explicit declarations on NODE's path compose by intersection.  Omitted
declarations retain the established CLI, invoke, and serve surfaces.  For
the default-closed MCP surface, neutral app/group containers pass through
while a command needs an explicit MCP declaration somewhere on its path."
  (unless (memq surface clime-surface-symbols)
    (error "Unknown Clime surface: %S" surface))
  (let* ((path (cons node (clime-node-ancestors node)))
         (declared (delq nil (mapcar #'clime-node-surfaces path)))
         (permitted (cl-every (lambda (surfaces) (memq surface surfaces))
                              declared)))
    (and permitted
         (or (memq surface clime--default-open-surfaces)
             (not (clime-command-p node))
             (cl-some (lambda (surfaces) (memq surface surfaces)) declared)))))

(defun clime-node-all-ancestor-flags (node)
  "Collect all option flags from ancestors of NODE.
Walk the parent chain, collecting each ancestor's option flags into a flat list."
  (cl-mapcan (lambda (ancestor)
               (cl-mapcan (lambda (opt)
                            (copy-sequence (clime-option-flags opt)))
                          (clime-node-options ancestor)))
             (clime-node-ancestors node)))

;;; ─── Tree Validation ────────────────────────────────────────────────────

(defun clime--validate-node-options (node)
  "Check NODE's options for duplicate flags and duplicate names.
Signals `error' on duplicates."
  (let ((flags (make-hash-table :test #'equal))
        (names (make-hash-table :test #'eq))
        (node-name (clime-node-name node)))
    (dolist (opt (clime-node-options node))
      ;; Duplicate option names
      (let ((name (clime-option-name opt)))
        (when (gethash name names)
          (error "Duplicate option name `%s' on node %s" name node-name))
        (puthash name t names))
      ;; Duplicate flags
      (dolist (flag (clime-option-flags opt))
        (when (gethash flag flags)
          (error "Duplicate flag %s on node %s" flag node-name))
        (puthash flag t flags)))))

(defun clime--validate-node-children (node)
  "Check NODE's children for duplicate names."
  (when (clime-group-p node)
    (let ((seen (make-hash-table :test #'equal)))
      (dolist (entry (clime-group-children node))
        (let ((name (car entry)))
          (when (gethash name seen)
            (error "Duplicate child name \"%s\" in group %s"
                   name (clime-node-name node)))
          (puthash name t seen))))))

(defun clime--validate-tree (root)
  "Validate ROOT and all descendants.
Checks per-node duplicates and ancestor flag collisions."
  ;; Reserve only the effective root spelling, including inline promotions.
  ;; Seeding the ancestor flag set would also forbid valid subcommand options.
  (when (and (clime-app-p root) (clime-node-find-option root "--timeout"))
    (error "Root option --timeout is reserved by the generated launcher; use a different root flag or a subcommand option"))
  (clime--validate-tree-1 root nil nil))

(defun clime--validate-tree-1 (node ancestor-flag-owners path)
  "Recursive walker for `clime--validate-tree'.
NODE is the current node.  ANCESTOR-FLAG-OWNERS and PATH track
ancestor collisions."
  (let* ((name (clime-node-name node))
         (path (append (or path '()) (list name))))
    ;; Per-node structural checks
    (clime--validate-node-options node)
    (clime--validate-node-children node)
    ;; Ancestor flag collision check
    (let ((local-flags (cl-mapcan (lambda (opt)
                                    (copy-sequence (clime-option-flags opt)))
                                  (clime-node-options node))))
      (dolist (flag local-flags)
        (let ((collision (assoc flag ancestor-flag-owners)))
          (when collision
            (error "Flag collision: %s in %s collides with ancestor %s"
                   flag (string-join path " ") (cdr collision)))))
      ;; Recurse into children
      (when (clime-branch-p node)
        (let ((merged (append (mapcar (lambda (f) (cons f name)) local-flags)
                              ancestor-flag-owners)))
          (dolist (entry (clime-group-children node))
            (clime--validate-tree-1 (cdr entry) merged path)))))))

;;; ─── Collision Checks ──────────────────────────────────────────────────

(defun clime-check-ancestor-collisions (node &optional ancestor-flag-owners path)
  "Check NODE's option flags for collisions with ancestor flags.
ANCESTOR-FLAG-OWNERS is an alist of (flag . ancestor-name) accumulated
from parent scopes.  PATH is a list of node name strings for error messages.
Signals `error' if a local flag collides with an ancestor flag.
Sibling collisions are allowed."
  (let* ((name (clime-node-name node))
         (path (append (or path '()) (list name)))
         (local-flags (cl-mapcan (lambda (opt)
                                   (copy-sequence (clime-option-flags opt)))
                                 (clime-node-options node))))
    ;; Check each local flag against ancestors
    (dolist (flag local-flags)
      (let ((collision (assoc flag ancestor-flag-owners)))
        (when collision
          (error "Flag collision: %s in %s collides with ancestor %s"
                 flag (string-join path " ") (cdr collision)))))
    ;; Build merged flag owners for children
    (let ((merged (append (mapcar (lambda (f) (cons f name)) local-flags)
                          ancestor-flag-owners)))
      (when (clime-branch-p node)
        (dolist (entry (clime-group-children node))
          (clime-check-ancestor-collisions (cdr entry) merged path))))))

;;; ─── Env var derivation ─────────────────────────────────────────────

(defun clime--env-var-for-option (opt app)
  "Return the env var name for OPT, or nil if none is configured.
:env STRING is a suffix (APP's :env-prefix prepended when present).
:env t opts in to auto-derivation from option name.
When :env is nil, no env var is derived."
  (let ((env (clime-option-env opt))
        (prefix (and (clime-app-p app) (clime-app-env-prefix app))))
    (cond
     ;; Explicit suffix string
     ((stringp env)
      (if prefix (concat prefix "_" env) env))
     ;; Explicit opt-in (t)
     (env
      (let ((derived (upcase (replace-regexp-in-string
                              "-" "_" (symbol-name (clime-option-name opt))))))
        (if prefix (concat prefix "_" derived) derived)))
     (t nil))))

(provide 'clime-core)
;;; clime-core.el ends here
