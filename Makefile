EMACS ?= emacs

BATCH = $(EMACS) --batch -Q -L . -L ./lib/web-server -L ./tests
CLIME_MAKE = $(BATCH) -l clime-make-main.el --

.PHONY: all compile lint test test-all test-full test-futur-leg tests dist bins readme clean clean-elc help submodules

all: compile

# ── Submodules ────────────────────────────────────────────────────
submodules: lib/web-server/web-server.el

lib/web-server/web-server.el:
	@git submodule update --init --recursive

SRCS := $(filter-out clime-make-main.el,$(wildcard *.el))

compile:
	@echo "Compiling clime Elisp files..."
	@$(BATCH) -f batch-byte-compile $(SRCS)

lint:
	@echo "Running lint checks..."
	@$(BATCH) --eval '(require (quote bytecomp))' --eval '(setq byte-compile-error-on-warn t byte-compile-warnings (quote (not docstrings-wide)) byte-compile-docstring-max-column 10000)' -f batch-byte-compile $(SRCS)
	@echo "Byte-compile clean."
	@$(BATCH) --eval '(require (quote checkdoc))' --eval '(setq checkdoc-autofix-flag nil checkdoc--argument-missing-flag nil checkdoc-verb-check-experimental-flag nil)' --eval '(let ((files (directory-files "." t "^clime.*\\.el$$")) (ok t)) (dolist (f files) (with-temp-buffer (insert-file-contents f) (emacs-lisp-mode) (condition-case err (checkdoc-current-buffer) (error (setq ok nil) (message "checkdoc: %s: %s" f (error-message-string err)))))) (unless ok (kill-emacs 1)))'
	@echo "Lint complete."

# Capture caller intent before Makefile defaults.  An explicit selector stays a
# focused one-shot run; the unselected target is the named representative.
SEL_ORIGIN := $(origin SEL)
SELECT_ORIGIN := $(origin SELECT)
SELECTOR_ORIGIN := $(origin SELECTOR)
FOCUSED_SELECTOR_ORIGIN := $(filter command\ line environment environment\ override,$(SEL_ORIGIN) $(SELECT_ORIGIN) $(SELECTOR_ORIGIN))

SEL ?= ^clime-test-
SELECT ?= $(SEL)
SELECTOR ?= $(SELECT)
# VERBOSE=1 to show message output from tests (not swallowed by ERT)
VERBOSE ?=

# Exact default membership; terminal $$ preserves the ERT regexp anchor after
# recursive Make expansion.  `bin/clime-make' is a required part of the
# representative because its named integration tests execute it end-to-end.
REPRESENTATIVE_SELECTOR = ^clime-test-\\(make-option/basic\\|parse/long-option-equals\\|dsl/parse-integration\\|run/success-returns-0\\|invoke/assign-keys-collision\\|contract/policy-is-mandatory-and-closed\\|mcp/initialize-negotiates-tools-only-session\\|telemetry/lifecycle-sink-persists-safe-correlated-pairs\\|spool/process-one-dispatches-and-writes-response\\|skill/render-deterministic\\|integration/\\(init-adds-shebang\\|quickstart-works-end-to-end\\|bundle-basic\\)\\|gates/make-default-and-full-are-pinned\\)$$

tests: test
ifeq ($(strip $(FOCUSED_SELECTOR_ORIGIN)),)
test: bin/clime-make clean-elc submodules
	@test -x bin/clime-make
	@CLIME_TEST_VERBOSE=$(VERBOSE) $(BATCH) -l ./tests/clime-tests-preflight.el \
		--eval '(clime-test-preflight-project)' \
		-l ./tests/clime-tests-runner.el \
		--eval '(clime-run-tests-batch "$(REPRESENTATIVE_SELECTOR)")' \
		< /dev/null
else
test: clean-elc submodules
	@CLIME_TEST_VERBOSE=$(VERBOSE) $(BATCH) -l ./tests/clime-tests-preflight.el \
		--eval '(clime-test-preflight-project)' \
		-l ./tests/clime-tests-runner.el \
		--eval '(clime-run-tests-batch "$(SELECTOR)")' \
		< /dev/null
endif

# Exhaustive target: every registered test is selected, and all executable
# artifacts required by its integration surfaces are built by this command.
test-full: bin/clime-make bin/clime bin/greeter bin/pkm clean-elc submodules
	@env -u SEL -u SELECT -u SELECTOR CLIME_TEST_VERBOSE=$(VERBOSE) $(BATCH) -l ./tests/clime-tests-preflight.el \
		--eval '(clime-test-preflight-project)' \
		-l ./tests/clime-tests-runner.el \
		--eval '(clime-run-tests-batch "^clime-test-")' \
		< /dev/null

# Compatibility spelling for the historical build-then-exhaustive target.
test-all: test-full

# The C10 Futur leg of top-level dispatch on the reviewed
# futur.el.  The test verifies its digest and starts its own fresh Emacs on
# Futur's timer backend; here a missing file fails instead of skipping.  CI
# supplies the file via .github/scripts/provide-futur.sh.
test-futur-leg: clean-elc submodules
	@test -n "$$CLIME_TEST_FUTUR_FILE" && test -f "$$CLIME_TEST_FUTUR_FILE" || \
		{ echo "test-futur-leg: set CLIME_TEST_FUTUR_FILE to the reviewed futur.el" >&2; exit 2; }
	@CLIME_TEST_FUTUR_REQUIRED=1 $(BATCH) -l ./tests/clime-tests-preflight.el \
		--eval '(clime-test-preflight-project)' \
		-l ./tests/clime-tests-runner.el \
		--eval '(clime-run-tests-batch "^clime-test-serve/tl-futur-")' \
		< /dev/null

DIST_DIR ?= dist
DIST_SRCS = clime-settings.el clime-core.el clime-param-type.el clime-parse.el \
	clime-config.el clime-dsl.el clime-help.el clime-output.el \
	clime-dotenv.el clime-run.el clime-dispatch.el \
	clime-contract.el clime-invoke.el clime-serve.el clime-skill.el clime-data.el clime-pipe.el \
	clime-mcp.el clime-telemetry.el clime.el clime-batch-hygiene.el clime-make.el

dist:
	@$(CLIME_MAKE) bundle -o $(DIST_DIR)/clime.el \
		--provide clime --main clime-make-main.el \
		--description "Declarative CLI framework for Emacs Lisp" \
		$(DIST_SRCS)
	@$(CLIME_MAKE) init --standalone --env CLIME_MAIN_APP=clime \
		$(DIST_DIR)/clime.el

# ── Local executables (gitignored) ─────────────────────────────────
BIN_DIR := bin

$(BIN_DIR):
	@mkdir -p $@

# Auto-discover straight.el repos for cloq dependencies
STRAIGHT_DIR ?= $(HOME)/.emacs.d/.local/straight/repos
CLOQ_DEPS_LIST := org-ql s.el dash.el ts.el
CLOQ_LP := $(foreach d,$(CLOQ_DEPS_LIST),-L $(STRAIGHT_DIR)/$(d))

# Bootstrap: build clime-make using batch loader
bin/clime-make: clime-make.el | $(BIN_DIR)
	@$(CLIME_MAKE) quickstart $< -o $@ -L . --standalone --env CLIME_MAIN_APP=clime-make

bin/clime: $(DIST_SRCS) clime-make-main.el | $(BIN_DIR)
	@$(MAKE) --no-print-directory dist
	@cp $(DIST_DIR)/clime.el $@

# Examples use built clime-make as a self-check
bin/greeter: examples/greeter.el bin/clime-make | $(BIN_DIR)
	@./bin/clime-make quickstart $< -o $@ -R .. --standalone

bin/cloq: examples/cloq.el bin/clime-make | $(BIN_DIR)
	@./bin/clime-make quickstart $< -o $@ -R .. --standalone \
		--env CLIME_MAIN_APP=cloq $(CLOQ_LP)

bin/pkm: examples/pkm.el bin/clime-make | $(BIN_DIR)
	@./bin/clime-make quickstart $< -o $@ -R .. --standalone

bins: bin/clime bin/clime-make bin/cloq bin/greeter bin/pkm

clean-elc:
	@rm -f *.elc tests/*.elc

clean: clean-elc
	@echo "Cleaning up all build artifacts..."
	@rm -rf .packages $(DIST_DIR) $(BIN_DIR)
	@echo "Done."

help:
	@echo "clime Makefile targets:"
	@echo "  all       - Default target. Same as 'compile'"
	@echo "  compile   - Byte-compile all Elisp files"
	@echo "  lint      - Byte-compile with warnings + checkdoc"
	@echo "  test      - Run the named representative (SEL= to focus, VERBOSE=1 for messages)"
	@echo "  test-full - Build required executables then run the exhaustive test inventory"
	@echo "  test-all  - Alias for test-full (historical build-then-exhaustive target)"
	@echo "  test-futur-leg - Top-level dispatch Futur leg (CLIME_TEST_FUTUR_FILE=reviewed futur.el)"
	@echo "  tests     - Alias for 'test'"
	@echo "  dist      - Build single-file dist/clime.el bundle"
	@echo "  bins      - Build all local executables in bin/ (gitignored)"
	@echo "              STRAIGHT_DIR= to override straight.el repos path"
	@echo "  bin/clime-make - Build clime-make standalone binary"
	@echo "  bin/clime      - Build bundled clime binary"
	@echo "  bin/greeter    - Build greeter example (emacsclient wrapper)"
	@echo "  bin/cloq       - Build cloq example"
	@echo "  bin/pkm        - Build pkm example"
	@echo "  submodules - Initialize git submodules (lib/web-server)"
	@echo "  install   - Install Clime into PREFIX (default: HOME/.local)"
	@echo "  verify-install - Verify the owned installed Clime runtime"
	@echo "  uninstall - Remove the owned launcher and managed runtime"
	@echo "  clean     - Remove .elc files and build artifacts"
	@echo "  clean-elc - Remove only .elc files"
	@echo "  help      - Show this help message"

# Clime consumes the same installer as its applications.  The CLI lives in
# clime-make.el; the dispatch-on-load main script remains a bundle input only.
APP := clime
ENTRY := clime-make.el
FEATURE := clime-make
ENTRY_FUNCTION := clime-make-main
# DIST_SRCS is explicit.  Spool is also shipped for generated source apps;
# vendored load roots alone do not copy their dependency files.  The resource
# manifest reader is a standalone library that consumers load from an owned
# runtime by its own feature, so it ships here but stays out of the bundle.
MODULES := $(DIST_SRCS) clime-spool.el clime-install-manifest.el \
	lib/web-server/web-server.el lib/web-server/web-server-status-codes.el
LIB_DIRS := lib/web-server
RESOURCES := LICENSE lib/web-server/COPYING
INSTALL_SMOKE := --help
PREFIX ?= $(HOME)/.local
CLIME_INSTALL_ROOT := $(CURDIR)

ifneq ($(wildcard mk/install.mk),)
include mk/install.mk
else
.PHONY: install verify-install uninstall
install verify-install uninstall:
	@echo 'clime install: REFUSE missing mk/install.mk; restore the Clime source checkout' >&2
	@exit 2
endif
