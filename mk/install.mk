# Shared owned-prefix installer for Clime applications.
#
# Consumers declare application metadata only.  The lifecycle implementation
# stays in tools/clime-install so no consumer copies staging or publication
# logic into its own Makefile.

APP ?=
ENTRY ?=
FEATURE ?=
ENTRY_FUNCTION ?=
MODULES ?=
LIB_DIRS ?=
RESOURCES ?=
INSTALL_SMOKE ?= --help
INSTALL_PRE_EVAL ?=
INSTALL_ACTIVE_LAUNCHER ?=
PREFIX ?= $(HOME)
BINDIR ?= $(PREFIX)/bin
DATADIR ?= $(PREFIX)/share
ifeq ($(origin CLIME_INSTALL_ROOT), undefined)
CLIME_INSTALL_ROOT := $(abspath $(dir $(lastword $(MAKEFILE_LIST)))/..)
endif
ifeq ($(origin CLIME_INSTALL), undefined)
CLIME_INSTALL := $(CLIME_INSTALL_ROOT)/tools/clime-install
endif
CLIME_INSTALL_SAVED_DEFAULT_GOAL := $(.DEFAULT_GOAL)

.PHONY: install verify-install uninstall clime-install-check

clime-install-check:
	@test -n "$(APP)" || { echo 'clime install: REFUSE missing APP' >&2; exit 2; }
	@test -n "$(ENTRY)" || { echo 'clime install: REFUSE missing ENTRY' >&2; exit 2; }
	@test -n "$(FEATURE)" || { echo 'clime install: REFUSE missing FEATURE' >&2; exit 2; }
	@test -n "$(ENTRY_FUNCTION)" || { echo 'clime install: REFUSE missing ENTRY_FUNCTION' >&2; exit 2; }
	@test -n "$(MODULES)" || { echo 'clime install: REFUSE missing MODULES' >&2; exit 2; }
	@test -x "$(CLIME_INSTALL)" || { echo "clime install: REFUSE missing helper $(CLIME_INSTALL)" >&2; exit 2; }

install: clime-install-check
	@APP='$(APP)' ENTRY='$(ENTRY)' FEATURE='$(FEATURE)' \
		ENTRY_FUNCTION='$(ENTRY_FUNCTION)' MODULES='$(MODULES)' \
		LIB_DIRS='$(LIB_DIRS)' RESOURCES='$(RESOURCES)' \
		INSTALL_SMOKE='$(INSTALL_SMOKE)' PREFIX='$(PREFIX)' \
		BINDIR='$(BINDIR)' DATADIR='$(DATADIR)' EMACS='$(EMACS)' \
		CLIME_INSTALL_ROOT='$(CLIME_INSTALL_ROOT)' \
		'$(CLIME_INSTALL)' install

# The app form is Lisp text, so it reaches the helper only through the
# environment, never through recipe shell text.  Only install exports it:
# verify-install checks the form baked into the installed runtime.
install: export INSTALL_PRE_EVAL := $(INSTALL_PRE_EVAL)
# Literal pathname data, never interpolated into recipe shell source.
install: export INSTALL_ACTIVE_LAUNCHER := $(INSTALL_ACTIVE_LAUNCHER)

verify-install: clime-install-check
	@APP='$(APP)' ENTRY='$(ENTRY)' FEATURE='$(FEATURE)' \
		ENTRY_FUNCTION='$(ENTRY_FUNCTION)' MODULES='$(MODULES)' \
		LIB_DIRS='$(LIB_DIRS)' RESOURCES='$(RESOURCES)' \
		INSTALL_SMOKE='$(INSTALL_SMOKE)' PREFIX='$(PREFIX)' \
		BINDIR='$(BINDIR)' DATADIR='$(DATADIR)' EMACS='$(EMACS)' \
		CLIME_INSTALL_ROOT='$(CLIME_INSTALL_ROOT)' \
		'$(CLIME_INSTALL)' verify

uninstall: clime-install-check
	@APP='$(APP)' PREFIX='$(PREFIX)' BINDIR='$(BINDIR)' DATADIR='$(DATADIR)' \
		'$(CLIME_INSTALL)' uninstall

# This fragment may be included before a consumer declares its first target.
# Restoring an empty saved value makes that later target the default; a
# consumer default selected before the include is preserved unchanged.
.DEFAULT_GOAL := $(CLIME_INSTALL_SAVED_DEFAULT_GOAL)
