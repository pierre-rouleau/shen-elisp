# MAKEFILE FILE: Makefile
#
# Purpose   : Build shen-elisp control.
# Created   : Thursday, December 17 2026.
# Author    : Pierre Rouleau <prouleau001@gmail.com>
# Time-stamp: <2026-12-24 15:06:21 EST, updated by Pierre Rouleau>
# ----------------------------------------------------------------------------
# Description
# -----------
#

# Controls the complete build of the shen-elisp files.  This project must
# generate Emacs Lisp code from the Shen KLambda files.  This is done by the
# logic located in the shen-elisp__install.el file.  That file uses the
# shen-elisp-primitives.el logic.  The shen-elisp-primitives.el is therefore
# compiled first, then shen-elisp__install.el is compiled and then used to
# build the file shen-elisp.el.  The shen-elisp.el is then compiled and the
# remaining files are compiled in order of their dependencies.
#
# The file shen-elisp.el is a generated file.  It could be excluded from the
# list of files committed in the project, but that would mean that every user
# would have to build it using GNU Make.  It may also be a little slow on some
# systems.  Therefore the generated file is committed, simplifying the build
# for most users while allowing the evolution of the project to support later
# versions of Shen by updating the KLambda files.
#
# The Emacs Lisp files are byte compiled.  They are also natively-compiled if
# your Emacs supports native compilation.

# ----------------------------------------------------------------------------
# Dependencies
# ------------
#
# GNU Make, POSIX compliant shell.

# ----------------------------------------------------------------------------
# Code
# ----
#
#
# Portable makefile
.POSIX:

# Allow overriding the Emacs binary at the command line.
EMACS ?= emacs
BATCH = $(EMACS) -Q --batch -L .
WITH_EMACS_NATIVE_COMP := $(shell $(EMACS) --batch --eval '(when \
                                                      (and (fboundp (quote native-comp-available-p)) \
                                                           (native-comp-available-p)) \
                                                        (princ "yes"))' 2>/dev/null)

# -- File List definition
INSTALL_EL := install/shen-elisp__install.el
INSTALL_ELC := $(INSTALL_EL:.el=.elc)

EL_FILES := $(INSTALL_EL) \
            shen-elisp-batch.el \
            shen-elisp-ffi.el \
            shen-elisp.el \
            shen-elisp-overlays.el \
            shen-elisp-primitives.el \
            shen-elisp-repl.el
ELC_FILES := $(EL_FILES:.el=.elc)

RT_EL_FILES = $(filter-out $(INSTALL_EL), $(EL_FILES))
RT_ELC_FILES = $(RT_EL_FILES:.el=.elc)

# The following are Shen S43.9 KLambda files.
# These only contain pure deun definitions (with no load-time side effects)
# therefore the load time does not matter.
#
# What does matter is calling (shen.initialise) (and (stlib.initialise) if you
# include stlib.kl) after all .kl files are loaded.

KL_FILES = \
        KLambda/toplevel.kl \
        KLambda/core.kl \
        KLambda/sys.kl \
        KLambda/dict.kl \
        KLambda/sequent.kl \
        KLambda/yacc.kl \
        KLambda/reader.kl \
        KLambda/prolog.kl \
        KLambda/track.kl \
        KLambda/load.kl \
        KLambda/writer.kl \
        KLambda/macros.kl \
        KLambda/declarations.kl \
        KLambda/t-star.kl \
        KLambda/types.kl \
        KLambda/init.kl \
	KLambda/stlib.kl

# ----------------------------------------------------------------------------
# Rules

# Single .el file byte-compile to .elc rule
.SUFFIXES: .el .elc

# Normally all warnings are considered errors.
# However when a large amount of code change is done (like updating Shen
# version) it's nice to be able to build and see all warnings.  To do that
# use: make INVESTIGATE_ONLY=1

ifdef SEE_WARNINGS
  WARN_FLAGS :=
else
  WARN_FLAGS := --eval '(setq byte-compile-error-on-warn t)'
endif

ifeq ($(WITH_EMACS_NATIVE_COMP), yes)
.el.elc:
	$(BATCH) $(WARN_FLAGS) -f batch-byte-compile   "$<" || { status=$$?; rm -f "$@"; exit $$status; }
	$(BATCH) $(WARN_FLAGS) -f batch-native-compile "$<" || { status=$$?; rm -f "$@"; exit $$status; }
else
.el.elc:
	$(BATCH) $(WARN_FLAGS) -f batch-byte-compile "$<"
endif


# ----------------------------------------------------------------------------
# Targets

.PHONY: all compile install uninstall check-install-dir clean clean-eln test help print-eln-dir

all: compile   ## Default target: byte-compile (and native-compile if supported) all .el files

# ----------------------------------------------------------------------------
# -- Compile
# Byte/native-compile the committed runtime files in strict dependency order
compile: $(ELC_FILES)  ## Byte-compile (and native-compile) all .el files in dependency order

# Explicit dependency chain so make compiles prerequisites before dependents
$(INSTALL_ELC): shen-elisp-primitives.elc

shen-elisp.el: shen-elisp-primitives.elc $(INSTALL_ELC) $(KL_FILES) LICENSE-KLambda.md
	$(BATCH) \
		-l $(INSTALL_ELC) \
		--eval "(let ((*temp-shen-buffer* (find-file-noselect \"shen-elisp.el\"))) \
		          (eval-klambda-files *klambda-files*))"

shen-elisp-batch.elc:      shen-elisp-primitives.elc shen-elisp.elc
shen-elisp-ffi.elc:        shen-elisp-primitives.elc shen-elisp.elc
shen-elisp.elc:            shen-elisp-primitives.elc
shen-elisp-overlays.elc:   shen-elisp-primitives.elc shen-elisp.elc
# shen-elisp-primitives.elc:
shen-elisp-repl.elc:       shen-elisp-primitives.elc shen-elisp.elc shen-elisp-overlays.elc shen-elisp-ffi.elc


detangle: ## Update shen-elisp.org from edits made in the .el files
	$(BATCH) --eval "(require 'ob-tangle)" \
		--eval "(dolist (f '(\"shen-elisp-primitives.el\" \"$(INSTALL_EL)\" \"shen-elisp-overlays.el\" \"shen-elisp-repl.el\")) \
		          (org-babel-detangle f))" \
		--eval "(with-current-buffer (find-file-noselect \"shen-elisp.org\") (save-buffer))"

# ----------------------------------------------------------------------------
# -- Clean
ifeq ($(WITH_EMACS_NATIVE_COMP), yes)
clean-eln:
	@$(EMACS) --batch --eval "\
          (let ((targets (split-string \"$(notdir $(basename $(EL_FILES)))\"))) \
	    (if (and targets \
	             (boundp 'native-comp-eln-load-path) \
	             (boundp 'comp-native-version-dir)) \
	        (let* ((eln-dir (expand-file-name comp-native-version-dir \
	                                          (car native-comp-eln-load-path))) \
	               (regexp (concat \"^\" (regexp-opt targets t) \"-.*[.]eln$$\"))) \
	          (if (file-directory-p eln-dir) \
	              (let ((matches (directory-files eln-dir t regexp))) \
	                (if matches \
	                    (dolist (f matches) \
	                      (princ (format \"Deleting %s\\n\" f)) \
	                      (delete-file f)) \
	                  (princ (format \"No matching .eln files in %s\\n\" eln-dir)))) \
	            (princ (format \"Directory not found: %s\\n\" eln-dir)))) \
	      (princ (format \"Skipped: targets=%S native-comp=%S\\n\" \
	                     targets (boundp 'native-comp-eln-load-path)))))"
else
clean-eln:
	@printf "No eln files to delete. This Emacs does not support native compilation\n"
endif


clean: clean-eln ## Remove all compiled .elc, .eln files and generated shen-elisp.el
	rm -f $(ELC_FILES) test/test-shen-elisp-repl.elc
	rm -f shen-elisp.el

# ----------------------------------------------------------------------------
# -- Test

test/test-shen-elisp-repl.elc: test/test-shen-elisp-repl.el shen-elisp-repl.elc
	$(BATCH) -l shen-elisp-repl.elc $(WARN_FLAGS) -f batch-byte-compile "$<" || { status=$$?; rm -f "$@"; exit $$status; }

test/shen-elisp-io-test.elc: test/shen-elisp-io-test.el shen-elisp.elc
	$(BATCH) -l shen-elisp.elc $(WARN_FLAGS) -f batch-byte-compile "$<" || { status=$$?; rm -f "$@"; exit $$status; }

test/shen-elisp-batch-test.elc: test/shen-elisp-batch-test.el shen-elisp-batch.elc
	$(BATCH) -l shen-elisp-batch.elc $(WARN_FLAGS) -f batch-byte-compile "$<" || { status=$$?; rm -f "$@"; exit $$status; }

test: test/test-shen-elisp-repl.elc test/shen-elisp-io-test.elc test/shen-elisp-batch-test.elc ## Run the ERT tests
	$(BATCH) -l shen-elisp-primitives.el -l test/test-shen-elisp-01.el \
		-l test/test-shen-elisp-repl.elc \
		-l test/shen-elisp-io-test.elc \
		-l test/shen-elisp-batch-test.elc \
		-f ert-run-tests-batch-and-exit

# ----------------------------------------------------------------------------
# -- Shen Conformance Tests
SHEN_VERSION := 43.9
SHEN_REPO := https://github.com/Shen-Language/shen-sources.git
CONFORMANCE_DIR := test/shen-conformance

test/shen-elisp-conformance-test.elc: test/shen-elisp-conformance-test.el shen-elisp.elc shen-elisp-overlays.elc
	$(BATCH) -l shen-elisp.elc -l shen-elisp-overlays.elc $(WARN_FLAGS) -f batch-byte-compile "$<" || { status=$$?; rm -f "$@"; exit $$status; }

get-conformance-test: ## Download the upstream Shen 43.9 conformance test suite
	@if [ ! -f "$(CONFORMANCE_DIR)/runme.shen" ]; then \
		mkdir -p "$(CONFORMANCE_DIR)" && \
		tmp=$$(mktemp -d) && \
		git clone --depth 1 --branch "shen-$(SHEN_VERSION)" "$(SHEN_REPO)" "$$tmp" && \
		cp -R "$$tmp/tests/." "$(CONFORMANCE_DIR)/" && \
		rm -rf "$$tmp"; \
	fi

conformance-test: test/shen-elisp-conformance-test.elc ## Run the local Shen 43.9 conformance suite
	@if [ ! -f "$(CONFORMANCE_DIR)/runme.shen" ]; then \
		echo "Error: $(CONFORMANCE_DIR)/runme.shen not found. Run 'make get-conformance-test' first." >&2; \
		exit 1; \
	fi
	$(BATCH) -l shen-elisp-primitives.el \
		-l test/shen-elisp-conformance-test.elc \
		-f ert-run-tests-batch-and-exit

.PHONY: get-conformance-test conformance-test conformance-test-ci
conformance-test-ci: get-conformance-test ## Fetch and run the Shen 43.9 conformance suite (for CI)
	$(MAKE) conformance-test

# ----------------------------------------------------------------------------
# -- Install/Uninstall
check-install-dir:
	@if [ -z "$(INSTALL_DIR)" ]; then \
		printf "Error: INSTALL_DIR is not set.\n" >&2; \
		printf "Usage: make install INSTALL_DIR=/path/to/install/dir\n" >&2; \
		exit 1; \
	fi

install: check-install-dir $(RT_ELC_FILES) ## Install runtime files (usage: make install INSTALL_DIR=/path/to/dir)
	mkdir -p "$(INSTALL_DIR)"
	cp -f $(RT_EL_FILES) $(RT_ELC_FILES) "$(INSTALL_DIR)/"
	@printf "Installed shen-elisp to %s\n" "$(INSTALL_DIR)"

uninstall: check-install-dir ## Remove installed files (usage: make uninstall INSTALL_DIR=/path/to/dir)
	@for file in $(RT_EL_FILES) $(RT_ELC_FILES); do \
		rm -f "$(INSTALL_DIR)/$$file" || exit $$?; \
	done

# ----------------------------------------------------------------------------
# -- Help
help: ## Display this help message
	@printf "Usage: make [TARGET] [EMACS=/path/to/emacs]\n\n"
	@printf "Detected Emacs: %s (with%s native-comp)\n\n" "$(EMACS)" "$(if $(filter yes,$(WITH_EMACS_NATIVE_COMP)),,out)"
	@printf "Targets:\n"
	@awk 'BEGIN {FS = ":.*## "} /^[a-zA-Z0-9_-]+:.*## / {printf "  %-20s %s\n", $$1, $$2}' $(MAKEFILE_LIST)
	@printf "\nNote:\n"
	@printf "To build all from scratch, use:          make clean && make\n"
	@printf "To build and see all warnings, use:      make clean && make SEE_WARNINGS=1\n"
	@printf "To install inside ~/.emacs.d/utils, use: make install INSTALL_DIR=\$$HOME/.emacs.d/utils\n\n"


ifeq ($(WITH_EMACS_NATIVE_COMP), yes)
help-eln: ## Print location of eln files if Emacs that support native compilation
	@$(EMACS) --batch --eval "\
	  (if (and (featurep 'native-compile) \
	           (boundp 'native-comp-eln-load-path) \
	           (boundp 'comp-native-version-dir)) \
	      (princ (format \"%s\\n\" \
	                     (expand-file-name comp-native-version-dir \
	                                       (car native-comp-eln-load-path)))) \
	    (princ \"Native compilation is not available.\\n\"))"
else
help-eln:
	@printf "This Emacs does not support native compilation.\n"
	@printf "There are no eln files.\n"
endif
# ----------------------------------------------------------------------------
