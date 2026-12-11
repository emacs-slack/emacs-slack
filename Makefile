# Makefile for emacs-slack — install deps, byte-compile, reload, run tests.
#
# Variables:
#   EMACS       path to emacs (default: auto-detected)
#   ELPA_DIR   package cache for dependencies (default: ~/.cache/emacs-slack/elpa)
#   JOBS        files compiled at once (default: the number of processors)
#
# Recipes:
#   make install     — fetch missing dependencies into ELPA_DIR
#   make compile     — byte-compile each .el file in its own Emacs
#   make reload      — reload the package into a running Emacs (via emacsclient)
#   make test        — run the ERT suite (source-preferred)
#   make check       — install deps, compile, then test (what the hook runs)
#   make clean       — remove .elc files

EMACS     ?= $(shell command -v emacs 2>/dev/null)
ELPA_DIR  ?= $(if $(XDG_CACHE_HOME),$(XDG_CACHE_HOME),$(HOME)/.cache)/emacs-slack/elpa
EL_FILES  := $(wildcard *.el)
ELC_FILES := $(EL_FILES:.el=.elc)

EMACS_BATCH  = $(EMACS) -Q --batch \
  --eval "(progn \
    (require 'package) \
    (setq load-prefer-newer t \
          package-user-dir \"$(ELPA_DIR)\") \
    (package-initialize) \
    (add-to-list 'load-path default-directory))"

DEPS = websocket request circe alert emojify dash s ts

.PHONY: install compile reload test check clean

install:
	@mkdir -p "$(ELPA_DIR)"
	@echo "Installing dependencies into $(ELPA_DIR)..."
	@$(EMACS) -Q --batch \
	  --eval "(progn \
	    (require 'package) \
	    (setq package-user-dir \"$(ELPA_DIR)\" \
	          package-archives \
	          '((\"gnu\" . \"https://elpa.gnu.org/packages/\") \
	            (\"melpa\" . \"https://melpa.org/packages/\"))) \
	    (package-initialize) \
	    (package-refresh-contents) \
	    (dolist (pkg '(websocket request circe alert emojify dash s ts)) \
	      (unless (package-installed-p pkg) \
	        (message \"Installing %s...\" pkg) \
	        (package-install pkg))))"
	@echo "Dependencies installed."

# Each file compiles in a batch Emacs of its own, as native compilation
# compiles it.  In one Emacs compiling them all, a file that lacks a
# require or a declare-function compiles clean when a file compiled
# before it loaded what it uses.  JOBS of them run at once.
JOBS ?= $(shell getconf _NPROCESSORS_ONLN 2>/dev/null || echo 4)

compile:
	@printf '%s\n' $(EL_FILES) | xargs -P $(JOBS) -n 1 $(EMACS_BATCH) -f batch-byte-compile

reload:
	@emacsclient -e "(progn \
	  (let ((default-directory \"$(CURDIR)\")) \
	    (load-file \"slack.el\") \
	    (message \"emacs-slack reloaded\")))" 2>/dev/null \
	  || echo "No running Emacs server; skipping reload."

test:
	@$(EMACS_BATCH) -l ./test/run-test.el

check: install compile test

clean:
	rm -f $(ELC_FILES)
