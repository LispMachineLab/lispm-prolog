EMACS ?= emacs
LISPM_AGENT ?= ../lispm-agent
LISPM_UI ?= ../lispm-ui
LISPM_KIT ?= ../lispm-kit
LISPM_FINDER ?= ../lispm-finder
LISPM_AUTH ?= ../lispm-auth
LISPM_KERNEL ?= ../lispm-kernel
LISPM_ACP ?= ../lispm-acp

ELS = $(addprefix lisp/, \
      lispm-prolog-workspace.el \
      lispm-prolog-runtime.el \
      lispm-prolog-format.el \
      lispm-prolog-tools.el \
      lispm-prolog.el)

UI_LOAD_DIRS = $(shell test -d $(LISPM_UI)/src && find $(LISPM_UI)/src -type d | sed 's/^/-L /')

DEPS = --eval "(progn (require 'package) (setq package-user-dir (expand-file-name \"$(LISPM_AGENT)/.deps\")) (package-initialize))" \
       -L $(LISPM_UI) $(UI_LOAD_DIRS) -L $(LISPM_KIT) -L $(LISPM_FINDER) \
       -L $(LISPM_AUTH) -L $(LISPM_KERNEL)/lisp -L $(LISPM_ACP) \
       -L $(LISPM_AGENT)/lisp -L lisp

.PHONY: all compile test clean

all: compile test

compile:
	$(EMACS) -Q --batch $(DEPS) --eval "(setq byte-compile-error-on-warn t)" \
	  -f batch-byte-compile $(ELS)
	rm -f lisp/*.elc

test:
	$(EMACS) -Q --batch $(DEPS) -L $(LISPM_AGENT)/test -L test \
	  -l test/lispm-prolog-test.el \
	  -f ert-run-tests-batch-and-exit

clean:
	rm -f lisp/*.elc test/*.elc
