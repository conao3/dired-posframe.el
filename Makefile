## Makefile

all:

REPO_USER    := conao3
PACKAGE_NAME := dired-posframe
REPO_NAME    := dired-posframe.el

EMACS        ?= emacs
POSFRAME_DIR ?=
ELISP_FILES  := $(PACKAGE_NAME).el $(PACKAGE_NAME)-tests.el

##################################################

.PHONY: all help build test lint clean

all: help

help:
	$(info )
	$(info Commands)
	$(info ========)
	$(info   - make          # Show this help)
	$(info   - make build    # Compile Elisp files)
	$(info   - make test     # Compile Elisp files and test $(PACKAGE_NAME))
	$(info   - make lint     # Lint Elisp files)
	$(info )
	$(info Cleaning)
	$(info ========)
	$(info   - make clean    # Clean compiled files)
	$(info )
	$(info Set POSFRAME_DIR to use a local posframe checkout instead of keg.)
	$(info See https://github.com/$(REPO_USER)/$(REPO_NAME)#contribution)
	$(info )

##############################

ifeq ($(strip $(POSFRAME_DIR)),)
RUN_EMACS := keg exec $(EMACS) --batch -L .

build:
	keg build

lint:
	keg lint

clean:
	keg clean
else
RUN_EMACS := $(EMACS) -Q --batch -L "$(POSFRAME_DIR)" -L .

build:
	$(RUN_EMACS) --eval '(setq byte-compile-error-on-warn t)' \
		-f batch-byte-compile $(ELISP_FILES)

lint:
	$(RUN_EMACS) -l checkdoc $(foreach f,$(ELISP_FILES),$(f) -f checkdoc-batch)

clean:
	$(RM) $(ELISP_FILES:.el=.elc)
endif

test: build
	$(RUN_EMACS) -l ./$(PACKAGE_NAME)-tests.el -f ert-run-tests-batch-and-exit
