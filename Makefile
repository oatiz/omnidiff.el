EMACS ?= emacs
BATCH = $(EMACS) -Q --batch -L .

SRCS = omnidiff-theme.el \
       omnidiff-engine.el \
       omnidiff-syntax.el \
       omnidiff-media.el \
       omnidiff-image.el \
       omnidiff-dual.el \
       omnidiff-inspect.el \
       omnidiff-render.el \
       omnidiff-git.el \
       omnidiff.el \
       omnidiff-container.el \
       omnidiff-magit.el \
       omnidiff-tui.el

.PHONY: all compile test test-src test-magit clean

all: test

compile:
	$(BATCH) --eval "(setq byte-compile-warnings t byte-compile-error-on-warn t)" -f batch-byte-compile $(SRCS)

test: compile
	$(BATCH) -L test -l ert -l omnidiff-test -f ert-run-tests-batch-and-exit

test-src:
	$(BATCH) --eval "(setq load-prefer-newer t)" -L test -l ert -l omnidiff-test -f ert-run-tests-batch-and-exit

test-magit: compile
	$(BATCH) -L test -l package --eval "(progn (package-load-all-descriptors) (package-activate 'magit) (require 'magit))" \
	  -l ert -l omnidiff-magit-test --eval '(ert-run-tests-batch-and-exit "^omnidiff-magit-test/")'

clean:
	rm -f *.elc test/*.elc
