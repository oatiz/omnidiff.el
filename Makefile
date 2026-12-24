EMACS ?= emacs
BATCH = $(EMACS) -Q --batch -L .

CC ?= cc
UNAME_S := $(shell uname -s)
ifeq ($(UNAME_S),Darwin)
  CORE_EXT = .dylib
  CORE_LDFLAGS = -dynamiclib -framework ImageIO -framework CoreGraphics -framework CoreFoundation -lz
else
  CORE_EXT = .so
  CORE_LDFLAGS = -shared -fPIC -lz
endif
EMACS_MOD_HDR := $(shell $(BATCH) --eval '(let ((cs (list (expand-file-name "../include/emacs-module.h" data-directory) (expand-file-name "../../../include/emacs-module.h" data-directory) "/opt/homebrew/include/emacs-module.h" "/usr/local/include/emacs-module.h" "/usr/include/emacs-module.h"))) (princ (or (seq-find (function file-readable-p) cs) "")))' 2>/dev/null)
CORE_INC := $(firstword $(EMACS_MOD_HDR) $(wildcard /opt/homebrew/include/emacs-module.h /usr/local/include/emacs-module.h /usr/include/emacs-module.h))
CORE_CFLAGS = -std=c11 -O3 -Wall -Wextra -Wno-unused-parameter $(if $(CORE_INC),-I$(patsubst %/,%,$(dir $(CORE_INC))),)

SRCS = omnidiff-core.el \
       omnidiff-theme.el \
       omnidiff-engine.el \
       omnidiff-syntax.el \
       omnidiff-media.el \
       omnidiff-git.el \
       omnidiff-linkmap.el \
       omnidiff-image.el \
       omnidiff-dual.el \
       omnidiff-inspect.el \
       omnidiff-render.el \
       omnidiff.el \
       omnidiff-container.el \
       omnidiff-magit.el \
       omnidiff-tui.el

.PHONY: all core compile test test-src test-magit audit bench clean

all: test

core:
	@if [ -n "$(CORE_INC)" ] && command -v $(CC) >/dev/null 2>&1; then \
	  $(CC) $(CORE_CFLAGS) omnidiff-core.c $(CORE_LDFLAGS) -o omnidiff-core$(CORE_EXT); \
	fi

compile:
	$(BATCH) --eval "(setq load-prefer-newer t byte-compile-warnings t byte-compile-error-on-warn t)" -f batch-byte-compile $(SRCS)

test: compile
	$(BATCH) -L test -l ert -l omnidiff-test -f ert-run-tests-batch-and-exit

test-src:
	rm -f *.elc test/*.elc
	$(BATCH) --eval "(setq load-prefer-newer t)" -L test -l ert -l omnidiff-test -f ert-run-tests-batch-and-exit

test-magit: compile
	$(BATCH) -L test -l package --eval "(progn (package-load-all-descriptors) (package-activate 'magit) (require 'magit))" \
	  -l ert -l omnidiff-magit-test --eval '(ert-run-tests-batch-and-exit "^omnidiff-magit-test/")'

clean:
	rm -f *.elc test/*.elc omnidiff-core.dylib omnidiff-core.so

bench: core compile
	$(BATCH) -L test -l omnidiff-bench -f omnidiff-bench-run-batch

audit: compile
	$(BATCH) -L test -l omnidiff-audit -f omnidiff-audit-run-batch
