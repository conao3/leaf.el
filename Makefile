## Makefile

TOP          := $(dir $(lastword $(MAKEFILE_LIST)))
EMACS        ?= emacs
BATCH        := $(EMACS) -Q --batch -L $(TOP)
LINT_FLAGS   ?= --eval '(package-initialize)'

TESTFILE     := leaf-tests.el
ELS          := leaf.el leaf-lock.el

.PHONY: all git-hook build lint check test info clean-soft clean

all: git-hook build

git-hook:
	cp -a git-hooks/* .git/hooks/

build: $(ELS:%.el=%.elc)

%.elc: %.el
	$(BATCH) -f batch-byte-compile $<

lint:
	$(BATCH) $(LINT_FLAGS) -l tools/lint.el

check: build
	$(BATCH) -l $(TESTFILE) -f cort-test-run
	$(BATCH) -l leaf-lock-tests.el -f ert-run-tests-batch-and-exit

test: check

info: README.org
	$(BATCH) -l ox-texinfo --eval "(with-current-buffer (find-file-noselect \"README.org\") (org-texinfo-export-to-info))"
	@if [ -f README.texi ]; then mv -f README.texi leaf.texi; fi
	@if [ -f README.info ]; then mv -f README.info leaf.info; fi
	@if command -v install-info >/dev/null 2>&1 && [ -f leaf.info ]; then install-info leaf.info dir; fi

clean-soft:
	rm -rf $(ELS:%.el=%.elc) .make

clean: clean-soft
	rm -rf leaf.texi leaf.info dir README.texi README.info
