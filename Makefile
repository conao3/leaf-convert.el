## Makefile

# Copyright (C) 2020  Naoya Yamashita

# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License, or
# (at your option) any later version.

# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.

# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.

all:

REPO_USER    := conao3
PACKAGE_NAME := leaf-convert
REPO_NAME    := leaf-convert.el
TESTFILE     := leaf-convert-test.el

EMACS        ?= emacs
ELS          := $(shell cask files)

GIT_HOOKS    := pre-commit

##################################################

.PHONY: all git-hook help build lint test clean

all: git-hook help

git-hook: $(GIT_HOOKS:%=.git/hooks/%)

.git/hooks/%: git-hooks/%
	cp -a $< $@

help:
	$(info )
	$(info Commands)
	$(info ========)
	$(info   - make          # Install git-hook to your local .git folder)
	$(info   - make build    # Compile Elisp files)
	$(info   - make lint     # Run package-lint and checkdoc)
	$(info   - make test     # Compile Elisp files and test $(PACKAGE_NAME))
	$(info )
	$(info Cleaning)
	$(info ========)
	$(info   - make clean    # Clean compiled files)
	$(info )
	$(info This Makefile required `cask`)
	$(info See https://github.com/$(REPO_USER)/$(REPO_NAME)#contribution)
	$(info )

##############################

%.elc: %.el .cask
	cask exec $(EMACS) -Q --batch -f batch-byte-compile $<

.cask: Cask
	cask install
	touch $@

##############################

build: $(ELS:%.el=%.elc)

lint: .cask
	PACKAGE_LINT_USER_DIR="$$(cask package-directory)" cask exec $(EMACS) -Q --batch -l package-lint \
	  --eval '(setq package-user-dir (getenv "PACKAGE_LINT_USER_DIR") package-lint-batch-fail-on-warnings t)' \
	  -f package-lint-batch-and-exit $(ELS)
	cask exec $(EMACS) -Q --batch -l checkdoc --eval '(cl-letf (((symbol-function (quote warn)) (symbol-function (quote error)))) (mapc (function checkdoc-file) (prog1 command-line-args-left (setq command-line-args-left nil))))' $(ELS)

test: build
	cask exec $(EMACS) -Q --batch -l $(TESTFILE) -f cort-test-run-silence

clean:
	rm -rf $(ELS:%.el=%.elc) .cask
