# SPDX-License-Identifier: GPL-2.0-or-later
# This Makefile is for convenience only; it is not needed for building the package.

# Needed for when tests are run from another directory: `make -f ./path/to/Makefile`.
BASE_DIR := $(dir $(abspath $(lastword $(MAKEFILE_LIST))))

.PHONY: all
all: test

.PHONY: test
test: FORCE
	@cd "$(BASE_DIR)" && \
	python3 ./tests/xref_rst_tests.py

.PHONY: clean
clean: FORCE
	rm -f *.elc tests/*.elc

FORCE:
