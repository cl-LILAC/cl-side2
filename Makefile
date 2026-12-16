SBCL ?= sbcl

.PHONY: test check

test:
	$(SBCL) --noinform --non-interactive --load tests/run-tests.lisp

check: test
