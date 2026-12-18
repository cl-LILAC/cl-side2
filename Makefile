SBCL ?= sbcl

.PHONY: test check

test:
	$(SBCL) --noinform --non-interactive --load tests/run-tests.lisp
	SBCL="$(SBCL)" python3 tests/tls-integration.py

check: test
