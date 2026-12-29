# The automation entry point. CI calls `make check`; so does a contributor.
#
# Nothing here installs anything. The toolchain arrives from `guix shell -D -f guix.scm`.

SHELL := bash

.PHONY: check docs contract site clean test

# The documents themselves: they hold together, and they say what the
# architecture says about this repository. Nothing here needs an implementation.
docs: pairing contracts
test: contract

# The contracts as executable assertions, against the implementation. This is a
# different question from whether the documents are sound, and it cannot be
# answered until there is something to run it against.
contract: invariants

check: docs test

# Every bilingual pair was edited together.
pairing:
	python3 scripts/verify-pairing.py

# Every component this repository ships has a contract document.
contracts:
	python3 scripts/verify-contracts.py

# The contracts in docs/reference/, as executable assertions. The suite is written
# against the documents, so it runs before there is anything to run it against: with
# no implementation it fails loudly rather than passing by having nothing to check.
invariants:
	@if [ ! -f src/eutopia/protocol-host.scm ]; then \
	  echo "no implementation at src/eutopia/protocol-host.scm"; \
	  echo "the contract suite cannot run"; \
	  exit 1; \
	fi
	guile -L src -L ../eutopia-cordis/src test/invariants.scm

site:
	mkdocs build --clean --strict

clean:
	rm -rf site
