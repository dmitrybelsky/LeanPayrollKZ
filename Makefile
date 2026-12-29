ifeq ($(shell uname -s),Darwin)
export MACOSX_DEPLOYMENT_TARGET := 14.0
endif

.PHONY: build test test-ci
build:
	lake build

UNIT_TESTS = python3 -m unittest discover -s tests -v
test-ci: UNIT_TESTS = python3 ci/run.py
test-ci: test

test: build
	lake env lean tests/Boundaries.lean
	lake env lean tests/Time.lean
	lake env lean tests/Benefits.lean
	$(UNIT_TESTS)
	python3 tests/check_extras.py
	python3 tests/check_social_windows.py
	python3 tests/check_foreign_sector.py
	python3 tests/check_methodology.py
	python3 tests/check_transition_leave.py
	python3 tests/check_p24.py
	python3 -u tests/mutations.py
	python3 cases/check_mutations.py
