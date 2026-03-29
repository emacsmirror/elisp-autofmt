# SPDX-License-Identifier: GPL-3.0-or-later

PYTHON ?= python

test: FORCE  # Run the tests.
	$(PYTHON) tests/test_full_compare.py
	$(PYTHON) tests/test_generate_defs.py
	$(PYTHON) tests/test_unit.py

overrides: FORCE  # Generate JSON from Python source.
	$(PYTHON) elisp-autofmt.overrides.json.py


check_mypy: FORCE
	mypy --strict elisp-autofmt.py elisp-autofmt-cmd.py tests/*.py

check_pylint: FORCE
	pylint elisp-autofmt.py elisp-autofmt-cmd.py --max-line-length=120 --output-format=parseable --reports=n \
		--disable=C0103,C0123,C0209,C0302,C0415,R0902,R0903,R0904,R0912,R0913,R0914,R0915,R0916,R0917,R1702,W0201,W0212,W0511

check_flake8: FORCE
	flake8 elisp-autofmt.py elisp-autofmt-cmd.py --max-line-length=120

format: FORCE  # Run autopep8 on the Python source.
	autopep8 --in-place elisp-autofmt.py elisp-autofmt-cmd.py

check_ruff: FORCE
	ruff check elisp-autofmt.py elisp-autofmt-cmd.py

check_vulture: FORCE
	vulture elisp-autofmt.py elisp-autofmt-cmd.py

help: FORCE  # Print available targets and variables.
	@echo "Targets:"
	@echo "  test            Run the test suite."
	@echo "  overrides       Generate JSON from Python source."
	@echo "  check_mypy      Run mypy strict type checking."
	@echo "  check_pylint    Run pylint."
	@echo "  check_flake8    Run flake8."
	@echo "  check_ruff      Run ruff."
	@echo "  format          Run autopep8 formatting."
	@echo "  check_vulture   Run vulture (unused code detection)."
	@echo "  help            Print this help."
	@echo ""
	@echo "Variables:"
	@echo "  PYTHON           Python interpreter (default: python)."

FORCE:
