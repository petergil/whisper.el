EMACS ?= emacs
SHELLCHECK ?= shellcheck
PYTHON ?= python3
RUFF ?= ruff

.PHONY: test test-emacs test-python coverage lint lint-shellcheck lint-emacs lint-python format pre-commit install-hooks fixup

test: test-emacs test-python

test-emacs:
	$(EMACS) -Q --batch --eval '(setq load-prefer-newer t)' -L . \
		-l whisper-test.el -f ert-run-tests-batch-and-exit

test-python:
	$(PYTHON) -B scripts/test_whisper_meeting.py

# Not whisper-languages.el, which has no code to run
coverage:
	$(EMACS) -Q --batch -L . -l scripts/coverage.el whisper.el whisper-live.el \
		whisper-voice.el whisper-transcribe.el

lint: lint-shellcheck lint-emacs lint-python

lint-shellcheck:
	$(SHELLCHECK) .hooks/*

lint-emacs:
	$(EMACS) -Q --batch -L . -l scripts/lint.el *.el scripts/*.el

lint-python:
	$(RUFF) check --no-cache scripts
	$(RUFF) format --no-cache --check scripts

# Only the Python files
format:
	$(RUFF) format --no-cache scripts

fixup: format

pre-commit: lint test

# Git then uses them from there, so changes to them need no reinstalling
install-hooks:
	git config core.hooksPath .hooks
