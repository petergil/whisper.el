EMACS ?= emacs
SHELLCHECK ?= shellcheck
PYTHON ?= python3
RUFF ?= ruff
# Number of processes to split the Emacs tests over; empty for the default
SHARDS ?=

.PHONY: test test-emacs test-python coverage lint lint-shellcheck lint-emacs lint-python format pre-commit install-hooks fixup

test: test-emacs test-python

test-emacs:
	EMACS="$(EMACS)" scripts/run-tests.sh $(SHARDS)

test-python:
	$(PYTHON) -B scripts/test_whisper_meeting.py

# Not whisper-languages.el, which has no code to run
coverage:
	$(EMACS) -Q --batch -L . -L test -l scripts/coverage.el whisper.el whisper-cpp.el \
		whisper-segments.el whisper-live.el whisper-voice.el \
		whisper-voice-commands.el whisper-voice-mark.el whisper-transcribe.el

lint: lint-shellcheck lint-emacs lint-python

lint-shellcheck:
	$(SHELLCHECK) scripts/*.sh .hooks/*

lint-emacs:
	$(EMACS) -Q --batch -L . -L test -l scripts/lint.el *.el test/*.el scripts/*.el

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
