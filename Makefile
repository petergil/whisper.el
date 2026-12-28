EMACS ?= emacs
SHELLCHECK ?= shellcheck

.PHONY: test coverage lint lint-shellcheck lint-emacs pre-commit install-hooks

test:
	$(EMACS) -Q --batch --eval '(setq load-prefer-newer t)' -L . \
		-l whisper-test.el -f ert-run-tests-batch-and-exit

# Not whisper-languages.el, which has no code to run
coverage:
	$(EMACS) -Q --batch -L . -l scripts/coverage.el whisper.el whisper-voice.el

lint: lint-shellcheck lint-emacs

lint-shellcheck:
	$(SHELLCHECK) .hooks/*

lint-emacs:
	$(EMACS) -Q --batch -L . -l scripts/lint.el *.el scripts/*.el

pre-commit: lint test

# Git then uses them from there, so changes to them need no reinstalling
install-hooks:
	git config core.hooksPath .hooks
