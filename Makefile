PYTHON ?= python3
EMACS ?= emacs
export EMACS

.DEFAULT_GOAL := test
.PHONY: test test-helm test-focused test-helm-focused lint package deps doctor harness-test prelude

# STUDIO_AGENT_VERSION=0.84.1 (default), 0.98.2 or 1.0.5 selects a locked profile.
# STUDIO_MAGIT_VERSION=4.7.2 (default) or 4.0.0 (tested floor on Emacs 29.1).
# STUDIO_ELPA=/absolute/elpa stages installed dependency versions and requirements.
# STUDIO_GIT=/absolute/path/to/git selects only Git for the isolated test/doctor PATH.
# STUDIO_OFFLINE=1 prohibits fetching even when using the lock.
test test-helm test-focused test-helm-focused lint package deps doctor:
	$(PYTHON) -B tools/build.py $@

harness-test:
	$(PYTHON) -B tools/test_harness.py

prelude:
	$(PYTHON) -B tools/archive.py --prelude
