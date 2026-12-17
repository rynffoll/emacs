.PHONY: help
help:
	@echo "Available targets:"
	@echo "  make config         - Tangle config.org into init.el and early-init.el"
	@echo "  make test           - Run config, test-config, and all ERT suites"
	@echo "  make test-config    - Test that config loads without errors"
	@echo "  make test-NAME      - Run the ERT suite test/NAME-tests.el"
	@echo "  make quickstart     - Regenerate package-quickstart.el from installed packages"
	@echo "  make images         - Draw the tab-bar images in the running Emacs"
	@echo "  make install-skills - Install the shared skills into ~/.claude/skills"

.PHONY: config
config:
	emacs --batch -l org -l ob-emacs-lisp --eval "(progn (advice-add 'hack-local-variables :override #'ignore) (org-babel-tangle-file \"config.org\"))"

.PHONY: test-config
test-config:
	emacs --batch --eval '(package-activate-all)' --eval '(prepare-user-lisp t)' -l init.el --eval '(message "Config loaded successfully")'

# One target per test/NAME-tests.el: test-NAME.
TESTS := $(patsubst test/%-tests.el,test-%,$(wildcard test/*-tests.el))

.PHONY: $(TESTS)
$(TESTS): test-%:
	emacs --batch --eval '(setq load-prefer-newer t)' --eval '(package-activate-all)' --eval '(prepare-user-lisp t)' -l test/$*-tests.el -f ert-run-tests-batch-and-exit

.PHONY: test
test: config test-config $(TESTS)
	@echo "All tests passed!"

.PHONY: quickstart
quickstart:
	emacs --batch -l package -f package-quickstart-refresh

# Skills for every project: linked from .claude/skills into ~/.claude/skills.
SHARED_SKILLS := emacs-ai-buffer
SKILLS_DIR := $(HOME)/.claude/skills

.PHONY: install-skills
install-skills:
	@mkdir -p $(SKILLS_DIR)
	@for s in $(SHARED_SKILLS); do \
	  dst=$(SKILLS_DIR)/$$s; \
	  if [ -e "$$dst" ] && [ ! -L "$$dst" ]; then \
	    echo "skip $$dst: exists and is not a symlink"; continue; \
	  fi; \
	  ln -sfn "$(CURDIR)/.claude/skills/$$s" "$$dst" && echo "linked $$dst"; \
	done

.PHONY: images
images:
	for f in scripts/tab-bar-images-*.el; do \
	  emacsclient -e "(load \"$(CURDIR)/$$f\" nil t)" || exit 1; \
	done
