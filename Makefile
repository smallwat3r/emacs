EMACS ?= emacs

.PHONY: help link check test compile clean

help: ## Show this help
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) | \
		awk 'BEGIN {FS = ":.*?## "}; {printf "  %-10s %s\n", $$1, $$2}'

link: ## Symlink this directory to ~/.emacs.d
	@if [ -e ~/.emacs.d ]; then \
		echo "~/.emacs.d already exists, remove it first"; exit 1; \
	fi
	ln -s $(CURDIR) ~/.emacs.d
	@echo "Linked $(CURDIR) -> ~/.emacs.d"

# early-init.el turns garbage collection off, and in batch nothing turns it
# on again: installing the packages would take more than 10GB of memory
check: ## Smoke test: load config, its leader keys, what it uses of packages
	$(EMACS) --batch --init-directory=$(CURDIR) \
		--eval '(setq debug-on-error t)' \
		-l $(CURDIR)/early-init.el \
		--eval '(setq gc-cons-threshold (* 64 1024 1024) gc-cons-percentage 0.1)' \
		-l $(CURDIR)/init.el \
		--eval '(elpaca-wait)' \
		--eval '(setq recentf-save-file (make-temp-name "/tmp/check-recentf"))' \
		--eval '(setq savehist-file (make-temp-name "/tmp/check-savehist"))' \
		--eval '(setq save-place-file (make-temp-name "/tmp/check-places"))' \
		--eval "(run-hooks 'sw-first-input-hook 'sw-first-file-hook 'sw-first-buffer-hook)" \
		--eval '(message "Config loaded OK")' \
		-l $(CURDIR)/test/sw-bindings-check.el -f sw-bindings-check-batch \
		-l $(CURDIR)/test/sw-packages-check.el -f sw-packages-check-batch

# Each file in an Emacs of its own, so that a module one of them
# forgets to require is not loaded by another
test: ## Run the ERT tests in batch, without loading the config
	@status=0; \
	for test in $(sort $(wildcard $(CURDIR)/test/*-test.el)); do \
		echo "== $$(basename $$test)"; \
		$(EMACS) -Q --batch -L $(CURDIR)/lisp -L $(CURDIR)/test \
			--eval '(setq load-prefer-newer t)' -l $$test \
			-f ert-run-tests-batch-and-exit || status=1; \
	done; \
	exit $$status

compile: ## Byte-compile each file on its own, fail on unknown sw- symbols
	$(EMACS) -Q --batch -l $(CURDIR)/test/sw-compile-check.el \
		-f sw-compile-check-batch

# Where early-init.el has Emacs keep them
DATA := $(or $(XDG_DATA_HOME),$(HOME)/.local/share)/emacs

clean: ## Remove all installed packages
	rm -rf "$(DATA)/elpaca" "$(DATA)/eln-cache"
