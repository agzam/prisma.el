ELPA_DIR = $(CURDIR)/.elpa
SANDBOX_DIR = $(CURDIR)/.sandbox
TEST_CHECK_URL = https://github.com/agzam/test-check.el
SPEC_URL = https://github.com/agzam/spec.el
MUTANTE_URL = https://github.com/agzam/mutante.el
JOBS ?= 4

# -Q alone still writes eln-cache trampolines and other state under ~/.emacs.d.
EMACS_Q = emacs -Q --batch --init-directory="$(SANDBOX_DIR)"

EMACS_BATCH = $(EMACS_Q) \
	--eval "(setq load-prefer-newer t)" \
	--eval "(setq package-user-dir \"$(ELPA_DIR)\")" \
	--eval "(require 'package)" \
	--eval "(add-to-list 'package-archives '(\"melpa\" . \"https://melpa.org/packages/\"))" \
	--eval "(package-initialize)"

E2E_TESTS = test/prisma-tests.el test/prisma-diff-tests.el test/prisma-org-tests.el \
	test/prisma-md-tests.el test/prisma-text-diff-tests.el test/prisma-fixture-tests.el \
	test/prisma-isolation-tests.el test/prisma-yank-tests.el

# The Markdown parser needs the tree-sitter grammars; Doom keeps them here.
TREESIT_PATH = --eval "(dolist (d '(\"$(HOME)/.emacs.d/.local/.cache/tree-sitter\" \"$(HOME)/.emacs.d/.local/cache/tree-sitter\" \"$(HOME)/.emacs.d/tree-sitter\")) (when (file-directory-p d) (push d treesit-extra-load-path)))"

.PHONY: help test test-e2e mutate deps check-autoloads check-compile compile clean

help:
	@echo "Available commands:"
	@echo "  make deps              Install dependencies"
	@echo "  make test              Run unit tests"
	@echo "  make test-e2e          Run end-to-end tests"
	@echo "  make mutate            Grade the tests with mutante (FILE, DEFUNS)"
	@echo "  make compile           Byte-compile the package"
	@echo "  make check-autoloads   Generate and load autoloads"
	@echo "  make check-compile     Check for clean byte-compilation"
	@echo "  make clean             Remove compiled files"

$(SANDBOX_DIR):
	@mkdir -p $(SANDBOX_DIR)

# package-vc-install records the clone in the sandbox's projects.eld and
# fails when the directory is missing.  test-check, spec and mutante are
# not on MELPA yet.
$(ELPA_DIR): | $(SANDBOX_DIR)
	@echo "Installing dependencies..."
	$(EMACS_BATCH) \
	--eval "(package-refresh-contents)" \
	--eval "(package-install 'buttercup)" \
	--eval "(package-install 'markdown-mode)" \
	--eval "(package-vc-install \"$(TEST_CHECK_URL)\")" \
	--eval "(package-vc-install \"$(SPEC_URL)\")" \
	--eval "(package-vc-install \"$(MUTANTE_URL)\")"

deps: $(ELPA_DIR)

test: $(ELPA_DIR)
	$(EMACS_BATCH) --directory . --directory test \
	--eval "(setq buttercup-stack-frame-style 'omit)" \
	-l test/prisma-tests.el \
	-l test/prisma-diff-tests.el \
	-l test/prisma-org-tests.el \
	-l test/prisma-text-diff-tests.el \
	-l test/prisma-yank-tests.el \
	--funcall buttercup-run

test-e2e: $(ELPA_DIR)
	$(EMACS_BATCH) --directory . --directory test $(TREESIT_PATH) \
	--eval "(setq buttercup-stack-frame-style 'omit)" \
	$(foreach f,$(E2E_TESTS),-l $(f)) \
	--funcall buttercup-run

# make mutate FILE=prisma-org.el DEFUNS='^prisma-org--parse-list$'
# $(value DEFUNS) keeps the $ that anchors the regexp from make's expansion.
mutate: $(ELPA_DIR)
	$(EMACS_BATCH) --directory . --directory test $(TREESIT_PATH) \
	-l mutante -f mutante-batch-and-exit \
	--jobs $(JOBS) --defuns '$(value DEFUNS)' $(FILE) -- $(E2E_TESTS)

test-live:
	@echo "Live tests removed. Use 'make test-e2e' for fixture tests."

check-autoloads:
	@echo "Generating and loading autoloads..."
	rm -f prisma-autoloads.el
	$(EMACS_Q) \
	--eval "(setq generated-autoload-file (expand-file-name \"prisma-autoloads.el\" \"$(CURDIR)\"))" \
	--eval "(update-directory-autoloads \"$(CURDIR)\")" \
	--eval "(load generated-autoload-file nil 'nomessage)"

SRCS = prisma.el prisma-model.el prisma-diff.el prisma-ts.el prisma-md.el prisma-org.el prisma-yank.el

check-compile: $(ELPA_DIR) check-autoloads
	@echo "Checking byte-compilation..."
	$(EMACS_BATCH) \
	--eval "(setq byte-compile-error-on-warn t)" \
	--eval "(add-to-list 'load-path \".\")" \
	$(foreach f,$(SRCS),--eval "(byte-compile-file \"$(f)\")")

compile: $(ELPA_DIR)
	@echo "Byte-compiling package files..."
	$(EMACS_BATCH) \
	--eval "(add-to-list 'load-path \".\")" \
	$(foreach f,$(SRCS),--eval "(byte-compile-file \"$(f)\")")

clean:
	@echo "Cleaning compiled files..."
	rm -f *.elc test/*.elc
	rm -rf $(ELPA_DIR) $(SANDBOX_DIR)
