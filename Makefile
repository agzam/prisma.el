ELPA_DIR = $(CURDIR)/.elpa
SANDBOX_DIR = $(CURDIR)/.sandbox
TEST_CHECK_URL = https://github.com/agzam/test-check.el
SPEC_URL = https://github.com/agzam/spec.el
MUTANTE_URL = https://github.com/agzam/mutante.el
MELPAZOID ?= $(HOME)/GitHub/riscy/melpazoid/melpazoid/melpazoid.el
JOBS ?= 4

# The files that ship in the package.
SRCS = prisma.el prisma-model.el prisma-diff.el prisma-md.el prisma-org.el prisma-yank.el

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

.PHONY: help test test-e2e mutate deps lint checkdoc melpazoid check-autoloads check-compile compile clean

help:
	@echo "Available commands:"
	@echo "  make deps              Install dependencies"
	@echo "  make test              Run unit tests"
	@echo "  make test-e2e          Run end-to-end tests"
	@echo "  make mutate            Grade the tests with mutante (FILE, DEFUNS)"
	@echo "  make lint              Run package-lint"
	@echo "  make checkdoc          Run checkdoc"
	@echo "  make melpazoid         Run melpazoid, the checks a MELPA reviewer runs"
	@echo "  make compile           Byte-compile the package"
	@echo "  make check-autoloads   Generate and load autoloads"
	@echo "  make check-compile     Check for clean byte-compilation"
	@echo "  make clean             Remove compiled files and the sandbox"

$(SANDBOX_DIR):
	@mkdir -p $(SANDBOX_DIR)

# package-vc-install records the clone in the sandbox's projects.eld and
# fails when the directory is missing.  test-check, spec and mutante are
# not on MELPA yet.
$(ELPA_DIR): | $(SANDBOX_DIR)
	@echo "Installing dependencies..."
	$(EMACS_BATCH) \
	--eval "(package-refresh-contents)" \
	--eval "(dolist (p '(buttercup markdown-mode package-lint pkg-info)) (package-install p))" \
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

# Nothing is filtered out of the output: MELPA's own CI does not filter
# either, so a warning hidden here would only surface during review.
lint: $(ELPA_DIR)
	$(EMACS_BATCH) --directory . \
	--eval "(require 'package-lint)" \
	--eval "(setq package-lint-main-file \"prisma.el\")" \
	-f package-lint-batch-and-exit $(SRCS)

# With packages loaded, checkdoc also asks for quotes around the names of
# their functions, as it does in melpazoid.
checkdoc: $(ELPA_DIR)
	@out=$$($(EMACS_BATCH) \
	--eval "(require 'checkdoc)" \
	--eval "(dolist (f '($(foreach f,$(SRCS),\"$(f)\"))) (checkdoc-file f))" 2>&1); \
	if [ -n "$$out" ]; then echo "$$out"; exit 1; else echo "checkdoc: clean"; fi

# melpazoid finds dependencies in (locate-user-emacs-file "elpa"), and it
# checks every .el file in its directory, so it runs on a copy of SRCS.
melpazoid: $(ELPA_DIR)
	@test -f "$(MELPAZOID)" || { \
	echo "no melpazoid at $(MELPAZOID)"; \
	echo "clone https://github.com/riscy/melpazoid, or set MELPAZOID=/path/to/melpazoid.el"; \
	exit 1; }
	@ln -sfn "$(ELPA_DIR)" "$(SANDBOX_DIR)/elpa"
	@stage=$$(mktemp -d) && cp $(SRCS) $$stage/ && \
	out=$$(cd $$stage && PACKAGE_MAIN=prisma.el $(EMACS_BATCH) \
	--load="$(MELPAZOID)" 2>&1); \
	rm -rf $$stage; \
	if [ -n "$$out" ]; then echo "$$out"; exit 1; else echo "melpazoid: clean"; fi

check-autoloads:
	@echo "Generating and loading autoloads..."
	rm -f prisma-autoloads.el
	$(EMACS_Q) \
	--eval "(loaddefs-generate \"$(CURDIR)\" (expand-file-name \"prisma-autoloads.el\" \"$(CURDIR)\"))" \
	--eval "(load (expand-file-name \"prisma-autoloads.el\" \"$(CURDIR)\") nil 'nomessage)"

# The .elc files are removed afterwards: a check is not a build, and a
# leftover .elc would shadow later edits of its .el.
check-compile: $(ELPA_DIR) check-autoloads
	@echo "Checking byte-compilation..."
	@$(EMACS_BATCH) --directory . \
	--eval "(setq byte-compile-error-on-warn t)" \
	--eval "(dolist (f '($(foreach f,$(SRCS),\"$(f)\"))) (unless (byte-compile-file f) (kill-emacs 1)))"; \
	status=$$?; rm -f *.elc; exit $$status

compile: $(ELPA_DIR)
	@echo "Byte-compiling package files..."
	$(EMACS_BATCH) --directory . \
	$(foreach f,$(SRCS),--eval "(byte-compile-file \"$(f)\")")

clean:
	@echo "Cleaning compiled files..."
	rm -f *.elc test/*.elc prisma-autoloads.el
	rm -rf $(ELPA_DIR) $(SANDBOX_DIR)
