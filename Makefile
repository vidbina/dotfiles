SHELL = /usr/bin/env sh

HOME_MANAGER = home-manager
NIX_SHELL = nix-shell
DARWIN_REBUILD = sudo darwin-rebuild
HOSTNAME := $(shell hostname)

# Third-party Homebrew taps that must be trusted before `brew bundle` runs —
# Homebrew refuses to load formulae/casks from untrusted taps. `brew trust` is
# idempotent, so we just re-assert these on every switch (no state to track).
# Add new third-party taps here.
TRUSTED_TAPS = felixkratz/formulae anomalyco/tap anthropics/tap docker/tap

# Tangle all org files to generate configuration files
# Respects local variables in org files (e.g., trailing whitespace cleanup hooks)
.PHONY: tangle
tangle:
	@echo "📝 Tangling org files..."
	emacs --batch \
	  --eval "(setq enable-local-variables :all)" \
	  --eval "(setq enable-local-eval t)" \
	  --eval "(setq org-confirm-babel-evaluate nil)" \
	  --eval "(require 'org)" \
	  --eval "(dolist (file '(\"README.org\" \"emacs/README.org\")) \
	    (find-file file) \
	    (message \"📌 Tangling file %s\" file) \
	    (hack-local-variables) \
	    (org-babel-tangle) \
	    (kill-buffer))"
	@echo "✅ Tangling complete"

# Verify parity between tangled outputs and committed files.
# Fails if org sources were modified but tangled outputs weren't committed.
# Note: Only checks tangled outputs (.org files are excluded from diff)
.PHONY: verify-parity
verify-parity:
	@echo "🔄 Checking parity..."
	@if ! git diff --exit-code -- ':!*.org'; then \
		echo "❌ Parity check failed - run 'make tangle' and commit"; \
		exit 1; \
	fi
	@echo "✅ Parity check passed"

# Validate Nix configuration (fast, no actual build)
# Only checks that config evaluates correctly - catches syntax/reference errors
# Use this for quick feedback during development (~5-10 seconds)
.PHONY: validate
validate:
	@echo "🔍 Validating Nix configuration..."
	@nix flake check --no-build
	@nix build .#darwinConfigurations.berlin26.system --dry-run
	@echo "✅ Validation complete"

# Unit tests for the repo's Python scripts (VID-862). Each folder keeps its
# scripts with a test_*.py beside them; add a new folder here and CI's
# script-tests job, which runs this target, picks it up. Standard-library
# unittest only, so a plain python3 is enough: no nix shell, no installs.
# A listed folder without tests fails the run, so a stale entry can't hide
# (VID-874). "Where tests run" in README.org maps every script to its tests.
TEST_DIRS = claude/hooks scripts openrig/rigawake openrig/rigtidy openrig/rigfit openrig/rigs/standard security git/credential-agent

.PHONY: test
test:
	@status=0; \
	for dir in $(TEST_DIRS); do \
		if ! ls "$$dir"/test_*.py >/dev/null 2>&1; then \
			echo "❌ $$dir is in TEST_DIRS but has no test_*.py"; \
			status=1; \
			continue; \
		fi; \
		echo "🧪 $$dir"; \
		python3 -m unittest discover -s "$$dir" -p 'test_*.py' -v || status=1; \
	done; \
	exit $$status

# Line coverage of all the repo's Python (VID-874): the TEST_DIRS suites run
# under coverage.py, and every folder that holds a tracked .py file is
# measured, so a script no test runs shows up at 0%. coverage.py comes from
# the flake's pinned nixpkgs: run this inside `nix develop` (or the lean
# `nix develop .#coverage`). Report only, no threshold. .coveragerc (README.org,
# "Where tests run") holds the settings. With COVERAGE_SUMMARY set, the table
# is also appended there as Markdown (CI's job summary).
COVERAGE_SOURCES = $(shell git ls-files '*.py' | xargs -n1 dirname | sort -u | paste -sd, -)

.PHONY: coverage
coverage:
	@python3 -c 'import coverage' 2>/dev/null || { echo "❌ coverage.py not found: run make coverage inside nix develop"; exit 1; }
	@rm -f .coverage .coverage.*
	@status=0; \
	for dir in $(TEST_DIRS); do \
		echo "🧪 $$dir"; \
		python3 -m coverage run --source="$(COVERAGE_SOURCES)" -m unittest discover -s "$$dir" -p 'test_*.py' || status=1; \
	done; \
	python3 -m coverage combine -q; \
	python3 -m coverage report; \
	if [ -n "$(COVERAGE_SUMMARY)" ]; then \
		{ echo "## Python line coverage"; echo; python3 -m coverage report --format=markdown; } >> "$(COVERAGE_SUMMARY)"; \
	fi; \
	exit $$status

# Verify literate config integrity: tangle org sources, confirm parity
# with committed outputs, and validate the resulting Nix configuration.
# Run before pushing. Fast path (~10s with warm cache): no build step.
.PHONY: check-config
check-config: tangle verify-parity validate
	@echo "✅ All checks passed"

# Build nix-darwin configuration (thorough but slower)
# Actually builds packages - catches compilation errors that validate misses
# Use before merging/deploying (takes minutes depending on cache)
.PHONY: nix-darwin-build
nix-darwin-build:
	${DARWIN_REBUILD} check --flake .#${HOSTNAME}

# Trust third-party Homebrew taps so `brew bundle` (run during the switch)
# doesn't abort on an untrusted tap. Idempotent; runs as the invoking user,
# which is the context whose trust.json the bundle reads.
.PHONY: trust-taps
trust-taps:
	@echo "🔐 Trusting third-party Homebrew taps..."
	@for tap in ${TRUSTED_TAPS}; do brew trust "$$tap"; done

# Point ~/.dotfiles at this machine's checkout. The live config links
# (dotfilesPath in home-darwin.nix) go through ~/.dotfiles, so the repo can be
# cloned anywhere and no path lives in git (VID-853). Run from a linked
# worktree, it still links the main checkout, so a worktree's branch never
# becomes the live config. Without git metadata (an unpacked copy) it links the
# current folder. Refuses to replace a real ~/.dotfiles folder or file.
.PHONY: link-dotfiles
link-dotfiles:
	@common=$$(git -C "$(CURDIR)" rev-parse --path-format=absolute --git-common-dir 2>/dev/null); \
	if [ -z "$$common" ]; then \
	  checkout="$(CURDIR)"; \
	  echo "⚠️  No git metadata in $(CURDIR); linking it as the checkout"; \
	elif [ "$$(basename "$$common")" = ".git" ]; then \
	  checkout=$$(dirname "$$common"); \
	else \
	  checkout=$$(git -C "$(CURDIR)" rev-parse --show-toplevel); \
	fi; \
	if [ -e "$$HOME/.dotfiles" ] && [ ! -L "$$HOME/.dotfiles" ]; then \
	  echo "❌ $$HOME/.dotfiles exists and is not a symlink; move it aside first"; \
	  exit 1; \
	fi; \
	ln -sfn "$$checkout" "$$HOME/.dotfiles" || exit 1; \
	echo "🔗 $$HOME/.dotfiles -> $$checkout"

# host-applier's own worktree, .worktrees/applier in the main checkout
# (VID-872). It is detached (no branch): the applier checks out each pinned
# commit with `git switch --detach <sha>`, so there is no branch to drift.
# Starts at origin/main. Leaves an existing worktree alone. It is for builds
# and the inspector's diff; the real switch runs in the main checkout, and
# switch-preflight below refuses one from here.
.PHONY: applier-worktree
applier-worktree:
	@common=$$(git -C "$(CURDIR)" rev-parse --path-format=absolute --git-common-dir) || exit 1; \
	main=$$(dirname "$$common"); \
	if [ -e "$$main/.worktrees/applier" ]; then \
	  echo "✅ $$main/.worktrees/applier exists; left as is"; \
	else \
	  git -C "$$main" worktree add --detach "$$main/.worktrees/applier" origin/main || exit 1; \
	  echo "🌱 $$main/.worktrees/applier detached at origin/main"; \
	fi

# Refuse a real switch outside the main checkout, or off origin/main (or
# SWITCH_COMMIT), before anything else runs. The live links read the main
# checkout through ~/.dotfiles, so switching from a worktree or a stale
# checkout builds one tree while the links read another, and reports success
# (01-02). nix-darwin-build has no preflight, so test builds run anywhere.
# SWITCH_PREFLIGHT=skip overrides it, loudly.
.PHONY: switch-preflight
switch-preflight:
	@python3 scripts/switch_preflight.py "$(CURDIR)"

# Deploy nix-darwin configuration (builds and activates)
# Actually switches your system to the new configuration
# Use after testing with nix-darwin-build, from the main checkout only
.PHONY: nix-darwin-switch
nix-darwin-switch: switch-preflight
	@$(MAKE) --no-print-directory link-dotfiles trust-taps
	${DARWIN_REBUILD} switch --flake .#${HOSTNAME}
	@$(MAKE) --no-print-directory brew-app-check

# Reinstall Homebrew cask apps that went missing from disk (VID-806). Homebrew
# keeps a cask's record after its app is deleted, so brew bundle sees nothing
# to do. Loud MISSING line per app; fails if a reinstall fails. Runs as the
# invoking user (no sudo): Homebrew refuses root.
.PHONY: brew-app-check
brew-app-check:
	@python3 scripts/brew_app_check.py --flake .#${HOSTNAME}

# Report drift between the declared model set and what ollama actually has.
# Read-only — it never pulls or removes anything. Deliberately NOT part of
# check-config: it reflects machine state and needs a running ollama, whereas
# check-config validates the repo and runs in CI where neither exists.
.PHONY: ollama-sync
ollama-sync:
	@echo "🔍 Reconciling ollama models against ollama-models.txt..."
	@tmp=$$(mktemp -d); \
	grep -vE '^[[:space:]]*(#|$$)' ollama-models.txt | awk 'NF {print $$1}' | sort -u > $$tmp/declared; \
	ollama list | tail -n +2 | awk 'NF {print $$1}' | sort -u > $$tmp/installed; \
	missing=$$(comm -23 $$tmp/declared $$tmp/installed); \
	extra=$$(comm -13 $$tmp/declared $$tmp/installed); \
	rm -rf $$tmp; \
	if [ -n "$$missing" ]; then \
	  echo "❌ Declared but not installed — run 'make ollama-pull':"; \
	  echo "$$missing" | sed 's/^/     /'; \
	fi; \
	if [ -n "$$extra" ]; then \
	  echo "⚠️  Installed but not declared — adopt in README.org or 'ollama rm':"; \
	  echo "$$extra" | sed 's/^/     /'; \
	fi; \
	if [ -z "$$missing" ] && [ -z "$$extra" ]; then \
	  echo "✅ Model set matches the manifest"; \
	fi

# Pull every declared model. `ollama pull` is idempotent — it fetches what is
# missing and updates what is stale — so this one operation covers both cases
# without needing to introspect which is which. That is why ollama-sync does
# not try to detect staleness: re-running the idempotent op is cheaper and
# more reliable than querying the registry per model.
.PHONY: ollama-pull
ollama-pull:
	@grep -vE '^[[:space:]]*(#|$$)' ollama-models.txt | awk 'NF {print $$1}' | while read -r model; do \
	  echo "⬇️  $$model"; \
	  ollama pull "$$model"; \
	done
	@echo "✅ All declared models present and current"

# Default target - show help
.PHONY: help
help:
	@echo "Available targets:"
	@echo "  make tangle            - Tangle all org files to generate config files"
	@echo "  make verify-parity     - Verify tangled outputs match committed files"
	@echo "  make validate          - Validate Nix configuration without building"
	@echo "  make check-config      - Verify literate config (tangle + parity + nix validate)"
	@echo "  make test              - Run the unit tests of the repo's Python scripts"
	@echo "  make coverage          - Report line coverage of all the repo's Python (in nix develop)"
	@echo "  make nix-darwin-build  - Build nix-darwin config"
	@echo "  make link-dotfiles     - Point ~/.dotfiles at this checkout (switch runs it)"
	@echo "  make applier-worktree  - Create host-applier's .worktrees/applier (VID-872)"
	@echo "  make nix-darwin-switch - Switch nix-darwin config (main checkout at origin/main only)"
	@echo "  make switch-preflight  - Check this folder may run a real switch (switch runs it)"
	@echo "  make brew-app-check    - Reinstall Homebrew cask apps missing from disk"
	@echo "  make ollama-sync       - Report drift between ollama-models.txt and ollama list"
	@echo "  make ollama-pull       - Pull/update every declared ollama model (idempotent)"

.DEFAULT_GOAL := help
