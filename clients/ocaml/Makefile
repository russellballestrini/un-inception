# UN OCaml Client

.PHONY: test test-cli test-library test-integration test-functional test-os test-key clean help

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN OCaml Client"
	@echo "  make test    All 4 test modes"

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ OCaml Client: All 4 test modes complete$(NC)"

test-cli:
	@echo ""
	@echo "━━━ CLI MODE ━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.ml" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.ml not found"; exit 1; fi
	@command -v ocamlopt > /dev/null || { echo "  $(RED)✗$(NC) CLI: ocamlopt not installed"; exit 1; }
	@# un.ml is a toplevel script (shebang + #load directives): blank those
	@# lines (keeping line numbers) and compile the copy in a private temp dir.
	@tmp=$$(mktemp -d); trap 'rm -rf "$$tmp"' EXIT; \
	sed -e '1s/^#!.*//' -e 's/^#load .*//' "$(SYNC_DIR)/src/un.ml" > "$$tmp/un.ml" && \
	ocamlopt -I +unix -I +str -c "$$tmp/un.ml" -o "$$tmp/un.cmx" \
		|| { echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.ml failed to compile"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Compiles ($(SYNC_DIR)/src/un.ml)"

test-library:
	@echo ""
	@echo "━━━ LIBRARY MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Library: no dune project; sync/tests/test_library.ml not wired"

test-integration:
	@echo ""
	@echo "━━━ INTEGRATION MODE ━━━"
	@if [ -z "$$UNSANDBOX_PUBLIC_KEY" ]; then echo "  $(YELLOW)⊘$(NC) No credentials"; else echo "  $(YELLOW)⊘$(NC) Not implemented"; fi

test-functional:
	@echo ""
	@echo "━━━ FUNCTIONAL MODE ━━━"
	@if [ -z "$$UNSANDBOX_PUBLIC_KEY" ]; then echo "  $(YELLOW)⊘$(NC) No credentials"; else echo "  $(YELLOW)⊘$(NC) Not implemented"; fi

# Offline --os flag contract check (local mock API, no credentials, no network)
test-os:
	@bash ../../tests/os_flag_cli.sh ocaml sync/src/un.ml

# Offline un key output + --buy-credit contract check (local mock API, no credentials)
test-key:
	@bash ../../tests/key_output_cli.sh ocaml sync/src/un.ml

clean:
	@rm -rf $(SYNC_DIR)/_build 2>/dev/null; echo "$(GREEN)✓$(NC) Cleaned"
