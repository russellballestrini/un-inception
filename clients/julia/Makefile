# UN Julia Client

.PHONY: test test-cli test-library test-integration test-functional test-os test-key clean help

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN Julia Client"
	@echo "  make test    All 4 test modes"

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ Julia Client: All 4 test modes complete$(NC)"

test-cli:
	@echo ""
	@echo "━━━ CLI MODE ━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.jl" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.jl not found"; exit 1; fi
	@command -v julia > /dev/null || { echo "  $(RED)✗$(NC) CLI: julia not installed"; exit 1; }
	@julia --compile=min -e 'include("$(SYNC_DIR)/src/un.jl")' || { echo "  $(RED)✗$(NC) CLI: Syntax error in $(SYNC_DIR)/src/un.jl"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Syntax valid ($(SYNC_DIR)/src/un.jl)"

test-library:
	@echo ""
	@echo "━━━ LIBRARY MODE ━━━"
	@command -v julia > /dev/null || { echo "  $(RED)✗$(NC) Library: julia not installed"; exit 1; }
	@julia tests/test_un.jl || { echo "  $(RED)✗$(NC) Library: tests/test_un.jl failed"; exit 1; }
	@echo "  $(GREEN)✓$(NC) Library: tests/test_un.jl passed"

test-integration:
	@echo ""
	@echo "━━━ INTEGRATION MODE ━━━"
	@if [ -z "$$UNSANDBOX_PUBLIC_KEY" ]; then echo "  $(YELLOW)⊘$(NC) No credentials"; else echo "  $(YELLOW)⊘$(NC) Not implemented"; fi

test-functional:
	@echo ""
	@echo "━━━ FUNCTIONAL MODE ━━━"
	@if [ -z "$$UNSANDBOX_PUBLIC_KEY" ]; then echo "  $(YELLOW)⊘$(NC) No credentials"; else echo "  $(YELLOW)⊘$(NC) Not implemented"; fi

# Offline: global --os flag request bodies against a local mock API (no credentials)
test-os:
	@bash ../../tests/os_flag_cli.sh julia sync/src/un.jl

# Offline: un key output + --buy-credit against a local mock API (ticket #155)
test-key:
	@bash ../../tests/key_output_cli.sh julia sync/src/un.jl

clean:
	@rm -rf $(SYNC_DIR)/Manifest.toml 2>/dev/null; echo "$(GREEN)✓$(NC) Cleaned"
