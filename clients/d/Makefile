# UN D Client

.PHONY: test test-cli test-library test-integration test-functional test-key clean help test-os

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN D Client"
	@echo "  make test    All 4 test modes"

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ D Client: All 4 test modes complete$(NC)"

test-cli:
	@echo ""
	@echo "━━━ CLI MODE ━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.d" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.d not found"; exit 1; fi
	@command -v dmd > /dev/null || { echo "  $(RED)✗$(NC) CLI: dmd not installed"; exit 1; }
	@dmd -o- "$(SYNC_DIR)/src/un.d" || { echo "  $(RED)✗$(NC) CLI: Syntax error in $(SYNC_DIR)/src/un.d"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Syntax valid ($(SYNC_DIR)/src/un.d)"

test-library:
	@echo ""
	@echo "━━━ LIBRARY MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Library: sync/tests/test_un.d not wired (needs a dub project)"

test-integration:
	@echo ""
	@echo "━━━ INTEGRATION MODE ━━━"
	@if [ -z "$$UNSANDBOX_PUBLIC_KEY" ]; then echo "  $(YELLOW)⊘$(NC) No credentials"; else echo "  $(YELLOW)⊘$(NC) Not implemented"; fi

test-functional:
	@echo ""
	@echo "━━━ FUNCTIONAL MODE ━━━"
	@if [ -z "$$UNSANDBOX_PUBLIC_KEY" ]; then echo "  $(YELLOW)⊘$(NC) No credentials"; else echo "  $(YELLOW)⊘$(NC) Not implemented"; fi

# Offline: un key output + --buy-credit against a local mock API (ticket #155)
test-key:
	@mkdir -p build && dmd -of=build/un-d $(SYNC_DIR)/src/un.d
	@bash $(ROOT_DIR)/tests/key_output_cli.sh ./build/un-d

# Offline: global --os flag request bodies against a local mock API (no credentials)
test-os:
	@mkdir -p build && dmd -of=build/un-d $(SYNC_DIR)/src/un.d
	@bash $(ROOT_DIR)/tests/os_flag_cli.sh ./build/un-d

clean:
	@rm -rf $(SYNC_DIR)/.dub 2>/dev/null; echo "$(GREEN)✓$(NC) Cleaned"
