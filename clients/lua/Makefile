# UN Lua Client - Build and Test

.PHONY: all test test-cli test-library test-integration test-functional test-os test-key clean help

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN Lua Client - Build and Test"
	@echo ""
	@echo "  make test             All 4 test modes"
	@echo "  make test-cli         CLI mode"
	@echo "  make test-library     Library mode (require module)"
	@echo ""

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ Lua Client: All 4 test modes complete$(NC)"

test-cli:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "CLI MODE: Testing Lua CLI"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.lua" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.lua not found"; exit 1; fi
	@command -v lua > /dev/null || { echo "  $(RED)✗$(NC) CLI: lua not installed"; exit 1; }
	@lua -e 'assert(loadfile("$(SYNC_DIR)/src/un.lua"))' || { echo "  $(RED)✗$(NC) CLI: Syntax error in $(SYNC_DIR)/src/un.lua"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Syntax valid ($(SYNC_DIR)/src/un.lua)"

test-library:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "LIBRARY MODE: Testing Lua module"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@lua tests/test_library.lua || { echo "  $(RED)✗$(NC) Library: tests/test_library.lua failed"; exit 1; }
	@echo "  $(GREEN)✓$(NC) Library: tests/test_library.lua passed"

test-integration:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "INTEGRATION MODE: Testing API contract"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@if [ -z "$$UNSANDBOX_PUBLIC_KEY" ]; then echo "  $(YELLOW)⊘$(NC) Skipping (no API credentials)"; \
	else echo "  $(YELLOW)⊘$(NC) Integration: Not yet implemented"; fi

test-functional:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "FUNCTIONAL MODE: Real-world scenarios"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@if [ -z "$$UNSANDBOX_PUBLIC_KEY" ]; then echo "  $(YELLOW)⊘$(NC) Skipping (no API credentials)"; \
	else echo "  $(YELLOW)⊘$(NC) Functional: Not yet implemented"; fi

# Offline: global --os flag request bodies against a local mock API (no credentials)
test-os:
	@bash ../../tests/os_flag_cli.sh lua sync/src/un.lua

# Offline: un key output + --buy-credit against a local mock API (ticket #155)
test-key:
	@bash ../../tests/key_output_cli.sh lua sync/src/un.lua

clean:
	@echo "$(GREEN)✓$(NC) Nothing to clean for Lua"
