# UN Dart Client

.PHONY: test test-cli test-library test-integration test-functional test-key clean help test-os

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN Dart Client"
	@echo "  make test    All 4 test modes"

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ Dart Client: All 4 test modes complete$(NC)"

test-cli:
	@echo ""
	@echo "━━━ CLI MODE ━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.dart" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.dart not found"; exit 1; fi
	@command -v dart > /dev/null || { echo "  $(RED)✗$(NC) CLI: dart not installed"; exit 1; }
	@dart analyze --no-fatal-warnings "$(SYNC_DIR)/src/un.dart" || { echo "  $(RED)✗$(NC) CLI: Syntax error in $(SYNC_DIR)/src/un.dart"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Syntax valid ($(SYNC_DIR)/src/un.dart)"

test-library:
	@echo ""
	@echo "━━━ LIBRARY MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Library: no dart test suite for un.dart yet"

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
	@bash $(ROOT_DIR)/tests/key_output_cli.sh dart run $(SYNC_DIR)/src/un.dart

# Offline: global --os flag request bodies against a local mock API (no credentials)
test-os:
	@OS_FLAG_TIMEOUT=$${OS_FLAG_TIMEOUT:-120} bash $(ROOT_DIR)/tests/os_flag_cli.sh dart run $(SYNC_DIR)/src/un.dart

clean:
	@rm -rf $(SYNC_DIR)/.dart_tool 2>/dev/null; echo "$(GREEN)✓$(NC) Cleaned"
