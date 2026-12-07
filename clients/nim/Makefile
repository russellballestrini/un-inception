# UN Nim Client

.PHONY: test test-cli test-library test-integration test-functional test-key clean help test-os

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN Nim Client"
	@echo "  make test    All 4 test modes"

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ Nim Client: All 4 test modes complete$(NC)"

test-cli:
	@echo ""
	@echo "━━━ CLI MODE ━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.nim" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.nim not found"; exit 1; fi
	@command -v nim > /dev/null || { echo "  $(RED)✗$(NC) CLI: nim not installed"; exit 1; }
	@nim check --hints:off "$(SYNC_DIR)/src/un.nim" || { echo "  $(RED)✗$(NC) CLI: Syntax error in $(SYNC_DIR)/src/un.nim"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Syntax valid ($(SYNC_DIR)/src/un.nim)"

test-library:
	@echo ""
	@echo "━━━ LIBRARY MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Library: no nimble test suite for un.nim yet"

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
	@mkdir -p build && nim c --hints:off -o:build/un-nim $(SYNC_DIR)/src/un.nim
	@bash $(ROOT_DIR)/tests/key_output_cli.sh ./build/un-nim

# Offline: global --os flag request bodies against a local mock API (no credentials)
test-os:
	@mkdir -p build && nim c --hints:off -o:build/un-nim $(SYNC_DIR)/src/un.nim
	@bash $(ROOT_DIR)/tests/os_flag_cli.sh ./build/un-nim

clean:
	@rm -rf $(SYNC_DIR)/nimcache 2>/dev/null; echo "$(GREEN)✓$(NC) Cleaned"
