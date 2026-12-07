# UN Zig Client

.PHONY: test test-cli test-library test-integration test-functional test-key clean help test-os

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN Zig Client"
	@echo "  make test    All 4 test modes"
	@echo "  make test-key  Offline un key output + --buy-credit check (tests/key_output_cli.sh)"

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ Zig Client: All 4 test modes complete$(NC)"

test-cli:
	@echo ""
	@echo "━━━ CLI MODE ━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.zig" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.zig not found"; exit 1; fi
	@command -v zig > /dev/null || { echo "  $(RED)✗$(NC) CLI: zig not installed"; exit 1; }
	@zig ast-check "$(SYNC_DIR)/src/un.zig" || { echo "  $(RED)✗$(NC) CLI: Syntax error in $(SYNC_DIR)/src/un.zig"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Syntax valid ($(SYNC_DIR)/src/un.zig)"

test-library:
	@echo ""
	@echo "━━━ LIBRARY MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Library: no build.zig; sync/tests/test_un.zig not wired"

test-key:
	@zig build-exe $(SYNC_DIR)/src/un.zig -lc -femit-bin=un-zig-key
	@bash $(ROOT_DIR)/tests/key_output_cli.sh ./un-zig-key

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
	@zig build-exe $(SYNC_DIR)/src/un.zig -lc -femit-bin=un-zig-os
	@bash $(ROOT_DIR)/tests/os_flag_cli.sh ./un-zig-os

clean:
	@rm -rf $(SYNC_DIR)/zig-cache $(SYNC_DIR)/zig-out un-zig-key un-zig-key.o un-zig-os un-zig-os.o 2>/dev/null; echo "$(GREEN)✓$(NC) Cleaned"
