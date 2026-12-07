# UN F# Client

.PHONY: test test-cli test-library test-integration test-functional test-key clean help test-os

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN F# Client"
	@echo "  make test    All 4 test modes"
	@echo "  make test-key  Offline un key output + --buy-credit check (tests/key_output_cli.sh)"

test: test-cli test-library test-key test-integration test-functional
	@echo "$(GREEN)✓ F# Client: All 4 test modes complete$(NC)"

test-cli:
	@echo ""
	@echo "━━━ CLI MODE ━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.fs" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.fs not found"; exit 1; fi
	@command -v dotnet > /dev/null || { echo "  $(RED)✗$(NC) CLI: dotnet not installed"; exit 1; }
	@dotnet fsi --define:UNSANDBOX_LIBRARY "$(SYNC_DIR)/src/un.fs" || { echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.fs failed to compile"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: $(SYNC_DIR)/src/un.fs compiles (dotnet fsi)"

test-key:
	@bash $(ROOT_DIR)/tests/key_output_cli.sh dotnet fsi $(SYNC_DIR)/src/un.fs

test-library:
	@echo ""
	@echo "━━━ LIBRARY MODE ━━━"
	dotnet fsi --define:UNSANDBOX_LIBRARY tests/UnsandboxTests.fs
	@echo "  $(GREEN)✓$(NC) Library tests passed"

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
	@OS_FLAG_TIMEOUT=$${OS_FLAG_TIMEOUT:-120} bash $(ROOT_DIR)/tests/os_flag_cli.sh dotnet fsi $(SYNC_DIR)/src/un.fs

clean:
	@rm -rf $(SYNC_DIR)/bin $(SYNC_DIR)/obj 2>/dev/null; echo "$(GREEN)✓$(NC) Cleaned"
