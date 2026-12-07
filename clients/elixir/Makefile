# UN Elixir Client - Build and Test

.PHONY: test-os test-key all build test test-cli test-library test-integration test-functional clean help

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
ASYNC_DIR := async
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN Elixir Client - Build and Test"
	@echo ""
	@echo "  make build            Compile with mix"
	@echo "  make test             All 4 test modes"
	@echo ""

build:
	@if [ -f "$(SYNC_DIR)/mix.exs" ]; then \
		cd $(SYNC_DIR) && mix compile && echo "$(GREEN)✓$(NC) Sync SDK compiled"; \
	else echo "$(YELLOW)⊘$(NC) No mix.exs found"; fi

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ Elixir Client: All 4 test modes complete$(NC)"

test-cli:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "CLI MODE: Testing Elixir CLI"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.ex" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.ex not found"; exit 1; fi
	@command -v elixir > /dev/null || { echo "  $(RED)✗$(NC) CLI: elixir not installed"; exit 1; }
	@elixir -e 'File.read!("$(SYNC_DIR)/src/un.ex") |> Code.string_to_quoted!()' || { echo "  $(RED)✗$(NC) CLI: Syntax error in $(SYNC_DIR)/src/un.ex"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Syntax valid ($(SYNC_DIR)/src/un.ex)"

test-library:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "LIBRARY MODE: Testing Elixir modules"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "  $(YELLOW)⊘$(NC) Library: sync/tests/test_library.exs needs API credentials (not wired here)"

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
	@OS_FLAG_TIMEOUT=300 bash ../../tests/os_flag_cli.sh elixir $(SYNC_DIR)/src/un.ex

# Offline: un key output + --buy-credit against a local mock API (ticket #155)
test-key:
	@KEY_OUTPUT_TIMEOUT=300 bash ../../tests/key_output_cli.sh elixir $(SYNC_DIR)/src/un.ex

clean:
	@rm -rf $(SYNC_DIR)/_build $(ASYNC_DIR)/_build 2>/dev/null || true
	@echo "$(GREEN)✓$(NC) Cleaned Elixir artifacts"
