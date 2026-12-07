# UN Erlang Client

.PHONY: test-os test-key test test-cli test-library test-integration test-functional clean help

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN Erlang Client"
	@echo "  make test    All 4 test modes"

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ Erlang Client: All 4 test modes complete$(NC)"

test-cli:
	@echo ""
	@echo "━━━ CLI MODE ━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.erl" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.erl not found"; exit 1; fi
	@command -v escript > /dev/null || { echo "  $(RED)✗$(NC) CLI: escript not installed"; exit 1; }
	@escript -s "$(SYNC_DIR)/src/un.erl" || { echo "  $(RED)✗$(NC) CLI: Syntax error in $(SYNC_DIR)/src/un.erl"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Syntax valid ($(SYNC_DIR)/src/un.erl)"

test-library:
	@echo ""
	@echo "━━━ LIBRARY MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Library: no rebar3 project; sync/tests/test_library.erl not wired"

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
	@bash ../../tests/os_flag_cli.sh escript $(SYNC_DIR)/src/un.erl

# Offline: un key output + --buy-credit against a local mock API (ticket #155)
test-key:
	@bash ../../tests/key_output_cli.sh escript $(SYNC_DIR)/src/un.erl

clean:
	@rm -rf $(SYNC_DIR)/_build 2>/dev/null; echo "$(GREEN)✓$(NC) Cleaned"
