# UN Raku Client

.PHONY: test test-cli test-library test-integration test-functional test-os test-key clean help

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ Raku Client: All 4 test modes complete$(NC)"

test-cli:
	@echo "━━━ CLI MODE ━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.raku" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.raku not found"; exit 1; fi
	@command -v raku > /dev/null || { echo "  $(RED)✗$(NC) CLI: raku not installed"; exit 1; }
	@raku -c "$(SYNC_DIR)/src/un.raku" > /dev/null || { echo "  $(RED)✗$(NC) CLI: Syntax error in $(SYNC_DIR)/src/un.raku"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Syntax valid ($(SYNC_DIR)/src/un.raku)"

test-library:
	@echo "━━━ LIBRARY MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Library: no zef test suite for un.raku yet"

test-integration:
	@echo "━━━ INTEGRATION MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Not implemented"

test-functional:
	@echo "━━━ FUNCTIONAL MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Not implemented"

# Offline: global --os flag request bodies against a local mock API (no credentials)
test-os:
	@bash ../../tests/os_flag_cli.sh raku sync/src/un.raku

# Offline: un key output + --buy-credit against a local mock API (ticket #155)
test-key:
	@bash ../../tests/key_output_cli.sh raku sync/src/un.raku

clean:
	@rm -rf $(SYNC_DIR)/.precomp 2>/dev/null; echo "$(GREEN)✓$(NC) Cleaned"
