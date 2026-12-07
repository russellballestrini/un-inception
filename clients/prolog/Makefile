# UN Prolog Client

.PHONY: test test-cli test-library test-integration test-functional test-os test-key clean help

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ Prolog Client: All 4 test modes complete$(NC)"

test-cli:
	@echo "━━━ CLI MODE ━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.pro" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.pro not found"; exit 1; fi
	@command -v swipl > /dev/null || { echo "  $(RED)✗$(NC) CLI: swipl not installed"; exit 1; }
	@out=$$(swipl -q -g halt -s "$(SYNC_DIR)/src/un.pro" 2>&1); rc=$$?; \
	if [ $$rc -ne 0 ] || printf '%s\n' "$$out" | grep -qE '^(ERROR|Warning):'; then \
		printf '%s\n' "$$out"; echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.pro failed to load cleanly"; exit 1; \
	fi
	@echo "  $(GREEN)✓$(NC) CLI: Loads cleanly ($(SYNC_DIR)/src/un.pro)"

test-library:
	@echo "━━━ LIBRARY MODE ━━━"
	@bash tests/test_un.sh || { echo "  $(RED)✗$(NC) Library: tests/test_un.sh failed"; exit 1; }
	@echo "  $(GREEN)✓$(NC) Library: tests/test_un.sh passed"

test-integration:
	@echo "━━━ INTEGRATION MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Not implemented"

test-functional:
	@echo "━━━ FUNCTIONAL MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Not implemented"

# Offline: global --os flag request bodies against a local mock (no credentials)
test-os:
	@bash ../../tests/os_flag_cli.sh swipl $(SYNC_DIR)/src/un.pro

# Offline: un key output + --buy-credit against a local mock API (ticket #155)
test-key:
	@bash ../../tests/key_output_cli.sh swipl $(SYNC_DIR)/src/un.pro

clean:
	@echo "$(GREEN)✓$(NC) Cleaned"
