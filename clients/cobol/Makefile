# UN COBOL Client

.PHONY: test test-cli test-library test-integration test-functional test-key clean help test-os

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ COBOL Client: All 4 test modes complete$(NC)"

test-cli:
	@echo "━━━ CLI MODE ━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.cob" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.cob not found"; exit 1; fi
	@command -v cobc > /dev/null || { echo "  $(RED)✗$(NC) CLI: cobc not installed"; exit 1; }
	@cobc -fsyntax-only "$(SYNC_DIR)/src/un.cob" || { echo "  $(RED)✗$(NC) CLI: Syntax error in $(SYNC_DIR)/src/un.cob"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Syntax valid ($(SYNC_DIR)/src/un.cob)"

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

# Offline: un key output + --buy-credit against a local mock API (ticket #155)
test-key:
	@tmp=$$(mktemp -d); \
	cobc -x -o $$tmp/un $(SYNC_DIR)/src/un.cob && bash $(ROOT_DIR)/tests/key_output_cli.sh $$tmp/un; rc=$$?; \
	rm -rf $$tmp; exit $$rc

# Offline: global --os flag request bodies against a local mock API (no credentials)
test-os:
	@tmp=$$(mktemp -d); trap 'rm -rf "$$tmp"' EXIT; \
	cobc -x -o "$$tmp/un" $(SYNC_DIR)/src/un.cob && bash $(ROOT_DIR)/tests/os_flag_cli.sh "$$tmp/un"

clean:
	@rm -f *.o *.so 2>/dev/null; echo "$(GREEN)✓$(NC) Cleaned"
