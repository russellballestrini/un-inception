# UN R Client - Build and Test

.PHONY: test test-cli test-library test-integration test-functional test-os test-key clean help

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN R Client"
	@echo "  make test    All 4 test modes"

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ R Client: All 4 test modes complete$(NC)"

test-cli:
	@echo ""
	@echo "━━━ CLI MODE ━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.r" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.r not found"; exit 1; fi
	@command -v Rscript > /dev/null || { echo "  $(RED)✗$(NC) CLI: Rscript not installed"; exit 1; }
	@Rscript --vanilla -e 'invisible(parse(file = "$(SYNC_DIR)/src/un.r"))' || { echo "  $(RED)✗$(NC) CLI: Syntax error in $(SYNC_DIR)/src/un.r"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Syntax valid ($(SYNC_DIR)/src/un.r)"

test-library:
	@echo ""
	@echo "━━━ LIBRARY MODE ━━━"
	@command -v Rscript > /dev/null || { echo "  $(RED)✗$(NC) Library: Rscript not installed"; exit 1; }
	@Rscript tests/test_un.r || { echo "  $(RED)✗$(NC) Library: tests/test_un.r failed"; exit 1; }
	@echo "  $(GREEN)✓$(NC) Library: tests/test_un.r passed"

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
	@bash ../../tests/os_flag_cli.sh Rscript sync/src/un.r

# Offline: un key output + --buy-credit against a local mock API (ticket #155)
test-key:
	@bash ../../tests/key_output_cli.sh Rscript sync/src/un.r

clean:
	@rm -f $(SYNC_DIR)/*.Rcheck 2>/dev/null; echo "$(GREEN)✓$(NC) Cleaned"
