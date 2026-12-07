# UN AWK Client - Build and Test

.PHONY: all test test-cli test-library test-integration test-functional test-os test-key clean help

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN AWK Client - Build and Test"
	@echo ""
	@echo "  make test             All 4 test modes"
	@echo "  make test-cli         CLI mode"
	@echo "  make test-library     Library mode"
	@echo ""

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ AWK Client: All 4 test modes complete$(NC)"

test-cli:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "CLI MODE: Testing AWK CLI"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.awk" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.awk not found"; exit 1; fi
	@command -v gawk > /dev/null || { echo "  $(RED)✗$(NC) CLI: gawk not installed"; exit 1; }
	@gawk --pretty-print=/dev/null -f "$(SYNC_DIR)/src/un.awk" || { echo "  $(RED)✗$(NC) CLI: Syntax error in $(SYNC_DIR)/src/un.awk"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Syntax valid ($(SYNC_DIR)/src/un.awk)"

test-library:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "LIBRARY MODE: Testing AWK functions"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@PWD="$(CURDIR)" awk -f tests/test_library.awk || { echo "  $(RED)✗$(NC) Library: tests/test_library.awk failed"; exit 1; }
	@echo "  $(GREEN)✓$(NC) Library: tests/test_library.awk passed"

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
	@bash ../../tests/os_flag_cli.sh gawk -f sync/src/un.awk --

test-key:
	@bash ../../tests/key_output_cli.sh gawk -f sync/src/un.awk --

clean:
	@echo "$(GREEN)✓$(NC) Nothing to clean for AWK"
