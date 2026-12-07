# UN Bash Client - Build and Test
#
# Usage:
#   make test         # Run all 4 test modes
#   make test-cli     # CLI mode only
#   make test-library # Library mode only
#   make test-integration # Integration mode only
#   make test-functional  # Functional mode only

.PHONY: all test test-cli test-library test-integration test-functional test-os test-key clean help

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN Bash Client - Build and Test"
	@echo ""
	@echo "  make test             All 4 test modes"
	@echo "  make test-cli         CLI mode"
	@echo "  make test-library     Library mode (source functions)"
	@echo "  make test-integration Integration mode"
	@echo "  make test-functional  Functional mode"
	@echo "  make lint             Lint with shellcheck"
	@echo ""

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ Bash Client: All 4 test modes complete$(NC)"

test-cli:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "CLI MODE: Testing Bash CLI"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.sh" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.sh not found"; exit 1; fi
	@command -v bash > /dev/null || { echo "  $(RED)✗$(NC) CLI: bash not installed"; exit 1; }
	@bash -n "$(SYNC_DIR)/src/un.sh" || { echo "  $(RED)✗$(NC) CLI: Syntax error in $(SYNC_DIR)/src/un.sh"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Syntax valid ($(SYNC_DIR)/src/un.sh)"

test-library:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "LIBRARY MODE: Testing Bash functions"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@bash tests/test_library.sh || { echo "  $(RED)✗$(NC) Library: tests/test_library.sh failed"; exit 1; }
	@echo "  $(GREEN)✓$(NC) Library: tests/test_library.sh passed"

test-integration:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "INTEGRATION MODE: Testing API contract"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@if [ -z "$$UNSANDBOX_PUBLIC_KEY" ] || [ -z "$$UNSANDBOX_SECRET_KEY" ]; then \
		echo "  $(YELLOW)⊘$(NC) Skipping (no API credentials)"; \
	else \
		echo "  $(YELLOW)⊘$(NC) Integration: Not yet implemented"; \
	fi

test-functional:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "FUNCTIONAL MODE: Real-world scenarios"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@if [ -z "$$UNSANDBOX_PUBLIC_KEY" ] || [ -z "$$UNSANDBOX_SECRET_KEY" ]; then \
		echo "  $(YELLOW)⊘$(NC) Skipping (no API credentials)"; \
	else \
		echo "  $(YELLOW)⊘$(NC) Functional: Not yet implemented"; \
	fi

lint:
	@echo "Linting Bash..."
	@command -v shellcheck > /dev/null || { echo "  $(RED)✗$(NC) shellcheck not installed"; exit 1; }
	@shellcheck "$(SYNC_DIR)/src/un.sh"

# Offline: global --os flag request bodies against a local mock API (no credentials)
test-os:
	@bash ../../tests/os_flag_cli.sh bash sync/src/un.sh

test-key:
	@bash ../../tests/key_output_cli.sh bash sync/src/un.sh

clean:
	@echo "$(GREEN)✓$(NC) Nothing to clean for Bash"
