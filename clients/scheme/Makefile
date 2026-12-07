# UN Scheme Client

.PHONY: test test-cli test-library test-integration test-functional test-key clean help test-os

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ Scheme Client: All 4 test modes complete$(NC)"

test-cli:
	@echo "━━━ CLI MODE ━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.scm" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.scm not found"; exit 1; fi
	@command -v guile > /dev/null || { echo "  $(RED)✗$(NC) CLI: guile not installed"; exit 1; }
	@guile --no-auto-compile -c '(call-with-input-file "$(SYNC_DIR)/src/un.scm" (lambda (p) (let loop ((x (read p))) (if (not (eof-object? x)) (loop (read p))))))' || { echo "  $(RED)✗$(NC) CLI: Syntax error in $(SYNC_DIR)/src/un.scm"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Syntax valid ($(SYNC_DIR)/src/un.scm)"

test-library:
	@echo "━━━ LIBRARY MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Library: no unit test suite for un.scm yet"

# Offline un key output + --buy-credit contract check (local mock API, no credentials)
test-key:
	@bash $(ROOT_DIR)/tests/key_output_cli.sh guile --no-auto-compile $(SYNC_DIR)/src/un.scm

test-integration:
	@echo "━━━ INTEGRATION MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Not implemented"

test-functional:
	@echo "━━━ FUNCTIONAL MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Not implemented"

# Offline: global --os flag request bodies against a local mock API (no credentials)
test-os:
	@bash $(ROOT_DIR)/tests/os_flag_cli.sh guile --no-auto-compile $(SYNC_DIR)/src/un.scm

clean:
	@echo "$(GREEN)✓$(NC) Cleaned"
