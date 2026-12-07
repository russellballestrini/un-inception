# UN Groovy Client

.PHONY: test test-cli test-library test-integration test-functional test-os test-key clean help

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ Groovy Client: All 4 test modes complete$(NC)"

test-cli:
	@echo "━━━ CLI MODE ━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.groovy" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.groovy not found"; exit 1; fi
	@command -v groovyc > /dev/null || { echo "  $(RED)✗$(NC) CLI: groovyc not installed"; exit 1; }
	@tmp=$$(mktemp -d); trap 'rm -rf "$$tmp"' EXIT; \
	groovyc -d "$$tmp" "$(SYNC_DIR)/src/un.groovy" || { echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.groovy failed to compile"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Compiles ($(SYNC_DIR)/src/un.groovy)"

test-library:
	@echo "━━━ LIBRARY MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Library: no gradle project; sync/tests/UnTest.groovy not wired"

test-os:
	@echo "━━━ --os FLAG (offline, local mock API) ━━━"
	@OS_FLAG_TIMEOUT=$${OS_FLAG_TIMEOUT:-120} bash $(ROOT_DIR)/tests/os_flag_cli.sh groovy $(SYNC_DIR)/src/un.groovy

test-key:
	@echo "━━━ un key output + --buy-credit (offline, local mock API) ━━━"
	@KEY_OUTPUT_TIMEOUT=$${KEY_OUTPUT_TIMEOUT:-120} bash $(ROOT_DIR)/tests/key_output_cli.sh groovy $(SYNC_DIR)/src/un.groovy

test-integration:
	@echo "━━━ INTEGRATION MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Not implemented"

test-functional:
	@echo "━━━ FUNCTIONAL MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Not implemented"

clean:
	@rm -rf $(SYNC_DIR)/build 2>/dev/null; echo "$(GREEN)✓$(NC) Cleaned"
