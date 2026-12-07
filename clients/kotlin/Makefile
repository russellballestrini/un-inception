# UN Kotlin Client - Build and Test

.PHONY: all build test test-cli test-library test-integration test-functional test-key clean help test-os

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
ASYNC_DIR := async
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN Kotlin Client - Build and Test"
	@echo ""
	@echo "  make build            Compile Kotlin"
	@echo "  make test             All 4 test modes"
	@echo "  make test-key         un key output + --buy-credit (offline, needs kotlinc)"
	@echo ""

build:
	@if [ -f "$(SYNC_DIR)/build.gradle.kts" ]; then \
		cd $(SYNC_DIR) && gradle build -q && echo "$(GREEN)✓$(NC) Sync SDK compiled"; \
	elif [ -f "$(SYNC_DIR)/pom.xml" ]; then \
		cd $(SYNC_DIR) && mvn compile -q && echo "$(GREEN)✓$(NC) Sync SDK compiled"; \
	else echo "$(YELLOW)⊘$(NC) No build config found"; fi

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ Kotlin Client: All 4 test modes complete$(NC)"

test-cli:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "CLI MODE: Testing Kotlin CLI"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.kt" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.kt not found"; exit 1; fi
	@command -v kotlinc > /dev/null || { echo "  $(RED)✗$(NC) CLI: kotlinc not installed"; exit 1; }
	@tmp=$$(mktemp -d); trap 'rm -rf "$$tmp"' EXIT; \
	kotlinc "$(SYNC_DIR)/src/un.kt" -d "$$tmp" || { echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.kt failed to compile"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Compiles ($(SYNC_DIR)/src/un.kt)"

test-library:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "LIBRARY MODE: Testing Kotlin classes"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "  $(YELLOW)⊘$(NC) Library: no gradle project; sync/tests/UnTest.kt (JUnit) not wired"

# un key output + --buy-credit (offline, local mock API; ticket #155). Needs kotlinc.
test-key:
	@KEY_OUTPUT_TIMEOUT=$${KEY_OUTPUT_TIMEOUT:-300} bash $(ROOT_DIR)/tests/key_output_cli.sh kotlinc -script $(SYNC_DIR)/src/un.kt --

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

# Offline: global --os flag request bodies against a local mock API (no credentials). Needs kotlinc.
test-os:
	@OS_FLAG_TIMEOUT=$${OS_FLAG_TIMEOUT:-300} bash $(ROOT_DIR)/tests/os_flag_cli.sh kotlinc -script $(SYNC_DIR)/src/un.kt --

clean:
	@rm -rf $(SYNC_DIR)/build $(ASYNC_DIR)/build 2>/dev/null || true
	@echo "$(GREEN)✓$(NC) Cleaned Kotlin artifacts"
