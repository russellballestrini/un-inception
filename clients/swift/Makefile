# UN Swift Client - Build and Test

.PHONY: all build test test-cli test-library test-integration test-functional test-os test-key clean help

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN Swift Client - Build and Test"
	@echo ""
	@echo "  make build            Compile with swift build"
	@echo "  make test             All 4 test modes"
	@echo "  make test-os          Offline --os flag check (tests/os_flag_cli.sh)"
	@echo "  make test-key         Offline un key output + --buy-credit check (tests/key_output_cli.sh)"
	@echo ""

build:
	@if [ -f "$(SYNC_DIR)/Package.swift" ]; then \
		cd $(SYNC_DIR) && swift build && echo "$(GREEN)✓$(NC) Sync SDK compiled"; \
	else echo "$(YELLOW)⊘$(NC) No Package.swift found"; fi

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ Swift Client: All 4 test modes complete$(NC)"

test-cli:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "CLI MODE: Testing Swift CLI"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.swift" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.swift not found"; exit 1; fi
	@command -v swiftc > /dev/null || { echo "  $(RED)✗$(NC) CLI: swiftc not installed"; exit 1; }
	@swiftc -parse-as-library -typecheck "$(SYNC_DIR)/src/un.swift" || { echo "  $(RED)✗$(NC) CLI: Syntax error in $(SYNC_DIR)/src/un.swift"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Syntax valid ($(SYNC_DIR)/src/un.swift)"

test-library:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "LIBRARY MODE: Testing Swift modules"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "  $(YELLOW)⊘$(NC) Library: no Package.swift / XCTest suite yet"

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

test-os:
	swiftc -parse-as-library -o un-swift $(SYNC_DIR)/src/un.swift
	@bash ../../tests/os_flag_cli.sh ./un-swift

test-key:
	swiftc -parse-as-library -o un-swift $(SYNC_DIR)/src/un.swift
	@bash ../../tests/key_output_cli.sh ./un-swift

clean:
	@rm -rf $(SYNC_DIR)/.build un-swift 2>/dev/null || true
	@echo "$(GREEN)✓$(NC) Cleaned Swift artifacts"
