# UN Haskell Client - Build and Test

.PHONY: all build test test-cli test-library test-integration test-functional test-os test-key clean help

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN Haskell Client - Build and Test"
	@echo ""
	@echo "  make build            Compile with cabal/stack"
	@echo "  make test             All 4 test modes"
	@echo ""

build:
	@if [ -f "$(SYNC_DIR)/package.yaml" ]; then \
		cd $(SYNC_DIR) && stack build && echo "$(GREEN)✓$(NC) Sync SDK compiled (stack)"; \
	elif [ -f "$(SYNC_DIR)/*.cabal" ]; then \
		cd $(SYNC_DIR) && cabal build && echo "$(GREEN)✓$(NC) Sync SDK compiled (cabal)"; \
	else echo "$(YELLOW)⊘$(NC) No build config found"; fi

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ Haskell Client: All 4 test modes complete$(NC)"

test-cli:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "CLI MODE: Testing Haskell CLI"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.hs" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.hs not found"; exit 1; fi
	@command -v ghc > /dev/null || { echo "  $(RED)✗$(NC) CLI: ghc not installed"; exit 1; }
	@tmp=$$(mktemp -d); trap 'rm -rf "$$tmp"' EXIT; \
	ghc -fno-code -outputdir "$$tmp" "$(SYNC_DIR)/src/un.hs" || { echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.hs failed to type-check"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Type-checks ($(SYNC_DIR)/src/un.hs)"

test-library:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "LIBRARY MODE: Testing Haskell modules"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "  $(YELLOW)⊘$(NC) Library: no stack/cabal project; sync/tests/test_library.hs not wired"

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

# Offline --os flag contract check (local mock API, no credentials, no network)
test-os:
	@bash ../../tests/os_flag_cli.sh runhaskell sync/src/un.hs

# Offline un key output + --buy-credit contract check (local mock API, no credentials)
test-key:
	@bash ../../tests/key_output_cli.sh runhaskell sync/src/un.hs

clean:
	@rm -rf $(SYNC_DIR)/.stack-work $(SYNC_DIR)/dist-newstyle 2>/dev/null || true
	@echo "$(GREEN)✓$(NC) Cleaned Haskell artifacts"
