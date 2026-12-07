# UN TypeScript Client - Build and Test

.PHONY: all build test test-cli test-library test-integration test-functional test-os test-key clean help

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
ASYNC_DIR := async
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

# Type checker: pinned typescript + @types/node via npx (fails loudly if unavailable)
TSC := npx --yes -p typescript@5 -p @types/node tsc
TSC_FLAGS := --skipLibCheck --target es2022 --module nodenext --moduleResolution nodenext --types node

.DEFAULT_GOAL := help

help:
	@echo "UN TypeScript Client - Build and Test"
	@echo ""
	@echo "  make build            Compile TypeScript"
	@echo "  make test             All 4 test modes"
	@echo "  make test-cli         CLI mode"
	@echo "  make test-library     Library mode"
	@echo "  make test-os          Offline --os flag check (local mock API)"
	@echo "  make test-key         Offline un key output + --buy-credit check (local mock API)"
	@echo ""

build:
	@if [ -f "$(SYNC_DIR)/tsconfig.json" ]; then \
		cd $(SYNC_DIR) && npx tsc && echo "$(GREEN)✓$(NC) Sync SDK compiled"; \
	else echo "$(YELLOW)⊘$(NC) No tsconfig.json found"; fi

test: test-cli test-library test-os test-key test-integration test-functional
	@echo "$(GREEN)✓ TypeScript Client: All test modes complete$(NC)"

test-cli:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "CLI MODE: Testing TypeScript CLI"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.ts" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.ts not found"; exit 1; fi
	@$(TSC) --noEmit $(TSC_FLAGS) "$(SYNC_DIR)/src/un.ts" || { echo "  $(RED)✗$(NC) CLI: Type check failed (un.ts)"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Sync SDK type check passed"

test-library:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "LIBRARY MODE: Testing TypeScript imports"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@if [ -f "$(SYNC_DIR)/package.json" ]; then \
		cd $(SYNC_DIR) && npm test || { echo "  $(RED)✗$(NC) Library: npm test failed"; exit 1; }; \
		echo "  $(GREEN)✓$(NC) Library: tests passed"; \
	else echo "  $(YELLOW)SKIP$(NC) Library: no package.json / test suite in $(SYNC_DIR)"; fi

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
	@bash $(ROOT_DIR)/tests/os_flag_cli.sh node $(SYNC_DIR)/src/un.ts

test-key:
	@bash $(ROOT_DIR)/tests/key_output_cli.sh node $(SYNC_DIR)/src/un.ts

clean:
	@rm -rf $(SYNC_DIR)/dist $(ASYNC_DIR)/dist 2>/dev/null || true
	@echo "$(GREEN)✓$(NC) Cleaned TypeScript artifacts"
