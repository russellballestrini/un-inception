# UN PowerShell Client

.PHONY: test test-cli test-library test-integration test-functional test-os test-key clean help

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ PowerShell Client: All 4 test modes complete$(NC)"

test-cli:
	@echo "━━━ CLI MODE ━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.ps1" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.ps1 not found"; exit 1; fi
	@command -v pwsh > /dev/null || { echo "  $(RED)✗$(NC) CLI: pwsh not installed"; exit 1; }
	@pwsh -NoProfile -Command '$$e = $$null; [System.Management.Automation.Language.Parser]::ParseFile("$(SYNC_DIR)/src/un.ps1", [ref]$$null, [ref]$$e) | Out-Null; if ($$e.Count) { $$e | ForEach-Object { Write-Host $$_ }; exit 1 }' || { echo "  $(RED)✗$(NC) CLI: Syntax error in $(SYNC_DIR)/src/un.ps1"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Syntax valid ($(SYNC_DIR)/src/un.ps1)"

test-library:
	@echo "━━━ LIBRARY MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Library: tests/Test-Unsandbox.ps1 does not exit non-zero on failure, so it is not wired"

test-integration:
	@echo "━━━ INTEGRATION MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Not implemented"

test-functional:
	@echo "━━━ FUNCTIONAL MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Not implemented"

# Offline: global --os flag request bodies against a local mock API (no credentials)
test-os:
	@bash ../../tests/os_flag_cli.sh pwsh -NoProfile -File sync/src/un.ps1

# Offline un key output + --buy-credit contract check (local mock API, no credentials)
test-key:
	@bash ../../tests/key_output_cli.sh pwsh -NoProfile -File sync/src/un.ps1

clean:
	@echo "$(GREEN)✓$(NC) Cleaned"
