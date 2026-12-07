# UN Fortran Client

.PHONY: test test-cli test-library test-integration test-functional test-key clean help test-os

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ Fortran Client: All 4 test modes complete$(NC)"

test-cli:
	@echo "━━━ CLI MODE ━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.f90" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.f90 not found"; exit 1; fi
	@command -v gfortran > /dev/null || { echo "  $(RED)✗$(NC) CLI: gfortran not installed"; exit 1; }
	@tmp=$$(mktemp -d); trap 'rm -rf "$$tmp"' EXIT; \
	gfortran -ffree-line-length-none -fsyntax-only -J "$$tmp" "$(SYNC_DIR)/src/un.f90" || { echo "  $(RED)✗$(NC) CLI: Syntax error in $(SYNC_DIR)/src/un.f90"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Syntax valid ($(SYNC_DIR)/src/un.f90)"

test-library:
	@echo "━━━ LIBRARY MODE ━━━"
	@bash tests/test_un.sh || { echo "  $(RED)✗$(NC) Library: tests/test_un.sh failed"; exit 1; }
	@echo "  $(GREEN)✓$(NC) Library: tests/test_un.sh passed"

test-integration:
	@echo "━━━ INTEGRATION MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Not implemented"

test-functional:
	@echo "━━━ FUNCTIONAL MODE ━━━"
	@echo "  $(YELLOW)⊘$(NC) Not implemented"

# Offline: un key output + --buy-credit against a local mock API (ticket #155)
test-key:
	@tmp=$$(mktemp -d); \
	gfortran -ffree-line-length-none -o $$tmp/un $(SYNC_DIR)/src/un.f90 && bash $(ROOT_DIR)/tests/key_output_cli.sh $$tmp/un; rc=$$?; \
	rm -rf $$tmp; exit $$rc

# Offline: global --os flag request bodies against a local mock API (no credentials)
test-os:
	@tmp=$$(mktemp -d); trap 'rm -rf "$$tmp"' EXIT; \
	gfortran -ffree-line-length-none -o "$$tmp/un" $(SYNC_DIR)/src/un.f90 && bash $(ROOT_DIR)/tests/os_flag_cli.sh "$$tmp/un"

clean:
	@rm -rf $(SYNC_DIR)/build 2>/dev/null; echo "$(GREEN)✓$(NC) Cleaned"
