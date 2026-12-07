# UN Common Lisp Client - Build and Test

.PHONY: all test test-cli test-library test-integration test-functional test-key clean help test-os

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN Common Lisp Client - Build and Test"
	@echo ""
	@echo "  make test             All 4 test modes"
	@echo "  make test-cli         CLI mode"
	@echo "  make test-library     Library mode"
	@echo ""

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ Lisp Client: All 4 test modes complete$(NC)"

test-cli:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "CLI MODE: Testing Common Lisp CLI"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@if [ ! -f "$(SYNC_DIR)/src/un.lisp" ]; then echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.lisp not found"; exit 1; fi
	@command -v sbcl > /dev/null || { echo "  $(RED)✗$(NC) CLI: sbcl not installed (apt install sbcl)"; exit 1; }
	@tmp=$$(mktemp -d); trap 'rm -rf "$$tmp"' EXIT; \
	sbcl --noinform --non-interactive --eval '(require :asdf)' --eval '(require :sb-posix)' \
		--eval "(multiple-value-bind (out warn fail) (compile-file \"$(SYNC_DIR)/src/un.lisp\" :output-file \"$$tmp/un.fasl\") (declare (ignore warn)) (sb-ext:exit :code (if (and out (not fail)) 0 1)))" \
		|| { echo "  $(RED)✗$(NC) CLI: $(SYNC_DIR)/src/un.lisp failed to compile"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Compiles without errors or warnings ($(SYNC_DIR)/src/un.lisp)"

test-library:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "LIBRARY MODE: Testing Lisp package"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "  $(YELLOW)⊘$(NC) Library: Use ASDF/Quicklisp for package management"

# Offline un key output + --buy-credit contract check (local mock API, no credentials)
test-key:
	@bash $(ROOT_DIR)/tests/key_output_cli.sh sbcl --script $(SYNC_DIR)/src/un.lisp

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
	@bash $(ROOT_DIR)/tests/os_flag_cli.sh sbcl --script $(SYNC_DIR)/src/un.lisp

clean:
	rm -f *.fasl *.fas *.lib
	@echo "$(GREEN)✓$(NC) Cleaned Lisp artifacts"
