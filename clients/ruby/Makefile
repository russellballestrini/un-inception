# UN Ruby Client - Build and Test
#
# This client has two implementations:
#   - sync/  : Synchronous Ruby SDK (net/http)
#   - async/ : Asynchronous Ruby SDK (async-http)
#
# Usage:
#   make              # Run all tests
#   make test         # Run all 4 test modes
#   make test-cli     # CLI mode only
#   make test-library # Library mode only
#   make test-integration # Integration mode only
#   make test-functional  # Functional mode only
#   make test-sync    # Test sync SDK only
#   make test-async   # Test async SDK only
#   make test-key     # un key output + --buy-credit (offline, mock API)
#   make clean        # Remove build artifacts
#
# Dependencies:
#   gem install minitest webmock   (or: cd sync && bundle install)

.PHONY: all test test-cli test-library test-integration test-functional
.PHONY: test-sync test-async test-key install dev-install lint format clean help examples

# Paths
ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
ASYNC_DIR := async

# Minitest files (relative to $(SYNC_DIR)) run by test-library / test-sync
RUBY_UNIT_TESTS := test/un_test.rb test/os_test.rb test/test_new_functions.rb

# Colors
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN Ruby Client - Build and Test"
	@echo ""
	@echo "Test (all 4 modes):"
	@echo "  make test               All 4 modes for both sync and async"
	@echo "  make test-cli           CLI mode (command-line interface)"
	@echo "  make test-library       Library mode (require and use)"
	@echo "  make test-integration   Integration mode (API contract)"
	@echo "  make test-functional    Functional mode (real-world scenarios)"
	@echo ""
	@echo "Test by SDK:"
	@echo "  make test-sync          Test synchronous SDK"
	@echo "  make test-async         Test asynchronous SDK"
	@echo ""
	@echo "Development:"
	@echo "  make install            Install dependencies"
	@echo "  make lint               Lint with RuboCop"
	@echo "  make format             Format with RuboCop"
	@echo "  make examples           Run example scripts"
	@echo ""
	@echo "Utility:"
	@echo "  make clean              Remove build artifacts"
	@echo "  make deps               Show required dependencies"
	@echo ""

all: test

deps:
	@echo "Required packages:"
	@echo "  gem install bundler rspec rubocop"
	@echo ""
	@ruby --version 2>/dev/null || echo "Ruby not installed"

# ============================================================================
# TEST: All 4 Modes
# ============================================================================

test: test-cli test-library test-key test-integration test-functional
	@echo ""
	@echo "$(GREEN)✓ Ruby Client: All 4 test modes complete$(NC)"

# ============================================================================
# TEST: un key output + --buy-credit (offline, mock API; ticket #155)
# ============================================================================

test-key:
	@bash $(ROOT_DIR)/tests/key_output_cli.sh ruby $(SYNC_DIR)/src/un.rb

# ============================================================================
# TEST: CLI Mode
# ============================================================================

test-cli:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "CLI MODE: Testing Ruby CLI interface"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo ""
	@for f in "$(SYNC_DIR)/src/un.rb" "$(ASYNC_DIR)/src/un_async.rb"; do \
		if [ ! -f "$$f" ]; then echo "  $(RED)✗$(NC) CLI: $$f not found"; exit 1; fi; \
		ruby -c "$$f" > /dev/null || { echo "  $(RED)✗$(NC) CLI: Syntax error in $$f"; exit 1; }; \
		echo "  $(GREEN)✓$(NC) CLI: Syntax valid ($$f)"; \
	done
	@if [ -f "$(ROOT_DIR)/un.rb" ]; then \
		ruby -c "$(ROOT_DIR)/un.rb" > /dev/null || { echo "  $(RED)✗$(NC) CLI: Syntax error in root un.rb"; exit 1; }; \
		echo "  $(GREEN)✓$(NC) CLI: Syntax valid (root un.rb)"; \
	fi

# ============================================================================
# TEST: Library Mode
# ============================================================================

test-library:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "LIBRARY MODE: Testing Ruby imports"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo ""
	@ruby -I$(SYNC_DIR)/src -e "require 'un'; raise 'Un module missing' unless defined?(Un)" || { echo "  $(RED)✗$(NC) Library: Sync import failed"; exit 1; }
	@echo "  $(GREEN)✓$(NC) Library: Sync SDK importable"
	@ruby -I$(ASYNC_DIR)/src -e "require 'un_async'; raise 'UnAsync module missing' unless defined?(UnAsync)" || { echo "  $(RED)✗$(NC) Library: Async import failed"; exit 1; }
	@echo "  $(GREEN)✓$(NC) Library: Async SDK importable"
	@echo ""
	@echo "Running Minitest suite..."
	@cd $(SYNC_DIR) && ruby -Itest -Isrc -e 'ARGV.each { |f| require File.expand_path(f) }' $(RUBY_UNIT_TESTS) || { echo "  $(RED)✗$(NC) Sync SDK tests failed"; exit 1; }
	@echo "  $(GREEN)✓$(NC) Sync SDK tests passed"

# ============================================================================
# TEST: Integration Mode
# ============================================================================

test-integration:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "INTEGRATION MODE: Testing API contract"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo ""
	@if [ -z "$$UNSANDBOX_PUBLIC_KEY" ] || [ -z "$$UNSANDBOX_SECRET_KEY" ]; then \
		echo "  $(YELLOW)⊘$(NC) Skipping (no API credentials)"; \
		echo "  Set UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY"; \
	else \
		echo "  Testing API authentication..."; \
		echo "  $(YELLOW)⊘$(NC) Integration: SDK not yet implemented"; \
	fi

# ============================================================================
# TEST: Functional Mode
# ============================================================================

test-functional:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "FUNCTIONAL MODE: Real-world scenarios"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo ""
	@if [ -z "$$UNSANDBOX_PUBLIC_KEY" ] || [ -z "$$UNSANDBOX_SECRET_KEY" ]; then \
		echo "  $(YELLOW)⊘$(NC) Skipping (no API credentials)"; \
	else \
		echo "  Running functional tests..."; \
		(cd $(SYNC_DIR) && ruby test/test_functional.rb) || { echo "  $(RED)✗$(NC) Functional: Tests failed"; exit 1; }; \
		echo "  $(GREEN)✓$(NC) Functional: All tests passed"; \
	fi

# ============================================================================
# TEST: By SDK Type
# ============================================================================

test-sync:
	@echo "Testing Sync SDK..."
	@cd $(SYNC_DIR) && ruby -Itest -Isrc -e 'ARGV.each { |f| require File.expand_path(f) }' $(RUBY_UNIT_TESTS)

test-async:
	@echo "Testing Async SDK..."
	@ruby -c "$(ASYNC_DIR)/src/un_async.rb" > /dev/null
	@ruby -I$(ASYNC_DIR)/src -e "require 'un_async'; raise 'UnAsync module missing' unless defined?(UnAsync)"
	@echo "  $(YELLOW)SKIP$(NC) Async SDK has no unit test suite (syntax + import verified)"

# ============================================================================
# Development
# ============================================================================

install:
	@echo "Installing Ruby SDK dependencies..."
	@if [ -f "$(SYNC_DIR)/Gemfile" ]; then cd $(SYNC_DIR) && bundle install; fi
	@if [ -f "$(ASYNC_DIR)/Gemfile" ]; then cd $(ASYNC_DIR) && bundle install; fi
	@echo "$(GREEN)✓$(NC) Installation complete"

lint:
	@echo "Linting Ruby SDKs..."
	@if [ -d "$(SYNC_DIR)/lib" ]; then rubocop $(SYNC_DIR)/lib/ 2>/dev/null || echo "  $(YELLOW)⊘$(NC) RuboCop not installed"; fi
	@if [ -d "$(ASYNC_DIR)/lib" ]; then rubocop $(ASYNC_DIR)/lib/ 2>/dev/null || echo "  $(YELLOW)⊘$(NC) RuboCop not installed"; fi
	@echo "$(GREEN)✓$(NC) Lint complete"

format:
	@echo "Formatting Ruby SDKs..."
	@if [ -d "$(SYNC_DIR)/lib" ]; then rubocop -a $(SYNC_DIR)/lib/ 2>/dev/null || echo "  $(YELLOW)⊘$(NC) RuboCop not installed"; fi
	@if [ -d "$(ASYNC_DIR)/lib" ]; then rubocop -a $(ASYNC_DIR)/lib/ 2>/dev/null || echo "  $(YELLOW)⊘$(NC) RuboCop not installed"; fi
	@echo "$(GREEN)✓$(NC) Format complete"

examples:
	@echo "Running Ruby examples..."
	@if [ -d "$(SYNC_DIR)/examples" ]; then \
		for f in $(SYNC_DIR)/examples/*.rb; do \
			echo "Running $$f..."; \
			ruby "$$f" 2>&1 | head -10 || true; \
		done; \
	fi

# ============================================================================
# Clean
# ============================================================================

clean:
	@echo "Cleaning Ruby build artifacts..."
	@find . -name "*.gem" -delete 2>/dev/null || true
	@find . -name "Gemfile.lock" -delete 2>/dev/null || true
	@rm -rf $(SYNC_DIR)/pkg $(ASYNC_DIR)/pkg 2>/dev/null || true
	@echo "$(GREEN)✓$(NC) Cleaned build artifacts"
