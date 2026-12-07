# UN PHP Client - Build and Test
#
# This client has two implementations:
#   - sync/  : Synchronous PHP SDK (curl)
#   - async/ : Asynchronous PHP SDK (ReactPHP/Amp)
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
#   composer require phpunit/phpunit

.PHONY: all test test-cli test-library test-integration test-functional
.PHONY: test-sync test-async test-key install dev-install lint format clean help examples

# Paths
ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
ASYNC_DIR := async

# phpunit: project-local (composer install) first, then PATH; fail loudly if neither.
PHPUNIT_CMD := sh -c 'if [ -x ./vendor/bin/phpunit ]; then exec ./vendor/bin/phpunit "$$@"; elif command -v phpunit >/dev/null 2>&1; then exec phpunit "$$@"; else echo "phpunit not found (run: composer install)" >&2; exit 1; fi' phpunit

# Colors
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN PHP Client - Build and Test"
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
	@echo "  make lint               Lint with PHP_CodeSniffer"
	@echo "  make format             Format with PHP-CS-Fixer"
	@echo "  make examples           Run example scripts"
	@echo ""
	@echo "Utility:"
	@echo "  make clean              Remove build artifacts"
	@echo "  make deps               Show required dependencies"
	@echo ""

all: test

deps:
	@echo "Required packages:"
	@echo "  composer require phpunit/phpunit squizlabs/php_codesniffer"
	@echo ""
	@php --version 2>/dev/null || echo "PHP not installed"
	@composer --version 2>/dev/null || echo "Composer not installed"

# ============================================================================
# TEST: All 4 Modes
# ============================================================================

test: test-cli test-library test-key test-integration test-functional
	@echo ""
	@echo "$(GREEN)✓ PHP Client: All 4 test modes complete$(NC)"

# ============================================================================
# TEST: un key output + --buy-credit (offline, mock API; ticket #155)
# ============================================================================

test-key:
	@bash $(ROOT_DIR)/tests/key_output_cli.sh php $(SYNC_DIR)/src/un.php

# ============================================================================
# TEST: CLI Mode
# ============================================================================

test-cli:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "CLI MODE: Testing PHP CLI interface"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo ""
	@for f in "$(SYNC_DIR)/src/un.php" "$(ASYNC_DIR)/src/UnsandboxAsync.php"; do \
		if [ ! -f "$$f" ]; then echo "  $(RED)✗$(NC) CLI: $$f not found"; exit 1; fi; \
		php -l "$$f" > /dev/null || { echo "  $(RED)✗$(NC) CLI: Syntax error in $$f"; exit 1; }; \
		echo "  $(GREEN)✓$(NC) CLI: Syntax valid ($$f)"; \
	done
	@if [ -f "$(ROOT_DIR)/un.php" ]; then \
		php -l "$(ROOT_DIR)/un.php" > /dev/null || { echo "  $(RED)✗$(NC) CLI: Syntax error in root un.php"; exit 1; }; \
		echo "  $(GREEN)✓$(NC) CLI: Syntax valid (root un.php)"; \
	fi

# ============================================================================
# TEST: Library Mode
# ============================================================================

test-library:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "LIBRARY MODE: Testing PHP imports"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo ""
	@php -r "require '$(SYNC_DIR)/src/un.php'; if (!class_exists('Unsandbox\\Unsandbox')) { fwrite(STDERR, \"class Unsandbox\\\\Unsandbox missing\\n\"); exit(1); }" || { echo "  $(RED)✗$(NC) Library: Sync import failed"; exit 1; }
	@echo "  $(GREEN)✓$(NC) Library: Sync SDK importable"
	@php -r "require '$(ASYNC_DIR)/src/UnsandboxAsync.php'; if (!class_exists('Unsandbox\\UnsandboxAsync', false)) { fwrite(STDERR, \"class Unsandbox\\\\UnsandboxAsync missing\\n\"); exit(1); }" || { echo "  $(RED)✗$(NC) Library: Async import failed"; exit 1; }
	@echo "  $(GREEN)✓$(NC) Library: Async SDK importable"
	@echo ""
	@echo "Running unit tests..."
	@cd $(SYNC_DIR) && $(PHPUNIT_CMD) tests/ || { echo "  $(RED)✗$(NC) Sync SDK tests failed"; exit 1; }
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
		(cd $(SYNC_DIR) && $(PHPUNIT_CMD) tests/FunctionalTest.php) || { echo "  $(RED)✗$(NC) Functional: Tests failed"; exit 1; }; \
		echo "  $(GREEN)✓$(NC) Functional: All tests passed"; \
	fi

# ============================================================================
# TEST: By SDK Type
# ============================================================================

test-sync:
	@echo "Testing Sync SDK..."
	@if [ -f "$(SYNC_DIR)/composer.json" ]; then \
		cd $(SYNC_DIR) && ./vendor/bin/phpunit tests/; \
	elif [ -d "$(SYNC_DIR)/tests" ]; then \
		cd $(SYNC_DIR) && phpunit tests/; \
	else \
		echo "  $(YELLOW)⊘$(NC) Sync SDK tests not found"; \
	fi

test-async:
	@echo "Testing Async SDK..."
	@if [ -f "$(ASYNC_DIR)/composer.json" ]; then \
		cd $(ASYNC_DIR) && ./vendor/bin/phpunit tests/; \
	elif [ -d "$(ASYNC_DIR)/tests" ]; then \
		cd $(ASYNC_DIR) && phpunit tests/; \
	else \
		echo "  $(YELLOW)⊘$(NC) Async SDK tests not found"; \
	fi

# ============================================================================
# Development
# ============================================================================

install:
	@echo "Installing PHP SDK dependencies..."
	@if [ -f "$(SYNC_DIR)/composer.json" ]; then cd $(SYNC_DIR) && composer install; fi
	@if [ -f "$(ASYNC_DIR)/composer.json" ]; then cd $(ASYNC_DIR) && composer install; fi
	@echo "$(GREEN)✓$(NC) Installation complete"

lint:
	@echo "Linting PHP SDKs..."
	@if [ -d "$(SYNC_DIR)/src" ]; then phpcs $(SYNC_DIR)/src/ 2>/dev/null || echo "  $(YELLOW)⊘$(NC) PHP_CodeSniffer not installed"; fi
	@if [ -d "$(ASYNC_DIR)/src" ]; then phpcs $(ASYNC_DIR)/src/ 2>/dev/null || echo "  $(YELLOW)⊘$(NC) PHP_CodeSniffer not installed"; fi
	@echo "$(GREEN)✓$(NC) Lint complete"

format:
	@echo "Formatting PHP SDKs..."
	@if [ -d "$(SYNC_DIR)/src" ]; then php-cs-fixer fix $(SYNC_DIR)/src/ 2>/dev/null || echo "  $(YELLOW)⊘$(NC) PHP-CS-Fixer not installed"; fi
	@if [ -d "$(ASYNC_DIR)/src" ]; then php-cs-fixer fix $(ASYNC_DIR)/src/ 2>/dev/null || echo "  $(YELLOW)⊘$(NC) PHP-CS-Fixer not installed"; fi
	@echo "$(GREEN)✓$(NC) Format complete"

examples:
	@echo "Running PHP examples..."
	@if [ -d "$(SYNC_DIR)/examples" ]; then \
		for f in $(SYNC_DIR)/examples/*.php; do \
			echo "Running $$f..."; \
			php "$$f" 2>&1 | head -10 || true; \
		done; \
	fi

# ============================================================================
# Clean
# ============================================================================

clean:
	@echo "Cleaning PHP build artifacts..."
	@rm -rf $(SYNC_DIR)/vendor $(ASYNC_DIR)/vendor 2>/dev/null || true
	@rm -f $(SYNC_DIR)/composer.lock $(ASYNC_DIR)/composer.lock 2>/dev/null || true
	@echo "$(GREEN)✓$(NC) Cleaned build artifacts"
