# UN Python Client - Build and Test
#
# This client has two implementations:
#   - sync/  : Synchronous Python SDK (requests-based)
#   - async/ : Asynchronous Python SDK (aiohttp-based)
#
# Usage:
#   make test         # Run all 4 test modes (auto-creates venv)
#   make test-cli     # CLI mode only
#   make test-library # Library mode only
#   make test-sync    # Test sync SDK only
#   make test-async   # Test async SDK only
#   make test-key     # un key output + --buy-credit, sync and async CLIs (offline, mock API)
#   make clean        # Remove build artifacts + venv
#
# The Makefile manages a .venv automatically. No manual pip install needed.

.PHONY: all test test-cli test-library test-integration test-functional
.PHONY: test-sync test-async test-key lint format clean help examples venv gen-async

# Paths
ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
ASYNC_DIR := async
VENV := .venv
PYTHON := $(VENV)/bin/python
PYTEST := $(VENV)/bin/pytest

# Colors
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN Python Client - Build and Test"
	@echo ""
	@echo "Test (all 4 modes):"
	@echo "  make test               All 4 modes (auto-creates venv)"
	@echo "  make test-cli           CLI mode (command-line interface)"
	@echo "  make test-library       Library mode (import and use)"
	@echo "  make test-integration   Integration mode (API contract)"
	@echo "  make test-functional    Functional mode (real-world scenarios)"
	@echo ""
	@echo "Test by SDK:"
	@echo "  make test-sync          Test synchronous SDK"
	@echo "  make test-async         Test asynchronous SDK"
	@echo ""
	@echo "Development:"
	@echo "  make venv               Create/update virtual environment"
	@echo "  make gen-async          Regenerate async/src/un_async.py from sync/src/un.py"
	@echo "  make lint               Lint both SDKs"
	@echo "  make format             Format both SDKs"
	@echo "  make examples           Run example scripts"
	@echo ""
	@echo "Utility:"
	@echo "  make clean              Remove build artifacts + venv"
	@echo ""

all: test

# ============================================================================
# Virtual Environment
# ============================================================================

$(VENV)/bin/activate:
	@echo "Creating virtual environment..."
	@python3 -m venv $(VENV)
	@$(VENV)/bin/pip install --upgrade pip -q

$(VENV)/.deps-installed: $(VENV)/bin/activate
	@echo "Installing test dependencies into venv..."
	@$(VENV)/bin/pip install -q requests pytest pytest-cov pytest-asyncio aiohttp
	@if [ -f "$(SYNC_DIR)/setup.py" ]; then \
		cd $(SYNC_DIR) && ../$(VENV)/bin/pip install -q -e . 2>/dev/null || true; \
	fi
	@if [ -f "$(ASYNC_DIR)/setup.py" ]; then \
		cd $(ASYNC_DIR) && ../$(VENV)/bin/pip install -q -e . 2>/dev/null || true; \
	fi
	@touch $(VENV)/.deps-installed

venv: $(VENV)/.deps-installed
	@echo "$(GREEN)✓$(NC) Virtual environment ready at $(VENV)/"

# ============================================================================
# TEST: All 4 Modes
# ============================================================================

test: test-cli test-library test-key test-integration test-functional
	@echo ""
	@echo "$(GREEN)✓ Python Client: All 4 test modes complete$(NC)"

# ============================================================================
# TEST: CLI Mode
# ============================================================================

test-cli: $(VENV)/.deps-installed
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "CLI MODE: Testing Python CLI interface"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo ""
	@set -e; \
	for f in "$(SYNC_DIR)/src/un.py" "$(ASYNC_DIR)/src/un_async.py"; do \
		if [ ! -f "$$f" ]; then echo "  $(RED)✗$(NC) CLI: $$f not found"; exit 1; fi; \
		$(PYTHON) -m py_compile "$$f" || { echo "  $(RED)✗$(NC) CLI: Syntax error in $$f"; exit 1; }; \
		echo "  $(GREEN)✓$(NC) CLI: Syntax valid ($$f)"; \
	done
	@if [ -f "$(ROOT_DIR)/un.py" ]; then \
		$(PYTHON) -m py_compile "$(ROOT_DIR)/un.py" || { echo "  $(RED)✗$(NC) CLI: Syntax error in root un.py"; exit 1; }; \
		echo "  $(GREEN)✓$(NC) CLI: Syntax valid (root un.py)"; \
	fi
	@$(PYTHON) "$(SYNC_DIR)/src/un.py" --help > /dev/null || { echo "  $(RED)✗$(NC) CLI: sync --help failed"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: sync --help works"
	@$(PYTHON) "$(ASYNC_DIR)/src/un_async.py" --help > /dev/null || { echo "  $(RED)✗$(NC) CLI: async --help failed"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: async --help works"

# ============================================================================
# TEST: Library Mode
# ============================================================================

test-library: $(VENV)/.deps-installed
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "LIBRARY MODE: Testing Python imports"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo ""
	@cd $(SYNC_DIR)/src && ../../$(PYTHON) -c "import un; assert callable(un.execute_code)" || { echo "  $(RED)✗$(NC) Library: Sync import failed"; exit 1; }
	@echo "  $(GREEN)✓$(NC) Library: Sync un importable"
	@cd $(ASYNC_DIR)/src && ../../$(PYTHON) -c "import un_async" || { echo "  $(RED)✗$(NC) Library: Async import failed"; exit 1; }
	@echo "  $(GREEN)✓$(NC) Library: Async un_async importable"
	@echo ""
	@echo "Running unit tests..."
	@cd $(SYNC_DIR) && PYTHONPATH=src ../$(PYTEST) tests/ -q --tb=short || { echo "  $(RED)✗$(NC) Sync SDK tests failed"; exit 1; }
	@echo "  $(GREEN)✓$(NC) Sync SDK tests passed"
	@cd $(ASYNC_DIR) && PYTHONPATH=src ../$(PYTEST) tests/ -q --tb=short || { echo "  $(RED)✗$(NC) Async SDK tests failed"; exit 1; }
	@echo "  $(GREEN)✓$(NC) Async SDK tests passed"
	@$(PYTEST) tests/test_audit_fixes.py -q --tb=short || { echo "  $(RED)✗$(NC) Audit regression tests failed"; exit 1; }
	@echo "  $(GREEN)✓$(NC) Audit regression tests passed"

# ============================================================================
# TEST: un key output + --buy-credit (offline, mock API; ticket #155)
# ============================================================================

test-key: $(VENV)/.deps-installed
	@bash $(ROOT_DIR)/tests/key_output_cli.sh $(PYTHON) $(SYNC_DIR)/src/un.py
	@bash $(ROOT_DIR)/tests/key_output_cli.sh $(PYTHON) $(ASYNC_DIR)/src/un_async.py

# ============================================================================
# TEST: Integration Mode
# ============================================================================

test-integration: $(VENV)/.deps-installed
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
		$(PYTHON) -c "import sys; sys.path.insert(0, '$(SYNC_DIR)/src'); import un; r = un.execute_code('python', 'print(42)'); assert '42' in (r.get('stdout') or ''), r; print('  ✓ Integration: API auth works')" || { echo "  $(RED)✗$(NC) Integration: API call failed"; exit 1; }; \
	fi

# ============================================================================
# TEST: Functional Mode
# ============================================================================

test-functional: $(VENV)/.deps-installed
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "FUNCTIONAL MODE: Real-world scenarios"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo ""
	@if [ -z "$$UNSANDBOX_PUBLIC_KEY" ] || [ -z "$$UNSANDBOX_SECRET_KEY" ]; then \
		echo "  $(YELLOW)⊘$(NC) Skipping (no API credentials)"; \
	else \
		echo "  Running functional tests..."; \
		cd $(SYNC_DIR) && PYTHONPATH=src ../$(PYTEST) tests/test_functional.py -v || { echo "  $(RED)✗$(NC) Functional: Sync verification failed"; exit 1; }; \
		echo "  $(GREEN)✓$(NC) Functional: Sync SDK verified"; \
	fi

# ============================================================================
# TEST: By SDK Type
# ============================================================================

test-sync: $(VENV)/.deps-installed
	@echo "Testing Sync SDK..."
	@if [ -d "$(SYNC_DIR)/tests" ]; then \
		cd $(SYNC_DIR) && PYTHONPATH=src ../$(PYTEST) tests/ -v; \
	else \
		echo "  $(YELLOW)⊘$(NC) Sync SDK tests not found"; \
	fi

test-async: $(VENV)/.deps-installed
	@echo "Testing Async SDK..."
	@if [ -d "$(ASYNC_DIR)/tests" ]; then \
		cd $(ASYNC_DIR) && PYTHONPATH=src ../$(PYTEST) tests/ -v; \
	else \
		echo "  $(YELLOW)⊘$(NC) Async SDK tests not found"; \
	fi

# ============================================================================
# Development
# ============================================================================

gen-async:
	@python3 scripts/gen_async.py $(SYNC_DIR)/src/un.py $(ASYNC_DIR)/src/un_async.py

lint: $(VENV)/.deps-installed
	@echo "Linting Python SDKs..."
	@$(VENV)/bin/pip install -q flake8 2>/dev/null || true
	@if [ -d "$(SYNC_DIR)/src" ]; then $(VENV)/bin/flake8 $(SYNC_DIR)/src/ --max-line-length=120 || true; fi
	@if [ -d "$(ASYNC_DIR)/src" ]; then $(VENV)/bin/flake8 $(ASYNC_DIR)/src/ --max-line-length=120 || true; fi
	@echo "$(GREEN)✓$(NC) Lint complete"

format: $(VENV)/.deps-installed
	@echo "Formatting Python SDKs..."
	@$(VENV)/bin/pip install -q black 2>/dev/null || true
	@if [ -d "$(SYNC_DIR)/src" ]; then $(VENV)/bin/black $(SYNC_DIR)/src/ $(SYNC_DIR)/tests/ 2>/dev/null || true; fi
	@if [ -d "$(ASYNC_DIR)/src" ]; then $(VENV)/bin/black $(ASYNC_DIR)/src/ $(ASYNC_DIR)/tests/ 2>/dev/null || true; fi
	@echo "$(GREEN)✓$(NC) Format complete"

examples: $(VENV)/.deps-installed
	@echo "Running Python examples..."
	@if [ -f "$(ASYNC_DIR)/Makefile" ]; then $(MAKE) -C $(ASYNC_DIR) examples; fi

# ============================================================================
# Clean
# ============================================================================

clean:
	@echo "Cleaning Python build artifacts..."
	@rm -rf $(VENV)
	@find . -type d -name __pycache__ -exec rm -rf {} + 2>/dev/null || true
	@find . -type f -name "*.pyc" -delete 2>/dev/null || true
	@find . -type d -name ".pytest_cache" -exec rm -rf {} + 2>/dev/null || true
	@find . -type d -name ".mypy_cache" -exec rm -rf {} + 2>/dev/null || true
	@find . -type d -name "*.egg-info" -exec rm -rf {} + 2>/dev/null || true
	@find . -type d -name "htmlcov" -exec rm -rf {} + 2>/dev/null || true
	@find . -type d -name "dist" -exec rm -rf {} + 2>/dev/null || true
	@find . -type d -name "build" -exec rm -rf {} + 2>/dev/null || true
	@echo "$(GREEN)✓$(NC) Cleaned build artifacts + venv"
