# UN Rust Client - Build and Test
#
# This client has two implementations:
#   - sync/  : Synchronous Rust SDK (blocking reqwest)
#   - async/ : Asynchronous Rust SDK (tokio + async reqwest)
#
# Usage:
#   make              # Build all
#   make test         # Run all 4 test modes
#   make test-cli     # CLI mode only
#   make test-library # Library mode only
#   make test-integration # Integration mode only
#   make test-functional  # Functional mode only
#   make test-key     # un key output + --buy-credit (offline, mock API)
#   make build        # Build binaries
#   make clean        # Remove build artifacts
#
# Dependencies:
#   rustup (https://rustup.rs/)
#   cargo

.PHONY: all build test test-cli test-library test-integration test-functional
.PHONY: test-sync test-async test-key clean help examples fmt clippy doc

# Run every recipe under bash with pipefail so piped cargo output
# (e.g. `cargo build | tail`) can never mask a non-zero exit code.
SHELL := /bin/bash
.SHELLFLAGS := -o pipefail -c

# Paths
ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
ASYNC_DIR := async

# Colors
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN Rust Client - Build and Test"
	@echo ""
	@echo "Build:"
	@echo "  make build            Build all binaries"
	@echo "  make build-sync       Build sync SDK"
	@echo "  make build-async      Build async SDK"
	@echo ""
	@echo "Test (all 4 modes):"
	@echo "  make test             All 4 modes for both sync and async"
	@echo "  make test-cli         CLI mode (command-line interface)"
	@echo "  make test-library     Library mode (cargo test)"
	@echo "  make test-integration Integration mode (API contract)"
	@echo "  make test-functional  Functional mode (real-world scenarios)"
	@echo ""
	@echo "Test by SDK:"
	@echo "  make test-sync        Test synchronous SDK"
	@echo "  make test-async       Test asynchronous SDK"
	@echo ""
	@echo "Code Quality:"
	@echo "  make fmt              Format with rustfmt"
	@echo "  make clippy           Lint with clippy"
	@echo "  make doc              Generate documentation"
	@echo ""
	@echo "Utility:"
	@echo "  make clean            Remove build artifacts"
	@echo "  make deps             Show required dependencies"
	@echo ""

all: build

deps:
	@echo "Required:"
	@echo "  rustup (https://rustup.rs/)"
	@echo ""
	@rustc --version 2>/dev/null || echo "Rust not installed"
	@cargo --version 2>/dev/null || echo "Cargo not installed"

# ============================================================================
# BUILD
# ============================================================================

build: build-sync build-async
	@echo "$(GREEN)✓ All Rust SDKs built$(NC)"

build-sync:
	@echo "Building sync SDK..."
	@if [ -f "$(SYNC_DIR)/Cargo.toml" ]; then \
		cd $(SYNC_DIR) && cargo build --release 2>&1 | tail -5 && echo "$(GREEN)✓$(NC) Sync SDK compiled"; \
	elif [ -d "$(SYNC_DIR)/src" ]; then \
		echo "$(YELLOW)⊘$(NC) Sync SDK needs Cargo.toml"; \
	else \
		echo "$(YELLOW)⊘$(NC) Sync SDK not found"; \
	fi

build-async:
	@echo "Building async SDK..."
	@if [ -f "$(ASYNC_DIR)/Cargo.toml" ]; then \
		cd $(ASYNC_DIR) && cargo build --release 2>&1 | tail -5 && echo "$(GREEN)✓$(NC) Async SDK compiled"; \
	elif [ -d "$(ASYNC_DIR)/src" ]; then \
		echo "$(YELLOW)⊘$(NC) Async SDK needs Cargo.toml"; \
	else \
		echo "$(YELLOW)⊘$(NC) Async SDK not found"; \
	fi

# ============================================================================
# TEST: All 4 Modes
# ============================================================================

test: test-cli test-library test-key test-integration test-functional
	@echo ""
	@echo "$(GREEN)✓ Rust Client: All 4 test modes complete$(NC)"

# ============================================================================
# TEST: un key output + --buy-credit (offline, mock API; ticket #155)
# ============================================================================

test-key:
	@cd $(SYNC_DIR) && cargo build --release --bin un 2>&1 | tail -5
	@bash $(ROOT_DIR)/tests/key_output_cli.sh $(SYNC_DIR)/target/release/un

# ============================================================================
# TEST: CLI Mode
# ============================================================================

test-cli:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "CLI MODE: Testing Rust CLI interface"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo ""
	@# Root un.rs is a symlink to sync/src/lib.rs (needs crate deps), so it
	@# is covered by cargo check below. Any other un.rs is checked standalone.
	@if [ -f "$(ROOT_DIR)/un.rs" ] && ! [ "$(ROOT_DIR)/un.rs" -ef "$(SYNC_DIR)/src/lib.rs" ]; then \
		tmp=$$(mktemp -d); trap 'rm -rf "$$tmp"' EXIT; \
		rustc --edition 2021 --emit=metadata --out-dir "$$tmp" "$(ROOT_DIR)/un.rs" || { echo "  $(RED)✗$(NC) CLI: Root un.rs failed to compile"; exit 1; }; \
		echo "  $(GREEN)✓$(NC) CLI: Root un.rs syntax valid"; \
	fi
	@for d in "$(SYNC_DIR)" "$(ASYNC_DIR)"; do \
		if [ ! -f "$$d/Cargo.toml" ]; then echo "  $(RED)✗$(NC) CLI: $$d/Cargo.toml not found"; exit 1; fi; \
		(cd "$$d" && cargo check) || { echo "  $(RED)✗$(NC) CLI: $$d SDK compile failed"; exit 1; }; \
		echo "  $(GREEN)✓$(NC) CLI: $$d SDK compiles"; \
	done

# ============================================================================
# TEST: Library Mode
# ============================================================================

test-library:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "LIBRARY MODE: Testing Rust crate"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo ""
	@for d in "$(SYNC_DIR)" "$(ASYNC_DIR)"; do \
		if [ ! -f "$$d/Cargo.toml" ]; then echo "  $(RED)✗$(NC) Library: $$d/Cargo.toml not found"; exit 1; fi; \
		(cd "$$d" && cargo test) || { echo "  $(RED)✗$(NC) Library: $$d tests failed"; exit 1; }; \
		echo "  $(GREEN)✓$(NC) Library: $$d tests passed"; \
	done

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
		out=$$(cd $(SYNC_DIR) && cargo run --release --bin un -- -s python 'print(42)' 2>&1); rc=$$?; \
		if [ $$rc -ne 0 ] || ! printf '%s\n' "$$out" | grep -q "42"; then \
			echo "  $(RED)✗$(NC) Integration: API call failed (exit $$rc)"; printf '%s\n' "$$out"; exit 1; \
		fi; \
		echo "  $(GREEN)✓$(NC) Integration: API auth works"; \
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
		(cd $(SYNC_DIR) && cargo test --test functional_test -- --nocapture) || { echo "  $(RED)✗$(NC) Functional: Tests failed"; exit 1; }; \
		echo "  $(GREEN)✓$(NC) Functional: All tests passed"; \
	fi

# ============================================================================
# TEST: By SDK Type
# ============================================================================

test-sync:
	@echo "Testing Sync SDK..."
	@if [ -f "$(SYNC_DIR)/Cargo.toml" ]; then \
		cd $(SYNC_DIR) && cargo test; \
	else \
		echo "  $(YELLOW)⊘$(NC) Sync SDK not found"; \
	fi

test-async:
	@echo "Testing Async SDK..."
	@if [ -f "$(ASYNC_DIR)/Cargo.toml" ]; then \
		cd $(ASYNC_DIR) && cargo test; \
	else \
		echo "  $(YELLOW)⊘$(NC) Async SDK not found"; \
	fi

# ============================================================================
# Code Quality
# ============================================================================

fmt:
	@echo "Formatting Rust code..."
	@if [ -f "$(SYNC_DIR)/Cargo.toml" ]; then cd $(SYNC_DIR) && cargo fmt; fi
	@if [ -f "$(ASYNC_DIR)/Cargo.toml" ]; then cd $(ASYNC_DIR) && cargo fmt; fi
	@echo "$(GREEN)✓$(NC) Format complete"

clippy:
	@echo "Running clippy..."
	@if [ -f "$(SYNC_DIR)/Cargo.toml" ]; then cd $(SYNC_DIR) && cargo clippy 2>&1 || true; fi
	@if [ -f "$(ASYNC_DIR)/Cargo.toml" ]; then cd $(ASYNC_DIR) && cargo clippy 2>&1 || true; fi
	@echo "$(GREEN)✓$(NC) Clippy complete"

doc:
	@echo "Generating documentation..."
	@if [ -f "$(SYNC_DIR)/Cargo.toml" ]; then cd $(SYNC_DIR) && cargo doc --no-deps; fi
	@if [ -f "$(ASYNC_DIR)/Cargo.toml" ]; then cd $(ASYNC_DIR) && cargo doc --no-deps; fi
	@echo "$(GREEN)✓$(NC) Documentation generated"

# ============================================================================
# Examples
# ============================================================================

examples:
	@echo "Running Rust examples..."
	@if [ -d "$(SYNC_DIR)/examples" ] && [ -f "$(SYNC_DIR)/Cargo.toml" ]; then \
		cd $(SYNC_DIR) && for f in examples/*.rs; do \
			name=$$(basename "$$f" .rs); \
			echo "Running $$name..."; \
			cargo run --example "$$name" 2>&1 | head -10 || true; \
		done; \
	fi

# ============================================================================
# Clean
# ============================================================================

clean:
	@echo "Cleaning Rust build artifacts..."
	@if [ -d "$(SYNC_DIR)/target" ]; then rm -rf $(SYNC_DIR)/target; fi
	@if [ -d "$(ASYNC_DIR)/target" ]; then rm -rf $(ASYNC_DIR)/target; fi
	@echo "$(GREEN)✓$(NC) Cleaned build artifacts"
