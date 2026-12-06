# UN C Client - Build and Test
#
# Usage:
#   make              # Build un binary
#   make test         # Run all 4 test modes
#   make test-cli     # CLI mode only
#   make test-library # Library mode only
#   make test-integration # Integration mode only
#   make test-functional  # Functional mode only
#   make test-os      # --os flag request bodies (offline, mock API)
#   make test-key     # un key output + --buy-credit (offline, mock API)
#   make test-jobs    # GET /jobs list parsing: bare array + {"jobs":[...]} (offline)
#   make clean        # Remove build artifacts
#
# Dependencies:
#   apt install build-essential libcurl4-openssl-dev libwebsockets-dev libssl-dev

.PHONY: all build test test-cli test-library test-audit test-jobs test-integration test-functional test-os test-exit test-key clean help examples

# Paths
ROOT_DIR := $(shell cd ../.. && pwd)
SRC_DIR := src
SRC := $(SRC_DIR)/un.c
HEADER := $(SRC_DIR)/un.h
BIN := un
TEST_DIR := tests
EXAMPLES_DIR := examples

# Compiler settings
CC := gcc
CFLAGS := -O2 -Wall -Wextra -I$(SRC_DIR)
CFLAGS_LIB := $(CFLAGS) -DUNSANDBOX_LIBRARY
LDFLAGS := -lcurl -lwebsockets -lssl -lcrypto

# Colors
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

# CLI binary (for inception testing)
CLI := un

.DEFAULT_GOAL := build

help:
	@echo "UN C Client - Build and Test"
	@echo ""
	@echo "Build:"
	@echo "  make              Build library and examples"
	@echo "  make build        Same as above"
	@echo "  make lib          Build just the library"
	@echo "  make examples     Build example programs"
	@echo ""
	@echo "Test:"
	@echo "  make test         Run all tests"
	@echo "  make test-library Test library functions"
	@echo "  make test-os      Test --os flag request bodies (offline)"
	@echo "  make test-key     Test un key output + --buy-credit (offline)"
	@echo ""
	@echo "Utility:"
	@echo "  make clean        Remove build artifacts"
	@echo "  make deps         Show required dependencies"
	@echo ""

all: build

build: cli lib examples

cli: $(CLI)
	@echo "$(GREEN)✓$(NC) CLI binary built: $(CLI)"

$(CLI): $(SRC) $(HEADER)
	@echo "Building CLI binary..."
	$(CC) $(CFLAGS) -o $@ $(SRC) $(LDFLAGS)
	@echo "$(GREEN)✓$(NC) Built: $@"

lib: $(SRC) $(HEADER)
	@echo "$(GREEN)✓$(NC) Library files ready:"
	@echo "  - $(SRC_DIR)/un.c (implementation)"
	@echo "  - $(SRC_DIR)/un.h (header)"

examples: $(EXAMPLES_DIR)/hello_world $(EXAMPLES_DIR)/fibonacci
	@echo "$(GREEN)✓$(NC) Examples built"

$(EXAMPLES_DIR)/hello_world: $(EXAMPLES_DIR)/hello_world.c $(SRC) $(HEADER)
	@mkdir -p $(EXAMPLES_DIR)
	@echo "Building hello_world example..."
	$(CC) $(CFLAGS_LIB) -o $@ $< $(SRC) $(LDFLAGS)
	@echo "$(GREEN)✓$(NC) Built: $@"

$(EXAMPLES_DIR)/fibonacci: $(EXAMPLES_DIR)/fibonacci.c $(SRC) $(HEADER)
	@mkdir -p $(EXAMPLES_DIR)
	@echo "Building fibonacci example..."
	$(CC) $(CFLAGS_LIB) -o $@ $< $(SRC) $(LDFLAGS)
	@echo "$(GREEN)✓$(NC) Built: $@"

deps:
	@echo "Required packages:"
	@echo "  apt install build-essential libcurl4-openssl-dev libwebsockets-dev libssl-dev"

# ============================================================================
# TEST
# ============================================================================

test: build $(TEST_DIR)/test_library $(TEST_DIR)/test_audit_fixes $(TEST_DIR)/test_jobs_list
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "LIBRARY MODE: Testing un.c functions"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo ""
	@./$(TEST_DIR)/test_library
	@$(MAKE) --no-print-directory test-audit
	@$(MAKE) --no-print-directory test-jobs
	@$(MAKE) --no-print-directory test-cli

test-cli: cli
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "CLI MODE: Testing un binary"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo ""
	@./$(CLI) --help >/dev/null
	@$(MAKE) --no-print-directory test-os
	@$(MAKE) --no-print-directory test-key
	@$(MAKE) --no-print-directory test-exit
	@bash $(TEST_DIR)/test_jobs_cli.sh

test-audit: build $(TEST_DIR)/test_audit_fixes
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "AUDIT FIXES: Security & memory-safety tests"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo ""
	@./$(TEST_DIR)/test_audit_fixes

test-jobs: build $(TEST_DIR)/test_jobs_list
	@echo ""
	@./$(TEST_DIR)/test_jobs_list

test-library: build $(TEST_DIR)/test_library
	@./$(TEST_DIR)/test_library

test-os: cli
	@bash $(TEST_DIR)/test_os_flag.sh

test-key: cli
	@bash $(ROOT_DIR)/tests/key_output_cli.sh ./$(CLI)

test-exit: cli
	@bash $(TEST_DIR)/test_exit_status.sh

test-integration: build
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "INTEGRATION: Testing --account flag priority"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo ""
	@bash $(TEST_DIR)/test_account_flag.sh

test-functional: build $(TEST_DIR)/test_functional
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "FUNCTIONAL MODE: Testing against real API"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo ""
	@./$(TEST_DIR)/test_functional

$(TEST_DIR)/test_library: $(TEST_DIR)/test_library.c $(SRC) $(HEADER)
	@mkdir -p $(TEST_DIR)
	@echo "Building test suite..."
	$(CC) $(CFLAGS_LIB) -o $@ $< $(SRC) $(LDFLAGS)
	@echo "$(GREEN)✓$(NC) Test binary ready"

$(TEST_DIR)/test_audit_fixes: $(TEST_DIR)/test_audit_fixes.c $(SRC) $(HEADER)
	@mkdir -p $(TEST_DIR)
	@echo "Building audit fixes test suite..."
	$(CC) $(CFLAGS_LIB) -o $@ $< $(SRC) $(LDFLAGS)
	@echo "$(GREEN)✓$(NC) Audit fixes test binary ready"

$(TEST_DIR)/test_jobs_list: $(TEST_DIR)/test_jobs_list.c $(SRC) $(HEADER)
	@mkdir -p $(TEST_DIR)
	@echo "Building /jobs list parsing test suite..."
	$(CC) $(CFLAGS_LIB) -o $@ $< $(SRC) $(LDFLAGS)
	@echo "$(GREEN)✓$(NC) /jobs list test binary ready"

$(TEST_DIR)/test_functional: $(TEST_DIR)/test_functional.c $(SRC) $(HEADER)
	@mkdir -p $(TEST_DIR)
	@echo "Building functional test suite..."
	$(CC) $(CFLAGS_LIB) -o $@ $< $(SRC) $(LDFLAGS)
	@echo "$(GREEN)✓$(NC) Functional test binary ready"

# ============================================================================
# Clean
# ============================================================================

clean:
	rm -f $(CLI)
	rm -f $(TEST_DIR)/test_library
	rm -f $(TEST_DIR)/test_audit_fixes
	rm -f $(TEST_DIR)/test_jobs_list
	rm -f $(TEST_DIR)/test_functional
	rm -f $(EXAMPLES_DIR)/hello_world
	rm -f $(EXAMPLES_DIR)/fibonacci
	rm -f $(EXAMPLES_DIR)/*.o
	rm -f $(TEST_DIR)/*.o
	@echo "$(GREEN)✓$(NC) Cleaned build artifacts"
