# UN C++ Client - Build and Test

.PHONY: all test test-cli test-library test-integration test-functional test-unit test-os test-key clean help

ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
SRC := $(SYNC_DIR)/src/un.cpp
BIN := un
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

CXX := g++
CXXFLAGS := -O2 -Wall -Wextra -std=c++17
LDFLAGS := -lcurl -lssl -lcrypto

.DEFAULT_GOAL := help

help:
	@echo "UN C++ Client - Build and Test"
	@echo ""
	@echo "  make build            Build CLI binary"
	@echo "  make test             All 4 test modes"
	@echo "  make test-cli         CLI mode"
	@echo "  make test-library     Library mode"
	@echo "  make test-unit        Offline unit tests (sync/tests/test_un.cpp)"
	@echo "  make test-os          Offline --os flag check (tests/os_flag_cli.sh)"
	@echo ""

all: build

build: $(BIN)

$(BIN): $(SRC)
	@echo "Building C++ CLI..."
	$(CXX) $(CXXFLAGS) -o $@ $< $(LDFLAGS)
	@echo "$(GREEN)✓$(NC) Built: $@"

test: test-cli test-library test-integration test-functional
	@echo "$(GREEN)✓ C++ Client: All 4 test modes complete$(NC)"

test-cli:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "CLI MODE: Testing C++ CLI"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@if [ ! -f "$(SRC)" ]; then echo "  $(RED)✗$(NC) CLI: $(SRC) not found"; exit 1; fi
	@command -v $(CXX) > /dev/null || { echo "  $(RED)✗$(NC) CLI: $(CXX) not installed"; exit 1; }
	@$(CXX) -fsyntax-only $(CXXFLAGS) "$(SRC)" || { echo "  $(RED)✗$(NC) CLI: Syntax error in $(SRC)"; exit 1; }
	@echo "  $(GREEN)✓$(NC) CLI: Syntax valid ($(SRC))"

test-library: test-unit
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "LIBRARY MODE: Testing C++ SDK functions (sync/tests/test_un.cpp)"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "  $(GREEN)✓$(NC) Library: sync/tests/test_un.cpp passed"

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

test-unit:
	$(CXX) -std=c++17 -o test_un $(SYNC_DIR)/tests/test_un.cpp -I$(SYNC_DIR)/src $(LDFLAGS)
	@env -u UNSANDBOX_PUBLIC_KEY -u UNSANDBOX_SECRET_KEY ./test_un  # offline: functional tests skip

test-os: $(BIN)
	@bash ../../tests/os_flag_cli.sh ./$(BIN)

# Offline: un key output + --buy-credit against a local mock API (ticket #155)
test-key: $(BIN)
	@bash ../../tests/key_output_cli.sh ./$(BIN)

clean:
	rm -f $(BIN) test_un
	@echo "$(GREEN)✓$(NC) Cleaned C++ artifacts"
