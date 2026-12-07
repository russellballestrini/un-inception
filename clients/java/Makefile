# UN Java Client - Build and Test
#
# This client has two implementations:
#   - sync/  : Synchronous Java SDK (HttpURLConnection)
#   - async/ : Asynchronous Java SDK (CompletableFuture/HttpClient)
#
# Usage:
#   make              # Build all
#   make test         # Run all 4 test modes
#   make test-cli     # CLI mode only
#   make test-library # Library mode only
#   make test-integration # Integration mode only
#   make test-functional  # Functional mode only
#   make test-key     # un key output + --buy-credit, sync CLI (offline, mock API)
#   make build        # Build JAR files
#   make clean        # Remove build artifacts
#
# Dependencies:
#   Java 11+ (for HttpClient)
#   Maven or Gradle

.PHONY: all build test test-cli test-library test-integration test-functional
.PHONY: test-sync test-async test-os test-key clean help examples

# Paths
ROOT_DIR := $(shell cd ../.. && pwd)
SYNC_DIR := sync
ASYNC_DIR := async

# Java settings
JAVA := java
JAVAC := javac
MAVEN := mvn
GRADLE := gradle

# Colors
GREEN := \033[32m
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN Java Client - Build and Test"
	@echo ""
	@echo "Build:"
	@echo "  make build            Build all JARs"
	@echo "  make build-sync       Build sync SDK"
	@echo "  make build-async      Build async SDK"
	@echo ""
	@echo "Test (all 4 modes):"
	@echo "  make test             All 4 modes for both sync and async"
	@echo "  make test-cli         CLI mode (command-line interface)"
	@echo "  make test-library     Library mode (JUnit tests)"
	@echo "  make test-integration Integration mode (API contract)"
	@echo "  make test-functional  Functional mode (real-world scenarios)"
	@echo ""
	@echo "Test by SDK:"
	@echo "  make test-sync        Test synchronous SDK"
	@echo "  make test-async       Test asynchronous SDK"
	@echo "  make test-os          Offline --os flag test, sync and async CLIs (local mock API)"
	@echo ""
	@echo "Utility:"
	@echo "  make clean            Remove build artifacts"
	@echo "  make deps             Show required dependencies"
	@echo ""

all: build

deps:
	@echo "Required:"
	@echo "  Java 11+ (for HttpClient)"
	@echo "  Maven or Gradle"
	@echo ""
	@java -version 2>&1 | head -1 || echo "Java not installed"
	@mvn --version 2>/dev/null | head -1 || echo "Maven not installed (optional)"
	@gradle --version 2>/dev/null | head -1 || echo "Gradle not installed (optional)"

# ============================================================================
# BUILD
# ============================================================================

build: build-sync build-async
	@echo "$(GREEN)✓ All Java SDKs built$(NC)"

build-sync:
	@echo "Building sync SDK..."
	@if [ -f "$(SYNC_DIR)/pom.xml" ]; then \
		cd $(SYNC_DIR) && $(MAVEN) compile -q && echo "$(GREEN)✓$(NC) Sync SDK compiled (Maven)"; \
	elif [ -f "$(SYNC_DIR)/build.gradle" ]; then \
		cd $(SYNC_DIR) && $(GRADLE) build -q && echo "$(GREEN)✓$(NC) Sync SDK compiled (Gradle)"; \
	elif [ -d "$(SYNC_DIR)/src" ]; then \
		echo "$(YELLOW)⊘$(NC) Sync SDK needs pom.xml or build.gradle"; \
	else \
		echo "$(YELLOW)⊘$(NC) Sync SDK not found"; \
	fi

build-async:
	@echo "Building async SDK..."
	@if [ -f "$(ASYNC_DIR)/pom.xml" ]; then \
		cd $(ASYNC_DIR) && $(MAVEN) compile -q && echo "$(GREEN)✓$(NC) Async SDK compiled (Maven)"; \
	elif [ -f "$(ASYNC_DIR)/build.gradle" ]; then \
		cd $(ASYNC_DIR) && $(GRADLE) build -q && echo "$(GREEN)✓$(NC) Async SDK compiled (Gradle)"; \
	elif [ -d "$(ASYNC_DIR)/src" ]; then \
		echo "$(YELLOW)⊘$(NC) Async SDK needs pom.xml or build.gradle"; \
	else \
		echo "$(YELLOW)⊘$(NC) Async SDK not found"; \
	fi

# ============================================================================
# TEST: All 4 Modes
# ============================================================================

test: test-cli test-library test-key test-integration test-functional
	@echo ""
	@echo "$(GREEN)✓ Java Client: All 4 test modes complete$(NC)"

# ============================================================================
# TEST: CLI Mode
# ============================================================================

test-cli:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "CLI MODE: Testing Java CLI interface"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo ""
	@# Compile each SDK with its build tool, or plain javac into a mktemp dir
	@# when it has no build configuration (async). Any failure exits non-zero.
	@for d in "$(SYNC_DIR)" "$(ASYNC_DIR)"; do \
		if [ -f "$$d/pom.xml" ]; then \
			(cd "$$d" && $(MAVEN) compile -q) || { echo "  $(RED)✗$(NC) CLI: $$d SDK compile failed (Maven)"; exit 1; }; \
		elif [ -f "$$d/build.gradle" ]; then \
			(cd "$$d" && $(GRADLE) compileJava -q) || { echo "  $(RED)✗$(NC) CLI: $$d SDK compile failed (Gradle)"; exit 1; }; \
		elif ls "$$d"/src/*.java >/dev/null 2>&1; then \
			tmp=$$(mktemp -d); \
			$(JAVAC) -nowarn -d "$$tmp" "$$d"/src/*.java; rc=$$?; rm -rf "$$tmp"; \
			[ $$rc -eq 0 ] || { echo "  $(RED)✗$(NC) CLI: $$d SDK compile failed (javac)"; exit 1; }; \
		else \
			echo "  $(RED)✗$(NC) CLI: $$d SDK sources not found"; exit 1; \
		fi; \
		echo "  $(GREEN)✓$(NC) CLI: $$d SDK compiles"; \
	done

# ============================================================================
# TEST: Library Mode
# ============================================================================

test-library:
	@echo ""
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo "LIBRARY MODE: Testing Java classes"
	@echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
	@echo ""
	@if [ -f "$(SYNC_DIR)/pom.xml" ]; then \
		(cd $(SYNC_DIR) && $(MAVEN) test -q) || { echo "  $(RED)✗$(NC) Library: Sync tests failed (Maven)"; exit 1; }; \
	elif [ -f "$(SYNC_DIR)/build.gradle" ]; then \
		(cd $(SYNC_DIR) && $(GRADLE) test -q) || { echo "  $(RED)✗$(NC) Library: Sync tests failed (Gradle)"; exit 1; }; \
	else \
		echo "  $(RED)✗$(NC) Library: Sync SDK has no build configuration"; exit 1; \
	fi
	@echo "  $(GREEN)✓$(NC) Library: Sync tests passed"
	@if [ -f "$(ASYNC_DIR)/pom.xml" ]; then \
		(cd $(ASYNC_DIR) && $(MAVEN) test -q) || { echo "  $(RED)✗$(NC) Library: Async tests failed (Maven)"; exit 1; }; \
		echo "  $(GREEN)✓$(NC) Library: Async tests passed"; \
	elif [ -f "$(ASYNC_DIR)/build.gradle" ]; then \
		(cd $(ASYNC_DIR) && $(GRADLE) test -q) || { echo "  $(RED)✗$(NC) Library: Async tests failed (Gradle)"; exit 1; }; \
		echo "  $(GREEN)✓$(NC) Library: Async tests passed"; \
	else \
		echo "  $(YELLOW)SKIP$(NC) Library: Async SDK has no unit test suite (compiled in test-cli)"; \
	fi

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
		if [ -f "$(SYNC_DIR)/tests/TestFunctional.java" ] && [ -f "$(SYNC_DIR)/src/Un.java" ]; then \
			tmp=$$(mktemp -d); \
			$(JAVAC) -cp $(SYNC_DIR)/src $(SYNC_DIR)/tests/TestFunctional.java -d "$$tmp" && \
			$(JAVA) -cp "$$tmp":$(SYNC_DIR)/src TestFunctional; rc=$$?; \
			rm -rf "$$tmp"; \
			[ $$rc -eq 0 ] || { echo "  $(RED)✗$(NC) Functional: Tests failed"; exit 1; }; \
			echo "  $(GREEN)✓$(NC) Functional: All tests passed"; \
		fi; \
	fi

# ============================================================================
# TEST: By SDK Type
# ============================================================================

test-sync:
	@echo "Testing Sync SDK..."
	@if [ -f "$(SYNC_DIR)/pom.xml" ]; then \
		cd $(SYNC_DIR) && $(MAVEN) test; \
	elif [ -f "$(SYNC_DIR)/build.gradle" ]; then \
		cd $(SYNC_DIR) && $(GRADLE) test; \
	else \
		echo "  $(YELLOW)⊘$(NC) Sync SDK tests not found"; \
	fi

test-async:
	@echo "Testing Async SDK..."
	@if [ -f "$(ASYNC_DIR)/pom.xml" ]; then \
		cd $(ASYNC_DIR) && $(MAVEN) test; \
	elif [ -f "$(ASYNC_DIR)/build.gradle" ]; then \
		cd $(ASYNC_DIR) && $(GRADLE) test; \
	else \
		echo "  $(YELLOW)⊘$(NC) Async SDK tests not found"; \
	fi

# ============================================================================
# Examples
# ============================================================================

examples:
	@echo "Running Java examples..."
	@if [ -f "$(SYNC_DIR)/pom.xml" ]; then \
		cd $(SYNC_DIR) && $(MAVEN) exec:java -Dexec.mainClass="examples.HelloWorld" 2>&1 | head -10 || true; \
	fi

# ============================================================================
# TEST: --os flag (offline, local mock API, no credentials)
# ============================================================================

test-os:
	@rm -rf build/os-sync build/os-async && mkdir -p build/os-sync build/os-async
	@$(JAVAC) -nowarn -d build/os-sync $(SYNC_DIR)/src/Un.java
	@$(JAVAC) -nowarn -d build/os-async $(ASYNC_DIR)/src/UnsandboxAsync.java
	@bash $(ROOT_DIR)/tests/os_flag_cli.sh $(JAVA) -cp build/os-sync Un
	@bash $(ROOT_DIR)/tests/os_flag_cli.sh $(JAVA) -cp build/os-async UnsandboxAsync

# ============================================================================
# TEST: un key output + --buy-credit (offline, local mock API; ticket #155)
# The async CLI prints the raw validate map, so only sync follows CLI_SPEC here.
# ============================================================================

test-key:
	@rm -rf build/key-sync && mkdir -p build/key-sync
	@$(JAVAC) -nowarn -d build/key-sync $(SYNC_DIR)/src/Un.java
	@bash $(ROOT_DIR)/tests/key_output_cli.sh $(JAVA) -cp build/key-sync Un

# ============================================================================
# Clean
# ============================================================================

clean:
	@echo "Cleaning Java build artifacts..."
	@if [ -f "$(SYNC_DIR)/pom.xml" ]; then cd $(SYNC_DIR) && $(MAVEN) clean -q 2>/dev/null || true; fi
	@if [ -f "$(ASYNC_DIR)/pom.xml" ]; then cd $(ASYNC_DIR) && $(MAVEN) clean -q 2>/dev/null || true; fi
	@if [ -f "$(SYNC_DIR)/build.gradle" ]; then cd $(SYNC_DIR) && $(GRADLE) clean -q 2>/dev/null || true; fi
	@if [ -f "$(ASYNC_DIR)/build.gradle" ]; then cd $(ASYNC_DIR) && $(GRADLE) clean -q 2>/dev/null || true; fi
	@rm -rf $(SYNC_DIR)/target $(ASYNC_DIR)/target 2>/dev/null || true
	@rm -rf $(SYNC_DIR)/build $(ASYNC_DIR)/build build/os-sync build/os-async 2>/dev/null || true
	@echo "$(GREEN)✓$(NC) Cleaned build artifacts"
