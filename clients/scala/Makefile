# UN Scala Client - NOT IMPLEMENTED
#
# clients/scala/ has no source yet: sync/src/ and async/src/ are empty and
# there is no un.scala. Our root Makefile leaves scala out of CLIENT_DIRS
# (UNIMPLEMENTED_CLIENTS), so `make test-clients` never counts it as a pass.
#
# Running a test target here directly fails on purpose: an SDK that does not
# exist cannot pass a test. Add sync/src/un.scala (plus build.sbt) and real
# test targets to bring this client online.

.PHONY: all build test test-cli test-library test-integration test-functional test-os test-key clean help

SYNC_DIR := sync
RED := \033[31m
YELLOW := \033[33m
NC := \033[0m

.DEFAULT_GOAL := help

help:
	@echo "UN Scala Client - NOT IMPLEMENTED"
	@echo ""
	@echo "  No source in $(SYNC_DIR)/src/ (un.scala missing)."
	@echo "  All build/test targets exit non-zero until our SDK exists."
	@echo ""

all build test test-cli test-library test-integration test-functional test-os test-key:
	@echo "  $(YELLOW)⊘$(NC) Scala client not implemented: $(SYNC_DIR)/src/un.scala does not exist"
	@echo "  $(RED)✗$(NC) $@: nothing to build or test"
	@exit 1

clean:
	@rm -rf $(SYNC_DIR)/target
