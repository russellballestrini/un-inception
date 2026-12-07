#!/bin/bash
# This is free software for the public good of a permacomputer hosted at
# permacomputer.com, an always-on computer by the people, for the people.
# One which is durable, easy to repair, & distributed like tap water
# for machine learning intelligence.
#
# The permacomputer is community-owned infrastructure optimized around
# four values:
#
#   TRUTH      First principles, math & science, open source code freely distributed
#   FREEDOM    Voluntary partnerships, freedom from tyranny & corporate control
#   HARMONY    Minimal waste, self-renewing systems with diverse thriving connections
#   LOVE       Be yourself without hurting others, cooperation through natural law
#
# This software contributes to that vision by enabling code execution across all supported languages (44) through a unified interface, accessible to all.
# Code is seeds to sprout on any abandoned technology.

# Generate dynamic test matrix based on detected changes
# Reads changes.json, outputs test-matrix.yml as a child pipeline config

set -e

# CRITICAL: Tags ALWAYS run full test matrix, no matter what
# Also support --force-all flag or FORCE_FULL_MATRIX env var for manual triggers
# GitLab: CI_COMMIT_TAG. Forgejo / GitHub Actions: GITHUB_REF_TYPE / GITHUB_REF.
if [ -n "${CI_COMMIT_TAG:-}" ] || [ "${GITHUB_REF_TYPE:-}" = "tag" ] || [[ "${GITHUB_REF:-}" == refs/tags/* ]]; then
    echo "Tag detected (${CI_COMMIT_TAG:-${GITHUB_REF_NAME:-${GITHUB_REF#refs/tags/}}}) - forcing full test matrix"
    TEST_ALL="true"
    CHANGED_LANGS=""
elif [ "$1" = "--force-all" ] || [ "$FORCE_FULL_MATRIX" = "true" ]; then
    echo "Manual trigger - forcing full test matrix"
    TEST_ALL="true"
    CHANGED_LANGS=""
else
    # Read changes from detect-changes output
    CHANGES=$(cat changes.json)
    CHANGED_LANGS=$(echo "$CHANGES" | jq -r '.changed_langs[]' 2>/dev/null || echo "")
    TEST_ALL=$(echo "$CHANGES" | jq -r '.test_all' 2>/dev/null || echo "false")
fi

# Fetch ALL supported languages from the unsandbox API (the source of truth)
# Bounded timeouts + "|| true" so set -e / pipefail never abort before our fallback
ALL_SDKS=$(curl -s --connect-timeout 10 --max-time 30 "https://api.unsandbox.com/languages" | jq -r '.languages[]' 2>/dev/null | tr '\n' ' ' || true)
if [ -z "$ALL_SDKS" ]; then
    # Fallback if API is unavailable
    # All supported languages (44), matching GET /languages
    ALL_SDKS="awk bash c clojure cobol commonlisp cpp crystal csharp d dart deno dotnet elixir erlang forth fortran fsharp go groovy haskell java javascript julia kotlin lua lumbda nim objc ocaml perl php powershell prolog python r raku ruby rust scheme tcl typescript v zig"
    echo "Warning: Could not fetch languages from API, using fallback list"
fi
echo "Available SDKs from API: $ALL_SDKS"

# Test ALL languages - the sandbox has compilers for compiled languages too!

if [ "$TEST_ALL" = "true" ]; then
    LANGS="$ALL_SDKS"
elif [ -z "$CHANGED_LANGS" ]; then
    # No changes - create minimal valid child pipeline that does nothing
    cat > test-matrix.yml << 'EOF'
# No SDK changes detected - skip tests
stages:
  - skip

skip-tests:
  stage: skip
  tags:
    - build
  script:
    - echo "No SDK changes detected - skipping inception tests"
EOF
    echo "No SDK changes - created skip pipeline"
    cat test-matrix.yml
    # Forgejo / GitHub Actions: always emit a valid JSON matrix so
    # fromJson(needs.generate-matrix.outputs.matrix) never sees empty output.
    if [ -n "${GITHUB_OUTPUT:-}" ]; then
        echo "matrix=[]" >> "$GITHUB_OUTPUT"
        echo "Emitted empty matrix output for Actions runner: []"
    fi
    exit 0
else
    LANGS="$CHANGED_LANGS"
fi

# Count languages
LANG_COUNT=$(echo $LANGS | wc -w)
echo "Testing $LANG_COUNT languages: $LANGS"

# Concurrency lanes. All jobs share one API key with a fixed concurrency
# budget (8 slots). Each language job runs its tests serially, so it holds at
# most one slot; lanes cap concurrent language jobs, and test-shared takes one
# more slot. Default 6 + 1 = 7, leaving headroom under 8. Override with the
# INCEPTION_LANES CI variable (set it to key concurrency minus 1, or less).
INCEPTION_LANES="${INCEPTION_LANES:-6}"
if ! [[ "$INCEPTION_LANES" =~ ^[0-9]+$ ]] || [ "$INCEPTION_LANES" -lt 1 ]; then
    echo "ERROR: INCEPTION_LANES must be a positive integer (got '$INCEPTION_LANES')"
    exit 1
fi
echo "Concurrency lanes: $INCEPTION_LANES (+1 for test-shared)"

# Generate child pipeline config
cat > test-matrix.yml << 'EOF'
# Dynamically generated child pipeline - inception tests
# Each test runs: build/un → unsandbox → SDK → unsandbox → test code

stages:
  - build
  - cleanup
  - test

default:
  tags:
    - build

# CI variables inherited from parent pipeline

build-cli:
  stage: build
  script:
    - bash scripts/build-clients.sh
  artifacts:
    paths:
      - build/
    expire_in: 1 hour

# Cleanup orphaned test resources before fan-out to avoid concurrency limits
# ONLY targets resources with "test-" in the name to avoid destroying real services
# Uses parallel cleanup script for speed
cleanup-services:
  stage: cleanup
  needs:
    - build-cli
  script:
    - bash scripts/cleanup-test-resources.sh
  allow_failure: true

# Language-independent API tests (exec flags, languages, sessions, service
# lifecycle, snapshots, images, key) run ONCE here instead of once per language.
test-shared:
  stage: test
  needs:
    - build-cli
    - cleanup-services
  resource_group: inception-shared
  script:
    - bash scripts/test-sdk.sh --shared
  artifacts:
    reports:
      junit: "test-results-shared/test-results.xml"
    paths:
      - "test-results-shared/"
    expire_in: 30 days
    when: always
  retry:
    max: 1
    when:
      - runner_system_failure
      - stuck_or_timeout_failure
      - api_failure

# Per-language template. Each language job is pinned to a literal lane
# resource_group, so at most INCEPTION_LANES language jobs hold API slots at
# once (plus test-shared). Retry only on infrastructure failures: real test
# failures stay red and don't re-burst the shared key.
.sdk-test:
  stage: test
  needs:
    - build-cli
    - cleanup-services
  script:
    - bash scripts/test-sdk.sh "$SDK_LANG"
  artifacts:
    reports:
      junit: "test-results-$SDK_LANG/test-results.xml"
    paths:
      - "test-results-$SDK_LANG/"
    expire_in: 30 days
    when: always
  retry:
    max: 1
    when:
      - runner_system_failure
      - stuck_or_timeout_failure
      - api_failure
EOF

# One explicit job per language, round-robin across lanes. Job names keep the
# "test: [LANG]" shape that parallel:matrix produced, because perf-report
# finds test jobs by that prefix and parses LANG out of it.
i=0
for LANG in $LANGS; do
    LANE=$((i % INCEPTION_LANES))
    cat >> test-matrix.yml << EOF

"test: [$LANG]":
  extends: .sdk-test
  variables:
    SDK_LANG: "$LANG"
  resource_group: inception-lane-$LANE
EOF
    i=$((i + 1))
done

echo ""
echo "Generated test-matrix.yml with $LANG_COUNT language jobs across $INCEPTION_LANES lanes + test-shared:"
cat test-matrix.yml

# ----------------------------------------------------------------------
# Forgejo / GitHub Actions support: also emit the matrix as a JSON list
# to $GITHUB_OUTPUT so the .unforge/workflows/ci.yml matrix consumer can
# `${{ fromJson(needs.generate-matrix.outputs.matrix) }}` it. No-op on
# gitlab (no $GITHUB_OUTPUT defined there).
if [ -n "$GITHUB_OUTPUT" ]; then
    # Build a JSON array of {SDK_LANG: <name>} objects from $LANGS, plus a
    # "shared" entry: test-sdk.sh treats SDK_LANG=shared as --shared, so the
    # language-independent tests still run once on Actions too.
    JSON=$(printf '%s\n' $LANGS shared | jq -R . | jq -sc 'map({SDK_LANG: .})')
    echo "matrix=$JSON" >> "$GITHUB_OUTPUT"
    echo "Emitted matrix output for Actions runner: $JSON"
fi
