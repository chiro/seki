#!/usr/bin/env bash

set -euo pipefail

repository_root=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)
artifact_directory=${SEKI_INTEGRATION_ARTIFACT_DIR:-"$repository_root/artifacts/integration"}
expected_manifest="$repository_root/ci/expected-integration-manifest.txt"
manifest="$artifact_directory/manifest.txt"
raw_log="$artifact_directory/integration.raw.log"
bounded_log="$artifact_directory/integration.log"

mkdir -p -- "$artifact_directory"
: >"$manifest"
: >"$raw_log"

if [[ -n ${SEKI_INTEGRATION_SCENARIOS:-} ]]; then
  selected_manifest="$artifact_directory/expected-manifest.txt"
  awk -F= -v selection="$SEKI_INTEGRATION_SCENARIOS" '
    BEGIN {
      count = split(selection, names, ",")
      for (i = 1; i <= count; i++) {
        gsub(/^[ \t]+|[ \t]+$/, "", names[i])
        selected[names[i]] = 1
      }
    }
    $0 == "enabled=true" || ($1 in selected)
  ' "$expected_manifest" >"$selected_manifest"
  expected_manifest=$selected_manifest
fi

if [[ -n ${SEKI_INTEGRATION_SHARD:-} ]]; then
  # The suite splits its registered scenarios by the same rule, so a scenario
  # that only one of the two lists names fails the comparison in some shard.
  shard_manifest="$artifact_directory/expected-shard-manifest.txt"
  awk -v index_="${SEKI_INTEGRATION_SHARD%/*}" -v count="${SEKI_INTEGRATION_SHARD#*/}" '
    NR == 1 || (NR - 2) % count == index_ - 1
  ' "$expected_manifest" >"$shard_manifest"
  expected_manifest=$shard_manifest
fi

finalize_log() {
  tail -c 1048576 -- "$raw_log" >"$bounded_log" 2>/dev/null || true
  rm -f -- "$raw_log"
}

fixture_build=""
cleanup() {
  local exit_status=$?
  set +e
  if [[ -n $fixture_build ]]; then
    rm -rf -- "$fixture_build"
    python3 integration/input/guard.py 2>&1 | tee -a "$raw_log"
    local guard_status=${PIPESTATUS[0]}
    if ((exit_status == 0 && guard_status != 0)); then
      exit_status=$guard_status
    fi
  fi
  finalize_log
  exit "$exit_status"
}
trap cleanup EXIT

cd -- "$repository_root"

python3 -B examples/waybar/test_seki.py
python3 -B integration/input/test_subscriber.py
python3 integration/input/guard.py
fixture_build=$(mktemp -d "${TMPDIR:-/tmp}/seki-input-build.XXXXXXXX")
bash integration/input/build.sh "$fixture_build"
export SEKI_INPUT_BACKEND="$fixture_build/backend.so"

set +e
cabal build seki-integration "$@" 2>&1 | tee -a "$raw_log"
build_status=${PIPESTATUS[0]}
set -e
if ((build_status != 0)); then
  printf 'integration build failed with status %d\n' "$build_status" | tee -a "$raw_log" >&2
  exit "$build_status"
fi

integration_executable=$(cabal list-bin seki-integration "$@" 2>>"$raw_log")
seki_executable=$(cabal list-bin seki-default "$@" 2>>"$raw_log")
reference_config_executable=$(cabal list-bin seki-reference-config "$@" 2>>"$raw_log")
daily_config_executable=$(cabal list-bin seki-daily-config "$@" 2>>"$raw_log")
launcher_executable=$(cabal list-bin seki "$@" 2>>"$raw_log")
sekictl_executable=$(cabal list-bin sekictl "$@" 2>>"$raw_log")

set +e
SEKI_RUN_INTEGRATION=1 \
  SEKI_LAUNCHER_EXECUTABLE="$launcher_executable" \
  SEKICTL_EXECUTABLE="$sekictl_executable" \
  SEKI_EXECUTABLE="$seki_executable" \
  SEKI_REFERENCE_CONFIG_EXECUTABLE="$reference_config_executable" \
  SEKI_DAILY_CONFIG_EXECUTABLE="$daily_config_executable" \
  SEKI_INTEGRATION_ARTIFACT_DIR="$artifact_directory" \
  SEKI_INTEGRATION_MANIFEST="$manifest" \
  timeout 480s "$integration_executable" 2>&1 | tee -a "$raw_log"
suite_status=${PIPESTATUS[0]}
set -e

manifest_status=0
if ! cmp -s -- "$expected_manifest" "$manifest"; then
  manifest_status=1
  {
    printf '%s\n' 'integration manifest was incomplete or unexpected'
    diff -u -- "$expected_manifest" "$manifest" || true
  } | tee -a "$raw_log" >&2
fi

if ((suite_status != 0)); then
  printf 'integration suite failed with status %d\n' "$suite_status" | tee -a "$raw_log" >&2
  exit "$suite_status"
fi

if ((manifest_status != 0)); then
  exit "$manifest_status"
fi

printf '%s\n' 'integration suite and complete manifest verified' | tee -a "$raw_log"
