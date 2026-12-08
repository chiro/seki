#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."

scratch=$(mktemp -d)
trap 'rm -rf -- "$scratch"' EXIT

cc -std=c11 -Wall -Wextra -Wpedantic -Werror \
  -g -O1 -fno-omit-frame-pointer \
  -fsanitize=address,undefined -fno-sanitize-recover=all \
  -Icbits \
  cbits/seki_wayland_transport.c \
  cbits/seki_keymap.c \
  test/cbits/test_cbits.c \
  -o "$scratch/test_cbits"

ASAN_OPTIONS="${ASAN_OPTIONS:-detect_leaks=1:abort_on_error=1}" \
UBSAN_OPTIONS="${UBSAN_OPTIONS:-print_stacktrace=1:halt_on_error=1}" \
  "$scratch/test_cbits"
