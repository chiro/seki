#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."

mapfile -d '' files < <(git ls-files -z '*.hs' ':!src-generated/*' ':!tools-generated/*')

if [ "${#files[@]}" -eq 0 ]; then
  echo "check-format: no tracked non-generated Haskell files found" >&2
  exit 1
fi

fourmolu --mode check "$@" "${files[@]}"
echo "check-format: ${#files[@]} tracked Haskell files match fourmolu.yaml"
