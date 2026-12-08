#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."

if ! find dist-newstyle -name '*.hie' -print -quit 2>/dev/null | grep -q .; then
  echo "check-weeder: no .hie files found under dist-newstyle; run 'cabal build all' first" >&2
  exit 1
fi

weeder --config weeder.toml --hie-directory dist-newstyle --require-hs-files -N "$@"
echo "check-weeder: no dead code or unused exports"
