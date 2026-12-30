#!/usr/bin/env bash
# Write the store paths of one toolchain to /dev/shm/toolchain/store.squashfs,
# with the files that mount-image.sh and shell.sh read beside it.
set -euo pipefail

name=$1
image=/dev/shm/toolchain
mkdir -p "$image"

if [[ $name == delivery ]]; then
  nix path-info --all | sort >"$RUNNER_TEMP/installed"
  nix build --no-write-lock-file --no-link .#config-delivery
  # Leave out seki itself, so that every run builds it.
  nix path-info --all | sort | comm -13 "$RUNNER_TEMP/installed" - \
    | grep -v -e '\.drv$' -e '-seki' -e '-with-packages$' >"$RUNNER_TEMP/paths"
  mapfile -t paths <"$RUNNER_TEMP/paths"
  nix-store --dump-db "${paths[@]}" >"$image/registration"
else
  nix develop --no-write-lock-file --profile "$RUNNER_TEMP/shell" ".#$name" --command true
  nix print-dev-env "$RUNNER_TEMP/shell" >"$image/env.sh"
  nix eval --no-write-lock-file --json .#integrationVersions.x86_64-linux >"$image/component-versions.json"
  mapfile -t paths < <(nix path-info -r "$RUNNER_TEMP/shell")
fi

mksquashfs "${paths[@]}" "$image/store.squashfs" \
  -no-strip -comp zstd -Xcompression-level 3 -b 256K -no-progress -quiet
ls -l "$image"
