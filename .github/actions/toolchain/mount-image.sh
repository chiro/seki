#!/usr/bin/env bash
# Put the store paths of /dev/shm/toolchain/store.squashfs in /nix/store.
set -euo pipefail

name=$1
image=/dev/shm/toolchain

sudo mkdir -p /mnt/toolchain /nix/store
sudo mount -t squashfs -o loop,ro "$image/store.squashfs" /mnt/toolchain

if [[ $name == delivery ]]; then
  # Nix still writes to this store, so the image goes under the installed one.
  sudo mkdir -p /nix/.overlay-work
  sudo mount -t overlay overlay \
    -o lowerdir=/mnt/toolchain/nix/store,upperdir=/nix/store,workdir=/nix/.overlay-work /nix/store
  sudo "$(command -v nix-store)" --load-db <"$image/registration"
else
  sudo mount --bind /mnt/toolchain/nix/store /nix/store
fi
