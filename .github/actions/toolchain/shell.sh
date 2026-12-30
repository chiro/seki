#!/usr/bin/env bash
# Run a workflow step's script inside the dev shell of the mounted toolchain.
source /dev/shm/toolchain/env.sh
exec bash -euo pipefail "$1"
