#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."
scratch=$(mktemp -d)
trap 'rm -rf -- "$scratch"' EXIT

cabal build lib:seki-wire "$@"
ghc_executable=$(cabal exec "$@" -- sh -c 'command -v ghc')
compiler_version=$("$ghc_executable" --numeric-version)
package_db="dist-newstyle/packagedb/ghc-$compiler_version"
cabal_version=$(awk '$1 == "version:" { print $2; exit }' seki.cabal)

resolve_wire_package() {
  if [ -f dist-newstyle/cache/plan.json ] && command -v python3 >/dev/null 2>&1; then
    local planned
    planned=$(
      python3 -c '
import json
plan = json.load(open("dist-newstyle/cache/plan.json", encoding="utf-8"))
units = [
    u["id"]
    for u in plan.get("install-plan", [])
    if u.get("pkg-name") == "seki" and u.get("component-name") == "lib:seki-wire"
]
if len(units) == 1:
    print(units[0])
'
    )
    if [ -n "$planned" ] && [ -f "$package_db/$planned.conf" ]; then
      printf '%s\n' "$planned"
      return 0
    fi
  fi

  # cabal-install 3.16's exec passes ghc-pkg a -package-env flag it rejects,
  # so inspect registration files newest-first per file when plan.json is absent.
  local conf id
  while IFS= read -r conf; do
    [ -n "$conf" ] || continue
    id=$(
      awk -v expected_version="$cabal_version" '
        $1 == "name:" { name = $2 }
        $1 == "version:" { version = $2 }
        $1 == "id:" { id = $2 }
        END {
          if (name == "z-seki-z-seki-wire" && version == expected_version && id != "") {
            print id
          }
        }
      ' "$conf"
    )
    if [ -n "$id" ]; then
      printf '%s\n' "$id"
      return 0
    fi
  done < <(ls -1t "$package_db"/*-seki-wire.conf 2>/dev/null || true)

  return 1
}

if ! wire_package=$(resolve_wire_package) || [ -z "$wire_package" ]; then
  echo "check-phase-types: could not locate active seki-wire registration in $package_db" >&2
  exit 1
fi

manage_requests=(
  "closeWindow w"
  "proposeWindowDimensions w 100 100"
  "useWindowSsd w"
  "setWindowTiled w edges"
  "setWindowCapabilities w caps"
  "setWindowDimensionBounds w 800 600"
  "fullscreenWindow w o"
  "exitWindowFullscreen w"
  "informWindowFullscreen w"
  "informWindowNotFullscreen w"
  "informResizeStart w"
  "informResizeEnd w"
  "setKeyBindingLayoutOverride kb 0"
  "enableKeyBinding kb"
  "disableKeyBinding kb"
  "enablePointerBinding pb"
  "startPointerOp s"
  "endPointerOp s"
  "focusWindow s w"
  "clearFocus s"
  "setDefaultLayerShellOutput lo"
)

render_requests=(
  "hideWindow w"
  "showWindow w"
  "setWindowBorders w edges 2 255 0 0 255"
  "setWindowContentClipBox w 0 0 100 100"
  "setNodePosition n 10 20"
  "placeNodeTop n"
  "placeNodeBottom n"
  "placeNodeAbove n n2"
  "placeNodeBelow n n2"
  "syncShellSurfaceNextCommit sh"
  "attachSurfaceBuffer surf buf 0 0"
  "setViewportDestination vp 800 600"
  "commitSurface surf"
)

actual_exports=$(
  awk '
    /^module Seki\.Run\.Phase \(/ { p = 1; next }
    p && /^\)/ { exit }
    p {
      sub(/--.*/, "")
      gsub(/[, ]/, "")
      if (length($0) > 0) print $0
    }
  ' src/Seki/Run/Phase.hs | sort -u
)

tested_exports=$(
  {
    printf '%s\n' ManageM RenderM ManagePhase RenderPhase 'PhaseOp(..)' inspectPhaseM runManageM runRenderM
    for expr in "${manage_requests[@]}" "${render_requests[@]}"; do
      printf '%s\n' "${expr%% *}"
    done
  } | sort -u
)

if ! diff -u --label "Seki.Run.Phase exports" --label "check-phase-types.sh coverage" <(printf '%s\n' "$actual_exports") <(printf '%s\n' "$tested_exports"); then
  echo "check-phase-types: export coverage does not match src/Seki/Run/Phase.hs" >&2
  exit 1
fi

args_type="Object RiverWindowV1 -> Object RiverOutputV1 -> Object RiverSeatV1 -> Object RiverPointerBindingV1 -> Object RiverXkbBindingV1 -> Object RiverLayerShellOutputV1 -> Object RiverNodeV1 -> Object RiverNodeV1 -> Object RiverShellSurfaceV1 -> Object WlSurface -> Maybe (Object WlBuffer) -> Object WpViewport -> RiverWindowV1EdgesFlags -> RiverWindowV1CapabilitiesFlags"
args_pat="w o s pb kb lo n n2 sh surf buf vp edges caps"
keep_args="const (const (const (const (const (const (const (const (const (const (const (const (const (const"
close_args="w) o) s) pb) kb) lo) n) n2) sh) surf) buf) vp) edges) caps"

{
  cat <<'HASKELL'
module Valid where
import Seki.Protocol.RiverLayerShellV1 (RiverLayerShellOutputV1)
import Seki.Protocol.RiverWindowManagementV1 (
  RiverNodeV1,
  RiverOutputV1,
  RiverPointerBindingV1,
  RiverSeatV1,
  RiverShellSurfaceV1,
  RiverWindowV1,
  RiverWindowV1CapabilitiesFlags,
  RiverWindowV1EdgesFlags,
 )
import Seki.Protocol.RiverXkbBindingsV1 (RiverXkbBindingV1)
import Seki.Protocol.Viewporter (WpViewport)
import Seki.Protocol.Wayland (WlBuffer, WlSurface)
import Seki.Run.Phase
import Seki.Wire.Connection (Connection, ConnectionError)
import Seki.Wire.Connection.ObjectTable (Object)

runManageValid :: Connection -> ManageM () -> IO (Either ConnectionError ())
runManageValid = runManageM

runRenderValid :: Connection -> RenderM () -> IO (Either ConnectionError ())
runRenderValid = runRenderM
HASKELL
  for index in "${!manage_requests[@]}"; do
    echo "manage$index :: $args_type -> ManageM ()"
    echo "manage$index $args_pat = $keep_args (${manage_requests[$index]}) $close_args"
  done
  for index in "${!render_requests[@]}"; do
    echo "render$index :: $args_type -> RenderM ()"
    echo "render$index $args_pat = $keep_args (${render_requests[$index]}) $close_args"
  done
} >"$scratch/Valid.hs"

invalid_sources=(RunManageWithRender RunRenderWithManage)
sed 's/^runManageValid :: Connection -> ManageM ()/runManageValid :: Connection -> RenderM ()/' \
  "$scratch/Valid.hs" >"$scratch/RunManageWithRender.hs"
sed 's/^runRenderValid :: Connection -> RenderM ()/runRenderValid :: Connection -> ManageM ()/' \
  "$scratch/Valid.hs" >"$scratch/RunRenderWithManage.hs"

for index in "${!manage_requests[@]}"; do
  invalid_sources+=("ManageInRender$index")
  sed "s/^manage$index :: \(.*\) -> ManageM ()/manage$index :: \1 -> RenderM ()/" \
    "$scratch/Valid.hs" >"$scratch/ManageInRender$index.hs"
done

for index in "${!render_requests[@]}"; do
  invalid_sources+=("RenderInManage$index")
  sed "s/^render$index :: \(.*\) -> RenderM ()/render$index :: \1 -> ManageM ()/" \
    "$scratch/Valid.hs" >"$scratch/RenderInManage$index.hs"
done

compile_all() {
  cabal exec "$@" -- bash -euo pipefail -s -- "$scratch" "$package_db" "$wire_package" "${invalid_sources[@]}" <<'EOF'
scratch=$1
package_db=$2
wire_package=$3
shift 3

compile() {
  ghc -dynamic -fno-code -package-db "$package_db" -package-id "$wire_package" "$1"
}

compile "$scratch/Valid.hs"
for invalid in "$@"; do
  if compile "$scratch/$invalid.hs" >"$scratch/$invalid.log" 2>&1; then
    echo "check-phase-types: $invalid unexpectedly compiled" >&2
    exit 1
  fi
  if ! grep -qE 'ManagePhase|RenderPhase' "$scratch/$invalid.log"; then
    cat "$scratch/$invalid.log" >&2
    echo "check-phase-types: $invalid failed for a reason other than phase separation" >&2
    exit 1
  fi
  echo "check-phase-types: $invalid rejected by the phase types"
done
EOF
}

compile_all "$@"
