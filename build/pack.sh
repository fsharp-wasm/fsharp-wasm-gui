#!/usr/bin/env bash
# pack.sh — NuGet packages of the GUI libraries (FSharp.Gui, FSharp.Gui.Charts): dist/nupkg/<PackageId>.<version>.nupkg
#
#   bash build/pack.sh [version]        # default: 0.1.0-preview (Directory.Build.props)
#
# The packages name the layers below them (fsharp-wasm-core, fsharp-wasm-graphics) as dependencies at the same version: a release of those comes first.  A version that is not
# released yet (a run of CI, a dry run of a release) is restored from a pack of the checkouts of those layers, of the same version, in a feed of its own: FSHARP_WASM_CORE_DIR and
# FSHARP_GRAPHICS_DIR, else the submodules under lib/.  Every project of src/ that says IsPackable is packed.  Nothing is published; a release uploads what this makes.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
OUT="$ROOT/dist/nupkg"
VERSION="${1:-0.1.0-preview}"
CORE="${FSHARP_WASM_CORE_DIR:-$ROOT/lib/fsharp-wasm-core}"
GFX="${FSHARP_GRAPHICS_DIR:-$ROOT/lib/graphics}"
FEED="$ROOT/dist/layer-feed"
rm -rf "$OUT" "$FEED"; mkdir -p "$OUT" "$FEED"
# A caller that has made the packages of the layers already (tools/fw/feed.sh of the core) names their feed in RestoreAdditionalProjectSources and they are not made again.
if [[ -z "${RestoreAdditionalProjectSources:-}" ]]; then
  export FSHARP_WASM_CORE_DIR="$CORE"   # the graphics layer packs against the same checkout of the core, not one of its own
  for layer in "$CORE" "$GFX"; do
    bash "$layer/build/pack.sh" "$VERSION" > /dev/null
    cp "$layer"/dist/nupkg/*.nupkg "$FEED/"
  done
  export RestoreAdditionalProjectSources="$FEED"
fi
for proj in $(grep -l '<IsPackable>true' "$ROOT"/src/*/*.fsproj | sort); do
  dotnet pack "$proj" -c Release -p:Version="$VERSION" -o "$OUT" --nologo -v q
done
ls -1 "$OUT"
