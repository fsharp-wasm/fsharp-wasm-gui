#!/usr/bin/env bash
# pack.sh — NuGet packages of the GUI libraries (FSharp.Gui, FSharp.Gui.Charts): dist/nupkg/<PackageId>.<version>.nupkg
#
#   bash build/pack.sh [version]        # default: 0.1.0-preview (Directory.Build.props)
#
# The packages name the layers below them (fsharp-wasm-core, fsharp-wasm-graphics) as dependencies at the same version: a release of those comes first.  A version that is not
# released yet (a run of CI, a dry run of a release) is restored from a pack of the checkouts of those layers, of the same version, in a feed of its own: FSHARP_WASM_CORE_DIR and
# FSHARP_GRAPHICS_DIR, else the submodules under lib/.  Every project of src/ that says IsPackable is packed.  Nothing is published; a release uploads what this makes.
set -euo pipefail
# The libraries ask for the lowest FSharp.Core they work with (10.0.100), not the one of the SDK that packs them: the release of 0.2.0-preview was packed on a runner with SDK 11 and asked its
# consumers for FSharp.Core 11.0.102, which an application on SDK 10 does not have (a FileNotFoundException at run time, found 2026-12-25).  A property given on the command line reaches every
# project of the pack, the layers below included; it is not in Directory.Build.props because a build there would then mix projects of two FSharp.Core versions (the submodules' own).
FSCORE=(-p:FSharpCoreImplicitPackageVersion=10.0.100)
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
  dotnet pack "$proj" -c Release -p:Version="$VERSION" "${FSCORE[@]}" -o "$OUT" --nologo -v q
done
ls -1 "$OUT"
