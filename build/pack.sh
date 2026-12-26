#!/usr/bin/env bash
# pack.sh — NuGet packages of the GUI libraries (every project of src/ that says IsPackable): dist/nupkg/<PackageId>.<version>.nupkg
#
#   bash build/pack.sh [version] [--pinned]    # default version: 0.1.0-preview (Directory.Build.props)
#
# The packages name the layers below them (fsharp-wasm-core, fsharp-wasm-graphics) as dependencies at one version, FwVersion: a release packs at its own version (a release of those comes first), --pinned
# (CI of a commit that is no release) leaves FwVersion at what Directory.Build.targets names, and an environment that sets FwVersion (tools/fw/latest.sh) wins over both.  Where the layers are not
# released at that version (a dry run of a release), they come from a feed: RestoreAdditionalProjectSources, which tools/fw/feed.sh of fsharp-wasm-core makes of their checkouts.
# Nothing is published; a release uploads what this makes.
set -euo pipefail
# The libraries ask for the lowest FSharp.Core they work with (10.0.100), not the one of the SDK that packs them: the release of 0.2.0-preview was packed on a runner with SDK 11 and asked its
# consumers for FSharp.Core 11.0.102, which an application on SDK 10 does not have (a FileNotFoundException at run time, found 2026-12-25).  A property given on the command line reaches every
# project of the pack; it is not in Directory.Build.props because a build there would then mix projects of two FSharp.Core versions.
FSCORE=(-p:FSharpCoreImplicitPackageVersion=10.0.100)
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
OUT="$ROOT/dist/nupkg"
VERSION="${1:-0.1.0-preview}"
FW=()
[[ -n "${FwVersion:-}" || "${2:-}" == --pinned || $# -eq 0 ]] || FW=("-p:FwVersion=$VERSION")
rm -rf "$OUT"; mkdir -p "$OUT"
for proj in $(grep -l '<IsPackable>true' "$ROOT"/src/*/*.fsproj | sort); do
  dotnet pack "$proj" -c Release -p:Version="$VERSION" "${FW[@]}" "${FSCORE[@]}" -o "$OUT" --nologo -v q
done
ls -1 "$OUT"
