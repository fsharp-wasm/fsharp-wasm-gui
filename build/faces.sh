#!/usr/bin/env bash
# faces.sh — the page of the six faces of the tree (tests/TreeFaces):  dist/faces/ (index.html, TreeFaces.wasm, runtime/).  Then: node tests/e2e/tree.mjs
#
#   bash build/faces.sh        (npm install first; wasm-tools and node on the PATH; FW_WASM names another compiler, see compile.sh)
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
RUNTIME="$ROOT/node_modules/@fsharp-wasm/runtime"
OUT="$ROOT/dist/faces"
rm -rf "$OUT" && mkdir -p "$OUT/runtime"
tmp="$(mktemp -d)"
bash "$ROOT/build/compile.sh" "$ROOT/tests/TreeFaces" "$tmp"
cp "$tmp/TreeFaces.wasm" "$OUT/" && rm -rf "$tmp"
cp "$ROOT"/tests/TreeFaces/web/index.html "$OUT/"
cp "$RUNTIME"/runtime/*.js "$OUT/runtime/"
echo "built: $OUT"
