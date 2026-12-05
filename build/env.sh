# source build/env.sh — the environment of a build in this repository.
#
#   git submodule update --init          # lib/graphics, lib/fsharp-wasm-core
#
# FSHARP_GRAPHICS_DIR: the checkout of fsharp-wasm-graphics the projects build on (the scene graph); here the submodule.
# FSHARP_WASM_CORE_DIR: the checkout of fsharp-wasm-core that fsharp-wasm-graphics and the programs compiled by fsharp-wasm are built with (the folder that holds FSharp.Wasm.Core/); here the submodule.
# The compiler is not a submodule: build/test.sh takes a release binary (FSHARP_WASM_BIN) or a checkout (FSHARP_WASM_DIR).
_gui_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
export FSHARP_GRAPHICS_DIR="${FSHARP_GRAPHICS_DIR:-$_gui_root/lib/graphics}"
export FSHARP_WASM_CORE_DIR="${FSHARP_WASM_CORE_DIR:-$_gui_root/lib/fsharp-wasm-core}"
unset _gui_root
