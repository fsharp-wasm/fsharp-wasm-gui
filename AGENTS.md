# AGENTS.md

How we work is written down once, in the compiler repository: **https://github.com/fsharp-wasm/fsharp-wasm/blob/develop/AGENTS.md**. Read it first; it applies here. What matters most:

- **The compiler comes first**: a fault found while building on the stack is fixed in the compiler (fsharp-wasm), never worked around here; this repository is written the natural way.
- Work on `develop`; `main` only by fast-forward after green CI; never rewrite pushed history.
- Author and committer **Sascha Dewald** (the git identity of the machine), with the `Co-Authored-By` trailer.
- Do not write it twice: look for what exists in a lower layer first.
- **Versions on `main`, the latest state on `develop` and on your disk** (section 16 of the central file, 2026-12-26): this repository names what it builds with by version (the libraries as packages at `FwVersion`, the compiler as the tool of `.config/dotnet-tools.json`, the glue from npm), never by submodule or by a path into a sibling; to work against the latest state of the layers: `eval "$(bash ../fsharp-wasm-core/tools/fw/latest.sh --export)"`. CI has a `pinned` and a `latest` leg, and `main` is decided by the pinned one.
- Claims are measured and dated; answers to the maintainer are in German; code, comments and commits in English.
- Nothing outward-facing (deploy, release, issue, secrets) without his go; a push, a pull request and a merge need no go when the checks are green (sections 5 and 17 of the central file).

This repository: the widgets of the platform, drawn by the scene graph (`FSharp.Gui`: theme, controls, property widgets, tabs, grid, and the trees, toolbars, menus and shells that applications are made of). They were `FSharp.Graphics.Widgets` in fsharp-wasm-graphics, which keeps the scene graph and nothing that is a widget. Tests run under .NET and as WebAssembly GC (`bash build/test.sh`).
