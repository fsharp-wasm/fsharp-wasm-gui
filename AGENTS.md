# AGENTS.md

How we work is written down once, in the compiler repository: **https://github.com/fsharp-wasm/fsharp-wasm/blob/develop/AGENTS.md**. Read it first; it applies here. What matters most:

- **The compiler comes first**: a fault found while building on the stack is fixed in the compiler (fsharp-wasm), never worked around here; this repository is written the natural way.
- Work on `develop`; `main` only by fast-forward after green CI; never rewrite pushed history.
- Author and committer **Sascha Dewald** (the git identity of the machine), with the `Co-Authored-By` trailer.
- Do not write it twice: look for what exists in a lower layer first.
- Claims are measured and dated; answers to the maintainer are in German; code, comments and commits in English.
- Nothing outward-facing (deploy, release, pull request, issue) without his go.

This repository: the widgets of the platform, drawn by the scene graph (`FSharp.Gui`: theme, controls, property widgets, tabs, grid, and the trees, toolbars, menus and shells that applications are made of). They were `FSharp.Graphics.Widgets` in fsharp-wasm-graphics, which keeps the scene graph and nothing that is a widget. Tests run under .NET and as WebAssembly GC (`bash build/test.sh`).
