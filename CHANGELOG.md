# Changelog

## Unreleased

- 2026-12-04: the repository starts with the widgets of fsharp-wasm-graphics (`FSharp.Graphics.Widgets`, now `FSharp.Gui`), so that the scene graph stays independent of them. The suites
  (11 sections, 178 checks under the former harness) run under .NET and, with Wasmecto, as WebAssembly GC.
- 2026-12-05: `Tree`, a tree widget on the new scene roles `Tree` and `TreeItem` (fsharp-wasm-graphics `dbf57dd`: `Semantics.Level`, the actions `Expand` and `Collapse`); the keys of a tree are in `Ui.handleKey`, and `Ui.focusOn` moves the focus from a widget's action. 12 sections under .NET and as WebAssembly GC, all passing.
