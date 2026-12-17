# Changelog

## Unreleased

- 2026-12-04: the repository starts with the widgets of fsharp-wasm-graphics (`FSharp.Graphics.Widgets`, now `FSharp.Gui`), so that the scene graph stays independent of them. The suites
  (11 sections, 178 checks under the former harness) run under .NET and, with Wasmecto, as WebAssembly GC.
- 2026-12-05: `Tree`, a tree widget on the new scene roles `Tree` and `TreeItem` (fsharp-wasm-graphics `dbf57dd`: `Semantics.Level`, the actions `Expand` and `Collapse`); the keys of a tree are in `Ui.handleKey`, and `Ui.focusOn` moves the focus from a widget's action. 12 sections under .NET and as WebAssembly GC, all passing.
- 2026-12-05: `Shell`, the frame of an application (header, navigation with a badge per area, alarm banner, page, status bar) on the scene roles `TabList`, `Tab`, `TabPanel`, `Region` and `Heading`; the colours of a tone keep a contrast of 4.5:1 in both themes. 13 sections under .NET and as WebAssembly GC, all passing.
- 2026-12-17: `Box`, the boxes of a terminal UI drawn by the scene graph (the `Block` of Amano.Tui): seven kinds of line (plain, rounded, double, heavy, dashed, corner brackets, notched), a title and a footer in the line, `view` (hugs its content) and `viewSized`. `Shell` has a compact frame for a window narrower than 640 pixels: a menu button (44 by 44 pixels) and a drawer over the page instead of the navigation, the status chips at the foot of the drawer, `Shell.key` for Escape; the wide frame draws what it drew (the tests of the shell are unchanged except one that asked for a page of width 0 in a window of 100 pixels, which is compact now). 15 sections under .NET and as WebAssembly GC (run 2026-12-17), all passing.
