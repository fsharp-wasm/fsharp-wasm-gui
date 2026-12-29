# fsharp-wasm-gui

<!-- status -->
[![CI](https://github.com/fsharp-wasm/fsharp-wasm-gui/actions/workflows/ci.yml/badge.svg?branch=develop)](https://github.com/fsharp-wasm/fsharp-wasm-gui/actions/workflows/ci.yml) · [Status of every repository](https://fsharp-wasm.github.io/status/)
<!-- /status -->

<!-- platform -->
> **Part of the [fsharp-wasm platform](https://fsharp-wasm.github.io/projects/)**: the widgets. Builds on [graphics](https://github.com/fsharp-wasm/fsharp-wasm-graphics) and [core](https://github.com/fsharp-wasm/fsharp-wasm-core).
> [All projects](https://fsharp-wasm.github.io/projects/) · [Roadmap](https://fsharp-wasm.github.io/docs/roadmap/) · [Tests](https://fsharp-wasm.github.io/tests/) · [Live demos](https://fsharp-wasm.github.io/demos/)
<!-- /platform -->

The widgets of the platform, written once for the scene graph of [fsharp-wasm-graphics](https://github.com/fsharp-wasm/fsharp-wasm-graphics) and compiled by
[fsharp-wasm](https://github.com/fsharp-wasm/fsharp-wasm) to WebAssembly GC: a theme that meets WCAG 2.2 AA for every colour pair a widget draws, controls that report their role, name and state
to assistive technology and answer the keyboard, property widgets, tabs, and a grid for tables far larger than the screen. The scene graph does not know any of it: it lays out, picks and routes,
and a widget is a function from a model and a theme to a scene.

| module | what it is |
|---|---|
| `Theme` | the colours and sizes a widget is drawn with: one record, a dark and a light theme; `Theme.touch` (targets of 44 px), `Theme.roomy` (controls of 48 px, letters of 16, for a phone) |
| `Brand` (`FSharp.Gui.Brand`, a project of its own) | the platform's colours: `Brand.light` and `Brand.dark`, made from the roles of `FSharp.Wasm.Design`; what an application of the platform starts with |
| `Csg` | shapes combined by union, intersection and (smooth) subtraction, as one signed distance field |
| `Memo` | a single-slot memo: while its key is unchanged the same sub-scene is returned |
| `Ui`, `UiState`, `TextEdit` | what a widget needs: the theme, the text engine, the state of focus, hover, scrolling and text editing, and where a message goes |
| `Label`, `Divider`, `Panel`, `Button`, `CheckBox`, `Toggle`, `ProgressBar`, `Slider`, `TextField`, `ScrollView`, `Dropdown` | the controls |
| `Properties` | the rows of an inspector: a number with a step, a choice, a colour of a palette, an angle, a section |
| `Tabs` | a strip of tabs (the panel under it is the application's); one with more tabs than room keeps the selected one in the middle, its neighbours one tap away |
| `Toolbar` | a row of icon buttons (tools that are on or off, separators; the keys of a toolbar) |
| `Host`, `Program` | what an application that runs on a canvas holds: the model, the state of the pointer and the focus, the focus a model asks for, the size of the window, the theme for it |
| `Tree` | a tree of nodes with a level, open and closed nodes, a selection and the keys of a tree (Right opens or steps in, Left closes or steps out); it draws only the rows of its window |
| `CodeEditor` | a text of many lines that is edited: line numbers, wrap, selection, marked passages; it draws only the rows of its window |
| `SplitPane` | two panes side by side and a divider that is dragged or walked with the arrows |
| `DocumentView` (`FSharp.Gui.Document`) | any document of `FSharp.Wasm.Info` set on a page, selected and marked like its source (Markdown: `FSharp.Wasm.Info.Markdown`) |
| `MarkdownTint` (`FSharp.Gui.Markdown`) | the colours of Markdown source in the editor |
| `FSharp.Gui.Review` | the comments of a `Review` beside a text: tree, box and card (`Panel`, `PanelView`), the revision of a model checked before it is applied (`RevisionDialog`), the export (`ExportPage`) |
| `FSharp.Gui.Accounts` | the accounts of `FSharp.Wasm.Accounts` on the screen: the form of a purpose as a value (`AccountForm`) and drawn, the card of a space and its code, the people, the audit log (`AccountViews`) |
| `Grid` | a table of any size: it draws what is in the window; a mouse drags a range of cells, a finger drags the table (as `Host.Finger` says what points, else by the theme; where it is a finger, `Host` gives every widget the touch theme) |
| `Shell` | the frame of an application: a header with a title and chips, a navigation of areas with a badge each (the worst alarm of an area), an alarm banner, the page, a status bar; the navigation is a tab list a keyboard and a screen reader can use; under 640 pixels it is compact: a menu button and a drawer instead of the navigation (or, with `TabBar`, a bar of up to five tabs at the foot, under the thumb), targets of 44 pixels |
| `Card`, `Choice`, `Stepper`, `Steps`, `Surface`, `Flow`, `Fit`, `Paragraph`, `Toast` | what a thumb works: a row of a list that is tapped whole, options side by side, a counter between less and more, where a process stands, a panel around a form, wrapping, a text cut to its room or broken into lines, a message over the page |
| `Box` | the boxes of a terminal UI (Amano.Tui `Block`): plain, rounded, double, heavy, dashed, corner brackets and notched lines, with a title and a footer that sit in the line and cut it |
| `QrView` (`FSharp.Gui.Qr`, a project of its own) | a QR code, dark on white with its quiet zone, from `FSharp.Wasm.Qr` |
| `ChartTheme`, `Chart` (`FSharp.Gui.Charts`, a project of its own) | the colours of a chart from the theme of the page, and a chart of `FSharp.Graphics.Plot` that hears the pointer and lights what is under it; `Chart.figureWith` does the same for any figure (networks, flows, hierarchies and maps of `FSharp.Graphics.Figures`) and tells which data a pressed mark is about |

## Build and test

```bash
dotnet tool restore              # the compiler (FSharp.Wasm.Cli), at the version of .config/dotnet-tools.json
bash build/test.sh dotnet        # the suites under .NET
bash build/test.sh wasm          # the same suites as WebAssembly GC, in Node (wasm-tools, and FSHARP_WASM_DIR: a checkout of fsharp-wasm for the runner of the suites)
```

No submodules: the layers below (fsharp-wasm-core, fsharp-wasm-graphics, GlyphAura) are packages at the version `FwVersion` names (`Directory.Build.targets`).  To change one of them and this repository in
one go, build against the latest state instead: `eval "$(bash ../fsharp-wasm-core/tools/fw/latest.sh --export)"` (AGENTS.md of the compiler repository, section 16); CI runs both ways on `develop`.
An application takes the GUI as a package, `FSharp.Gui`, at the same version.

## Licence

Apache-2.0.
