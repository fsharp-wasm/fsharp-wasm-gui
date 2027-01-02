# The widget graph as data (characterisation and proposal, 2027-01-01)

Issue: fsharp-wasm-gui#22 (part 5 of fsharp-wasm#83).  The maintainer, 2027-01-01: *the GUI graph must not be forgotten*: the scene graph at the bottom, a widget graph on it, the data graph beside it.
Nothing is built and nothing is removed by this page (AGENTS.md 13); "exists" was read from the `develop` checkouts of 2027-01-01, counts are lines of the files named.

## 0. The question that this page has to put first

Two decisions of the last days say, in words, that a screen is **not** data:

- `fsharp-wasm-core/docs/document-model.md` sec. 2 (2026-12-29): *the user interface of a running application is not a document.  The shell, its windows and panels, the inspector, a dialog: they are code, a function of the application's state to a `Scene`.  Putting them into the tree would give up the types of the widgets for string properties and gain nothing that anyone saves.  **What a person authors is a document, including a screen they design (widget editor, ...).***
- `fsharp-wasm-core/docs/navigation.md` (2027-01-01): *the widget tree and the scene graph are outputs: a view of the data and of the place.  Do not add a graph that keeps its own copy of the nodes: it goes stale.*

The maintainer's picture (a widget graph **on** the scene graph, the data graph **beside** it) does not contradict them if read this way, and the page proposes that reading:

> **There are two kinds of screen.**  (1) A screen that **code** makes from a model (the shell, an inspector, a grid, a dialog): it stays a function `Ui -> Vec2 -> Model -> Scene`; it has typed widgets and it is not saved.  (2) A screen that a **person authors** (a layout drawn in the widget editor, a form designed by an administrator, a card that a teacher arranges): it is **data** (a tree of widget nodes with ids, in a `Doc`), saved, edited with the same history and patches as any document, and **drawn by a renderer that is written once**.  A running program may hold screens of the second kind inside screens of the first (an area, gui#20), and the widget editor edits exactly what the program draws.

If the maintainer wants (1) to be data as well, that is a decision to take on this page's numbers (sec. 6), not a drift.

## 1. What exists

| | where | what it is | size |
|---|---|---|---|
| `Scene` | graphics `FSharp.Graphics.Scene` | immutable tree of shapes, text, layout, handlers (`Reactive`) and **`Semantic of Semantics * child`**; `Semantics.Id: string` is what the focus, the reveal and the screen reader follow | the scene graph; stays the output |
| `SceneDsl` | graphics | builds scenes in code (ops, optimiser) | 422 lines |
| widgets | gui `FSharp.Gui` (`Widgets.fs` 11 modules: Label, Divider, Panel, Button, CheckBox, Toggle, ProgressBar, Slider, TextField, ScrollView, Dropdown; more in `Grid`, `Tabs`, `Board`, `Week`, `Form`, `Tree`, `Shell`...) | functions `view ui id props : Scene`, **no common signature** (props records or positional arguments; handlers are closures `unit -> unit`, `string -> unit`); 5030 lines in all | the typed widgets of code screens |
| second widget set | graphics `FSharp.Graphics.Widgets` | the same 11 module names again, 1390 lines (sdk-reorg row 4, graphics#18); its last outside user is the backend's canvas demo | exists twice |
| toolkit state | gui `Ui<'Msg>`, `UiState` | `Hover`, `Pressed`, `Focus`, `Tapped`: all **`string option`**, the widget's id | one per host |
| the design of a screen | ide `WidgetEditor/Model.fs` | `Node` = one record of **16 fields** (`Id: int`, a closed `Kind` of 12 cases, `X Y W H`, `Text`, `On`, `Value`, `Variant`, `FontSize`, `Rotation`, `Opacity`, `Tone`, `Radius`, `Locked`, `Hidden`, `Group`), a **flat list**, absolute positions, no nesting | 2485 lines in 10 files |
| its history | ide | **was** `History<Snapshot>`: two snapshots of the model per step (the nodes share what did not change; the list cells in front of the changed element are copied: 568 / 1972 / 6760 bytes a step for pages of 6 / 50 / 200 elements, measured 2027-01-01, docs/histories.md of the core).  **Now** a `Graph.Timeline` over the design as a document (ide bec876c): 603 / 708 / 1054 bytes a step | |
| its file | ide `Persist.fs` | JSON of its own, `"fsharp-wasm-widget-editor"`, fields with defaults so older files open | 88 lines |
| its way out | ide `Export.fs` | the design as **F# source** that calls the widgets directly: the layout leaves the editor as code, so a running program cannot share it | 67 lines |
| a document's page | gui `Gui.Document` | draws `Info.Element` (Flow boxes) as a `Scene`; not widgets | 472 lines |
| the document tree | core `Info.Element` | `{ Kind: string; Props: (string * Atom) list; Kids: Element list; Origin }`, **already** the open "kind, properties, children" shape, stored in a `Graph.Doc` by `Info.create/update/read` (smallest patch), `Placed` gives node ids; `Flow` is its layout; `page`/`frame` with `x y w h rotate` are planned for "what is placed, not flowed (PPTX, designers, widget editor)" | document-model.md sec. 1 |
| the data graph | core `Graph.Doc` | nodes with **int** ids, fields, stamped patches, inverses, `Timeline` | |
| navigation | core docs/navigation.md | a place is a path of steps; it **says where the focus is**; ids are local to the document that the previous step opened | design only |

**Ids today, five kinds:** `Node.Id: int` (editor), `Doc` node id `int`, `Placed.Id: int`, `Semantics.Id`/`UiState` **`string`**, and the path of steps of a place.  gui#20 adds the scoping of the string ids per area (`UiState.within`, `Scene.scoped`): not built, its measurement first.

## 2. What exists twice (with the measure)

1. **Three node shapes for "a thing with a kind, properties and children"**: the editor's `Node` (closed kind, 16 typed fields, flat), `Info.Element` (open kind, `Props` as atoms, a tree) and `Graph.Doc` nodes underneath.  `information-graph.md` sec. 1 already lists the widget editor's `Node` among the shapes to be merged into `Element`; nothing has moved (no application calls `Info.create/read/update` yet, document-model.md sec. 1).
2. **Two histories** of the same editor: its snapshot log against `Timeline` (core#33).
3. **Two files**: `Persist` JSON against a `Doc`/`Info` document (which the Store, the wire and GGBP already carry).
4. **Two widget sets** (row 4) and **no common widget signature**, so that nothing can draw "a button with this text" from data: the editor's own `View.fs`/`DesignSurface.fs` (323 lines) draw the nodes with the widgets by a case on the 12 kinds, and `Export.fs` does the same case again in source text.  Those two cases are the renderer that this page wants written once.
5. **Two readings of "a layout"**: absolute `X Y W H` (editor) against the flow layout of `Flow`/`Stack` in scenes.

## 3. The widget graph as data

**A screen of the second kind is an `Info.Element` tree in a `Doc`.**  No new tree type, no new store: the existing open shape, read and patched by `Info`, with kinds in a namespace of their own.

```
{ Kind = "ui.button"; Props = [ "text", "Save"; "variant", "primary"; "on", "save" ]; Kids = [] }
{ Kind = "ui.box";    Props = [ "x", 40; "y", 24; "w", 200; "h", 120; "tone", 2 ];   Kids = [ ... ] }
```

- **Kinds** are the 12 of the editor to begin with (`ui.button label heading toggle check slider text progress card divider box icon`), then the others as they are needed; a kind is a name, so an application adds its own (`ui.week`, `ui.chart of=#table`, **`ui.area of=#doc/...`**: the embed of composition.md is a node of this graph, its `of` resolved by the same resolver).
- **Properties are data; handlers are names.**  A node has `"on": "save"`, never a closure.  The program gives `Bind: string -> Msg voption` (or a table): a press on a `ui.button` with `on = "save"` sends the program's message.  That is also what a screen reader and a test can read, and it is the price of saving a screen.  (Widgets with several events use `on.change`, `on.commit`; a value that the user edits is a property of the **running** program's model or of the doc, named by `bind`.)
- **One renderer**: `Widgets.render (kinds: KindTable<'Msg>) (ui: Ui<'Msg>) (scope: string) (e: Element) (size: Vec2) : Scene`, in `FSharp.Gui`, the **one** place with the case on kinds.  `KindTable` is the table of composition.md sec. 3 (*the application names its kinds once; screen and paper read the same table*) with a `View` for the screen.  The editor's `DesignSurface` and a running program call the same `render`: the editor draws what the program draws.
- **Ids.**  The Doc node id is the identity (`int`, stable, never reused).  The string id that the toolkit uses is **derived**, not stored: `scope + "/" + "n" + string nodeId`, where `scope` is the path of the area that holds the graph (gui#20).  So the focus, the reveal, the semantic tree and a place's last step are the same id; the same authored screen shown twice is two scopes and two id sets; a saved link uses the node's `name` property (navigation.md: links by keys and names, never ids).
- **Positions.**  `x y w h rotate` on a `ui.box`/`ui.frame` is the absolute layout of the editor (what it has today); a node without them flows (`Stack`/`Flow`).  Both exist in the tree, as in a presentation.
- **History and patches** come for free and are the point: a drag in the editor is a `Set` of two fields, a paste an `Insert` of a subtree; `Timeline` undoes it per actor; the same patch travels to another editor and to the running program (live edit).  This is also the replacement of the editor's snapshot log (histories.md step 4).

## 4. What merges into what, in which order (each step with its tests, none removes anything)

| # | step | first consumer | measure before |
|---|---|---|---|
| 1 | **`Widgets.render` and the `ui.*` kinds** in `FSharp.Gui` for the 12 kinds of the editor, next to the widgets (no change of them): a scene from an `Element`, with the derived ids | the widget editor's preview (it keeps drawing with its own code as well until the result is pixel-identical: AGENTS.md 13, 323 lines stay until then) | pixel check: the editor's surface for its sample page through both |
| 2 | **the editor's `Node` list becomes an `Element` tree in a `Doc`** through `Info.create/update` (first application to call them); `Persist` reads the old JSON and writes the new document; the old format stays readable | widget editor | bytes of a saved page, and of 200 steps of history before/after |
| 3 | **the editor's history is `Timeline`** (core#33, steps 1–4) | widget editor | bytes held by 200 typing steps: today 2 snapshots each |
| 4 | **a program holds an authored screen**: `ui.area` / `Embed` with `render`, ids scoped per area (gui#20) | a card of the school application or a cell of the accounting grid, as in composition.md; the screen is the one that the editor saved | the id-scoping measurement of gui#20 |
| 5 | **`Export.fs`** writes the tree as data (the file) and, where wanted, as F# that calls `render` with a constant tree, so that an application can embed a design without a file | widget editor | |
| 6 | the second widget set goes (row 4) | maintainer's go per AGENTS.md 13 | |

The order follows the layers: gui (`render`) first, then its consumers one repository at a time (ide), the compiler's pins last.  Steps 2–3 need core#33's `Timeline` limit and the `Edit.Doc` view, and touch no other application.

## 5. What is not merged

- **Screens of the first kind** (shell, panels, grids, dialogs) stay functions of a model to a scene: typed widgets, not property bags (document-model.md sec. 2).  They **may hold** a graph screen (step 4).
- The **scene graph** is not the model of a screen (handlers and glyph positions cannot be saved or compared, document-model.md sec. 2); it stays the output, with the semantic tree.
- `Gui.Document` (a page of text) is a different output of `Element` and stays.

## 6. Decisions asked (before any code)

1. **Reading of the picture**: two kinds of screen (sec. 0), the authored one as data; code screens stay code.  If the maintainer wants code screens as data too, say so: it costs the types of the widgets (handlers as names, props as atoms) for every screen of every application.
2. **The tree is `Info.Element`** (recommended) rather than a new `Doc` schema of its own: one shape, and the editor becomes the first application of `Info`'s graph half.  Risk: `Info` is documents-shaped (`Origin`, source lines); `Origin` is optional, so a screen has none.
3. **Handlers are names** resolved by the program (`Bind`), not closures.
4. **String ids derive from node ids and the area scope** (sec. 3): needs gui#20's scoping; until it exists the scope is `""` and the ids are `n<id>`.

## 7. Measured and not measured (2027-01-01)

Measured: the sizes and counts above, read from the files; the absence of a common widget signature (11 modules of `Widgets.fs`, `grep` of `let view`); the five kinds of id.  **Not measured** (and needed before steps 1–3): the pixel equality of a `render` of the editor's sample page against its current surface; the bytes of the snapshot log and of the `Doc` form; the cost of deriving ids per frame (gui#20's measurement).  No code was written for this page.

Looked for (find.mjs, 2027-01-01): `widget layout document node scene` -> `Info.Element`, `Graph.Doc`, `SceneDsl`, `WidgetEditor.Node`, `Gui.Document`, `FSharp.Graphics.Widgets`; nothing renders a widget from data today.

## 8. Status, 2027-01-02 (the numbers are measured; the steps of section 4 are done as far as this says)

- **Step 1 done** (gui 859fde0, ide 878d64f): `FSharp.Gui.Screen` draws the twelve `ui.*` kinds; 18 of 18 frames of the editor's page and kinds are byte-equal to `Nodes.widget` through the same stage, plus a rotated and faded box.  The old drawing (323 lines) stays until the maintainer says go.
- **Step 2 done in part** (ide 0b7bf84): the design is an `Info.Element` (`Page`), saved as version 2, and a file of version 1 opens (a test opens a file saved by the old writer).  The editor still edits its `Node` list; the document is its file and its log.
- **Step 3 done** (ide bec876c, core 9eab870, 0cfe6e5): the undo log is a `Graph.Timeline` over the design as a document; the model is a value again (`CanUndo`, `CanRedo`); the tape is bounded (`TapeLimit` 400).
- **The decisions of section 6** were accepted by the coordinator on 2027-01-01 (two kinds of screen, `Info.Element`, handlers as names, ids derived); the maintainer can overrule them.
- **Still to do:** the document as the editor's *model* (not only its file and its log), `ui.area` in an application (after gui#20), `Export`, and the newsletter and SCADA designers on the same base (ide#14: characterised next).
