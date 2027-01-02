/// The tests of the widget toolkit: the colour contrast of the themes, the semantics each widget reports, the placement of its elements, the keyboard, the clock, tabs, the grid, typed text
/// and the property widgets.  Written with Wasmecto: run under .NET (Program.fs) and as WebAssembly GC (the WasmTests project).
module FSharp.Gui.Tests.WidgetTests

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Graphics.Plot
open FSharp.Gui
open FSharp.Wasm.Edit
open FSharp.Wasm.Markdown
open Wasmecto

// ── harness: a check that fails is named and the section goes on, so that one run shows every check that broke ──
let private failed = ResizeArray<string>()
let check (name: string) (ok: bool) = if not ok then failed.Add name
let private section (name: string) (body: unit -> unit) : Test =
    testCase name <| fun () ->
        failed.Clear()
        body ()
        Expect.isTrue (failed.Count = 0) (String.concat "; " failed)

// ── 1. contrast (WCAG 1.4.3 text 4.5 : 1, 1.4.11 components 3 : 1) ────────
let channel (c: uint8) =
    let v = float c / 255.0
    if v <= 0.03928 then v / 12.92 else Math.Pow((v + 0.055) / 1.055, 2.4)
let luminance (c: Color) = 0.2126 * channel c.R + 0.7152 * channel c.G + 0.0722 * channel c.B
let contrast (a: Color) (b: Color) =
    let la, lb = luminance a, luminance b
    (max la lb + 0.05) / (min la lb + 0.05)

let contrastTests () =
    check "tempo: the durations and the curve are the design's"
        (Tempo.fast.DurationMs = 90.0f && Tempo.change.DurationMs = 160.0f && Tempo.enter.DurationMs = 280.0f && Tempo.leave.DurationMs = 160.0f
         && (match Tempo.enter.Easing with
             | CubicBezier(a, b) -> a = Vec2.create 0.2f 0.0f && b = Vec2.create 0.0f 1.0f
             | _ -> false))
    check "tempo: less motion is none" ((Tempo.respecting true Tempo.enter).DurationMs = 0.0f && Tempo.respecting false Tempo.enter = Tempo.enter)
    for name, (t: Theme) in [ "dark", Theme.dark; "light", Theme.light; "platform dark", Brand.dark; "platform light", Brand.light ] do
        let surfaces = [ "Background", t.Background; "Surface", t.Surface; "SurfaceRaised", t.SurfaceRaised ]
        let text (what: string) (fg: Color) (bg: Color) = check (sprintf "%s: %s %.2f : 1 (4.5)" name what (contrast fg bg)) (contrast fg bg >= 4.5)
        let part (what: string) (fg: Color) (bg: Color) = check (sprintf "%s: %s %.2f : 1 (3)" name what (contrast fg bg)) (contrast fg bg >= 3.0)
        for sname, s in surfaces do
            text (sprintf "Text on %s" sname) t.Text s
            text (sprintf "TextMuted on %s" sname) t.TextMuted s
            part (sprintf "Control on %s" sname) t.Control s
            part (sprintf "Focus on %s" sname) t.Focus s
            part (sprintf "Indicator on %s" sname) t.Indicator s
        // the label of a filled button in every state
        for what, fill in [ "Accent", t.Accent; "AccentHover", t.AccentHover; "AccentPressed", t.AccentPressed; "Danger", t.Danger
                            "Danger hover", hex 0xB91C1C; "Danger pressed", hex 0x991B1B ] do
            text (sprintf "OnAccent on %s" what) t.OnAccent fill
        // the label of the other variants on their fills
        for what, fill in [ "Surface", t.Surface; "SurfaceRaised (hover)", t.SurfaceRaised; "Border (pressed)", t.Border ] do
            text (sprintf "Text on %s" what) t.Text fill
        // the knob of a toggle that is off, on its track
        part "toggle knob off on SurfaceRaised" t.Control t.SurfaceRaised
        // a combo box row under the pointer
        text "OnAccent on Accent (menu row)" t.OnAccent t.Accent

// ── 2. a UI to build widgets with ──────────────────────────────────────────
let mutable state = UiState.empty
let mkUi () : Ui<UiMsg> =
    { Theme = Theme.dark; Text = TextEngine.approximate; State = state; Time = 0.0f; Lift = id
      Send = fun m -> state <- UiState.update state m }
let reset () = state <- UiState.empty

let nodes (scene: Scene) = SemanticTree.walk scene
let find (id: string) (scene: Scene) = nodes scene |> Array.find (fun s -> s.Id = id)
let resolved (scene: Scene) = Resolve.resolve TextEngine.approximate 10000.0f scene
let size (scene: Scene) = match Resolve.bounds (resolved scene) with Some b -> b | None -> Rect.zero

/// The texts a scene draws, in the order they are drawn.
let drawnTexts (scene: Scene) : string list =
    let found = ResizeArray<string>()
    let rec walk (s: Scene) =
        match s with
        | Text(t, _) -> found.Add t
        | Group items | Stack(_, items) -> List.iter walk items
        | Clip(_, c) | Padding(_, c) | Transform(_, c) | Opacity(_, c) | Reactive(_, c) | Semantic(_, c) | Cursor(_, c) | Animated(_, c) -> walk c
        | _ -> ()
    walk scene
    List.ofSeq found

/// A picture that can be found again.
let pictureOf (side: float32) : Scene =
    Semantic(Semantics.create "pic" Role.StaticText "pic", rectangle { bounds 0.0f 0.0f side side; fill Color.White })

/// Where the node `id` of a scene stands.
let placed (scene: Scene) (id: string) =
    SemanticTree.collect (Resolve.resolve TextEngine.approximate 10000.0f scene) |> Array.find (fun n -> n.Info.Id = id)

/// The colour the text `wanted` is drawn in.
let colorOf (wanted: string) (scene: Scene) : Color =
    let rec find (s: Scene) =
        match s with
        | Text(t, style) when t = wanted -> Some style.Color
        | Group items | Stack(_, items) -> List.tryPick find items
        | Clip(_, c) | Padding(_, c) | Transform(_, c) | Opacity(_, c) | Reactive(_, c) | Semantic(_, c) | Cursor(_, c) | Animated(_, c) -> find c
        | _ -> None
    (find scene).Value

let semanticsTests () =
    reset ()
    let ui = mkUi ()
    let clicked = ref 0
    let btn = Button.view ui "b" (Button.make "Save" (fun () -> clicked.Value <- clicked.Value + 1))
    let s = find "b" btn
    check "button: role Button, name is the label" (s.Role = Role.Button && s.Name = "Save")
    check "button: focusable, not disabled" (s.Focusable && not s.Disabled)
    s.Act SemanticAction.Activate
    check "button: Activate runs OnClick" (clicked.Value = 1)
    let off = Button.view ui "d" { Button.make "Off" ignore with Disabled = true }
    check "button: disabled is reported" ((find "d" off).Disabled)

    let toggled = ref false
    let cb = CheckBox.view ui "c" "Remember me" true (fun v -> toggled.Value <- v)
    let c = find "c" cb
    check "check box: role, name and checked state" (c.Role = Role.CheckBox && c.Name = "Remember me" && c.Checked = ValueSome true)
    c.Act SemanticAction.Activate
    check "check box: Activate flips the value" (toggled.Value = false)
    let tg = Toggle.view ui "t" "Notifications" false ignore
    check "toggle: role Switch, unchecked" ((find "t" tg).Role = Role.Switch && (find "t" tg).Checked = ValueSome false)

    let value = ref 0.5f
    let sl = Slider.viewNamed ui "s" "Volume" { Min = 0.0f; Max = 1.0f; Value = 0.5f; Width = 200.0f; OnChange = fun v -> value.Value <- v }
    let sn = find "s" sl
    check "slider: role, name, range and value" (sn.Role = Role.Slider && sn.Name = "Volume" && sn.Min = 0.0f && sn.Max = 1.0f && sn.Now = 0.5f && sn.Value = "50%")
    sn.Act SemanticAction.Increment
    check "slider: Increment is 5 % of the range" (abs (value.Value - 0.55f) < 1e-4f)
    sn.Act SemanticAction.Last
    check "slider: Last is the maximum" (value.Value = 1.0f)

    let tf = TextField.viewNamed ui "f" "Name" (fun _ -> ()) { Value = "Ada"; Placeholder = "Your name"; Width = 200.0f }
    let fn = find "f" tf
    check "text field: role TextBox, name is the label, not the placeholder" (fn.Role = Role.TextBox && fn.Name = "Name" && fn.Value = "Ada")

    let field (selected: bool) (value: string) = TextField.viewSelected ui "f" "Name" ignore selected { Value = value; Placeholder = "Your name"; Width = 200.0f }
    check "text field: selected text has a highlight behind it, empty text has nothing to highlight, and it is still the same text box"
        (countNodes (field true "Ada") = countNodes (field false "Ada") + 1 && countNodes (field true "") = countNodes (field false "") && (find "f" (field true "Ada")).Value = "Ada")

    let dd = Dropdown.viewNamed ui "v" "Variant" { Options = [ "A"; "B" ]; Selected = 1; Open = true; Width = 160.0f; OnToggle = ignore; OnSelect = ignore }
    let all = nodes dd
    check "combo box: role, value and expanded state" (let d = all |> Array.find (fun s -> s.Id = "v") in d.Role = Role.ComboBox && d.Value = "B" && d.Expanded = ValueSome true)
    check "combo box: an open menu lists its options, the selected one is marked"
        (all |> Array.filter (fun s -> s.Role = Role.Option) |> Array.map (fun s -> s.Name, s.Selected) = [| "A", false; "B", true |])

    let longName = "Slow customers and late deliveries"
    let narrow = Dropdown.viewNamed ui "v" "Variant" { Options = [ longName ]; Selected = 0; Open = true; Width = 90.0f; OnToggle = ignore; OnSelect = ignore }
    let named = nodes narrow
    check "combo box: a choice longer than the box is cut in what is drawn, not in what it says"
        (named |> Array.exists (fun s -> s.Role = Role.ComboBox && s.Value = longName) && named |> Array.exists (fun s -> s.Role = Role.Option && s.Name = longName)
         && (let drawn = drawnTexts narrow in drawn.Length = 2 && drawn |> List.forall (fun t -> t.EndsWith "…")))

    check "label: a heading is a heading, a body text is static text"
        ((nodes (Label.view ui Label.Heading "Inspector")).[0].Role = Role.Heading 2 && (nodes (Label.view ui Label.Body "Hello")).[0].Role = Role.StaticText)
    check "progress: role, name and value" (let p = (nodes (ProgressBar.viewNamed ui "Upload" 200.0f 0.25f)).[0] in p.Role = Role.ProgressBar && p.Name = "Upload" && p.Value = "25%")

/// What the pointer shows over a widget, at the middle of it.
let cursorOver (scene: Scene) : CursorKind =
    let r = resolved scene
    let b = match Resolve.bounds r with Some b -> b | None -> Rect.zero
    let d = Hit.Dispatcher()
    d.Handle(r, PointerMove(Vec2.create (b.X + b.W * 0.5f) (b.Y + b.H * 0.5f))) |> ignore
    d.Cursor

let cursorTests () =
    reset ()
    let ui = mkUi ()
    check "a button shows the pointing hand" (cursorOver (Button.view ui "b" (Button.make "Save" ignore)) = CursorKind.Pointer)
    check "a button that is off shows that it is" (cursorOver (Button.view ui "d" { Button.make "Off" ignore with Disabled = true }) = CursorKind.NotAllowed)
    check "a check box and a toggle show the pointing hand" (cursorOver (CheckBox.view ui "c" "Remember me" false ignore) = CursorKind.Pointer && cursorOver (Toggle.view ui "t" "On" false ignore) = CursorKind.Pointer)
    check "a text field shows the text cursor" (cursorOver (TextField.viewNamed ui "f" "Name" ignore { Value = "Ada"; Placeholder = ""; Width = 200.0f }) = CursorKind.Text)
    check "a slider shows the hand that grabs" (cursorOver (Slider.viewNamed ui "s" "Volume" { Min = 0.0f; Max = 1.0f; Value = 0.5f; Width = 200.0f; OnChange = ignore }) = CursorKind.Grab)
    check "a label shows nothing in particular" (cursorOver (Label.view ui Label.Body "Hello") = CursorKind.Default)

let placementTests () =
    reset ()
    let ui = mkUi ()
    for what, scene in [ "check box", CheckBox.view ui "c" "Remember me" false ignore
                         "toggle", Toggle.view ui "t" "On" false ignore
                         "slider", Slider.viewNamed ui "s" "V" { Min = 0.0f; Max = 1.0f; Value = 0.5f; Width = 200.0f; OnChange = ignore }
                         "button", Button.view ui "b" (Button.make "Save" ignore) ] do
        let b = size scene
        check (sprintf "%s is at least 24 x 24 (WCAG 2.5.8): %.0f x %.0f" what b.W b.H) (b.H >= 24.0f && b.W >= 24.0f)
    // the place of an element after the transforms around it
    let placed = Scene.translate 100.0f 50.0f (Button.view ui "b" (Button.make "Save" ignore))
    let all = SemanticTree.collect (resolved placed)
    let b = all.[0].Bounds
    check "collect: a button translated by (100, 50) is drawn there" (abs (b.X - 100.0f) < 0.01f && abs (b.Y - 50.0f) < 0.01f && b.W > 0.0f && b.H > 0.0f)
    check "collect: an element in a clip region that hides it is not visible"
        (let hidden = Clip(Rect.create 0.0f 0.0f 10.0f 10.0f, Scene.translate 100.0f 100.0f (Button.view ui "b" (Button.make "Save" ignore)))
         not (SemanticTree.collect (resolved hidden)).[0].Visible)
    check "collect: children follow their parent, siblings keep the scene's order"
        (let sc = Group [ Semantic(Semantics.create "list" Role.List "Items", Group [ Button.view ui "a" (Button.make "A" ignore); Button.view ui "b" (Button.make "B" ignore) ]) ]
         let n = SemanticTree.collect (resolved sc)
         n.Length = 3 && n.[0].Parent = -1 && n.[1].Parent = 0 && n.[2].Parent = 0 && n.[1].Info.Name = "A" && n.[2].Info.Name = "B")
    check "a Role.None element hides everything inside it, from the tab order too"
        (let sc = Group [ Semantic(Semantics.create "" Role.None "", Button.view ui "picture" (Button.make "A picture" ignore)); Button.view ui "real" (Button.make "Real" ignore) ]
         let names = SemanticTree.walk sc |> Array.map (fun s -> s.Name)
         let collected = SemanticTree.collect (resolved sc) |> Array.map (fun n -> n.Info.Name)
         names = [| "Real" |] && collected = [| "Real" |] && (SemanticTree.focusOrder (SemanticTree.walk sc)).Length = 1)
    check "collect: Order puts a sibling first"
        (let sc = Group [ Semantic({ Semantics.create "late" Role.Button "Late" with Order = 1 }, Empty); Semantic({ Semantics.create "early" Role.Button "Early" with Order = 0 }, Empty) ]
         (SemanticTree.walk sc |> Array.map (fun s -> s.Name)) = [| "Early"; "Late" |])

// ── 3. the keyboard ────────────────────────────────────────────────────────
let keyboardTests () =
    let keys = ResizeArray<string>()
    let value = ref 0.5f
    let clicks = ref 0
    let build () =
        let ui = mkUi ()
        let page =
            Group [
                Button.view ui "one" (Button.make "One" (fun () -> clicks.Value <- clicks.Value + 1))
                CheckBox.view ui "two" "Two" false ignore
                Slider.viewNamed ui "three" "Three" { Min = 0.0f; Max = 1.0f; Value = value.Value; Width = 200.0f; OnChange = fun v -> value.Value <- v }
                Button.view ui "off" { Button.make "Disabled" ignore with Disabled = true }
            ]
        Ui.root ui (fun k -> keys.Add k) page
    let press (key: string) =
        match build () with
        | Reactive(h, _) -> h (KeyDown key) |> ignore
        | _ -> ()
    reset ()
    press "Tab"
    check "Tab focuses the first focusable widget" (state.Focus = Some "one")
    press "Tab"
    press "Tab"
    check "Tab walks the order and arrives at the slider" (state.Focus = Some "three")
    press "Tab"
    check "Tab wraps around, a disabled widget is skipped" (state.Focus = Some "one")
    press "Shift" |> ignore
    reset ()
    // Shift+Tab goes backwards
    (match build () with Reactive(h, _) -> h (KeyDown "ShiftLeft") |> ignore | _ -> ())
    press "Tab"
    check "Shift+Tab from nowhere starts at the last focusable widget" (state.Focus = Some "three")
    (match build () with Reactive(h, _) -> h (KeyUp "ShiftLeft") |> ignore | _ -> ())
    state <- { state with Focus = Some "one" }
    press "Enter"
    press "Space"
    check "Enter and Space activate the focused button" (clicks.Value = 2)
    press " "
    check "a browser's \" \" is Space" (clicks.Value = 3)
    state <- { state with Focus = Some "three" }
    press "ArrowRight"
    check "ArrowRight on a slider steps up (a browser's name)" (abs (value.Value - 0.55f) < 1e-4f)
    press "Left"
    press "Left"
    check "Left steps down" (abs (value.Value - 0.45f) < 1e-4f)
    press "End"
    check "End jumps to the maximum" (value.Value = 1.0f)
    press "Home"
    check "Home jumps to the minimum" (value.Value = 0.0f)
    check "the keys the toolkit handled did not reach the application" (keys.Count = 0)
    press "q"
    check "other keys reach the application" (keys.Count = 1 && keys.[0] = "q")
    state <- { state with Focus = Some "two" }
    press "ArrowLeft"
    check "arrows on a check box are the application's (not a slider)" (keys.Count = 2 && keys.[1] = "Left")

// ── 5. a widget inside a scroll region ─────────────────────────────────────
let editFieldTests () =
    reset ()
    let ui = mkUi ()
    let calls = ResizeArray<int * bool>()
    let props (caret: int) (anchor: int) : TextField.EditProps = { Value = "hello world"; Placeholder = "Name"; Width = 200.0f; Height = 0.0f; Caret = caret; Anchor = anchor; Active = true }
    let field (caret: int) (anchor: int) = TextField.viewEditing ui "f" "Name" ignore (fun i extend -> calls.Add((i, extend))) (props caret anchor)
    let sn = find "f" (field 5 0)
    check "edit field: role TextBox, the name, and the text as its value" (sn.Role = Role.TextBox && sn.Name = "Name" && sn.Value = "hello world")
    let d = Hit.Dispatcher()
    let scene = field 0 0
    let at (x: float32) = Vec2.create x 14.0f
    d.Handle(scene, PointerMove (at 12.0f)) |> ignore
    d.Handle(scene, PointerDown(at 12.0f, 0)) |> ignore
    check "edit field: a press at the start of the text puts the caret before the first character" (calls.Count = 1 && calls.[0] = (0, false))
    check "edit field: and gives the field the focus" (state.Focus = Some "f")
    d.Handle(scene, PointerUp(at 12.0f, 0)) |> ignore
    calls.Clear()
    d.Handle(scene, PointerMove (at 190.0f)) |> ignore
    d.Handle(scene, PointerDown(at 190.0f, 0)) |> ignore
    check "edit field: a press past the end of the text puts the caret after the last character" (calls.Count = 1 && calls.[0] = (11, false))
    d.Handle(scene, PointerMove (at 40.0f)) |> ignore
    check "edit field: a drag extends the selection to the character nearest the pointer" (calls.Count = 2 && snd calls.[1] && fst calls.[1] > 0 && fst calls.[1] < 11)
    d.Handle(scene, PointerUp(at 40.0f, 0)) |> ignore
    let n = calls.Count
    d.Handle(scene, PointerMove (at 60.0f)) |> ignore
    check "edit field: a move after the release is no drag" (calls.Count = n)

type private Doc = { Selected: bool; Grid: bool }
type private DocMsg = Cut | Copy | Grid | Find

let private docCommands : Command<Doc, DocMsg> list =
    [ Commands.make "cut" "Edit" "Cut" [ "Ctrl+X" ] (fun _ -> Cut) |> Commands.whenEnabled (fun d -> d.Selected)
      Commands.make "copy" "Edit" "Copy" [ "Ctrl+C" ] (fun _ -> Copy) |> Commands.whenEnabled (fun d -> d.Selected)
      Commands.make "toggle-grid" "View" "Show the grid" [ "g" ] (fun _ -> Grid) |> Commands.whenActive (fun d -> d.Grid)
      Commands.make "find" "Help" "Find a command" [ "Ctrl+K"; "F1" ] (fun _ -> Find) ]

let commandTests () =
    reset ()
    let none, some = { Selected = false; Grid = false }, { Selected = true; Grid = true }
    check "a key resolves to the message of its command" (Commands.resolve docCommands some "Ctrl+X" = Some Cut && Commands.resolve docCommands some "F1" = Some Find)
    check "a command that cannot be done now does not resolve" (Commands.resolve docCommands none "Ctrl+X" = None)
    check "a key that is no command's resolves to nothing" (Commands.resolve docCommands some "Ctrl+Q" = None)
    check "the key that is shown is the first of its ways, a letter in capitals" (Commands.shortcut docCommands.[2] = "G" && Commands.shortcut docCommands.[3] = "Ctrl+K")
    check "a switch says whether it is on" (docCommands.[2].Active some && not (docCommands.[2].Active none))
    let ids (cs: Command<Doc, DocMsg> list) = cs |> List.map (fun c -> c.Id)
    check "search: every word has to be in the group, the title or the id" (ids (Commands.search docCommands some "edit cut") = [ "cut" ] && ids (Commands.search docCommands some "grid") = [ "toggle-grid" ])
    check "search: what can be done comes before what cannot" (ids (Commands.search docCommands none "edit") = [ "cut"; "copy" ] && ids (Commands.search docCommands { none with Selected = false } "e") |> List.head <> "cut")
    check "search: no query lists them all" ((Commands.search docCommands some "").Length = 4)
    check "help: the groups in order, with the commands that have a key" ((Commands.help [ "View"; "Edit" ] docCommands |> List.map (fun (g, cs) -> g, ids cs)) = [ "View", [ "toggle-grid" ]; "Edit", [ "cut"; "copy" ] ])

let paletteTests () =
    reset ()
    let none, some = { Selected = false; Grid = false }, { Selected = true; Grid = false }
    let press (k: string) (m: Doc) (p: PaletteState) = Palette.key false docCommands m k p
    let stay (o: PaletteOutcome<DocMsg>) = (match o with PaletteOutcome.Stay p -> p | _ -> failwith "expected Stay")
    let typed = Palette.start |> Palette.text "co" 
    check "typing goes into the query and lights the first hit" (typed.Query.Text = "co" && typed.Index = 0)
    let found, lit = Palette.hits docCommands some typed
    check "the hits are the commands that match (\"co\" is in copy and in command), the lit one inside the list" ((found |> List.map (fun c -> c.Id)) = [ "copy"; "find" ] && lit = 0)
    let down = stay (press "Down" some Palette.start)
    check "Down moves the light, Up moves it back, and not above the first" (down.Index = 1 && (stay (press "Up" some down)).Index = 0 && (stay (press "Up" some Palette.start)).Index = 0)
    check "the light stays inside the list however far Down went" (snd (Palette.hits docCommands some { Palette.start with Index = 50 }) = 3)
    check "Enter does the lit command" (press "Enter" some Palette.start = PaletteOutcome.Do Cut)
    check "Enter on a command that cannot be done now only closes" (press "Enter" none (Palette.start |> Palette.text "cut") = PaletteOutcome.Close)
    check "Escape closes" (press "Escape" some typed = PaletteOutcome.Close)
    check "step is what a key does short of running a command: Escape leaves, Up and Down move, a key of the line edits the query, another key changes nothing"
        (Palette.step false "Escape" typed = None
         && (Palette.step false "Down" typed |> Option.map (fun p -> p.Index)) = Some 1
         && (Palette.step false "x" typed |> Option.map (fun p -> p.Query.Text)) = Some "cox"
         && Palette.step false "F5" typed = Some typed)
    check "the keys of a line of text are the query's: a character, Backspace, the caret" ((stay (press "x" some typed)).Query.Text = "cox" && (stay (press "Backspace" some typed)).Query.Text = "c" && (stay (press "Left" some typed)).Query.Caret = 1)
    check "a key that is not the line's changes nothing" (press "F5" some typed = PaletteOutcome.Stay typed)
    // the scene: the row that is pressed runs its command and closes
    let ui = mkUi ()
    let closed, ran = ref 0, ResizeArray<DocMsg>()
    let win = Vec2.create 800.0f 600.0f
    let scene = Palette.view ui docCommands some Palette.start win (Palette.look "Type a command") (fun () -> closed.Value <- closed.Value + 1) (fun m -> ran.Add m)
    let d = Hit.Dispatcher()
    let p = Vec2.create (110.0f + 8.0f + 20.0f) (84.0f + 58.0f + 12.0f)           // x of the panel: (800 - 580) / 2, y: 14 % of the window
    d.Handle(scene, PointerMove p) |> ignore
    d.Handle(scene, PointerDown(p, 0)) |> ignore
    d.Handle(scene, PointerUp(p, 0)) |> ignore
    check "a press on the first row runs its command and closes the palette" (ran.Count = 1 && ran.[0] = Cut && closed.Value = 1)
    let outside = Vec2.create 10.0f 10.0f
    d.Handle(scene, PointerMove outside) |> ignore
    d.Handle(scene, PointerDown(outside, 0)) |> ignore
    check "a press on the backdrop closes it, and runs nothing" (closed.Value = 2 && ran.Count = 1)
    check "the palette is named for a screen reader" ((nodes scene |> Array.exists (fun s -> s.Id = Palette.id && s.Name.StartsWith "Command palette")))

let scrollTests () =
    reset ()
    let clicks = ref 0
    let ui = mkUi ()
    let inner = Button.view ui "inner" (Button.make "Inner" (fun () -> clicks.Value <- clicks.Value + 1))
    let scene = ScrollView.viewNamed ui "scroll" "Content" { Width = 200.0f; Height = 100.0f; Offset = 0.0f; OnScroll = ignore } inner
    let p = Vec2.create 20.0f 15.0f                                   // on the button
    // the router: the button is under the pointer, so it takes the press and the release; the region around it did not take them from it
    let d = Hit.Dispatcher()
    d.Handle(scene, PointerMove p) |> ignore
    d.Handle(scene, PointerDown(p, 0)) |> ignore
    d.Handle(scene, PointerUp(p, 0)) |> ignore
    check "a button in a ScrollView can be clicked" (clicks.Value = 1)
    check "a press on it focuses the button, not the region" (state.Focus = Some "inner")
    // where nothing of the content is, the region itself answers (a press focuses it)
    reset ()
    let q = Vec2.create 150.0f 80.0f
    d.Handle(scene, PointerMove q) |> ignore
    d.Handle(scene, PointerDown(q, 0)) |> ignore
    d.Handle(scene, PointerUp(q, 0)) |> ignore
    check "a press on the empty part of the region focuses the region" (state.Focus = Some "scroll")
    // a finger that is pressed on what is not a widget drags the content, as far as there is some and no further
    reset ()
    let seen = ref -1.0f
    let tall = rectangle { bounds 0.0f 0.0f 200.0f 400.0f; fill Theme.dark.Surface }
    let region (off: float32) = ScrollView.viewNamed ui "scroll" "Content" { Width = 200.0f; Height = 100.0f; Offset = off; OnScroll = (fun v -> seen.Value <- v) } tall
    let d2 = Hit.Dispatcher()
    let drag (off: float32) (from: float32) (target: float32) =
        let scene = region off
        d2.Handle(scene, PointerMove(Vec2.create 50.0f from)) |> ignore
        d2.Handle(scene, PointerDown(Vec2.create 50.0f from, 0)) |> ignore
        d2.Handle(scene, PointerMove(Vec2.create 50.0f target)) |> ignore
        seen.Value
    check "scroll: dragging up by 30 pixels moves the content 30 pixels up" (drag 0.0f 80.0f 50.0f = 30.0f)
    check "scroll: the drag follows the finger, from the offset where it began" (drag 100.0f 80.0f 50.0f = 130.0f && (d2.Handle(region 100.0f, PointerUp(Vec2.create 50.0f 50.0f, 0)) |> ignore; true))
    check "scroll: it stops at the end of the content (400 - 100)" (drag 250.0f 90.0f 10.0f = 300.0f && (d2.Handle(region 250.0f, PointerUp(Vec2.create 50.0f 10.0f, 0)) |> ignore; true))
    check "scroll: and at the start" (drag 10.0f 20.0f 90.0f = 0.0f && (d2.Handle(region 10.0f, PointerUp(Vec2.create 50.0f 90.0f, 0)) |> ignore; true))
    // after the release a moving pointer scrolls nothing
    seen.Value <- -1.0f
    d2.Handle(region 0.0f, PointerMove(Vec2.create 50.0f 70.0f)) |> ignore
    check "scroll: a pointer that moves over the region without being pressed does not scroll it" (seen.Value = -1.0f)

/// A host that draws only what changed asks the scene whether it changes with the clock: only a caret that blinks does, and only while its field has the focus.
let clockTests () =
    reset ()
    let ui = mkUi ()
    let field (focused: bool) =
        let ui = if focused then { ui with State = { ui.State with Focus = Some "f" } } else ui
        TextField.viewNamed ui "f" "Name" ignore { Value = "Ada"; Placeholder = ""; Width = 200.0f }
    check "a text field that has no focus does not depend on the clock" (not (isAnimating 0.0f (field false)))
    check "a text field that has the focus blinks, whenever one looks" (isAnimating 0.0f (field true) && isAnimating 987654.0f (field true))
    check "a button and a label stand still" (not (isAnimating 0.0f (Group [ Button.view ui "b" (Button.make "Save" ignore); Label.view ui Label.Body "Hello" ])))
    check "a caret sleeps between its steps: it asks to be drawn again when the next half second begins, never 'now'"
        (let d t = animationDelay t (field true)
         d 0.0f = ValueSome 500.0f && d 100.0f = ValueSome 400.0f && d 500.0f = ValueSome 500.0f && d 1234.0f = ValueSome 266.0f)
    check "an animation that moves continuously asks for a frame every time; with a caret next to it, too"
        (animationDelay 100.0f (Group [ field true; Animated(Transition.loop (Transition.linear 300), Empty) ]) = ValueSome 0.0f)
    check "a scene that stands still has no delay" (animationDelay 100.0f (field false) = ValueNone)
    check "a finite animation asks for frames until it has run, then no more"
        (let a = Animated(Transition.linear 500, Empty)
         isAnimating 100.0f a && not (isAnimating 500.0f a))
    check "an animation inside a transform, a clip, an opacity and a mask is found"
        (let a = Animated(Transition.loop (Transition.linear 500), Empty)
         [ Transform(Mat3x2.identity, a); Clip(Rect.create 0.0f 0.0f 1.0f 1.0f, a); Opacity(0.5f, a); Mask(Empty, a); Mask(a, Empty); Group [ Empty; Padding(Insets.zero, a) ] ]
         |> List.forall (isAnimating 0.0f))

// ── 7. tabs ────────────────────────────────────────────────────────────────
let tabsTests () =
    reset ()
    let ui = mkUi ()
    let chosen = ref ""
    let closed = ref ""
    let tab (id: string) (title: string) (closable: bool) : Tabs.Tab = { Id = id; Title = title; Closable = closable }
    let tabs = [ tab "pivot" "Pivot" false; tab "e1" "Entries 4010" true; tab "e2" "Entries 6200" true ]
    let props = { Tabs.make tabs "e1" (fun id -> chosen.Value <- id) with OnClose = fun id -> closed.Value <- id }
    let strip = Tabs.viewNamed ui "tabs" "Open tables" props
    let all = nodes strip
    check "tabs: the strip is a tab list with its name" (all |> Array.exists (fun s -> s.Id = "tabs" && s.Role = Role.TabList && s.Name = "Open tables"))
    let tabNodes = all |> Array.filter (fun s -> s.Role = Role.Tab)
    check "tabs: every tab is a tab, named by its title" (tabNodes |> Array.map (fun s -> s.Name) = [| "Pivot"; "Entries 4010"; "Entries 6200" |])
    check "tabs: exactly the selected one is selected, and only it is in the order of Tab" (tabNodes |> Array.map (fun s -> s.Selected, s.Focusable) = [| false, false; true, true; false, false |])
    check "tabs: a tab that can be closed has a button named after it" (all |> Array.filter (fun s -> s.Role = Role.Button) |> Array.map (fun s -> s.Name) = [| "Close Entries 4010"; "Close Entries 6200" |])
    (find "tabs/e2" strip).Act SemanticAction.Activate
    check "tabs: Activate selects the tab" (chosen.Value = "e2")
    (find "tabs/e1" strip).Act SemanticAction.Increment
    check "tabs: the right arrow goes to the next" (chosen.Value = "e2")
    (find "tabs/e1" strip).Act SemanticAction.Decrement
    check "tabs: the left arrow goes to the previous" (chosen.Value = "pivot")
    chosen.Value <- ""
    (find "tabs/e1" strip).Act SemanticAction.First
    check "tabs: Home goes to the first" (chosen.Value = "pivot")
    (find "tabs/e1" strip).Act SemanticAction.Last
    check "tabs: End goes to the last" (chosen.Value = "e2")
    chosen.Value <- ""
    (find "tabs/e1" (Tabs.viewNamed ui "tabs" "t" (Tabs.make [ tabs.[0]; tabs.[1] ] "e1" (fun id -> chosen.Value <- id)))).Act SemanticAction.Increment
    check "tabs: the right arrow on the last tab stays where it is" (chosen.Value = "")
    (find "tabs/close/e2" strip).Act SemanticAction.Activate
    check "tabs: the close button closes its tab" (closed.Value = "e2")
    let placed = Tabs.layout ui tabs
    check "tabs: tabs follow each other without gaps" (placed |> List.pairwise |> List.forall (fun ((_, x, w), (_, x2, _)) -> abs (x + w - x2) < 0.01f))
    check "tabs: a tab with a close button is wider than the same title without" (let (_, _, w) = placed.[1] in w > Ui.textWidth ui ui.Theme.FontSize "Entries 4010" + 2.0f * ui.Theme.PadX)
    // a click on the second tab, and on the first one's neighbour
    let d = Hit.Dispatcher()
    let (_, x, w) = placed.[2]
    let p = Vec2.create (x + 12.0f) 10.0f
    d.Handle(strip, PointerMove p) |> ignore
    d.Handle(strip, PointerDown(p, 0)) |> ignore
    d.Handle(strip, PointerUp(p, 0)) |> ignore
    check "tabs: a click on a tab selects it" (chosen.Value = "e2")
    check "tabs: a tab is hit-tested by its own area (the title's area has its width)" (w > 40.0f)
    // the arrows reach a focused tab through the toolkit's key handling
    reset ()
    chosen.Value <- ""
    let ui2 = { mkUi () with State = { UiState.empty with Focus = Some "tabs/e1" } }
    let stripFocused = Tabs.viewNamed ui2 "tabs" "Open tables" props
    let delivered = ref ""
    let root = Ui.root ui2 (fun k -> delivered.Value <- k) stripFocused
    (match root with Reactive(h, _) -> h (KeyDown "ArrowRight") |> ignore | _ -> ())
    check "tabs: the right arrow of a browser moves the focused tab to the next" (chosen.Value = "e2" && delivered.Value = "")

    // a strip with less room than its tabs need keeps the selected one in sight, and what is beside it
    reset ()
    let phone = mkUi ()
    let narrow (selected: string) = { Tabs.make tabs selected (fun id -> chosen.Value <- id) with Width = 200.0f }
    let widths = Tabs.layout phone tabs
    let total = widths |> List.sumBy (fun (_, _, w) -> w)
    check "tabs: a strip that has room does not move" (Tabs.offset phone { narrow "e2" with Width = total } = 0.0f)
    check "tabs: at the first tab it is at its start, at the last at its end" (Tabs.offset phone (narrow "pivot") = 0.0f && Tabs.offset phone (narrow "e2") = total - 200.0f)
    let (_, x1, w1) = widths.[1]
    check "tabs: a tab between them is in the middle" (abs (x1 - Tabs.offset phone (narrow "e1") + w1 * 0.5f - 100.0f) < 0.01f)
    // the last tab, which is far beyond the room, is where it is drawn: a tap on it there is a tap on it, and a tap to the left of the strip's room is on nothing
    chosen.Value <- ""
    let (_, x2, w2) = widths.[2]
    let strip2 = Tabs.viewNamed phone "tabs" "Open tables" (narrow "e2")
    let d4 = Hit.Dispatcher()
    let tap (x: float32) =
        d4.Handle(strip2, PointerMove(Vec2.create x 10.0f)) |> ignore
        d4.Handle(strip2, PointerDown(Vec2.create x 10.0f, 0)) |> ignore
        d4.Handle(strip2, PointerUp(Vec2.create x 10.0f, 0)) |> ignore
    tap (x2 + 12.0f)
    check "tabs: what has moved out of the room is not hit" (x2 + 12.0f > 200.0f && chosen.Value = "")
    tap (x2 - (total - 200.0f) + 12.0f)
    check "tabs: and what has moved into it is" (chosen.Value = "e2")

// ── 7b. the toolbar ────────────────────────────────────────────────────────
let toolbarTests () =
    reset ()
    let ui = mkUi ()
    let done_ = ResizeArray<string>()
    let icon (c: Color) : Scene = rectangle { bounds 0.0f 0.0f Toolbar.iconSize Toolbar.iconSize; fill c }
    let entries =
        [ Toolbar.item "new" "New project" icon true (fun () -> done_.Add "new")
          Toolbar.item "rename" "Rename" icon false (fun () -> done_.Add "rename")
          Toolbar.Separator
          Toolbar.item "up" "Move up" icon true (fun () -> done_.Add "up")
          Toolbar.item "down" "Move down" icon true (fun () -> done_.Add "down") ]
    let bar = Toolbar.view ui "tools" "Projects" entries
    let all = nodes bar
    check "toolbar: the row is a toolbar with its name" (all |> Array.exists (fun s -> s.Id = "tools" && s.Role = Role.Toolbar && s.Name = "Projects"))
    let buttons = all |> Array.filter (fun s -> s.Role = Role.Button)
    check "toolbar: every tool is a button named by what it does" (buttons |> Array.map (fun s -> s.Name) = [| "New project"; "Rename"; "Move up"; "Move down" |])
    check "toolbar: a tool that is off is disabled" (buttons |> Array.map (fun s -> s.Disabled) = [| false; true; false; false |])
    check "toolbar: only the first tool that is on is in the order of Tab" (buttons |> Array.map (fun s -> s.Focusable) = [| true; false; false; false |])
    (find "tools/new" bar).Act SemanticAction.Activate
    (find "tools/rename" bar).Act SemanticAction.Activate
    check "toolbar: Activate does what a tool that is on does, and a tool that is off does nothing" (List.ofSeq done_ = [ "new" ])
    done_.Clear()
    // the arrows walk the tools that are on and skip the one that is off
    (find "tools/new" bar).Act SemanticAction.Increment
    check "toolbar: the right arrow skips a tool that is off" (state.Focus = Some "tools/up")
    (find "tools/up" bar).Act SemanticAction.Decrement
    check "toolbar: the left arrow goes back over it" (state.Focus = Some "tools/new")
    (find "tools/new" bar).Act SemanticAction.Last
    check "toolbar: End goes to the last tool that is on" (state.Focus = Some "tools/down")
    (find "tools/down" bar).Act SemanticAction.First
    check "toolbar: Home goes to the first" (state.Focus = Some "tools/new")
    (find "tools/down" bar).Act SemanticAction.Increment
    check "toolbar: the right arrow on the last tool stays where it is" (state.Focus = Some "tools/new")
    // the focus moves the place in the order of Tab
    let ui2 = { mkUi () with State = { UiState.empty with Focus = Some "tools/up" } }
    let moved = nodes (Toolbar.view ui2 "tools" "Projects" entries) |> Array.filter (fun s -> s.Role = Role.Button)
    check "toolbar: the tool that has the focus is the one in the order of Tab" (moved |> Array.map (fun s -> s.Focusable) = [| false; false; true; false |])
    // the arrows of a keyboard reach a focused tool through the toolkit's key handling, and a button outside a toolbar keeps its arrows for the application
    reset ()
    let keyed (focus: string) (k: string) =
        state <- { UiState.empty with Focus = Some focus }
        let ui3 = mkUi ()
        let delivered = ref ""
        let both = Group [ Toolbar.view ui3 "tools" "Projects" entries; Button.view ui3 "save" (Button.make "Save" ignore) ]
        (match Ui.root ui3 (fun key -> delivered.Value <- key) both with Reactive(h, _) -> h (KeyDown k) |> ignore | _ -> ())
        state.Focus, delivered.Value
    check "toolbar: the right arrow of a browser moves the focus to the next tool" (keyed "tools/new" "ArrowRight" = (Some "tools/up", ""))
    check "toolbar: the left arrow moves it back" (keyed "tools/down" "ArrowLeft" = (Some "tools/up", ""))
    check "toolbar: Home and End go to the ends" (fst (keyed "tools/up" "Home") = Some "tools/new" && fst (keyed "tools/up" "End") = Some "tools/down")
    check "toolbar: a button that is not in a toolbar leaves its arrows to the application" (keyed "save" "ArrowRight" = (Some "save", "Right"))
    reset ()
    // the tooltip of the tool under the pointer: its name and its key, held inside the width that is given
    let hint (tool: string) = if tool = "new" then "Ctrl+N" else ""
    let over (tool: string) = { mkUi () with State = { UiState.empty with Hover = Some("tools/" + tool) } }
    check "toolbar: no tooltip without a tool under the pointer" (drawnTexts (Toolbar.tooltip ui "tools" 400.0f hint entries) = [])
    check "toolbar: the tooltip names the tool and its key" (drawnTexts (Toolbar.tooltip (over "new") "tools" 400.0f hint entries) = [ "New project"; "Ctrl+N" ])
    check "toolbar: a tool without a key has its name alone" (drawnTexts (Toolbar.tooltip (over "up") "tools" 400.0f hint entries) = [ "Move up"; "" ])
    // the places
    let placed = Toolbar.layout ui entries
    let side = Toolbar.toolSize ui
    check "toolbar: a tool is a target a finger can hit" (side >= ui.Theme.Target && side >= ui.Theme.ControlHeight)
    check "toolbar: the separator is narrower than a tool and the tools do not overlap" (placed |> List.pairwise |> List.forall (fun ((_, x, w), (_, x2, _)) -> x + w <= x2 + 0.01f) && (let (_, _, w) = placed.[2] in w < side))
    check "toolbar: the width is where the last entry ends, and a pane that is empty has none" (Toolbar.width ui entries = (let (_, x, w) = List.last placed in x + w) && Toolbar.width ui [] = 0.0f)
    check "toolbar: a touch screen makes the tools larger" (Toolbar.toolSize { ui with Theme = Theme.touch Theme.dark } >= 44.0f)
    // a click on a tool that is on, and on one that is off
    let d = Hit.Dispatcher()
    let click (x: float32) =
        let p = Vec2.create x (side * 0.5f)
        d.Handle(bar, PointerMove p) |> ignore
        d.Handle(bar, PointerDown(p, 0)) |> ignore
        d.Handle(bar, PointerUp(p, 0)) |> ignore
    let at (i: int) = let (_, x, w) = placed.[i] in x + w * 0.5f
    click (at 3)
    click (at 1)
    check "toolbar: a click does what the tool does; a click on a tool that is off does nothing" (List.ofSeq done_ = [ "up" ])

// ── 7c. the shell ──────────────────────────────────────────────────────────
let shellTests () =
    reset ()
    let ui = mkUi ()
    let chosen = ref ""
    let item (id: string) (title: string) (badge: Shell.Badge option) : Shell.NavItem = { Id = id; Title = title; Icon = Empty; Hint = ""; Badge = badge }
    let items = [ item "overview" "Overview" None; item "milling" "Milling" (Some { Count = 3; Tone = Shell.Alert }); item "alarms" "Alarms" (Some { Count = 0; Tone = Shell.Neutral }); item "trends" "Trends" (Some { Count = 142; Tone = Shell.Warn }) ]
    let frame = { Shell.make "Cerro Alto" items "milling" (fun id -> chosen.Value <- id) with Subtitle = "Concentrator"; Header = [ { Text = "Day shift"; Tone = Shell.Neutral }; { Text = "2 unacknowledged"; Tone = Shell.Alert } ]; Left = [ { Text = "PLC running"; Tone = Shell.Good } ]; Right = [ { Text = "10:42:07"; Tone = Shell.Neutral } ] }
    let size = Vec2.create 1280.0f 800.0f
    // where the page is
    let area = Shell.content frame size
    check "shell: the page is right of the navigation and between the header and the status bar" (area.X = Shell.navWidth && area.Y = Shell.headerHeight && area.W = 1280.0f - Shell.navWidth && area.H = 800.0f - Shell.headerHeight - Shell.statusHeight)
    let withBanner = { frame with BannerHeight = 40.0f }
    check "shell: a banner takes its height from the page" ((Shell.content withBanner size).Y = Shell.headerHeight + 40.0f && (Shell.content withBanner size).H = area.H - 40.0f)
    check "shell: a collapsed navigation gives the room to the page" ((Shell.content { frame with Collapsed = true } size).W = 1280.0f - Shell.navWidthCollapsed)
    check "shell: a window smaller than the chrome leaves no negative page" (let a = Shell.content frame (Vec2.create 100.0f 50.0f) in a.W >= 0.0f && a.H = 0.0f)
    check "shell: a wide window that is lower than the chrome leaves no page" (let a = Shell.content frame (Vec2.create 1280.0f 50.0f) in a.W = 1280.0f - Shell.navWidth && a.H = 0.0f)
    // what a screen reader gets
    let scene = Shell.view ui "app" frame size (Text("page", Ui.textStyle ui 14.0f Theme.dark.Text))
    let all = nodes scene
    check "shell: the navigation is a tab list named Areas" (all |> Array.exists (fun s -> s.Id = "app/nav" && s.Role = Role.TabList && s.Name = "Areas"))
    let tabs = all |> Array.filter (fun s -> s.Role = Role.Tab)
    check "shell: an item with alarms says how many in its name, one without says nothing" (tabs |> Array.map (fun s -> s.Name) = [| "Overview"; "Milling, 3 alarms waiting"; "Alarms"; "Trends, 142 alarms waiting" |])
    check "shell: only the selected item is in the order of Tab" (tabs |> Array.map (fun s -> s.Selected, s.Focusable) = [| false, false; true, true; false, false; false, false |])
    check "shell: the page is a tab panel named after the selected item" (all |> Array.exists (fun s -> s.Id = "app/page" && s.Role = Role.TabPanel && s.Name = "Milling"))
    check "shell: the application's name is the heading of the page" (all |> Array.exists (fun s -> s.Role = Role.Heading 1 && s.Name = "Cerro Alto"))
    check "shell: a badge is capped" (Shell.badgeText 142 = "99+" && Shell.badgeText 7 = "7")
    // a message is announced politely; the chips of the status bar (a clock) are not
    let announced (f: Shell.Frame) (w: Vec2) = nodes (Shell.view ui "app" f w Empty) |> Array.filter (fun s -> s.Live <> Live.Off)
    check "shell: the live region is there before there is anything to say, and it is polite" (announced frame size |> Array.map (fun s -> s.Id, s.Name, s.Live) = [| "app/announce", "", Live.Polite |])
    check "shell: a message is what the live region says" (announced { frame with Announce = "Saved" } size |> Array.map (fun s -> s.Name) = [| "Saved" |])
    check "shell: the live region is there on a phone too, where there is no status bar" (announced { frame with Announce = "Saved" } (Vec2.create 390.0f 844.0f) |> Array.map (fun s -> s.Name) = [| "Saved" |])
    // the keyboard and the pointer
    (find "app/nav/milling" scene).Act SemanticAction.Increment
    check "shell: the arrow goes to the next item" (chosen.Value = "alarms")
    (find "app/nav/milling" scene).Act SemanticAction.Decrement
    check "shell: and to the previous" (chosen.Value = "overview")
    (find "app/nav/milling" scene).Act SemanticAction.Last
    check "shell: End goes to the last" (chosen.Value = "trends")
    chosen.Value <- ""
    (find "app/nav/milling" scene).Act SemanticAction.Activate
    check "shell: Activate opens the item" (chosen.Value = "milling")
    let d = Hit.Dispatcher()
    let r = Shell.itemRect frame 3
    let p = Vec2.create (r.X + 40.0f) (r.Y + r.H * 0.5f)
    chosen.Value <- ""
    d.Handle(scene, PointerMove p) |> ignore
    d.Handle(scene, PointerDown(p, 0)) |> ignore
    d.Handle(scene, PointerUp(p, 0)) |> ignore
    check "shell: a click on an item opens it" (chosen.Value = "trends")
    // a click on the page is not a click on the navigation
    chosen.Value <- ""
    let q = Vec2.create (area.X + 100.0f) (area.Y + 100.0f)
    d.Handle(scene, PointerDown(q, 0)) |> ignore
    d.Handle(scene, PointerUp(q, 0)) |> ignore
    check "shell: a click on the page opens nothing" (chosen.Value = "")
    // the colours of the tones are readable in both themes
    for name, (t: Theme) in [ "dark", Theme.dark; "light", Theme.light ] do
        for tone in [ Shell.Neutral; Shell.Good; Shell.Info; Shell.Warn; Shell.Alert ] do
            let (fill, ink) = Shell.toneColors t tone
            check (sprintf "shell: %s %A text %.2f : 1 on its pill (4.5)" name tone (contrast ink fill)) (contrast ink fill >= 4.5)

// ── 7a. the boxes ──────────────────────────────────────────────────────────
let boxTests () =
    reset ()
    let ui = mkUi ()
    let body = rectangle { bounds 0.0f 0.0f 100.0f 40.0f; fill Theme.dark.Text }
    let styles = [ Box.Plain; Box.Rounded; Box.Double; Box.Heavy; Box.Dashed; Box.Brackets; Box.Notched ]
    for st in styles do
        let p = Box.make st
        let name = sprintf "box %A" st
        // nothing is drawn outside the size that was asked for, and the box has exactly that size
        let scene = Box.viewSized ui { p with Title = "Title"; Footer = "foot" } 240.0f 120.0f body
        let b = size scene
        check (sprintf "%s: the box is as large as it was asked to be (%.1f x %.1f)" name b.W b.H) (abs (b.W - 240.0f) < 0.6f && abs (b.H - 120.0f) < 0.6f && abs b.X < 0.6f && abs b.Y < 0.6f)
        // the content area is inside the box, the same on both sides, and the content hugged by a box fits it
        let area = Box.contentArea ui p 240.0f 120.0f
        check (sprintf "%s: the content area is symmetric inside the box" name) (area.X > 0.0f && abs (area.X - (240.0f - area.X - area.W)) < 0.01f && abs (area.Y - (120.0f - area.Y - area.H)) < 0.01f)
        let hugging = size (Box.view ui p body)
        check (sprintf "%s: a box that hugs its content is the content and its padding on every side (%.1f x %.1f)" name hugging.W hugging.H) (abs (hugging.W - (100.0f + 2.0f * area.X)) < 0.6f && abs (hugging.H - (40.0f + 2.0f * area.X)) < 0.6f)
        // a title is a region of the page named after it; a box without one is not
        let titled = nodes (Box.view ui { p with Title = "Crusher 1" } body)
        check (sprintf "%s: a title makes a region with the title as its name" name) (titled |> Array.exists (fun s -> s.Role = Role.Region && s.Name = "Crusher 1"))
        check (sprintf "%s: a box without a title is no region" name) (nodes (Box.view ui p body) |> Array.forall (fun s -> s.Role <> Role.Region))
        // a title and a footer take half their height above and below the line, and nothing else
        let plain = size (Box.view ui p body)
        let withTitle = size (Box.view ui { p with Title = "T" } body)
        let withBoth = size (Box.view ui { p with Title = "T"; Footer = "F" } body)
        check (sprintf "%s: a title adds the half of its height above the line" name) (withTitle.H > plain.H + 3.0f && withTitle.H < plain.H + 14.0f && withTitle.W = plain.W)
        check (sprintf "%s: a footer adds the same below it" name) (abs (withBoth.H - withTitle.H - (withTitle.H - plain.H)) < 0.6f)
    // what differs between the kinds
    let hug (st: Box.Style) = size (Box.view ui (Box.make st) body)
    check "box: a double line needs more room than a plain one (the second line and the gap)" ((hug Box.Double).W > (hug Box.Plain).W + 4.0f)
    check "box: a heavy line needs more room than a plain one" ((hug Box.Heavy).W > (hug Box.Plain).W)
    // the line is readable on the surface it is drawn on (WCAG 1.4.11, 3 : 1), the title on the colour behind the box (4.5 : 1)
    for name, (t: Theme) in [ "dark", Theme.dark; "light", Theme.light ] do
        check (sprintf "box: %s line %.2f : 1 on the fill (3)" name (contrast t.Control t.Surface)) (contrast t.Control t.Surface >= 3.0)
        check (sprintf "box: %s title %.2f : 1 on the colour behind (4.5)" name (contrast t.Text t.Background)) (contrast t.Text t.Background >= 4.5)

// ── 7a''. a touch screen ───────────────────────────────────────────────────
let touchTests () =
    reset ()
    let ui = { mkUi () with Theme = Theme.touch Theme.dark }
    let plain = mkUi ()
    let sliderProps : Slider.Props = { Min = 0.0f; Max = 1.0f; Value = 0.5f; Width = 200.0f; OnChange = ignore }
    let controls (ui: Ui<UiMsg>) =
        [ "button", Button.view ui "b" (Button.make "Save" ignore)
          "short button", Button.view ui "b" { Button.make "OK" ignore with Width = ValueSome 30.0f }
          "ghost button", Button.view ui "b" { Button.make "More" ignore with Variant = Button.Ghost }
          "check box", CheckBox.view ui "b" "Remember me" false ignore
          "toggle", Toggle.view ui "b" "On" false ignore
          "slider", Slider.viewNamed ui "b" "Volume" sliderProps
          "text field", TextField.viewNamed ui "b" "Name" ignore { Value = "Ada"; Placeholder = ""; Width = 200.0f }
          "combo box", Dropdown.viewNamed ui "b" "Unit" { Options = [ "kW"; "MW" ]; Selected = 0; Width = 200.0f; Open = false; OnToggle = ignore; OnSelect = ignore } ]
    for what, scene in controls ui do
        let b = (SemanticTree.collect (resolved scene) |> Array.find (fun n -> n.Info.Id = "b")).Bounds
        check (sprintf "touch: a %s is a target of 44 px (%.0f x %.0f)" what b.W b.H) (b.H >= 43.9f && b.W >= 43.9f)
    // the target grows around what is drawn: the face of a button is as high as it was, and is centred in its target
    let face = size (Button.view plain "b" (Button.make "Save" ignore))
    let target = (SemanticTree.collect (resolved (Button.view ui "b" (Button.make "Save" ignore))) |> Array.find (fun n -> n.Info.Id = "b")).Bounds
    check "touch: a button is drawn as high as it was, in a target that grows around it" (abs (face.H - 34.0f) < 0.6f && target.H >= 43.9f && abs ((target.Y + target.H * 0.5f) - face.H * 0.5f) < 0.6f)
    // a press in the part that was added is the button's
    let clicked = ref 0
    let btn = Button.view ui "b" (Button.make "Save" (fun () -> clicked.Value <- clicked.Value + 1))
    let d = Hit.Dispatcher()
    let above = Vec2.create 20.0f -4.0f
    d.Handle(resolved btn, PointerMove above) |> ignore
    d.Handle(resolved btn, PointerDown(above, 0)) |> ignore
    d.Handle(resolved btn, PointerUp(above, 0)) |> ignore
    check "touch: a click above the drawn button, in its target, is a click" (clicked.Value = 1)
    // the default theme draws what it drew: nothing is added to a control that is large enough
    let s = Button.view plain "b" (Button.make "Save" ignore)
    check "touch: with the default target a control is not wrapped" (obj.ReferenceEquals(Ui.reach plain 100.0f 34.0f s, s))
    check "touch: a tree row is a target of 44 px" (Tree.rowHeight ui >= 44.0f && Tree.rowHeight plain < 44.0f)
    check "touch: Theme.touch keeps a theme that asks for more, and changes nothing else" (let t = Theme.touch { Theme.dark with Target = 56.0f } in t.Target = 56.0f && (Theme.touch Theme.dark).ControlHeight = Theme.dark.ControlHeight)

// ── 7a'. the compact shell ─────────────────────────────────────────────────
let compactShellTests () =
    reset ()
    let ui = mkUi ()
    let chosen = ref ""
    let opened = ref false
    let item (id: string) (title: string) (badge: Shell.Badge option) : Shell.NavItem = { Id = id; Title = title; Icon = Empty; Hint = ""; Badge = badge }
    let items = [ item "overview" "Overview" None; item "milling" "Milling" (Some { Count = 3; Tone = Shell.Alert }); item "trends" "Trends" None ]
    let frame (isOpen: bool) =
        { Shell.make "Cerro Alto" items "overview" (fun id -> chosen.Value <- id) with
            Subtitle = "Concentrator"; Header = [ { Text = "Day shift"; Tone = Shell.Neutral }; { Text = "3 unacknowledged"; Tone = Shell.Alert } ]
            Left = [ { Text = "PLC running"; Tone = Shell.Good } ]; Right = [ { Text = "10:42:07"; Tone = Shell.Neutral } ]
            DrawerOpen = isOpen; OnDrawer = (fun o -> opened.Value <- o) }
    let phone = Vec2.create 390.0f 844.0f
    let wide = Vec2.create 1280.0f 800.0f
    check "compact: a window under 640 pixels is compact, one of 640 is not" (Shell.isCompact (Vec2.create 639.0f 800.0f) && not (Shell.isCompact (Vec2.create 640.0f 800.0f)))
    // the page has the whole width, under the header, down to the bottom: there is no status bar
    let area = Shell.content (frame false) phone
    check "compact: the page has the whole width and the height below the header" (area.X = 0.0f && area.Y = Shell.headerHeight && area.W = 390.0f && area.H = 844.0f - Shell.headerHeight)
    check "compact: a banner takes its height from the page" ((Shell.content { frame false with BannerHeight = 36.0f } phone).H = area.H - 36.0f)
    check "compact: the wide frame is what it was" (let a = Shell.content (frame false) wide in a.X = Shell.navWidth && a.W = 1280.0f - Shell.navWidth && a.H = 800.0f - Shell.headerHeight - Shell.statusHeight)
    // what a screen reader gets: a button named Menu, whether it is open, and no navigation until it is
    let closed = nodes (Shell.view ui "app" (frame false) phone Empty)
    check "compact: the menu is a button named Menu that says it is closed" (closed |> Array.exists (fun s -> s.Id = "app/menu" && s.Role = Role.Button && s.Name = "Menu" && s.Expanded = ValueSome false))
    check "compact: the navigation is not in the scene while the drawer is closed" (closed |> Array.forall (fun s -> s.Role <> Role.Tab && s.Role <> Role.TabList))
    check "compact: the status bar is not there" (closed |> Array.forall (fun s -> s.Id <> "app/status"))
    let openScene = Shell.view ui "app" (frame true) phone Empty
    let openNodes = nodes openScene
    check "compact: the open drawer is a region named Navigation with the items in it" (openNodes |> Array.exists (fun s -> s.Id = "app/drawer" && s.Name = "Navigation") && (openNodes |> Array.filter (fun s -> s.Role = Role.Tab) |> Array.length) = 3)
    check "compact: the menu says it is open" (openNodes |> Array.exists (fun s -> s.Id = "app/menu" && s.Expanded = ValueSome true))
    check "compact: the wide frame has no menu button" (nodes (Shell.view ui "app" (frame false) wide Empty) |> Array.forall (fun s -> s.Id <> "app/menu"))
    // the targets are what a finger hits
    check "compact: the menu button is a target of 44 pixels" (Shell.menuRect.W >= 44.0f && Shell.menuRect.H >= 44.0f)
    check "compact: an item of the drawer is a target of 44 pixels" ((Shell.drawerItemRect phone 0).H >= 44.0f)
    check "compact: the drawer leaves a strip of the page to tap on" (Shell.drawerWidth phone <= 390.0f - 56.0f)
    // the pointer: the menu opens it, an item chooses and closes, a tap beside the drawer closes it, a tap on the drawer does not
    let d = Hit.Dispatcher()
    let tap (scene: Scene) (p: Vec2) =
        d.Handle(scene, PointerMove p) |> ignore
        d.Handle(scene, PointerDown(p, 0)) |> ignore
        d.Handle(scene, PointerUp(p, 0)) |> ignore
    let centre (r: Rect) = Vec2.create (r.X + r.W * 0.5f) (r.Y + r.H * 0.5f)
    tap (Shell.view ui "app" (frame false) phone Empty) (centre Shell.menuRect)
    check "compact: a tap on the menu button opens the drawer" opened.Value
    opened.Value <- true
    tap (Shell.view ui "app" (frame true) phone Empty) (centre Shell.menuRect)
    check "compact: and a second tap closes it" (not opened.Value)
    opened.Value <- true; chosen.Value <- ""
    tap (Shell.view ui "app" (frame true) phone Empty) (centre (Shell.drawerItemRect phone 1))
    check "compact: a tap on an item chooses it" (chosen.Value = "milling")
    check "compact: and closes the drawer" (not opened.Value)
    // the whole row answers, not only the mark that is drawn in it
    let row = Shell.drawerItemRect phone 2
    for y in [ row.Y + 1.0f; row.Y + row.H - 1.0f ] do
        chosen.Value <- ""
        tap (Shell.view ui "app" (frame true) phone Empty) (Vec2.create (row.W * 0.5f) y)
        check "compact: an item is chosen at the edges of its row" (chosen.Value = "trends")
    opened.Value <- true; chosen.Value <- ""
    tap (Shell.view ui "app" (frame true) phone Empty) (Vec2.create 370.0f 500.0f)
    check "compact: a tap on the page beside the drawer closes it" (not opened.Value)
    check "compact: and chooses nothing" (chosen.Value = "")
    opened.Value <- true
    tap (Shell.view ui "app" (frame true) phone Empty) (Vec2.create 150.0f 700.0f)
    check "compact: a tap on the drawer where there is nothing does not close it" opened.Value
    // the keyboard
    opened.Value <- true
    check "compact: Escape closes an open drawer and the key is taken" (Shell.key (frame true) "Escape" && not opened.Value)
    opened.Value <- false
    check "compact: Escape with the drawer closed is left to the application" (not (Shell.key (frame false) "Escape") && not opened.Value)
    check "compact: another key is left to the application" (not (Shell.key (frame true) "Enter"))
    // the pills that do not fit beside the name are left out, so that nothing reaches past the window
    check "compact: the header of a narrow phone is not wider than the window" ((size (Shell.view ui "app" (frame false) (Vec2.create 320.0f 568.0f) Empty)).W <= 320.0f + 0.6f)
    check "compact: the scene of a phone is as large as the phone" (let b = size (Shell.view ui "app" (frame true) phone Empty) in abs (b.W - 390.0f) < 0.6f && abs (b.H - 844.0f) < 0.6f)

// ── 7b. the tree ───────────────────────────────────────────────────────────
let treeTests () =
    reset ()
    let ui = mkUi ()
    let selected = ref ""
    let toggled = ref ""
    let roots =
        [ Tree.node "p1" "Plant" [ Tree.node "a1" "Assets" [ Tree.leaf "a1x" "Pump 1"; Tree.leaf "a1y" "Valve 2" ]; Tree.leaf "d1" "Drawings" ]
          Tree.leaf "p2" "Archive" ]
    let isOpen (opened: string list) (id: string) = List.contains id opened
    let ids (rs: Tree.Row[]) = rs |> Array.map (fun r -> r.Node.Id)
    let view (opened: string list) (sel: string) = Tree.view ui "t" "Projects" (Tree.make roots sel (isOpen opened) (fun id -> selected.Value <- id) (fun id -> toggled.Value <- id))

    // the rows that are visible: depth first, a node's children follow it when it is open
    let rs = Tree.rows (isOpen [ "p1" ]) roots
    check "tree: only the children of an open node are rows" (ids rs = [| "p1"; "a1"; "d1"; "p2" |])
    check "tree: a row knows its depth, its parent, whether it has children and whether it is open" (rs |> Array.map (fun r -> r.Depth, r.Parent, r.HasChildren, r.Open) = [| 0, "", true, true; 1, "p1", true, false; 1, "p1", false, false; 0, "", false, false |])
    check "tree: opening a node inside an open one adds its children after it" (ids (Tree.rows (isOpen [ "p1"; "a1" ]) roots) = [| "p1"; "a1"; "a1x"; "a1y"; "d1"; "p2" |])
    check "tree: a node inside a closed one is not a row, and has no position" (ids (Tree.rows (isOpen [ "a1" ]) roots) = [| "p1"; "p2" |] && Tree.indexOf (Tree.rows (isOpen [ "a1" ]) roots) "a1x" = -1)
    check "tree: the position of a visible node is its row" (Tree.indexOf rs "d1" = 2 && Tree.indexOf rs "p2" = 3)
    check "tree: a window stays where it is while the row is in it, and moves by the least when it is not" (Tree.reveal 2 5 4 = 2 && Tree.reveal 4 5 2 = 2 && Tree.reveal 0 5 7 = 3 && Tree.reveal 3 0 9 = 3 && Tree.reveal 3 5 -1 = 3)

    // what assistive technology is told
    let sc = view [ "p1" ] "a1"
    let all = nodes sc
    check "tree: the tree is named, and its nodes are tree items with their names" (all.[0].Role = Role.Tree && all.[0].Name = "Projects" && (all |> Array.filter (fun n -> n.Role = Role.TreeItem) |> Array.map (fun n -> n.Name)) = [| "Plant"; "Assets"; "Drawings"; "Archive" |])
    let items = all |> Array.filter (fun n -> n.Role = Role.TreeItem)
    check "tree: a node says its level, from 1" (items |> Array.map (fun n -> n.Level) = [| 1; 2; 2; 1 |])
    check "tree: a node with children says whether it is open, a leaf says nothing" (items |> Array.map (fun n -> n.Expanded) = [| ValueSome true; ValueSome false; ValueNone; ValueNone |])
    check "tree: the selected node is selected, and only it is in the order of Tab" (items |> Array.map (fun n -> n.Selected, n.Focusable) = [| false, false; true, true; false, false; false, false |])
    check "tree: with nothing selected the first row is the one in the order of Tab" ((nodes (view [ "p1" ] "") |> Array.filter (fun n -> n.Role = Role.TreeItem) |> Array.map (fun n -> n.Focusable)) = [| true; false; false; false |])
    let marks = all |> Array.filter (fun n -> n.Role = Role.Button)
    check "tree: a node with children has a button that opens or closes it, named after it, and it is not in the order of Tab" (marks |> Array.map (fun n -> n.Name, n.Focusable) = [| "Close Plant", false; "Open Assets", false |])

    // a window of a large tree has only its rows
    let win = Tree.view ui "t" "Projects" { Tree.make roots "" (isOpen [ "p1" ]) ignore ignore with First = 1; Count = 2 }
    check "tree: only the rows of the window are in the scene" ((nodes win |> Array.filter (fun n -> n.Role = Role.TreeItem) |> Array.map (fun n -> n.Name)) = [| "Assets"; "Drawings" |])
    check "tree: a row is as high as a target a finger can hit" (Tree.rowHeight ui >= Ui.MinTarget)

    // what the nodes do when they are asked to
    let act (id: string) (a: SemanticAction) (opened: string list) = (find ("t/" + id) (view opened "")).Act a
    let focus () = state.Focus
    act "a1x" SemanticAction.Activate [ "p1"; "a1" ]
    check "tree: Activate selects the node" (selected.Value = "a1x")
    act "a1" SemanticAction.Expand [ "p1" ]
    check "tree: Right on a closed node opens it" (toggled.Value = "a1")
    toggled.Value <- ""
    act "p1" SemanticAction.Expand [ "p1" ]
    check "tree: Right on an open node steps into it" (focus () = Some "t/a1" && toggled.Value = "")
    act "d1" SemanticAction.Expand [ "p1" ]
    check "tree: Right on a leaf does nothing" (focus () = Some "t/a1" && toggled.Value = "")
    act "p1" SemanticAction.Collapse [ "p1" ]
    check "tree: Left on an open node closes it" (toggled.Value = "p1")
    toggled.Value <- ""
    act "a1" SemanticAction.Collapse [ "p1" ]
    check "tree: Left on a closed node steps out to its parent" (focus () = Some "t/p1" && toggled.Value = "")
    act "d1" SemanticAction.Collapse [ "p1" ]
    check "tree: Left on a leaf steps out to its parent" (focus () = Some "t/p1" && toggled.Value = "")
    focus () |> ignore
    act "p2" SemanticAction.Collapse [ "p1" ]
    check "tree: Left on a root that is closed goes nowhere" (focus () = Some "t/p1" && toggled.Value = "")
    act "a1" SemanticAction.Increment [ "p1" ]
    check "tree: Down goes to the next visible row" (focus () = Some "t/d1")
    act "a1" SemanticAction.Decrement [ "p1" ]
    check "tree: Up goes to the previous visible row" (focus () = Some "t/p1")
    act "a1" SemanticAction.Last [ "p1" ]
    check "tree: End goes to the last visible row" (focus () = Some "t/p2")
    act "a1" SemanticAction.First [ "p1" ]
    check "tree: Home goes to the first" (focus () = Some "t/p1")
    act "p1" SemanticAction.Decrement [ "p1" ]
    check "tree: Up on the first row stays where it is" (focus () = Some "t/p1")
    act "p2" SemanticAction.Increment [ "p1" ]
    check "tree: Down on the last row stays where it is" (focus () = Some "t/p1")

    // the mark has a target of its own, and a click on it does not select
    selected.Value <- ""
    toggled.Value <- ""
    (find "t/a1/toggle" (view [ "p1" ] "")).Act SemanticAction.Activate
    check "tree: the mark opens the node and does not select it" (toggled.Value = "a1" && selected.Value = "")
    let d = Hit.Dispatcher()
    let scene = view [ "p1" ] ""
    let h = Tree.rowHeight ui
    let at = Vec2.create 8.0f (h * 1.5f)
    let markAt = Vec2.create (8.0f + 16.0f + 8.0f) (h * 1.5f)
    toggled.Value <- ""
    d.Handle(scene, PointerMove markAt) |> ignore
    d.Handle(scene, PointerDown(markAt, 0)) |> ignore
    d.Handle(scene, PointerUp(markAt, 0)) |> ignore
    check "tree: a click on the mark of a row opens the node (and does not select it)" (toggled.Value = "a1" && selected.Value = "")
    d.Handle(scene, PointerMove at) |> ignore
    ignore at

    // the keys of a browser reach a focused node through the toolkit's key handling
    reset ()
    selected.Value <- ""
    toggled.Value <- ""
    let key (focused: string) (k: string) (opened: string list) =
        let ui2 = { mkUi () with State = { UiState.empty with Focus = Some focused } }
        let tree = Tree.view ui2 "t" "Projects" (Tree.make roots "" (isOpen opened) (fun id -> selected.Value <- id) (fun id -> toggled.Value <- id))
        let delivered = ref ""
        (match Ui.root ui2 (fun k -> delivered.Value <- k) tree with Reactive(h, _) -> h (KeyDown k) |> ignore | _ -> ())
        delivered.Value
    check "tree: ArrowRight on an open node moves into it, and the app does not hear the key" (key "t/p1" "ArrowRight" [ "p1" ] = "" && state.Focus = Some "t/a1")
    check "tree: ArrowLeft on a closed child moves out to the parent" (key "t/a1" "ArrowLeft" [ "p1" ] = "" && state.Focus = Some "t/p1")
    check "tree: ArrowRight on a closed node opens it" (key "t/a1" "ArrowRight" [ "p1" ] = "" && toggled.Value = "a1")
    check "tree: ArrowDown and ArrowUp walk the rows" (key "t/p1" "ArrowDown" [ "p1" ] = "" && state.Focus = Some "t/a1" && key "t/d1" "ArrowUp" [ "p1" ] = "" && state.Focus = Some "t/a1")
    check "tree: End and Home go to the ends" (key "t/p1" "End" [ "p1" ] = "" && state.Focus = Some "t/p2" && key "t/d1" "Home" [ "p1" ] = "" && state.Focus = Some "t/p1")
    check "tree: Enter and Space select the focused node" (key "t/d1" "Enter" [ "p1" ] = "" && selected.Value = "d1" && (selected.Value <- ""; key "t/a1" " " [ "p1" ] = "" && selected.Value = "a1"))

    // the same model as a drill-down: only the children of the node the path leads to, and a header that leaves
    reset ()
    let entered = ref ""
    let left = ref 0
    let drillView (path: string list) (sel: string) =
        Tree.view ui "d" "Projects" { Tree.make roots sel (fun _ -> false) (fun id -> selected.Value <- id) ignore with Mode = Tree.Drill; Path = path; OnEnter = (fun id -> entered.Value <- id); OnLeave = (fun () -> left.Value <- left.Value + 1) }
    let shown, here, whole = Tree.resolve roots [ "p1"; "a1" ]
    check "drill: a path leads to the children of its last node" (shown |> List.map (fun n -> n.Id) = [ "a1x"; "a1y" ] && here = Some (List.head (List.head roots).Children) && whole)
    let shown2, here2, whole2 = Tree.resolve roots [ "p1"; "zz"; "a1x" ]
    check "drill: a path that broke shows the nearest node that exists, and says so" (shown2 |> List.map (fun n -> n.Id) = [ "a1"; "d1" ] && (here2 |> Option.map (fun n -> n.Id)) = Some "p1" && not whole2)
    check "drill: the top shows the roots" (let s, h, w = Tree.resolve roots [] in s.Length = 2 && h.IsNone && w)
    check "drill: a phone drills, a wide window has the outline" (Tree.modeFor 390.0f = Tree.Drill && Tree.modeFor 1400.0f = Tree.Outline && Tree.modeFor 560.0f = Tree.Outline)
    let top = nodes (drillView [] "")
    check "drill: at the top there is no way back, and the roots are the rows" (top |> Array.filter (fun n -> n.Role = Role.Button) |> Array.isEmpty && (top |> Array.filter (fun n -> n.Role = Role.TreeItem) |> Array.map (fun n -> n.Name)) = [| "Plant"; "Archive" |])
    let deep = nodes (drillView [ "p1" ] "")
    check "drill: inside a node the header is a button that names where one is, and the rows are its children at level 2" ((deep |> Array.filter (fun n -> n.Role = Role.Button) |> Array.map (fun n -> n.Name)) = [| "Back from Plant" |] && (deep |> Array.filter (fun n -> n.Role = Role.TreeItem) |> Array.map (fun n -> n.Name, n.Level)) = [| "Assets", 2; "Drawings", 2 |])
    let dact (id: string) (a: SemanticAction) (path: string list) = (find ("d/" + id) (drillView path "")).Act a
    selected.Value <- ""
    dact "p1" SemanticAction.Activate []
    check "drill: a node with children is entered by Activate and is not selected" (entered.Value = "p1" && selected.Value = "")
    dact "p2" SemanticAction.Activate []
    check "drill: a leaf is selected by Activate" (selected.Value = "p2")
    entered.Value <- ""
    dact "p2" SemanticAction.Expand []
    check "drill: Right on a leaf does nothing" (entered.Value = "")
    dact "a1" SemanticAction.Expand [ "p1" ]
    check "drill: Right enters a node with children" (entered.Value = "a1")
    dact "a1" SemanticAction.Collapse [ "p1" ]
    check "drill: Left leaves" (left.Value = 1)
    dact "p1" SemanticAction.Collapse []
    check "drill: Left at the top goes nowhere" (left.Value = 1)
    (find "d/back" (drillView [ "p1" ] "")).Act SemanticAction.Activate
    check "drill: the header leaves" (left.Value = 2)
    dact "a1" SemanticAction.Increment [ "p1" ]
    check "drill: Down walks the rows of this node" (focus () = Some "d/d1")
    dact "a1" SemanticAction.Last [ "p1" ]
    check "drill: End goes to the last row of this node" (focus () = Some "d/d1")
    dact "d1" SemanticAction.First [ "p1" ]
    check "drill: Home goes to the first row of this node" (focus () = Some "d/a1")
    check "drill: a row is as high as a target a finger can hit" (Tree.rowHeight ui >= Ui.MinTarget)
    let dkey (focused: string) (k: string) (path: string list) =
        let ui2 = { mkUi () with State = { UiState.empty with Focus = Some focused } }
        let view2 = Tree.view ui2 "d" "Projects" { Tree.make roots "" (fun _ -> false) ignore ignore with Mode = Tree.Drill; Path = path; OnEnter = (fun id -> entered.Value <- id); OnLeave = (fun () -> left.Value <- left.Value + 1) }
        let delivered = ref ""
        (match Ui.root ui2 (fun k -> delivered.Value <- k) view2 with Reactive(h, _) -> h (KeyDown k) |> ignore | _ -> ())
        delivered.Value
    entered.Value <- ""
    check "drill: the keys of a browser: ArrowRight enters, ArrowLeft leaves, the app hears neither" (dkey "d/a1" "ArrowRight" [ "p1" ] = "" && entered.Value = "a1" && (let l = left.Value in dkey "d/a1" "ArrowLeft" [ "p1" ] = "" && left.Value = l + 1))

    // breadcrumbs: the same list under the path as buttons, each a way out; and the search
    let jumped = ref [ "-" ]
    let crumbView (path: string list) (width: float32) =
        Tree.view ui "c" "Projects" { Tree.make roots "" (fun _ -> false) ignore ignore with Mode = Tree.Crumbs; Path = path; Width = width; OnEnter = (fun id -> entered.Value <- id); OnJump = (fun p -> jumped.Value <- p) }
    let cn = nodes (crumbView [ "p1"; "a1" ] 400.0f)
    check "crumbs: the rows are the children of the node, the crumbs are buttons for the levels above and the last is no button" ((cn |> Array.filter (fun n -> n.Role = Role.TreeItem) |> Array.map (fun n -> n.Name)) = [| "Pump 1"; "Valve 2" |] && (cn |> Array.filter (fun n -> n.Role = Role.Button) |> Array.map (fun n -> n.Name)) = [| "Go to Projects"; "Go to Plant" |] && cn |> Array.exists (fun n -> n.Role = Role.StaticText && n.Name = "Assets"))
    check "crumbs: at the top there is no crumb row" (nodes (crumbView [] 400.0f) |> Array.filter (fun n -> n.Role = Role.Button) |> Array.isEmpty)
    (find "c/crumb/1" (crumbView [ "p1"; "a1" ] 400.0f)).Act SemanticAction.Activate
    check "crumbs: a crumb leaves to its level (the ids above it)" (jumped.Value = [ "p1" ])
    (find "c/crumb/0" (crumbView [ "p1"; "a1" ] 400.0f)).Act SemanticAction.Activate
    check "crumbs: the first is the top" (jumped.Value = [])
    check "crumbs: when they do not fit the oldest are one button that leaves one level above the first shown" (let narrow = nodes (crumbView [ "p1"; "a1" ] 20.0f) in (narrow |> Array.filter (fun n -> n.Role = Role.Button) |> Array.map (fun n -> n.Name)).[0] = "Earlier levels")
    check "search: nodes whose label holds the text, with where they are; nothing for an empty text" ((Tree.search roots "pu" |> List.map (fun n -> n.Id, n.Detail)) = [ "a1x", "Plant › Assets" ] && (Tree.search roots " ").IsEmpty && (Tree.search roots "A" |> List.map (fun n -> n.Id)) = [ "p1"; "a1"; "a1y"; "d1"; "p2" ])
    let fv = nodes (Tree.view ui "f" "Projects" { Tree.make roots "" (fun _ -> false) (fun id -> selected.Value <- id) ignore with Mode = Tree.Find; Query = "va" })
    check "search: the matches are rows of the list, with the keys of the tree" ((fv |> Array.filter (fun n -> n.Role = Role.TreeItem) |> Array.map (fun n -> n.Name)) = [| "Valve 2" |])

    // columns: one list per level, the path marked; the drop-down: the current node as a field, the list when dropped
    let colView (path: string list) (width: float32) (sel: string) =
        Tree.view ui "k" "Projects" { Tree.make roots sel (fun _ -> false) (fun id -> selected.Value <- id) ignore with Mode = Tree.Columns; Path = path; Width = width; OnJump = (fun p -> jumped.Value <- p) }
    let kn = nodes (colView [ "p1"; "a1" ] 0.0f "")
    let kitems = kn |> Array.filter (fun n -> n.Role = Role.TreeItem)
    check "columns: a column for the roots and one for each node of the path, in order" ((kitems |> Array.map (fun n -> n.Name, n.Level)) = [| "Plant", 1; "Archive", 1; "Assets", 2; "Drawings", 2; "Pump 1", 3; "Valve 2", 3 |])
    check "columns: the node of the path is marked in its column" ((kitems |> Array.filter (fun n -> n.Selected) |> Array.map (fun n -> n.Name)) = [| "Plant"; "Assets" |])
    check "columns: only the last columns that fit the width are in the scene" ((nodes (colView [ "p1"; "a1" ] 400.0f "") |> Array.filter (fun n -> n.Role = Role.TreeItem) |> Array.map (fun n -> n.Level) |> Array.distinct) = [| 2; 3 |])
    jumped.Value <- [ "-" ]
    (find "k/a1" (colView [ "p1" ] 0.0f "")).Act SemanticAction.Activate
    check "columns: a node with children is a way in: the path to it" (jumped.Value = [ "p1"; "a1" ])
    (find "k/d1" (colView [ "p1" ] 0.0f "")).Act SemanticAction.Activate
    check "columns: a leaf is chosen" (selected.Value = "d1" && jumped.Value = [ "p1"; "a1" ])
    (find "k/a1" (colView [ "p1"; "a1" ] 0.0f "")).Act SemanticAction.Collapse
    check "columns: Left goes out one level" (jumped.Value = [ "p1" ])
    (find "k/p2" (colView [] 0.0f "")).Act SemanticAction.Collapse
    check "columns: Left in the first column goes nowhere" (jumped.Value = [ "p1" ])
    (find "k/p1" (colView [] 0.0f "")).Act SemanticAction.Increment
    check "columns: Down walks the rows of the column" (focus () = Some "k/p2")
    let dropped = ref [ true ]
    let menuView (isDropped: bool) (path: string list) = Tree.view ui "m" "Projects" { Tree.make roots "" (fun _ -> false) ignore ignore with Mode = Tree.Menu; Path = path; Dropped = isDropped; Width = 240.0f; OnDrop = (fun d -> dropped.Value <- [ d ]); OnEnter = (fun id -> entered.Value <- id) }
    let m0 = nodes (menuView false [ "p1" ])
    let field = m0 |> Array.find (fun n -> n.Role = Role.ComboBox)
    check "menu: the field says where one is, and that the list is closed; no rows while it is closed" (field.Value = "Plant" && field.Expanded = ValueSome false && (m0 |> Array.filter (fun n -> n.Role = Role.TreeItem) |> Array.isEmpty))
    (find "m/field" (menuView false [])).Act SemanticAction.Activate
    check "menu: a press asks to show the list" (dropped.Value = [ true ])
    (find "m/field" (menuView true [])).Act SemanticAction.Activate
    check "menu: and a press on an open one asks to hide it" (dropped.Value = [ false ])
    let m1 = nodes (menuView true [ "p1" ])
    check "menu: dropped, the list is the drill-down of the node" ((m1 |> Array.find (fun n -> n.Role = Role.ComboBox)).Expanded = ValueSome true && (m1 |> Array.filter (fun n -> n.Role = Role.TreeItem) |> Array.map (fun n -> n.Name)) = [| "Assets"; "Drawings" |])
    check "menu: with no path the field carries the name of the tree" ((nodes (menuView false []) |> Array.find (fun n -> n.Role = Role.ComboBox)).Value = "Projects")

// ── 7f. what a thumb works ─────────────────────────────────────────────────
let thumbTests () =
    reset ()
    let ui = { mkUi () with Theme = Theme.roomy Brand.light }
    let tapped = ResizeArray<string>()
    let card =
        Card.view ui "card" 358.0f
            { Card.make "Chipata Traders and Sons of the Eastern Province Limited" with Detail = "2 x Cooking oil"; Value = "K290.00"; Chip = Some { Text = "Packed"; Tone = Shell.Info }; OnClick = Some(fun () -> tapped.Add "card") }
    let n = find "card" card
    check "card: one button that says all that is seen" (n.Role = Role.Button && n.Name = "Chipata Traders and Sons of the Eastern Province Limited, 2 x Cooking oil, K290.00, Packed")
    let size = (Ui.normalize ui card |> snd)
    check "card: as wide as asked, and a thumb's height" (size.X = 358.0f && size.Y >= 48.0f)
    n.Act SemanticAction.Activate
    check "card: Activate is a tap" (List.ofSeq tapped = [ "card" ])
    let long = "Chipata Traders and Sons"
    let listed (picture: Scene) (ink: Color voption) = Card.view ui "listed" 300.0f { Card.make long with Value = "K290.00"; Picture = picture; Ink = ink }
    let pictured = listed (pictureOf 40.0f) (ValueSome Color.White)
    let at = (placed pictured "pic").Bounds
    let titled (scene: Scene) = (drawnTexts scene |> List.head).Length
    check "card: the picture at the left, inside, and the title makes room for it" (at.X = ui.Theme.PadX && at.Y >= 0.0f && at.Y + at.H <= (snd (Ui.normalize ui pictured)).Y && titled pictured < titled (listed Empty ValueNone))
    check "card: the value in the colour asked for, else in the text's" (colorOf "K290.00" pictured = Color.White && colorOf "K290.00" (listed Empty ValueNone) = ui.Theme.Text)
    check "fit: a short text is left as it is, a long one is cut with a sign that it was" (Ui.ellipsis ui 16.0f 300.0f "Oil" = "Oil" && (let s = Ui.ellipsis ui 16.0f 80.0f "Cooking oil 5 litres" in s.EndsWith "…" && Ui.textWidth ui 16.0f s <= 80.0f))
    let wrapped = Fit.lines ui 16.0f 120.0f "not enough of CEMENT-50 in the Lusaka depot"
    check "lines: broken at spaces, each within the width, nothing lost" (wrapped.Length > 1 && wrapped |> List.forall (fun l -> Ui.textWidth ui 16.0f l <= 120.0f) && String.concat " " wrapped = "not enough of CEMENT-50 in the Lusaka depot")
    let closed = ref 0
    let toast = Toast.view ui "toast" 300.0f true "not enough of CEMENT-50 in the Lusaka depot" (fun () -> closed.Value <- closed.Value + 1)
    (find "toast" toast).Act SemanticAction.Activate
    check "toast: says it all, in lines, and a tap closes it" ((find "toast" toast).Name = "not enough of CEMENT-50 in the Lusaka depot" && closed.Value = 1 && (snd (Ui.normalize ui toast)).X = 300.0f)
    let chosen = ref -1
    let choice = Choice.view ui "pay" "Payment" 200.0f [ "Cash"; "Mobile money"; "On credit" ] 1 (fun i -> chosen.Value <- i)
    check "choice: the options in sight, the chosen one marked" ((find "pay/1" choice).Selected && not (find "pay/0" choice).Selected && (find "pay" choice).Role = Role.ListBox)
    (find "pay/2" choice).Act SemanticAction.Activate
    check "choice: Activate chooses" (chosen.Value = 2)
    check "choice: they go to the next line where the width ends" ((snd (Ui.normalize ui choice)).Y > ui.Theme.ControlHeight * 1.5f && (snd (Ui.normalize ui choice)).X <= 200.0f)
    let count = ref 3
    let stepper = Stepper.view ui "qty" "Cement" (Text(string count.Value, Ui.textStyle ui 16.0f ui.Theme.Text)) (fun () -> count.Value <- count.Value - 1) (fun () -> count.Value <- count.Value + 1)
    check "stepper: less and more are named after what is counted" ((find "qty/less" stepper).Name = "Less Cement" && (find "qty/more" stepper).Name = "More Cement")
    (find "qty/more" stepper).Act SemanticAction.Activate
    (find "qty/more" stepper).Act SemanticAction.Activate
    (find "qty/less" stepper).Act SemanticAction.Activate
    check "stepper: each does its own" (count.Value = 4)
    // a finger that starts on a button in a scroll region: a tap clicks, a drag scrolls and does not click
    let clicks = ref 0
    let offset = ref 0.0f
    let scene (off: float32) =
        ScrollView.viewNamed ui "page" "Page" { Width = 300.0f; Height = 200.0f; Offset = off; OnScroll = fun v -> offset.Value <- v }
            (column { gap 8.0f; children [ for i in 0 .. 9 -> Button.view ui ("b" + string i) (Button.make "Tap" (fun () -> clicks.Value <- clicks.Value + 1)) ] })
    let at (x: float32) (y: float32) = Vec2.create x y
    let drag (from: float32) (upTo: float32) =
        let d = Hit.Dispatcher()
        let s = scene 0.0f
        d.Handle(s, PointerDown(at 20.0f from, 0)) |> ignore
        d.Handle(s, PointerMove(at 20.0f upTo)) |> ignore
        d.Handle(s, PointerUp(at 20.0f upTo, 0)) |> ignore
    drag 20.0f 24.0f
    check "scroll: a press that hardly moves is a tap" (clicks.Value = 1 && offset.Value = 0.0f)
    drag 40.0f 10.0f
    check "scroll: a press on a button that goes up scrolls, and clicks nothing" (clicks.Value = 1 && offset.Value = 30.0f)
    // the focus ring: after a tap on a touch screen there is none, the keyboard and a pointer's screen keep theirs
    let rings (theme: Theme) (messages: UiMsg list) =
        let state = messages |> List.fold UiState.update UiState.empty
        match Ui.focusRing { ui with Theme = theme; State = state } "b" 40.0f 40.0f 4.0f with
        | Empty -> false
        | _ -> true
    check "focus ring: none behind a finger" (not (rings (Theme.roomy Brand.light) [ UiMsg.Press "b"; UiMsg.Focus "b"; UiMsg.Release ]))
    check "focus ring: the keyboard's focus shows" (rings (Theme.roomy Brand.light) [ UiMsg.Press "a"; UiMsg.Focus "a"; UiMsg.Release; UiMsg.Focus "b" ])
    check "focus ring: a screen for a mouse keeps it after a click" (rings Theme.light [ UiMsg.Press "b"; UiMsg.Focus "b"; UiMsg.Release ])
    // the bar of tabs of a phone
    let selected = ref ""
    let item (id: string) (title: string) (badge: Shell.Badge option) : Shell.NavItem = { Id = id; Title = title; Icon = Empty; Hint = ""; Badge = badge }
    let frame = { Shell.make "Logistics" [ item "home" "Home" None; item "orders" "Orders" (Some { Count = 2; Tone = Shell.Warn }) ] "home" (fun id -> selected.Value <- id) with TabBar = true }
    let phone = Vec2.create 390.0f 844.0f
    let area = Shell.content frame phone
    check "tab bar: the page ends where the bar begins" (area.H = 844.0f - Shell.headerHeight - Shell.tabBarHeight)
    let shell = Shell.view ui "app" frame phone Empty
    let tabs = nodes shell
    check "tab bar: the items are tabs, the menu button is gone" (tabs |> Array.exists (fun x -> x.Id = "app/nav/orders" && x.Role = Role.Tab && x.Name = "Orders, 2 waiting") && not (tabs |> Array.exists (fun x -> x.Id = "app/menu")))
    (find "app/nav/orders" shell).Act SemanticAction.Activate
    check "tab bar: a tap goes there" (selected.Value = "orders")
    // more items than a bar holds: four are named, the rest are behind "More", which opens the drawer above the bar
    let drawn = ref false
    let many =
        { frame with
            Items = frame.Items @ [ item "stock" "Stock" (Some { Count = 3; Tone = Shell.Alert }); item "settings" "Settings" None ]
            Tabs = [ "orders"; "home" ]; OnDrawer = (fun v -> drawn.Value <- v) }
    let closed = Shell.view ui "app" many phone Empty
    let bar = nodes closed
    check "tab bar: the named items are the tabs, in the order they are named" ((bar |> Array.filter (fun x -> x.Role = Role.Tab) |> Array.map (fun x -> x.Id)) = [| "app/nav/orders"; "app/nav/home" |])
    check "tab bar: what waits behind More is counted on it" ((find "app/more-tab" closed).Name = "More, 3 waiting")
    (find "app/more-tab" closed).Act SemanticAction.Activate
    check "tab bar: More opens the drawer" drawn.Value
    let opened = Shell.view ui "app" { many with DrawerOpen = true } phone Empty
    check "tab bar: the drawer has every item, with ids of its own" (nodes opened |> Array.exists (fun x -> x.Id = "app/more/nav/settings"))
    (find "app/more/nav/settings" opened).Act SemanticAction.Activate
    check "tab bar: a choice in the drawer goes there and closes it" (selected.Value = "settings" && not drawn.Value)

// ── 8. the grid ────────────────────────────────────────────────────────────
let gridFrame : Grid.Frame = { Rows = 1000; Cols = 12; Width = 240.0f + 4.0f * 112.0f; Height = 32.0f + 10.0f * 28.0f; Metrics = Grid.metrics }

let gridTests () =
    let f = gridFrame
    // 448 x 280 of body: 10 rows and 4 columns are in the window
    let c1 = Grid.clamp f { Grid.start with OffsetX = -5.0f; OffsetY = 1.0e9f }
    check "grid: offsets are held inside the table" (c1.OffsetX = 0.0f && c1.OffsetY = 1000.0f * 28.0f - 280.0f)
    check "grid: a table smaller than its window does not scroll" (let g = { f with Rows = 3; Cols = 2 } in let c = Grid.clamp g { Grid.start with OffsetX = 50.0f; OffsetY = 50.0f } in c.OffsetX = 0.0f && c.OffsetY = 0.0f)
    let r500 = Grid.reveal f 500 0 Grid.start
    check "grid: a cell far down is scrolled to by the least that shows it (its bottom at the window's)" (r500.OffsetY = 501.0f * 28.0f - 280.0f)
    check "grid: a cell that is in the window does not scroll" (let s = Grid.reveal f 3 1 Grid.start in s.OffsetX = 0.0f && s.OffsetY = 0.0f)
    check "grid: a cell above the window is scrolled to by its top" ((Grid.reveal f 2 0 { Grid.start with OffsetY = 1000.0f }).OffsetY = 56.0f)
    let h x y = Grid.hit f Grid.start x y
    check "grid: the body, the headers and the corner are told apart" (h 300.0f 50.0f = Grid.InBody(0, 0) && h 20.0f 50.0f = Grid.InRowHeader 0 && h 300.0f 10.0f = Grid.InColHeader 0 && h 10.0f 10.0f = Grid.Corner)
    check "grid: the cell under a point follows the scroll" (Grid.hit f { Grid.start with OffsetX = 112.0f; OffsetY = 56.0f } 245.0f 40.0f = Grid.InBody(2, 1))
    check "grid: outside the window, and past the last column, is nothing" (h -1.0f 5.0f = Grid.Outside && h 800.0f 50.0f = Grid.Outside && Grid.hit { f with Cols = 2 } Grid.start 600.0f 50.0f = Grid.Outside)
    let key name s = Grid.key f false name s
    let sel r c = { Grid.start with Selected = Some(r, c) }
    check "grid: a first arrow key selects the first cell" (match key "Down" Grid.start with Grid.Moved s -> s.Selected = Some(0, 0) | _ -> false)
    check "grid: the arrows move the selection by one, and stay at the edges"
        ((match key "Down" (sel 3 3) with Grid.Moved s -> s.Selected = Some(4, 3) | _ -> false)
         && (match key "Up" (sel 0 3) with Grid.Moved s -> s.Selected = Some(0, 3) | _ -> false)
         && (match key "Right" (sel 3 11) with Grid.Moved s -> s.Selected = Some(3, 11) | _ -> false)
         && (match key "Left" (sel 3 0) with Grid.Moved s -> s.Selected = Some(3, 0) | _ -> false))
    check "grid: a page is the window's height less a row" (match key "PageDown" (sel 3 0) with Grid.Moved s -> s.Selected = Some(12, 0) | _ -> false)
    check "grid: Home and End go to the ends of the row" ((match key "Home" (sel 5 7) with Grid.Moved s -> s.Selected = Some(5, 0) | _ -> false) && (match key "End" (sel 5 7) with Grid.Moved s -> s.Selected = Some(5, 11) | _ -> false))
    check "grid: moving the selection out of the window scrolls it into view" (match key "Down" (sel 9 0) with Grid.Moved s -> s.OffsetY = 11.0f * 28.0f - 280.0f | _ -> false)
    check "grid: Enter opens the cell, Space folds the row, Shift and Space the column"
        (key "Enter" (sel 4 2) = Grid.Open(4, 2) && key "Space" (sel 4 2) = Grid.ToggleRow 4 && Grid.key f true "Space" (sel 4 2) = Grid.ToggleCol 2)
    check "grid: other keys, and any key on an empty table, are left alone" (key "x" (sel 1 1) = Grid.Ignored && Grid.key { f with Rows = 0 } false "Down" Grid.start = Grid.Ignored)


    // the widget: only what is in the window is asked for
    reset ()
    let ui = mkUi ()
    let asked = ref 0
    let rowsAsked = ref 0
    let log = ref ""
    let shown = ref Grid.start
    let props (st: Grid.State) : Grid.Props<UiMsg> =
        { Frame = f; State = st; Corner = "Account / Period"
          Row = fun r -> rowsAsked.Value <- rowsAsked.Value + 1; { Label = (if r % 10 = 0 then "Group " + string r else "Row " + string r); Level = (if r % 10 = 0 then 0 else 1); Group = (r % 10 = 0); Open = false }
          Col = fun c -> { Label = "Col " + string c; Level = 0; Group = (c = 0); Open = true }
          Cell = fun r c -> asked.Value <- asked.Value + 1; { Text = string (r * 100 + c); Muted = (c = 3); Left = false }
          OnState = fun s -> shown.Value <- s
          OnToggleRow = fun r -> log.Value <- "row " + string r
          OnToggleCol = fun c -> log.Value <- "col " + string c
          OnOpen = fun r c -> log.Value <- sprintf "open %d,%d" r c }
    let scene = Grid.view ui "grid" "Ledger" (props (sel 4 2))
    check "grid: exactly the cells of the window are asked for (10 rows of 4 columns), and the selected one for its description, whatever the size of the table" (asked.Value = 10 * 4 + 1)
    check "grid: the rows of the window are asked for once, and the selected one for the description" (rowsAsked.Value = 10 + 1)
    // a text wider than its cell wraps: what is clipped to the cell is its first line alone
    let rec overOneLine (s: Scene) : bool =
        match s with
        | Clip(r, Text(_, st)) -> r.H > st.SizePx * st.LineHeight + 0.01f
        | Group cs -> List.exists overOneLine cs
        | Transform(_, c) | Clip(_, c) | Reactive(_, c) | Semantic(_, c) -> overOneLine c
        | _ -> false
    check "grid: a cell and a header show one line, never the top of a second" (not (overOneLine scene))
    // what does not fit is cut with a sign that it was, never dropped word by word ("Kaunda Hamoonga" must not read "Kaunda")
    let long = "Kaunda Hamoonga of the Kingfishers, who is away this week"
    let named : Grid.Line = { Label = long; Level = 0; Group = false; Open = false }
    let cut = Grid.view (mkUi ()) "grid" "Ledger" { props (sel 0 0) with Corner = long; Row = (fun _ -> named); Col = (fun _ -> named); Cell = fun _ _ -> { Text = long; Muted = false; Left = true } }
    let rec clipped (s: Scene) : (float32 * string * TextStyle) list =
        match s with
        | Clip(r, Text(t, st)) -> [ r.W, t, st ]
        | Group cs -> List.collect clipped cs
        | Transform(_, c) | Clip(_, c) | Reactive(_, c) | Semantic(_, c) -> clipped c
        | _ -> []
    check "grid: a text that does not fit ends with an ellipsis and fits its cell, its header and its corner"
        (let all = clipped cut
         not all.IsEmpty && all |> List.forall (fun (w, t, st) -> t.EndsWith "…" && ui.Text.Layout(t, st, 0.0f).Width <= w + 0.01f))
    let g = find "grid" scene
    check "grid: a region of its own, named, with the selected cell as its value" (g.Role = Role.Grid && g.Name = "Ledger" && g.Value = "Row 4, Col 2: 402")
    check "grid: the keys are in its description" (g.Description.Contains "Arrow keys")
    g.Act SemanticAction.Activate
    check "grid: Activate opens the selected cell" (log.Value = "open 4,2")
    // a pointer on the grid
    let d = Hit.Dispatcher()
    let at (x: float32) (y: float32) = Vec2.create x y
    let click (x: float32) (y: float32) =
        d.Handle(scene, PointerMove(at x y)) |> ignore
        d.Handle(scene, PointerDown(at x y, 0)) |> ignore
        d.Handle(scene, PointerUp(at x y, 0)) |> ignore
    click 300.0f 50.0f
    check "grid: a click on a cell selects it" (shown.Value.Selected = Some(0, 0))
    click 300.0f 50.0f
    reset ()
    let scene2 = Grid.view (mkUi ()) "grid" "Ledger" (props { Grid.start with Selected = Some(0, 0) })
    d.Handle(scene2, PointerMove(at 300.0f 50.0f)) |> ignore
    d.Handle(scene2, PointerDown(at 300.0f 50.0f, 0)) |> ignore
    check "grid: a click on the cell that is selected opens it" (log.Value = "open 0,0")
    click 20.0f 50.0f
    check "grid: a click on a row that is a total folds or opens it (row 0 is one)" (log.Value = "row 0")
    click 20.0f 80.0f
    check "grid: a click on a row that is not a total selects it in the column that is selected" (shown.Value.Selected = Some(1, 2))
    click 300.0f 10.0f
    check "grid: a click on the header of a column that is a total folds or opens it (column 0 is one)" (log.Value = "col 0")
    // ranges: Shift and the arrows, Shift and a click, a drag
    check "grid: a lone cell is a range of one, and nothing selected has none" (Grid.span (sel 3 4) = Some(3, 4, 3, 4) && Grid.span Grid.start = None && Grid.selectedCount (sel 3 4) = 1 && Grid.selectedCount Grid.start = 0)
    let stretched = (match Grid.key f true "Down" (sel 3 4) with Grid.Moved s -> s | _ -> Grid.start)
    check "grid: Shift and an arrow starts a range at the cell the cursor was on" (stretched.Selected = Some(4, 4) && stretched.Anchor = Some(3, 4) && Grid.span stretched = Some(3, 4, 4, 4))
    let wider = (match Grid.key f true "Right" stretched with Grid.Moved s -> s | _ -> Grid.start)
    check "grid: and goes on from where it started, up as well as down: a range is the rectangle between the anchor and the cursor" (Grid.span wider = Some(3, 4, 4, 5) && Grid.selectedCount wider = 4 && (match Grid.key f true "Up" (match Grid.key f true "Up" wider with Grid.Moved s -> s | _ -> wider) with Grid.Moved s -> Grid.span s = Some(2, 4, 3, 5) | _ -> false))
    check "grid: a move without Shift leaves the range and takes the cursor alone" (match Grid.key f false "Down" wider with Grid.Moved s -> s.Anchor = None && Grid.span s = Some(5, 5, 5, 5) | _ -> false)
    check "grid: a cell is in the range when it is in the rectangle" (Grid.contains wider 3 5 && Grid.contains wider 4 4 && not (Grid.contains wider 5 4) && not (Grid.contains wider 3 3))
    let rangeScene = Grid.view (mkUi ()) "grid" "Ledger" (props wider)
    check "grid: a range is announced in the value of the region" ((find "grid" rangeScene).Value.EndsWith "(2 rows by 2 columns selected)")
    let cellX (c: int) = 240.0f + float32 c * 112.0f + 10.0f
    let cellY (r: int) = 32.0f + float32 r * 28.0f + 10.0f
    let shiftUi = (let u = mkUi () in { u with State = { u.State with Shift = true } })
    let shiftScene = Grid.view shiftUi "grid" "Ledger" (props (sel 1 0))
    let d3 = Hit.Dispatcher()
    d3.Handle(shiftScene, PointerMove(at (cellX 2) (cellY 3))) |> ignore
    d3.Handle(shiftScene, PointerDown(at (cellX 2) (cellY 3), 0)) |> ignore
    check "grid: Shift and a click stretches the selection from the cell that had the cursor" (shown.Value.Anchor = Some(1, 0) && shown.Value.Selected = Some(3, 2))
    // a drag: the press selects, the moves that follow stretch the range from the press, and the release ends the gesture
    let dragScene = Grid.view (mkUi ()) "grid" "Ledger" (props (sel 0 3))
    let d4 = Hit.Dispatcher()
    d4.Handle(dragScene, PointerMove(at (cellX 0) (cellY 2))) |> ignore
    d4.Handle(dragScene, PointerDown(at (cellX 0) (cellY 2), 0)) |> ignore
    check "grid: a press on a cell selects it alone" (shown.Value.Selected = Some(2, 0) && shown.Value.Anchor = None)
    d4.Handle(dragScene, PointerMove(at (cellX 1) (cellY 4))) |> ignore
    check "grid: moving with the button down makes a range from the press to the cell under the pointer" (shown.Value.Anchor = Some(2, 0) && shown.Value.Selected = Some(4, 1))
    d4.Handle(dragScene, PointerMove(at (cellX 2) (cellY 5))) |> ignore
    check "grid: and follows it on, from the same cell" (shown.Value.Anchor = Some(2, 0) && shown.Value.Selected = Some(5, 2))
    d4.Handle(dragScene, PointerUp(at (cellX 2) (cellY 5), 0)) |> ignore
    shown.Value <- Grid.start
    d4.Handle(dragScene, PointerMove(at (cellX 3) (cellY 6))) |> ignore
    check "grid: after the release a move is only a move" (shown.Value = Grid.start)
    // sorting: the header of a column that is no total says so, and the column that is sorted by is marked
    let sorted = ref -1
    let plain = Grid.viewSorted (mkUi ()) "grid" "Ledger" None (fun c -> sorted.Value <- c) (props (sel 4 2))
    let marked = Grid.viewSorted (mkUi ()) "grid" "Ledger" (Some(1, true)) ignore (props (sel 4 2))
    let d2 = Hit.Dispatcher()
    d2.Handle(plain, PointerMove(at 420.0f 10.0f)) |> ignore
    d2.Handle(plain, PointerDown(at 420.0f 10.0f, 0)) |> ignore
    check "grid: a press on the header of a column that is no total is told to onSort, with its place (column 1)" (sorted.Value = 1)
    check "grid: the column that is sorted by is marked in its header, and a grid without a sort draws what it drew" (countNodes marked > countNodes plain && countNodes (Grid.view (mkUi ()) "grid" "Ledger" (props (sel 4 2))) = countNodes plain)
    // the wheel
    d.Handle(scene, PointerMove(at 300.0f 100.0f)) |> ignore
    d.Handle(scene, Scroll(at 0.0f 3.0f)) |> ignore
    check "grid: the wheel up at the top stays at the top" (shown.Value.OffsetY = 0.0f)
    d.Handle(scene, Scroll(at 0.0f -3.0f)) |> ignore
    check "grid: the wheel down (negative Y in notches) scrolls the table down, 36 px a notch" (shown.Value.OffsetY = 108.0f)
    d.Handle(scene, Scroll(at 1.0f 0.0f)) |> ignore
    check "grid: the wheel to the right scrolls toward the last column" (shown.Value.OffsetX = 36.0f)
    d.Handle(scene, Scroll(at 0.0f -1.0f)) |> ignore
    check "grid: a notch down is 36 px" (shown.Value.OffsetY = 36.0f)
    // an offset far down asks for rows far down
    asked.Value <- 0
    let far = Grid.view (mkUi ()) "grid" "Ledger" (props { Grid.start with OffsetY = 500.0f * 28.0f })
    check "grid: scrolled far down it still asks for a window's worth" (asked.Value = 10 * 4)
    check "grid: and says what it shows" ((find "grid" (Grid.view (mkUi ()) "grid" "Ledger" (props { Grid.start with OffsetY = 500.0f * 28.0f; Selected = Some(502, 1) }))).Value = "Row 502, Col 1: 50201")

    // under a finger (a touch theme) a drag scrolls the table, and a tap does what a click does, once the finger is lifted
    reset ()
    let thumbUi = (let u = mkUi () in { u with Theme = Theme.touch u.Theme })
    let under (st: Grid.State) = Grid.view thumbUi "grid" "Ledger" (props st)
    let thumb = Hit.Dispatcher()
    let finger (scene: Scene) (from: Vec2) (moves: Vec2 list) =
        thumb.Handle(scene, PointerMove from) |> ignore
        thumb.Handle(scene, PointerDown(from, 0)) |> ignore
        for m in moves do thumb.Handle(scene, PointerMove m) |> ignore
        thumb.Handle(scene, PointerUp((match List.tryLast moves with Some m -> m | None -> from), 0)) |> ignore
    shown.Value <- Grid.start
    log.Value <- ""
    finger (under Grid.start) (at (cellX 2) (cellY 5)) [ at (cellX 2 - 40.0f) (cellY 5 - 100.0f) ]
    check "grid: a finger that drags scrolls the table with it" (shown.Value.OffsetX = 40.0f && shown.Value.OffsetY = 100.0f)
    check "grid: and selects nothing and opens nothing" (shown.Value.Selected = None && log.Value = "")
    shown.Value <- { Grid.start with OffsetY = 100.0f }
    finger (under shown.Value) (at (cellX 0) (cellY 2)) [ at (cellX 0) (cellY 2 + 300.0f) ]
    check "grid: it stops where the table starts" (shown.Value.OffsetY = 0.0f)
    shown.Value <- Grid.start
    let tapped = under Grid.start
    thumb.Handle(tapped, PointerDown(at (cellX 1) (cellY 2), 0)) |> ignore
    check "grid: a finger that is only down has done nothing yet" (shown.Value = Grid.start)
    thumb.Handle(tapped, PointerMove(at (cellX 1 + 4.0f) (cellY 2 + 4.0f))) |> ignore
    thumb.Handle(tapped, PointerUp(at (cellX 1 + 4.0f) (cellY 2 + 4.0f), 0)) |> ignore
    check "grid: a tap, which is never quite still, selects the cell when the finger is lifted" (shown.Value.Selected = Some(2, 1) && shown.Value.OffsetY = 0.0f)
    let after = shown.Value
    thumb.Handle(tapped, PointerMove(at (cellX 3) (cellY 6))) |> ignore
    check "grid: what moves after the tap stretches no range" (shown.Value = after)
    finger (under after) (at (cellX 1) (cellY 2)) []
    check "grid: a tap on the selected cell opens it" (log.Value = "open 2,1")
    log.Value <- ""
    finger (under Grid.start) (at 20.0f (cellY 0)) [ at 20.0f (cellY 0 - 3.0f) ]
    check "grid: a tap on a total folds or opens it" (log.Value = "row 0")
    log.Value <- ""
    finger (under Grid.start) (at 20.0f (cellY 0)) [ at 20.0f (cellY 0 - 60.0f) ]
    check "grid: a drag that began on a total does not" (log.Value = "")

    // where the platform says what points, that decides, not the theme: a finger on a wide page scrolls, a mouse under a touch theme selects
    reset ()
    let told (theme: Theme) (by: bool) (st: Grid.State) =
        let u = mkUi ()
        Grid.view { u with Theme = theme; State = UiState.update u.State (UiMsg.Finger by) } "grid" "Ledger" (props st)
    shown.Value <- Grid.start
    finger (told Theme.dark true Grid.start) (at (cellX 2) (cellY 5)) [ at (cellX 2) (cellY 5 - 100.0f) ]
    check "grid: a finger on a wide page (no touch theme) scrolls" (shown.Value.OffsetY = 100.0f && shown.Value.Selected = None)
    shown.Value <- Grid.start
    finger (told (Theme.touch Theme.dark) false Grid.start) (at (cellX 0) (cellY 1)) [ at (cellX 1) (cellY 2) ]
    check "grid: a mouse under a touch theme selects a range" (shown.Value.OffsetY = 0.0f && shown.Value.Anchor = Some(1, 0) && shown.Value.Selected = Some(2, 1))
    check "what points: the platform's word before the theme's" (
        let u = mkUi ()
        let by (v: bool) = { u with State = UiState.update u.State (UiMsg.Finger v) }
        not (Ui.byFinger u) && Ui.byFinger { u with Theme = Theme.touch u.Theme } && Ui.byFinger (by true) && not (Ui.byFinger { by false with Theme = Theme.touch u.Theme }))

    // the options of a dropdown are as high as a finger needs
    reset ()
    let menu (theme: Theme) =
        let u = mkUi ()
        Dropdown.view { u with Theme = theme } "d" { Options = [ "One"; "Two" ]; Selected = 0; Open = true; Width = 200.0f; OnToggle = ignore; OnSelect = fun i -> log.Value <- "option " + string i }
    let pick (theme: Theme) (y: float32) =
        log.Value <- ""
        let scene, d5 = menu theme, Hit.Dispatcher()
        d5.Handle(scene, PointerDown(at 20.0f y, 0)) |> ignore
        d5.Handle(scene, PointerUp(at 20.0f y, 0)) |> ignore
        log.Value
    let below (theme: Theme) (y: float32) = theme.ControlHeight + 8.0f + y
    check "dropdown: a row is 30 high under a mouse" (pick Theme.dark (below Theme.dark 45.0f) = "option 1")
    check "dropdown: and 44 under a finger" (pick (Theme.touch Theme.dark) (below Theme.dark 40.0f) = "option 0" && pick (Theme.touch Theme.dark) (below Theme.dark 60.0f) = "option 1")

let textTests () =
    // what a browser says for a key is the character, with the layout and Shift applied: all of these were dropped
    let apply shift key = TextEdit.apply shift key ""
    check "text: punctuation as a browser names it is typed (. , - / ; ' = _)" ([ "."; ","; "-"; "/"; ";"; "'"; "="; "_" ] |> List.forall (fun k -> apply false k = k))
    check "text: what Shift made is typed as it is (! ? : \" @ #)" ([ "!"; "?"; ":"; "\""; "@"; "#" ] |> List.forall (fun k -> apply false k = k || apply true k = k))
    check "text: a letter of another layout is typed (ä ö ü ß)" ([ "ä"; "ö"; "ü"; "ß" ] |> List.forall (fun k -> apply false k = k))
    check "text: a key name of a desktop host is still a key (Period, Number1, Space, Backspace)" (apply false "Period" = "." && apply false "Number1" = "1" && apply false "Space" = " " && TextEdit.apply false "Backspace" "ab" = "a")
    check "text: a control character or an unknown key name types nothing" (apply false "\t" = "" && apply false "F5" = "" && apply false "Dead" = "")
    check "text: typed text is appended as the platform made it (Caps Lock, AltGr, accents, the euro sign)" (TextEdit.typed "H" "" = "H" && TextEdit.typed "@" "a" = "a@" && TextEdit.typed "\u20AC" "5" = "5\u20AC" && TextEdit.typed "\u00E9" "caf" = "caf\u00E9")
    check "text: a control character is not text" (TextEdit.typed "\n" "a" = "a" && TextEdit.typed "" "a" = "a")
    let keys = ResizeArray<string>()
    let texts = ResizeArray<string>()
    let ui = mkUi ()
    let page = Ui.rootText ui (fun k -> keys.Add k) (fun t -> texts.Add t) (Group [ Label.view ui Label.Caption "x" ])
    let send e = match page with Reactive(h, _) -> h e |> ignore | _ -> ()
    send (TextInput "@"); send (KeyDown "Backspace"); send (TextInput "H"); send (KeyDown "ArrowLeft")
    check "text: rootText hands text to onText and the other keys to onKey" (List.ofSeq texts = [ "@"; "H" ] && List.ofSeq keys = [ "Backspace"; "Left" ])
    let keys2 = ResizeArray<string>()
    let plain = Ui.root ui (fun k -> keys2.Add k) (Group [ Label.view ui Label.Caption "x" ])
    (match plain with Reactive(h, _) -> h (TextInput "a") |> ignore; h (KeyDown "Enter") |> ignore | _ -> ())
    check "text: root does not hear text, only keys" (List.ofSeq keys2 = [ "Enter" ])

let chartTests () =
    let dark, light = ChartTheme.ofTheme Theme.dark, ChartTheme.ofTheme Theme.light
    check "charts: the series start with the indicator of the page's theme, and there are six colours" (dark.Palette.Length = 6 && dark.Palette.[0] = Theme.dark.Indicator && light.Palette.[0] = Theme.light.Indicator)
    check "charts: the background, the plot, the text and the tones are the theme's" (dark.Background = Theme.dark.Background && dark.Plot = Theme.dark.Surface && dark.Text = Theme.dark.Text && dark.Up = Theme.dark.Success && dark.Down = Theme.dark.Danger)
    check "charts: the dark theme and the light one make charts that differ" (dark.Background <> light.Background && dark.Text <> light.Text)
    reset ()
    let ui = mkUi ()
    let spec = Plot.create |> Plot.title "MRR" |> Plot.categories [ "Jan"; "Feb"; "Mar" ] |> Plot.bars "Pro" [ 4.0; 6.0; 5.0 ] |> Plot.bars "Team" [ 2.0; 3.0; 3.5 ]
    let heard = ref (Some Vec2.zero)
    let view hidden pointer = Chart.view ui hidden pointer (fun p -> heard.Value <- p) ignore spec 400.0f 240.0f
    let chart = view [] None
    check "charts: a chart is an image named by its title" (let s = find "plot" chart in s.Role = Role.Image && s.Name = "MRR")
    let d = Hit.Dispatcher()
    d.Handle(chart, PointerMove(Vec2.create 120.0f 100.0f)) |> ignore
    check "charts: the pointer over the chart is told to the application, where it is in the chart" (heard.Value = Some(Vec2.create 120.0f 100.0f))
    d.Handle(chart, PointerLeave(Vec2.create 120.0f 100.0f)) |> ignore
    check "charts: and when it leaves" (heard.Value = None)
    check "charts: the pointer over a mark lights it and shows its card" (countNodes (view [] (Some(Vec2.create 120.0f 200.0f))) > countNodes chart || countNodes (view [] (Some(Vec2.create 60.0f 100.0f))) > countNodes chart)
    check "charts: a series that is switched off is not drawn" (countNodes (view [ "Team" ] None) < countNodes chart)
    // any figure: a mark that is tied to data can be pressed
    let tile = { Mark.make "tile" RectMark [| 20.0f; 20.0f; 100.0f; 60.0f |] Theme.dark.Indicator with Ties = [| "Rent" |]; Tip = { Title = "Rent"; Name = "Rent"; Value = "1" } }
    let figure =
        Figure.make (fun view ->
            let plan = Plot.plan view (Plot.create |> Plot.title "Costs")
            { plan with Pick = Nearest; Target = { plan.Target with Marks = [| tile |] } })
    let chosen = ResizeArray<string>()
    let shown selected = Chart.figureIn ui dark [] selected None ignore ignore (fun names -> chosen.AddRange names) figure 400.0f 240.0f
    d.Handle(shown [], PointerDown(Vec2.create 60.0f 40.0f, 0)) |> ignore
    d.Handle(shown [], PointerDown(Vec2.create 300.0f 200.0f, 0)) |> ignore
    check "charts: a press on a mark of a figure tells its names, a press beside it nothing" (List.ofSeq chosen = [ "Rent" ])
    // the page's text engine measures the labels: in a face three times as wide, names no longer stand level (months would be thinned instead: a sequence)
    let regions = Plot.create |> Plot.categories [ "North"; "South"; "East"; "West" ] |> Plot.bars "Pro" [ 4.0; 6.0; 5.0; 7.0 ]
    let wide =
        { new ITextEngine with
            member _.Layout(text, style, _) = { Glyphs = [||]; Width = float32 text.Length * style.SizePx * 1.8f; Height = style.SizePx * style.LineHeight } }
    let rec turned (s: Scene) : int =
        match s with
        | Transform(m, Transform(_, Clip(_, Scene.Text _))) when m.M12 <> 0.0f -> 1
        | Group cs -> cs |> List.sumBy turned
        | Transform(_, c) | Clip(_, c) | Semantic(_, c) | Reactive(_, c) | Cursor(_, c) -> turned c
        | _ -> 0
    let shownIn (ui: Ui<UiMsg>) = turned (Chart.view ui [] None ignore ignore regions 400.0f 240.0f)
    check "charts: the labels are measured by the text engine of the page" (shownIn ui = 0 && shownIn { ui with Text = wide } = 4)

let propertiesTests () =
    let ui = mkUi ()
    let sizeR = Properties.range 8.0f 96.0f 2.0f |> Properties.unit "px"
    check "properties: a value snaps to the step and stays inside the range" (Properties.snap sizeR 9.4f = 10.0f && Properties.snap sizeR 1.0f = 8.0f && Properties.snap sizeR 500.0f = 96.0f && Properties.snap sizeR 8.9f = 8.0f)
    check "properties: a value is shown with its unit and decimals" (Properties.show sizeR 16.0f = "16px" && Properties.show (Properties.range 0.0f 1.0f 0.05f |> Properties.decimals 2) 0.5f = "0.50" && Properties.show (Properties.range -10.0f 10.0f 1.0f) -3.0f = "-3")

    // the number with a step down and a step up
    let got = ResizeArray<float32>()
    let number v = Properties.number ui "fs" "Font size" sizeR v got.Add
    let act (id: string) (scene: Scene) = (find id scene).Act SemanticAction.Activate
    act "fs-plus" (number 16.0f); act "fs-minus" (number 16.0f)
    check "properties: the buttons of a number step it by the step" (List.ofSeq got = [ 18.0f; 14.0f ])
    check "properties: the step down is off at the lowest value, the step up at the highest" ((find "fs-minus" (number 8.0f)).Disabled && not (find "fs-plus" (number 8.0f)).Disabled && (find "fs-plus" (number 96.0f)).Disabled)
    check "properties: the value of a number is read out with its caption" (nodes (number 16.0f) |> Array.exists (fun s -> s.Name = "Font size 16px"))

    // a choice and its segments
    let picked = ResizeArray<int>()
    let align = Properties.choice ui "align" "Align" [ "Left"; "Centre"; "Right" ] 1 picked.Add
    act "align-2" align; act "align-0" align
    check "properties: a segment of a choice picks its index" (List.ofSeq picked = [ 2; 0 ])
    check "properties: every segment is a button with its name" ([ "Left"; "Centre"; "Right" ] |> List.forall (fun n -> nodes align |> Array.exists (fun s -> s.Role = Role.Button && s.Name = n)))

    // a colour of a palette
    let palette = [ "Red", Color.rgba 220uy 38uy 38uy 255uy; "Green", Color.rgba 22uy 163uy 74uy 255uy; "Blue", Color.rgba 37uy 99uy 235uy 255uy ]
    let chosen = ResizeArray<int>()
    let colour = Properties.color ui "tint" "Colour" palette 1 chosen.Add
    act "tint-0" colour; act "tint-2" colour
    check "properties: a swatch picks its colour" (List.ofSeq chosen = [ 0; 2 ])
    check "properties: the chosen swatch says it is chosen, the others do not" ((find "tint-1" colour).Checked = ValueSome true && (find "tint-0" colour).Checked = ValueSome false)
    check "properties: a swatch has the name of its colour and a target of 24 pixels" ((find "tint-0" colour).Name = "Red" && (size (Properties.color ui "t" "c" [ "A", Color.White ] 0 ignore)).H >= 24.0f)

    // an angle: the slider moves in steps of one, the presets are the right angles
    let turns = ResizeArray<float32>()
    let angle = Properties.angle ui "rot" "Rotation" 90.0f turns.Add
    act "rot-preset2" angle; act "rot-preset0" angle
    check "properties: the presets of an angle are the right angles" (List.ofSeq turns = [ 180.0f; 0.0f ])
    (find "rot" angle).Act SemanticAction.Increment
    check "properties: an arrow key moves the slider and the value is a whole degree" (turns.Count = 3 && turns.[2] = Properties.snap (Properties.range 0.0f 360.0f 1.0f) turns.[2] && turns.[2] > 90.0f)
    check "properties: the preset that is the value is the primary button" (nodes angle |> Array.exists (fun s -> s.Name = "90\u00B0"))

    // a section keeps its rows in order under the heading
    let sec = Properties.section ui "Text" [ Properties.toggle ui "bold" "Bold" true ignore; number 12.0f ]
    check "properties: a section has its heading and its rows" (nodes sec |> Array.exists (fun s -> s.Name = "Text") && nodes sec |> Array.exists (fun s -> s.Id = "bold") && nodes sec |> Array.exists (fun s -> s.Id = "fs-plus"))
    check "properties: a row is as wide as the column of the inspector" ((size (Properties.slider ui "w" "Width" sizeR 20.0f ignore)).W <= Properties.Width + 1.0f)
    // a label of its own size
    let big = Label.viewSized ui Label.Body (ValueSome 40.0f) "Hello"
    check "properties: a label of its own font size is taller than the body text" ((size big).H > (size (Label.view ui Label.Body "Hello")).H + 10.0f)

type private Counter = { Count: int; Window: Vec2; Asking: bool }
type private CounterMsg = Inc | Ask | Done | Resized of Vec2 | Gui of UiMsg

let hostTests () =
    let program : Program<Counter, CounterMsg> =
        { Update =
            (fun m msg ->
                match msg with
                | Inc -> { m with Count = m.Count + 1 }
                | Ask -> { m with Asking = true }
                | Done -> { m with Asking = false }
                | Resized s -> { m with Window = s }
                | Gui _ -> m)
          Lift = Gui
          Unlift = (function Gui u -> Some u | _ -> None)
          Focus = (fun before after -> if not before.Asking && after.Asking then Some "answer" elif before.Asking && not after.Asking then Some "list" else None)
          Theme = (fun size m -> if size.X < 400.0f then Theme.touch Theme.dark elif m.Count > 100 then Theme.light else Theme.dark)
          Fit = (fun size m -> if size.X <> m.Window.X || size.Y <> m.Window.Y then Some(Resized size) else None)
          View = (fun ui _ m -> Label.view ui Label.Body (string m.Count)) }
    let mutable now = 0.0
    let clock () = now <- now + 2.0; now
    let host = Host<Counter, CounterMsg>(TextEngine.approximate, program, { Count = 0; Window = Vec2.zero; Asking = false }, clock)
    host.Dispatch Inc
    host.Dispatch Inc
    check "host: a message is handled at once, and counted" (host.Model.Count = 2 && host.Version = 2)
    check "host: what a message cost is what the clock says" (host.LastUpdateMs = 2.0)
    host.Dispatch(Gui(UiMsg.Focus "a"))
    host.Dispatch(Gui(UiMsg.Hover "b"))
    check "host: the toolkit's messages move the state of the pointer and the focus, which the host holds" (host.State.Focus = Some "a" && host.State.Hover = Some "b")
    host.Dispatch Ask
    check "host: a model that changed its mode is asked where the focus goes, and it goes there" (host.State.Focus = Some "answer")
    host.Dispatch Done
    check "host: and where it goes when the mode is over" (host.State.Focus = Some "list")
    host.Dispatch Inc
    check "host: a message that changes no mode leaves the focus alone" (host.State.Focus = Some "list")
    let size = Vec2.create 800.0f 600.0f
    host.Build(0.0f, size) |> ignore
    check "host: a window of another size is told to the model before the scene is built" (host.Model.Window = size && host.Version = 8)
    host.Build(0.0f, size) |> ignore
    check "host: and only once" (host.Version = 8)
    let scene = host.Build(0.0f, Vec2.create 360.0f 640.0f)
    check "host: the window is the size it was told" (host.Model.Window.X = 360.0f && (match Resolve.bounds (Resolve.resolve TextEngine.approximate 10000.0f scene) with Some b -> b.H > 0.0f | None -> false))
    let before = host.Version
    host.Finger true
    check "host: what points is told to the state of the pointer, and the scene is out of date" (host.State.Finger = ValueSome true && host.Version = before + 1)
    host.Finger false
    check "host: and a mouse again" (host.State.Finger = ValueSome false)
    host.ReducedMotion true
    check "host: less motion is told to the state the views read" host.State.ReducedMotion

    // the same program as a core program: a command is asked by the update and carried out by the host's `perform`, and an emit is applied inside the update
    let asked = ResizeArray<string>()
    let core : FSharp.Wasm.Elmish.Program<Counter, CounterMsg> =
        { Init = (fun () -> { Count = 0; Window = Vec2.zero; Asking = false }, FSharp.Wasm.Elmish.Cmd.after 10 Inc)
          Update =
            (fun m msg ->
                match msg with
                | Inc when m.Count = 0 -> { m with Count = 1 }, FSharp.Wasm.Elmish.Batch [ FSharp.Wasm.Elmish.Emit Ask; FSharp.Wasm.Elmish.Cmd.call "storage" "save" (fun _ -> Done) ]
                | Inc -> { m with Count = m.Count + 1 }, FSharp.Wasm.Elmish.CmdNone
                | Ask -> { m with Asking = true }, FSharp.Wasm.Elmish.CmdNone
                | Done -> { m with Asking = false }, FSharp.Wasm.Elmish.CmdNone
                | Resized s -> { m with Window = s }, FSharp.Wasm.Elmish.CmdNone
                | Gui _ -> m, FSharp.Wasm.Elmish.CmdNone)
          Subscribe = (fun _ -> []) }
    let perform (dispatch: CounterMsg -> unit) (cmd: FSharp.Wasm.Elmish.Cmd<CounterMsg>) =
        match cmd with
        | FSharp.Wasm.Elmish.After(ms, _) -> asked.Add(sprintf "after %d" ms)
        | FSharp.Wasm.Elmish.Call(s, r, reply) -> asked.Add(s + " " + r); dispatch (reply "ok")
        | _ -> ()
    let coreHost = Host.ofCore TextEngine.approximate program core perform clock
    check "host of a core program: what Init asked is performed when the host is made" (List.ofSeq asked = [ "after 10" ])
    coreHost.Dispatch Inc
    check "host of a core program: an emit is applied inside the update, a call is performed and its answer is dispatched" (List.ofSeq asked = [ "after 10"; "storage save" ] && coreHost.Model.Count = 1 && not coreHost.Model.Asking)
    check "host of a core program: the answer of a command is a message of the host, counted like any other" (coreHost.Version = 2 && coreHost.Model.Count = 1)
    coreHost.Dispatch(Gui(UiMsg.Focus "a"))
    check "host of a core program: the toolkit's messages still move the state the host holds" (coreHost.State.Focus = Some "a")
    let button (h: Host<Counter, CounterMsg>) =
        Resolve.bounds (Resolve.resolve TextEngine.approximate 10000.0f (h.Build(0.0f, Vec2.create 1000.0f 600.0f))) |> Option.map (fun b -> b.H)
    let host3 = Host<Counter, CounterMsg>(TextEngine.approximate, { program with View = (fun ui _ _ -> Button.view ui "b" (Button.make "x" ignore)) }, { Count = 0; Window = Vec2.zero; Asking = false }, clock)
    let forMouse = button host3
    host3.Finger true
    check "host: a finger has a finger's targets on a wide window too" (button host3 <> forMouse)
    host3.Finger false
    check "host: and a mouse the program's theme again" (button host3 = forMouse)
    // the theme is the program's for the size and the model: what it chose reaches the widgets of the scene
    let drawn (h: Host<Counter, CounterMsg>) (w: float32) = Resolve.bounds (Resolve.resolve TextEngine.approximate 10000.0f (h.Build(0.0f, Vec2.create w 600.0f))) |> Option.map (fun b -> b.H)
    let host2 = Host<Counter, CounterMsg>(TextEngine.approximate, { program with View = (fun ui _ _ -> Button.view ui "b" (Button.make "x" ignore)) }, { Count = 0; Window = Vec2.zero; Asking = false }, clock)
    check "host: the program's theme is for the size of the window: a button is as high as a finger on a phone, and not on a desktop" (drawn host2 800.0f <> drawn host2 360.0f)

// ── the code editor and the split pane ─────────────────────────────────────
let private at (line: int) (col: int) : Pos = { Line = line; Col = col }

let editorTests () =
    reset ()
    // the approximate engine: every unit is 0.55 of the size wide, 5.5 px at size 10
    let lines = [| "hello world"; "a longer line that has to be wrapped somewhere"; ""; "emoji \uD83D\uDE00 end" |]
    let flow = TextFlow(TextEngine.approximate)
    flow.Arrange(lines, FontId 0UL, 10.0f, 5.5f * 20.0f)
    let rows = flow.Rows
    let ofLine (l: int) = rows |> Array.filter (fun r -> r.Line = l)
    check "a short line is one row, an empty one too" ((ofLine 0).Length = 1 && (ofLine 2).Length = 1)
    let long = ofLine 1
    check "a long line is wrapped after spaces" (long.Length = 3 && long |> Array.forall (fun r -> r.To = lines.[1].Length || lines.[1].[r.To - 1] = ' '))
    check "the rows cover the line without a gap" (long.[0].From = 0 && long.[1].From = long.[0].To && long.[2].From = long.[1].To && long.[2].To = lines.[1].Length)
    check "a place at a wrap is at the start of the next row" (flow.RowOf(at 1 long.[1].From) = flow.RowOf(at 1 (long.[1].From + 1)))
    let back =
        [ for l in 0 .. lines.Length - 1 do
            for c in 0 .. lines.[l].Length do
                if Lines.clamp lines (at l c) = at l c then yield flow.PosAt(flow.RowOf(at l c), flow.X(at l c)) = at l c ]
    check "every place is found again at its row and x" (List.forall id back)
    check "no place is inside a surrogate pair" (flow.PosAt(rows.Length - 1, 5.5f * 7.0f) = at 3 6)
    check "up and down keep the x" (flow.Vertical(at 0 3, 16.5f, 1) = at 1 3 && flow.Vertical(at 1 3, 16.5f, -1) = at 0 3)
    check "up from the first row is the start, down from the last the end" (flow.Vertical(at 0 3, 16.5f, -1) = at 0 0 && flow.Vertical(at 3 0, 0.0f, 9) = at 3 lines.[3].Length)
    check "a place below the window is scrolled into it, one inside is left" (flow.Reveal(at 3 0, 0.0f, 48.0f) > 0.0f && flow.Reveal(at 0 0, 0.0f, 48.0f) = 0.0f)

    check "a word is the letters around a place" (CodeEditor.wordAt lines (at 0 8) = (at 0 6, at 0 11))

    let placed = ResizeArray<Pos * bool>()
    let chosen = ResizeArray<Pos * Pos>()
    let marked = ResizeArray<string>()
    let ui = mkUi ()
    let mark : TextMark = { Id = "c1"; From = at 1 2; To = at 1 8; Color = hex 0xF59E0B; Strong = true }
    let props =
        { CodeEditor.make flow (Buffer.create lines) with
            Width = 300.0f; Height = 200.0f; Size = 10.0f; Font = FontId 0UL; Active = true; Marks = [ mark ]
            OnPlace = (fun p extend -> placed.Add((p, extend))); OnSelect = (fun a z -> chosen.Add((a, z))); OnMark = marked.Add }
    let scene = CodeEditor.view ui "e" "Plan" props
    let n = find "e" scene
    check "editor: a text box with a name, the line and where the caret is" (n.Role = Role.TextBox && n.Name = "Plan" && n.Value = "hello world" && n.Description = "line 1 of 4")
    // the margin is the width of three digits and 30 (47), the text 8 beyond it; rows are 16 high from 8
    let col (c: int) (row: int) = Vec2.create (55.0f + 5.5f * float32 c) (16.0f + 16.0f * float32 row)
    let d = Hit.Dispatcher()
    let shown = resolved scene
    let send (e: InputEvent) = d.Handle(shown, e) |> ignore
    send (PointerDown(col 3 0, 0))
    send (PointerMove(col 8 0))
    send (PointerUp(col 8 0, 0))
    check "editor: a press places, a drag extends" (List.ofSeq placed = [ at 0 3, false; at 0 8, true ])
    send (PointerDown(col 8 0, 0))
    send (PointerUp(col 8 0, 0))
    send (PointerDown(col 8 0, 0))
    send (PointerUp(col 8 0, 0))
    check "editor: a second press on the same place takes the word" (List.ofSeq chosen = [ at 0 6, at 0 11 ])
    send (PointerDown(Vec2.create 6.0f 32.0f, 0))
    send (PointerUp(Vec2.create 6.0f 32.0f, 0))
    check "editor: a press on the dot of a mark opens it" (List.ofSeq marked = [ "c1" ])

    // a code editor takes Tab for itself; the toolkit keeps it elsewhere
    let keys = ResizeArray<string>()
    let claimed = Ui.rootClaiming (fun k -> k = "Tab") ui keys.Add ignore scene
    Hit.Dispatcher().Handle(resolved claimed, KeyDown "Tab") |> ignore
    check "editor: a claimed key reaches the application" (List.ofSeq keys = [ "Tab" ])

let splitTests () =
    reset ()
    check "split: the two panes and the divider fill the width" (SplitPane.widths 409.0f 80.0f 0.5f = (200.0f, 200.0f))
    check "split: no pane is narrower than the least" (SplitPane.widths 409.0f 80.0f 0.0f = (80.0f, 320.0f) && SplitPane.widths 409.0f 80.0f 1.0f = (320.0f, 80.0f))
    check "split: a window too narrow for both is halved" (SplitPane.widths 109.0f 80.0f 0.9f = (50.0f, 50.0f))
    let ratio = ref 0.5f
    let ui = mkUi ()
    let scene =
        SplitPane.view ui "sp" "Source and preview"
            { Width = 409.0f; Height = 100.0f; Ratio = 0.5f; Min = 80.0f; OnRatio = (fun r -> ratio.Value <- r); First = (fun _ -> Empty); Second = (fun _ -> Empty) }
    let n = find "sp" scene
    check "split: the divider is a slider" (n.Role = Role.Slider && n.Now = 0.5f && n.Value = "50 %")
    let d = Hit.Dispatcher()
    let shown = resolved scene
    d.Handle(shown, PointerDown(Vec2.create 204.0f 50.0f, 0)) |> ignore
    d.Handle(shown, PointerMove(Vec2.create 244.0f 50.0f)) |> ignore
    d.Handle(shown, PointerUp(Vec2.create 244.0f 50.0f, 0)) |> ignore
    check "split: a drag of the divider moves it" (abs (ratio.Value - 0.6f) < 1e-4f)
    n.Act SemanticAction.Decrement
    check "split: the arrows walk it" (abs (ratio.Value - 0.48f) < 1e-4f)

// ── markdown: the page that knows its source, and the colours of the source ─
let private elements = FSharp.Wasm.Info.MarkdownElement.ofNodes

let markdownTests () =
    reset ()
    let source =
        [| "# Title of the plan"; ""; "Hello **bold** world, and a line that is long enough to be wrapped more than once."; "";
           "- [ ] first task"; "- a `code` item with a [link](http://x.y)"; ""; "```fs"; "let x = 1"; "```"; ""; "> quoted"; ""; "| a | b |"; "| - | - |"; "| c | d |" |]
    let nodes' = Parser.parseLines source
    let page = DocumentPage(TextEngine.approximate)
    page.Arrange(elements nodes', source, 160.0f, 10.0f)
    let texts = page.Fragments |> Array.filter (fun f -> f.Line >= 0)
    let wrong = texts |> Array.filter (fun f -> f.Col + f.Text.Length > source.[f.Line].Length || source.[f.Line].Substring(f.Col, f.Text.Length) <> f.Text)
    check ("every piece of the page is its source text: " + (wrong |> Array.map (fun f -> f.Text) |> String.concat "|")) (wrong.Length = 0 && texts.Length > 10)
    check "no piece is wider than the page" (texts |> Array.forall (fun f -> f.X + (page.Offsets f).[f.Text.Length] <= 160.0f + 6.0f))
    let found =
        texts |> Array.forall (fun f ->
            match page.PosAt(f.X + 1.0f, f.Y + f.H * 0.5f) with
            | Some p -> p.Line = f.Line && p.Col = f.Col
            | None -> false)
    check "a press at the start of a piece is its place in the source" found
    let bold = texts |> Array.find (fun f -> f.Text = "bold")
    check "a passage of the source is a place on the page" (page.Extent(bold, at 2 8, at 2 10) = ValueSome(bold.X, bold.X + (page.Offsets bold).[2]) && page.Extent(bold, at 4 0, at 5 0) = ValueNone)
    check "a source line is found on the page, in order" (page.YOf 0 = 0.0f && page.YOf 4 > page.YOf 2 && page.YOf 8 > page.YOf 5)

    let spans = MarkdownTint.spans Theme.dark nodes' source
    let look (line: int) = [ for t in spans line -> t.From, t.To, t.Font ]
    check "a heading is strong, its marker is not" (look 0 = [ 0, 2, ValueNone; 2, 19, ValueSome(Face.make true false true) ])
    check "bold text is bold, its stars are markers" (look 2 = [ 6, 8, ValueNone; 8, 12, ValueSome(Face.make true false true); 12, 14, ValueNone ])

    let placed = ResizeArray<Pos * bool>()
    let ticked = ResizeArray<int>()
    let ui = mkUi ()
    let scene =
        DocumentView.view ui "md" "Preview"
            { DocumentView.make page (elements nodes') source with
                Width = 200.0f; Height = 400.0f; Size = 10.0f; OnPlace = (fun p e -> placed.Add((p, e))); OnTask = ticked.Add }
    check "preview: a named region" ((find "md" scene).Role = Role.Region)
    let box = page.Decorations |> Seq.pick (fun d -> match d with CheckMark(r, _, _) -> Some r | _ -> None)
    let d = Hit.Dispatcher()
    let shown = resolved scene
    let tap (x: float32) (y: float32) =
        d.Handle(shown, PointerDown(Vec2.create x y, 0)) |> ignore
        d.Handle(shown, PointerUp(Vec2.create x y, 0)) |> ignore
    tap (box.X + 14.0f + 5.0f) (box.Y + 14.0f + 5.0f)
    check "preview: a press on a task box ticks its line" (List.ofSeq ticked = [ 4 ] && placed.Count = 0)
    let b = page.Fragments |> Array.find (fun f -> f.Text = "bold")
    tap (b.X + 14.0f + 1.0f) (b.Y + 14.0f + 5.0f)
    check "preview: a press on text places the caret there" (List.ofSeq placed = [ at b.Line b.Col, false ])

/// A page that is set again after a change keeps the blocks that read as before; it must be the page a new one would set.
let markdownResetTests () =
    let doc = [| "# Plan"; ""; "one two three four five six seven"; ""; "- [ ] a"; "- b"; ""; "```"; "code"; "```"; ""; "---"; ""; "> q"; ""; "| a |"; "| - |"; "| 1 |"; ""; "one two three four five six seven" |]
    let edits =
        [ "a line above", Array.append [| "new"; "" |] doc
          "a block in the middle changed", (doc |> Array.mapi (fun i l -> if i = 5 then "- b changed and longer than the row is wide" else l))
          "the first block gone", doc.[2..]
          "a block twice", Array.concat [ doc; [| "" |]; doc ]
          "back", doc ]
    let kept = DocumentPage(TextEngine.approximate)
    let set (page: DocumentPage) (lines: string[]) (w: float32) =
        page.Arrange(elements (Parser.parseLines lines), lines, w, 10.0f)
        page.Height, List.ofArray page.Fragments, List.ofSeq page.Decorations
    set kept doc 160.0f |> ignore
    for name, lines in edits do
        check ("set again, " + name) (set kept lines 160.0f = set (DocumentPage(TextEngine.approximate)) lines 160.0f)
    check "set again at another width" (set kept doc 90.0f = set (DocumentPage(TextEngine.approximate)) doc 90.0f)
    // what an embed shows is not in its lines: it is set anew although they read as before
    let embedding = [| "::: embed of=x"; ":::" |]
    let words (target: string) =
        let shown = FSharp.Wasm.Info.EmbedElement.expand (fun _ -> ValueSome(elements (Parser.parseLines [| target |]))) "plan" (elements (Parser.parseLines embedding))
        kept.Arrange(shown, embedding, 160.0f, 10.0f)
        kept.Fragments |> Array.map (fun f -> f.Text) |> String.concat ""
    words "old" |> ignore
    check "set again, what an embed shows" (words "new" = "new")

/// A picture stands at its size once it is there, its description stands in for it until then; a press on a link to a part says so.
let pictureTests () =
    let source = [| "See ![the plan](plan.png) and [the end](#end)."; ""; "![](gone.png)"; ""; "## End" |]
    let mutable arrived = 0
    let pictures =
        { new IPictures with
            member _.Size(src) = if arrived > 0 && src = "plan.png" then ValueSome(struct (400.0f, 100.0f)) else ValueNone
            member _.Arrived = arrived }
    let page = DocumentPage(TextEngine.approximate, pictures)
    let document = elements (Parser.parseLines source)
    page.Arrange(document, source, 200.0f, 10.0f)
    let shows (text: string) = page.Fragments |> Array.exists (fun f -> f.Text.Contains text)
    let drawn () = [ for d in page.Decorations do match d with Picture(r, src, line, col) -> yield r, src, line, col | _ -> () ]
    check "without the picture its description is read" (shows "the plan" && shows "image" && (drawn ()).IsEmpty)
    let before = page.Height
    arrived <- 1
    page.Arrange(document, source, 200.0f, 10.0f)
    match drawn () with
    | [ r, "plan.png", 0, 6 ] ->
        check "no wider than the row, in proportion" (r.W = 200.0f && r.H = 50.0f && page.Height > before && not (shows "the plan"))
        check "a press on it is a press on its description" (page.PosAt(r.X + 100.0f, r.Y + 25.0f) = Some(at 0 6))
        let link = page.Fragments |> Array.find (fun f -> f.Link = "#end" && f.Text <> "")
        check "a link says where it leads" (page.LinkAt(link.X + 1.0f, link.Y + 2.0f) = "#end" && page.LinkAt(r.X + 1.0f, r.Y + 1.0f) = "")
    | other -> check (sprintf "one picture, got %d" other.Length) false

/// Columns stand side by side on the screen as on paper, and a box is drawn around what it holds, its curves and all.
let markdownBoxTests () =
    let source = [| "::: columns"; "::: box ellipse fill=#eef2ff"; "Left"; ":::"; "::: box stroke=#cf222e"; "Right"; ":::"; ":::" |]
    let nodes' = Parser.parseLines source
    let page = DocumentPage(TextEngine.approximate)
    page.Arrange(elements nodes', source, 400.0f, 10.0f)
    let find (text: string) = page.Fragments |> Array.find (fun f -> f.Text = text)
    let left, right = find "Left", find "Right"
    check "columns are side by side, their text in its source line" (left.X < right.X && left.Line = 2 && right.Line = 5)
    match [ for d in page.Decorations do match d with Figure(form, r, paint) -> yield form, r, paint | _ -> () ] with
    | [ FSharp.Wasm.Info.Flow.Form.Ellipse, ellipse, a; FSharp.Wasm.Info.Flow.Form.Rectangle 0.0, rect, b ] ->
        check "the first is filled, the second only stroked" (a.Fill.IsSome && a.Stroke.IsNone && b.Fill.IsNone && b.Stroke.IsSome)
        let holds (r: Rect) (f: Fragment) = r.X <= f.X && f.X < r.X + r.W && r.Y <= f.Y && f.Y + f.H <= r.Y + r.H
        check "each around its own text" (holds ellipse left && holds rect right)
    | other -> check (sprintf "an ellipse and a rectangle, got %d figures" other.Length) false
    let ui = mkUi ()
    let scene = DocumentView.view ui "boxes" "Preview" { DocumentView.make page (elements nodes') source with Width = 440.0f; Height = 400.0f; Size = 10.0f }
    check "the preview draws them" ((resolved scene) |> ignore; true)
    check "the source marks the fences" ((MarkdownTint.spans Theme.dark nodes' source) 0 <> [])

// ── a diagram ──
let markdownDiagramTests () =
    let source = [| "::: diagram"; "::: box round name=a"; "Draft"; ":::"; "::: box diamond name=b"; "Checked?"; ":::"; "a -> b"; "b -> a: no"; ":::" |]
    let said = elements (Parser.parseLines source)
    let page = DocumentPage(TextEngine.approximate)
    page.Arrange(said, source, 400.0f, 10.0f)
    let find (text: string) = page.Fragments |> Array.find (fun f -> f.Text = text)
    let draft, check' = find "Draft", find "Checked?"
    check "laid out by the layers: one under the other, their words in their source lines" (draft.Y < check'.Y && draft.Line = 2 && check'.Line = 5)
    check "a link each way" ([ for d in page.Decorations do match d with Arrow(way, _) -> yield way | _ -> () ].Length = 2)
    let ui = mkUi ()
    let scene = DocumentView.view ui "diagram" "Preview" { DocumentView.make page said source with Width = 440.0f; Height = 400.0f; Size = 10.0f }
    resolved scene |> ignore

// ── a QR code ──
let qrTests () =
    match FSharp.Wasm.Qr.Qr.encode FSharp.Wasm.Qr.Level.Medium "https://example.org/#key=abc" with
    | Error e -> check e false
    | Ok code ->
        let scene = QrView.view "qr" "Sign-in link" 300.0f code
        let node = (SemanticTree.collect (Resolve.resolve TextEngine.approximate 10000.0f scene)).[0]
        check "an image with its name" (node.Info.Role = Role.Image && node.Info.Name = "Sign-in link")
        // the quiet zone on each side, modules of whole pixels, never wider than asked
        let cell = floor (300.0f / float32 (code.Size + 8))
        check "a square of whole modules" (node.Bounds.W = cell * float32 (code.Size + 8) && node.Bounds.H = node.Bounds.W && node.Bounds.W <= 300.0f)
        let tiny = (SemanticTree.collect (Resolve.resolve TextEngine.approximate 10000.0f (QrView.view "qr" "" 1.0f code))).[0]
        check "a module is at least a pixel" (tiny.Bounds.W = float32 (code.Size + 8))

let suites : Test list =
    [ testList "Widgets"
        [ section "Theme contrast" contrastTests
          section "Semantics" semanticsTests
          section "Placement" placementTests
          section "Cursor" cursorTests
          section "Keyboard" keyboardTests
          section "Scrolling" scrollTests
          section "What changes with the clock" clockTests
          section "Tabs" tabsTests
          section "Toolbar" toolbarTests
          section "The shell" shellTests
          section "The compact shell" compactShellTests
          section "A touch screen" touchTests
          section "Boxes" boxTests
          section "What a thumb works" thumbTests
          section "Tree" treeTests
          section "The grid" gridTests
          section "A field with a caret and a selection" editFieldTests
          section "Commands" commandTests
          section "The command palette" paletteTests
          section "Typed text" textTests
          section "The host" hostTests
          section "Charts" chartTests
          section "Property widgets" propertiesTests
          section "The code editor" editorTests
          section "The split pane" splitTests
          section "Markdown" markdownTests
          section "Markdown set again" markdownResetTests
          section "Markdown pictures and links" pictureTests
          section "Markdown boxes and columns" markdownBoxTests
          section "Markdown diagrams" markdownDiagramTests
          section "A QR code" qrTests ] ]
