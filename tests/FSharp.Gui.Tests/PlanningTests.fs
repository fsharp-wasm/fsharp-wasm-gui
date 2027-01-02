/// The tests of the board, the timeline, the record form, the key figures and the grouped navigation of the shell: their arithmetic, and a drag through the pointer router.
module FSharp.Gui.Tests.PlanningTests

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Gui
open FSharp.Wasm.Data
open FSharp.Wasm.Edit
open Wasmecto
open FSharp.Gui.Tests.WidgetTests

let private mkUi () : Ui<UiMsg> =
    let state = ref UiState.empty
    { Theme = Theme.dark; Text = TextEngine.approximate; State = state.Value; Time = 0.0f; Lift = id; Send = fun m -> state.Value <- UiState.update state.Value m }

let private centre (r: Rect) = Vec2.create (r.X + r.W * 0.5f) (r.Y + r.H * 0.5f)

/// Press, move and release as a host does it: every event meets the scene of the state the last one left.
let private drag (scene: unit -> Scene) (from: Vec2) (path: Vec2 list) =
    let router = Hit.Dispatcher()
    let send (e: InputEvent) = router.Handle(Resolve.resolve TextEngine.approximate 10000.0f (scene ()), e) |> ignore
    send (PointerMove from)
    send (PointerDown(from, 0))
    for p in path do send (PointerMove p)
    send (PointerUp((match List.tryLast path with Some p -> p | None -> from), 0))

let private card (id: string) : Board.Card = { Id = id; Title = "Card " + id; Caption = "caption"; Tags = []; Who = "Mutinta Banda"; Points = "3"; Tone = Shell.Neutral }

let private columns : Board.Column list =
    [ { Id = "new"; Title = "New"; Limit = 2; Cards = [ card "a"; card "b"; card "c" ] }
      { Id = "doing"; Title = "Doing"; Limit = 0; Cards = [ card "d" ] }
      { Id = "done"; Title = "Done"; Limit = 0; Cards = [] } ]

let private window = Vec2.create 900.0f 600.0f

let private board =
    testList "Board" [
        testCase "a point is on a card, a column or nothing" <| fun () ->
            Expect.equal (Board.hit window columns Board.start (centre (Board.cardRect window columns Board.start 0 1))) (Board.OnCard(0, 1)) "the second card"
            Expect.equal (Board.hit window columns Board.start (Vec2.create 20.0f 20.0f)) (Board.OnColumn 0) "the head of a column"
            Expect.equal (Board.hit window columns Board.start (Vec2.create -1.0f 100.0f)) Board.Outside "outside"
        testCase "the keys select across columns and move cards" <| fun () ->
            let at id = { Board.start with Selected = Some id }
            let selected k = match k with Board.Moved s -> s.Selected | _ -> None
            Expect.equal (selected (Board.key window columns false "Down" Board.start)) (Some "a") "the first card"
            Expect.equal (selected (Board.key window columns false "Right" (at "c"))) (Some "d") "the nearest place in the next column"
            Expect.equal (Board.key window columns false "Right" (at "d")) Board.Ignored "no card further right"
            Expect.equal (Board.key window columns true "Right" (at "a")) (Board.Move("a", "doing", 1)) "to the end of the next column"
            Expect.equal (Board.key window columns true "Up" (at "b")) (Board.Move("b", "new", 0)) "up"
            Expect.equal (Board.key window columns true "Up" (at "a")) Board.Ignored "already first"
            Expect.equal (Board.key window columns false "Enter" (at "d")) (Board.Open "d") "opened"
        testCase "a card dragged to another column is moved there, and a press is not a drag" <| fun () ->
            let ui = mkUi ()
            let state = ref Board.start
            let moves = ResizeArray<string * string * int>()
            let opened = ResizeArray<string>()
            let scene () =
                Board.view ui "board" "Admissions"
                    { Columns = columns; State = state.Value; Size = window; OnState = (fun s -> state.Value <- s)
                      OnMove = (fun c col i -> moves.Add((c, col, i))); OnOpen = opened.Add; OnAdd = None }
            let rect c i = centre (Board.cardRect window columns Board.start c i)
            drag scene (rect 0 0) [ rect 1 0; rect 2 0 ]
            Expect.equal (List.ofSeq moves) [ "a", "done", 0 ] "moved into the empty column"
            Expect.equal state.Value.Drag FSharp.Graphics.Interact.Idle "the drag is over"
            moves.Clear()
            drag scene (rect 0 1) []
            Expect.equal (moves.Count, opened.Count, state.Value.Selected) (0, 0, Some "b") "a press selects"
            drag scene (rect 0 1) []
            Expect.equal (List.ofSeq opened) [ "b" ] "a second press opens"
        testCase "a place among the other cards of the same column" <| fun () ->
            let slots = Board.slots window columns Board.start
            let below = slots |> List.find (fun s -> s.Id = 3)
            Expect.equal (Board.target columns "a" (FSharp.Graphics.Interact.Drop.place below FSharp.Graphics.Interact.Before)) (Some("new", 2)) "a dropped under its own column goes last"
    ]

let private bar id first last : Timeline.Bar = { Id = id; Title = id; First = first; Last = last; Progress = 0.5f; Tone = Shell.Neutral; Milestone = false }

let private timeline =
    let first = Dates.days (2027, 1, 4)
    let bars = [ bar "plan" first (first + 4); bar "build" (first + 5) (first + 20) ]
    let at = { Timeline.start first with Selected = Some "plan" }
    testList "Timeline" [
        testCase "the keys move a bar and its end, never before its start" <| fun () ->
            Expect.equal (Timeline.key window bars false "Right" at) (Timeline.Changed("plan", first + 1, first + 5)) "a day later"
            Expect.equal (Timeline.key window bars true "Right" at) (Timeline.Changed("plan", first, first + 5)) "a day longer"
            Expect.equal (Timeline.key window [ bar "plan" first first ] true "Left" at) Timeline.Ignored "a day is the least"
        testCase "a point is on a bar, its end or a row" <| fun () ->
            let y = Timeline.headerHeight + Timeline.rowHeight * 0.5f
            let x (day: int) = Timeline.dayX window at (float32 day)
            Expect.equal (Timeline.hit window bars at (Vec2.create (x (first + 1)) y)) (Timeline.OnBar 0) "the bar"
            Expect.equal (Timeline.hit window bars at (Vec2.create (x (first + 5) - 2.0f) y)) (Timeline.OnEnd 0) "its end"
            Expect.equal (Timeline.hit window bars at (Vec2.create 10.0f y)) (Timeline.OnRow 0) "its title"
        testCase "a dragged bar moves by whole days, the whole distance once" <| fun () ->
            let ui = mkUi ()
            let changes = ResizeArray<string * int * int>()
            let state = ref at
            let scene () =
                Timeline.view ui "plan" "Opening plan"
                    { Bars = bars; State = state.Value; Size = window; Today = first; OnState = (fun s -> state.Value <- s)
                      OnChange = (fun id f l -> changes.Add((id, f, l))); OnOpen = ignore }
            let y = Timeline.headerHeight + Timeline.rowHeight * 0.5f
            let from = Vec2.create (Timeline.dayX window at (float32 (first + 1))) y
            drag scene from [ Vec2.create (from.X + 36.0f) y; Vec2.create (from.X + 54.0f) y ]
            Expect.equal (List.ofSeq changes) [ "plan", first + 3, first + 7 ] "three days on, told once"
            Expect.equal state.Value.Preview None "the preview is gone"
    ]

let private fields =
    [ Form.field "name" "Name" Form.Line "Chola"; Form.field "grade" "Grade" (Form.Choice [ "1"; "2" ]) "1"; Form.field "note" "Note" Form.Line "" ]

let private sheet =
    testList "SlideSheet" [
        testCase "a sheet comes in over its time, leaves the way it came, and for less motion is there and gone at once" <| fun () ->
            let ui = mkUi ()
            let window = Vec2.create 1000.0f 600.0f
            let p : SlideSheet.Props = { Edge = SlideSheet.Right; Size = 300.0f; Enter = Transition.linear 100; Leave = Transition.linear 100 }
            let content = Semantic(Semantics.create "in" Role.Region "In", rectangle { bounds 0.0f 0.0f 100.0f 100.0f; fill Color.Transparent })
            let state = SlideSheet.start ()
            let left (ui: Ui<_>) (time: float32) (shown: Scene voption) =
                let scene = SlideSheet.view { ui with Time = time } window state p shown
                SemanticTree.walk scene |> Array.tryFind (fun n -> n.Id = "in") |> Option.map (fun _ -> (placed scene "in").Bounds.X)
            left ui 0.0f (ValueSome content) |> ignore
            Expect.equal (left ui 50.0f (ValueSome content), left ui 100.0f (ValueSome content)) (Some 850.0f, Some 700.0f) "half in, then in"
            left ui 100.0f ValueNone |> ignore
            let drawn (time: float32) =
                match SlideSheet.view { ui with Time = time } window state p ValueNone with
                | Empty -> false
                | scene -> Expect.equal (SemanticTree.walk scene).Length 0 "a picture only"; true
            Expect.equal (drawn 150.0f, drawn 200.0f) (true, false) "half out still drawn, then gone"
            let still = { ui with State = { ui.State with ReducedMotion = true } }
            Expect.equal (left still 300.0f (ValueSome content), left still 300.0f ValueNone) (Some 700.0f, None) "at once"
    ]

let private form =
    testList "Form" [
        testCase "Enter commits, Escape leaves, Tab goes to the next line" <| fun () ->
            let writing = Form.typed "Mwila" (Form.edit fields.Head)
            Expect.equal (Form.key fields false "Enter" writing) (Form.Commit("name", "Mwila", Form.start)) "typed over the selection"
            Expect.equal (Form.key fields false "Escape" writing) (Form.Stay Form.start) "left"
            match Form.key fields false "Tab" writing with
            | Form.Commit(_, _, next) -> Expect.equal (next.Editing |> Option.map fst) (Some "note") "the next line, past the choice"
            | _ -> failwith "Tab should commit"
        testCase "the fields stand in as many columns as the width holds, a long label or value takes more of them" <| fun () ->
            let ui = mkUi ()
            let line (id: string) (value: string) = Form.field id id Form.Line value
            let at (width: float32) (all: Form.Field list) =
                let scene = Form.view ui "f" { Fields = all; State = Form.start; Width = width; OnState = ignore; OnCommit = (fun _ _ -> ()); OnPick = ignore }
                [ for f in all -> let b = (placed scene ("f/" + f.Id)).Bounds in b.X, b.Y, b.W ]
            let three = [ line "a" "1"; line "b" "2"; line "c" "3" ]
            Expect.equal (at 700.0f three |> List.map (fun (_, y, _) -> y) |> List.distinct).Length 1 "side by side on a desk"
            Expect.equal (at 150.0f three |> List.map (fun (x, _, _) -> x) |> List.distinct) [ 0.0f ] "one under the other where it is narrow"
            let long = "a sentence that no column of this form could ever hold"
            for wide in [ line "b" long; { line "b" "2" with Label = long } ] do
                match at 700.0f [ line "a" "1"; wide; line "c" "3" ] with
                | [ (_, first, one); (x, _, w); (_, third, _) ] -> Expect.isTrue (w > 2.0f * one && x + w <= 700.0f && third > first) "more than a column, within the form"
                | _ -> failwith "three fields"
        testCase "the rarely needed stand behind More, which Tab skips, and a section says its name" <| fun () ->
            let ui = mkUi ()
            let line (id: string) = Form.field id id Form.Line ""
            let all = [ line "a"; { line "b" with More = true }; { line "c" with Heading = "Reach" } ]
            let state = ref Form.start
            let scene () = Form.view ui "f" { Fields = all; State = state.Value; Width = 300.0f; OnState = (fun s -> state.Value <- s); OnCommit = (fun _ _ -> ()); OnPick = ignore }
            let ids () = SemanticTree.walk (scene ()) |> Array.map (fun s -> s.Id)
            Expect.isTrue (not (Array.contains "f/b" (ids ())) && Array.contains "f/section/c" (ids ())) "hidden, and the heading"
            match Form.key all false "Tab" (Form.edit all.Head) with
            | Form.Commit(_, _, next) -> Expect.equal (next.Editing |> Option.map fst) (Some "c") "past the hidden one"
            | _ -> failwith "Tab should commit"
            (SemanticTree.walk (scene ()) |> Array.find (fun s -> s.Id = "f/more")).Act SemanticAction.Activate
            Expect.isTrue (state.Value.More && Array.contains "f/b" (ids ())) "shown"
            match Form.key all false "Enter" { Form.edit all.Head with More = true } with
            | Form.Commit(_, _, next) -> Expect.isTrue next.More "and stays shown"
            | _ -> failwith "Enter should commit"
        testCase "the fields are reported with their names and values" <| fun () ->
            let ui = mkUi ()
            let scene = Form.view ui "f" { Fields = fields; State = { Form.start with Open = Some "grade" }; Width = 300.0f; OnState = ignore; OnCommit = (fun _ _ -> ()); OnPick = ignore }
            let nodes = SemanticTree.walk scene
            Expect.isTrue (nodes |> Array.exists (fun s -> s.Id = "f/name" && s.Role = Role.TextBox && s.Value = "Chola")) "a line"
            Expect.equal (nodes |> Array.filter (fun s -> s.Role = Role.Option) |> Array.length) 2 "the open list"
        testCase "a date is picked from its month, paged to, or typed" <| fun () ->
            let ui = mkUi ()
            let today = Dates.days (2026, 12, 28)
            let due = [ Form.field "born" "Date of birth" (Form.Day today) "2018-12-13"; Form.field "note" "Note" Form.Line "" ]
            let state = ref { Form.start with Open = Some "born" }
            let committed = ResizeArray<string * string>()
            let nodes () =
                Form.view ui "f" { Fields = due; State = state.Value; Width = 344.0f; OnState = (fun s -> state.Value <- s); OnCommit = (fun f v -> committed.Add((f, v))); OnPick = ignore }
                |> SemanticTree.walk
            let press (id: string) = (nodes () |> Array.find (fun s -> s.Id = id)).Act SemanticAction.Activate
            Expect.equal (nodes () |> Array.filter (fun s -> s.Selected) |> Array.map (fun s -> s.Name)) [| "13 Dec 2018" |] "the month of the date"
            press "f/born/year-back"
            press "f/born/next"
            Expect.equal state.Value.Month (Some(Dates.days (2018, 1, 1))) "a year back and a month on"
            press "f/born/day/31"
            Expect.equal (List.ofSeq committed, state.Value) ([ "born", "2018-01-31" ], Form.start) "picked, and closed"
            state.Value <- { Form.start with Open = Some "born" }
            press "f/born"
            Expect.equal (state.Value.Editing |> Option.map fst, state.Value.Open) (Some "born", Some "born") "a second press writes, the calendar stays"
            match Form.key due false "Tab" (Form.typed "5.1.2019" state.Value) with
            | Form.Commit(field, text, next) -> Expect.equal (field, text, next.Editing |> Option.map fst) ("born", "5.1.2019", Some "note") "typed, and on to the next line"
            | _ -> failwith "Tab should commit"
    ]

let private frameParts =
    testList "Shell groups and figures" [
        testCase "headings push items down and the navigation reveals the one asked for" <| fun () ->
            let items = [ for i in 0 .. 19 -> ({ Id = string i; Title = "Sheet " + string i; Icon = Empty; Hint = ""; Badge = None }: Shell.NavItem) ]
            let f = { Shell.make "School" items "0" ignore with Headings = [ "0", "Overview"; "5", "People" ] }
            Expect.equal ((Shell.itemRect f 5).Y - (Shell.itemRect f 4).Y) (Shell.itemHeight + Shell.headingHeight) "a heading between"
            let size = Vec2.create 1200.0f 700.0f
            Expect.equal (Shell.reveal f size "0") 0.0f "the first needs no scrolling"
            Expect.isTrue (Shell.reveal f size "19" > 0.0f) "the last does"
        testCase "a key figure that leads somewhere is a button" <| fun () ->
            let ui = mkUi ()
            let went = ref 0
            let tile = Stat.view ui "s" 220.0f { Stat.make "Learners" "128" with Caption = "of 150"; Trend = [ 1.0f; 3.0f; 2.0f ]; Meter = ValueSome 0.8f; OnClick = Some(fun () -> went.Value <- went.Value + 1) }
            let node = SemanticTree.walk tile |> Array.find (fun s -> s.Id = "s")
            node.Act SemanticAction.Activate
            Expect.equal (node.Role, node.Name, went.Value) (Role.Button, "Learners: 128, of 150", 1) "pressed"
        testCase "a card says its heading and gives its content the room inside" <| fun () ->
            let ui = mkUi ()
            let room = ref (0.0f, 0.0f)
            let card = Panel.section ui { Panel.card with Padding = 18.0f } "Fees" 300.0f 200.0f (fun w h -> room.Value <- (w, h); Empty)
            let heading = SemanticTree.walk card |> Array.find (fun s -> s.Role = Role.Heading 2)
            Expect.equal (heading.Name, room.Value) ("Fees", (264.0f, 142.0f)) "heading and room"
        testCase "a segmented control says which choice is taken, and takes another" <| fun () ->
            let ui = mkUi ()
            let took = ref ""
            let item name chosen : Segmented.Item = { Text = name; Chosen = chosen; Choose = fun () -> took.Value <- name }
            let scene, width = Segmented.view ui "v" "View" [ item "Table" true; item "Board" false ]
            let nodes = SemanticTree.walk scene
            let board = nodes |> Array.find (fun s -> s.Id = "v/1")
            board.Act SemanticAction.Activate
            Expect.equal (nodes |> Array.filter (fun s -> s.Selected) |> Array.map (fun s -> s.Name)) [| "Table" |] "the chosen one"
            Expect.equal (took.Value, width > 80.0f) ("Board", true) "taken"
        testCase "tiles stand in as many columns as fit" <| fun () ->
            let widths = ResizeArray<float32>()
            let item (w: float32) = widths.Add w; Empty
            let grid : TileGrid.Props = { Width = 640.0f; Least = 200.0f; Most = 4; Height = 100.0f; Gap = 20.0f }
            let _, high = TileGrid.view grid [ item; item; item; item ]
            Expect.equal (TileGrid.columns grid 4, widths.[0], high) (3, 200.0f, 220.0f) "three across, two rows"
            Expect.equal (TileGrid.columns { grid with Width = 100.0f } 4, snd (TileGrid.view grid [])) (1, 0.0f) "narrow, and nothing"
        testCase "where there is nothing, the actions are buttons" <| fun () ->
            let ui = mkUi ()
            let added = ref 0
            let scene =
                EmptyState.view ui 400.0f 300.0f
                    { Picture = Empty; PictureSize = 40.0f; Title = "No learners yet"; About = "Add the first one."
                      Actions = [ "add", Button.make "Add" (fun () -> added.Value <- added.Value + 1); "import", Button.make "Import" ignore ] }
            (SemanticTree.walk scene |> Array.find (fun s -> s.Id = "add")).Act SemanticAction.Activate
            let _, width = Button.row ui [ "a", Button.make "Add" ignore; "b", Button.make "Add" ignore ]
            Expect.equal (added.Value, width) (1, 2.0f * Button.width ui (Button.make "Add" ignore) + ui.Theme.Gap) "pressed, side by side"
        testCase "where there is nothing, what it says is said whole" <| fun () ->
            let ui = mkUi ()
            let about = "The forecast uses usual values until you set your own, and says which they are."
            let view (about: string) =
                EmptyState.view ui 390.0f 600.0f
                    { Picture = Empty; PictureSize = 40.0f; Title = "Usual assumptions"; About = about; Actions = [ "own", Button.make "Set my own" ignore ] }
            let said = drawnTexts (view about) |> List.filter (fun t -> t <> "Usual assumptions" && t <> "Set my own")
            Expect.equal (String.concat " " said) about "in as many lines as it needs"
            let top (scene: Scene) = (SemanticTree.collect (resolved scene) |> Array.find (fun n -> n.Info.Id = "own")).Bounds.Y
            Expect.isTrue (top (view about) > top (view "Short.")) "and what can be done stands below all of it"
        testCase "a cell is written where it is read: one write for a change, none without one" <| fun () ->
            let frame : Grid.Frame = { Rows = 3; Cols = 3; Width = 600.0f; Height = 300.0f; Metrics = Grid.metrics }
            let at = { Grid.start with Selected = Some(1, 1) }
            let line (step: CellEdit.Step<string>) = step.Editing.Value
            let opened = line (CellEdit.opened CellEdit.Line "Banda" "name" (1, 1) at)
            Expect.equal (TextBuf.selected opened.Buf) "Banda" "all of it is selected"
            let written = CellEdit.typed "Mwale" opened
            for shift, name, cell in [ false, "Enter", (2, 1); true, "Enter", (0, 1); false, "Tab", (1, 2); true, "Tab", (1, 0); false, "Up", (0, 1); false, "Down", (2, 1) ] do
                let step = CellEdit.key frame shift name at written
                Expect.equal (step.Write, step.Grid.Selected, step.Editing.IsNone) (Some("name", "Mwale"), Some cell, true) name
            let left = CellEdit.key frame false "Escape" at written
            Expect.equal (left.Write, left.Editing.IsNone) (None, true) "Escape leaves it"
            Expect.equal (CellEdit.key frame false "Enter" at opened).Write None "nothing was changed"
            Expect.equal (line (CellEdit.key frame false "Backspace" at written)).Buf.Text "Mwal" "the line has its keys"
            Expect.equal (line (CellEdit.amended CellEdit.Line "Banda" "name" (1, 1) at)).Buf.Caret 5 "F2 stands behind the text"
            Expect.equal (line (CellEdit.typedOn CellEdit.Line "Banda" "name" (1, 1) "P" at)).Buf.Text "P" "typing writes it anew"
            Expect.equal (CellEdit.typedOn CellEdit.Line "Banda" "name" (1, 1) " " at).Editing.IsNone true "Space is the grid's"
        testCase "a cell turns, is asked for elsewhere or takes nothing; a press elsewhere takes the line" <| fun () ->
            let at = { Grid.start with Selected = Some(0, 0) }
            let turn value = (CellEdit.opened (CellEdit.Turn [ "No"; "Yes" ]) value "paid" (0, 0) at).Write
            Expect.equal (turn "No", turn "Yes", turn "") (Some("paid", "Yes"), Some("paid", "No"), Some("paid", "No")) "the next, the first after the last"
            let asked = CellEdit.opened CellEdit.Elsewhere "" "child" (0, 0) at
            Expect.equal (asked.Ask, asked.Write) (Some "child", None) "asked for"
            let fixedCell = CellEdit.opened CellEdit.Nothing "x" "code" (0, 0) at
            Expect.equal (fixedCell.Editing.IsNone, fixedCell.Write, fixedCell.Ask) (true, None, None) "nothing"
            let written = (CellEdit.opened CellEdit.Line "a" "a1" (0, 0) at).Editing |> Option.map (CellEdit.typed "b")
            Expect.equal (CellEdit.follow { at with OffsetY = 10.0f } written).Editing.IsSome true "a scroll keeps it"
            let away = CellEdit.follow { at with Selected = Some(1, 0) } written
            Expect.equal (away.Write, away.Editing.IsNone) (Some("a1", "b"), true) "taken"
        testCase "the line over a cell is a text field of the size of the cell" <| fun () ->
            let ui = mkUi ()
            let now = ref "Banda"
            let s : CellEdit.State<int> = { At = 1; Row = 0; Col = 0; Was = "Banda"; Buf = TextBuf.create "Banda" }
            let scene = CellEdit.editor ui "cell-edit" "Name" (fun n -> now.Value <- n.Buf.Text) s 120.0f 44.0f
            (find "cell-edit" scene).Act(SemanticAction.SetText "Phiri")
            Expect.equal (now.Value, (size scene).H) ("Phiri", 44.0f) "written by the platform too"
        testCase "buttons that do not fit side by side go on in the next line, all of them in sight" <| fun () ->
            let ui = mkUi ()
            let ui = { ui with Theme = Theme.roomy ui.Theme }
            let actions = [ for id, text in [ "found", "Set up my school"; "join", "Join"; "try", "Sample school" ] -> id, Button.make text ignore ]
            let scene = EmptyState.view ui 320.0f 600.0f { Picture = Empty; PictureSize = 40.0f; Title = "Teach"; About = "Records."; Actions = actions }
            let placed = SemanticTree.collect (resolved scene) |> Array.filter (fun n -> n.Info.Role = Role.Button)
            Expect.equal (placed.Length, placed |> Array.filter (fun n -> n.Bounds.X >= 0.0f && n.Bounds.X + n.Bounds.W <= 320.0f) |> Array.length) (3, 3) "none cut off"
        testCase "an application draws its own navigation where the list of items stands" <| fun () ->
            let ui = mkUi ()
            let own (w: float32) = Button.view ui "own" (Button.make (string w) ignore), 1000.0f
            let item : Shell.NavItem = { Id = "a"; Title = "A"; Icon = Empty; Hint = ""; Badge = None }
            let frame = { Shell.make "App" [ item ] "a" ignore with Nav = Some own }
            let has (window: Vec2) (f: Shell.Frame) =
                let ids = SemanticTree.walk (Shell.view ui "s" f window Empty) |> Array.map (fun s -> s.Id)
                Array.contains "own" ids, Array.contains "s/nav/a" ids
            let wide, phone = Vec2.create 1400.0f 800.0f, Vec2.create 390.0f 800.0f
            Expect.equal (has wide frame) (true, false) "beside the page"
            Expect.equal (has wide { frame with Collapsed = true }) (false, true) "collapsed, the pictures of the items"
            Expect.equal (has phone { frame with DrawerOpen = true }) (true, false) "in the drawer"
        testCase "a figure, the heading of a card and a line of what waits take a picture, and their words make room" <| fun () ->
            let ui = mkUi ()
            let picture = pictureOf 16.0f
            let label = "A label that is much too long for its tile"
            let tile (icon: Scene) = Stat.view ui "tile" 160.0f { Stat.make label "1" with Icon = icon }
            let at = (placed (tile picture) "pic").Bounds
            Expect.isTrue (at.X + at.W <= 160.0f && at.Y >= 0.0f && (drawnTexts (tile picture)).Head.Length < (drawnTexts (tile Empty)).Head.Length) "top right of the tile"
            let card (icon: Scene) = Panel.titled ui Panel.card icon label 200.0f 100.0f (fun _ _ -> Empty)
            let heading (scene: Scene) = (SemanticTree.collect (resolved scene) |> Array.find (fun n -> n.Info.Role = Role.Heading 2)).Bounds.X
            Expect.equal (heading (card picture) - heading (card Empty)) 24.0f "before the heading"
            Expect.equal (drawnTexts (card Empty)) (drawnTexts (Panel.section ui Panel.card label 200.0f 100.0f (fun _ _ -> Empty))) "`section` is the one without"
            let notices : Notices.Notice list = [ { Id = "n"; Title = "Task"; Note = "due"; Tone = Shell.Warn; Open = ignore } ]
            let line = Notices.viewWith (fun _ -> picture) ui 320.0f 100.0f notices
            Expect.isTrue ((placed line "pic").Bounds.X >= 0.0f && (placed line "pic").Bounds.X + 16.0f <= 24.0f) "where the dot was"
        testCase "notices open what they name, and say how many do not fit" <| fun () ->
            let ui = mkUi ()
            let opened = ref ""
            let notices : Notices.Notice list =
                [ for i in 1 .. 5 -> { Id = "n" + string i; Title = "Task " + string i; Note = "due"; Tone = Shell.Warn; Open = fun () -> opened.Value <- "n" + string i } ]
            let nodes = SemanticTree.walk (Notices.view ui 320.0f 110.0f notices)
            (nodes |> Array.find (fun s -> s.Id = "n2")).Act SemanticAction.Activate
            Expect.equal (opened.Value, nodes |> Array.filter (fun s -> s.Role = Role.Button) |> Array.length) ("n2", 2) "two of five"
            Expect.equal (SemanticTree.walk (Notices.view ui 320.0f 300.0f notices) |> Array.filter (fun s -> s.Role = Role.Button) |> Array.length) 5 "all of them"
        testCase "text is cut with an ellipsis to fit" <| fun () ->
            let ui = mkUi ()
            let long = "A very long name of a learner that does not fit"
            let cut = Ui.ellipsis ui 14.0f 120.0f long
            Expect.isTrue (cut.EndsWith "…" && Ui.textWidth ui 14.0f cut <= 120.0f) cut
            Expect.equal (Ui.ellipsis ui 14.0f 1000.0f long) long "fits"
            Expect.equal (Avatar.initials "mutinta grace banda", Avatar.initials "Chola", Avatar.initials "") ("MB", "C", "?") "initials"
    ]

let private periods : Week.Period list =
    [ { Title = "1"; Caption = "07:30"; Break = false }
      { Title = "Break"; Caption = ""; Break = true }
      { Title = "2"; Caption = "09:00"; Break = false } ]

let private lesson (id: string) (day: int) (period: int) : Week.Block =
    { Id = id; Day = day; Period = period; Title = id; Caption = "room"; Colour = Color.Transparent; Tone = Shell.Neutral }

let private lessons = [ lesson "maths" 0 0; lesson "english" 1 2; lesson "art" 1 2 ]

let private week =
    testList "Week" [
        testCase "a point is on a block, an empty cell or nothing, and a pause holds nothing" <| fun () ->
            let at day row = centre (Week.cellRect window 5 periods Week.start day row)
            Expect.equal (Week.hit window 5 periods lessons Week.start (at 0 0)) (Week.OnBlock "maths") "a block"
            Expect.equal (Week.hit window 5 periods lessons Week.start (at 2 0)) (Week.OnCell(2, 0)) "a free cell"
            Expect.equal (Week.hit window 5 periods lessons Week.start (at 2 1)) Week.Outside "the pause"
            Expect.equal (Week.hit window 5 periods lessons Week.start (Vec2.create 10.0f 100.0f)) Week.Outside "the labels"
        testCase "two blocks of one cell stand side by side" <| fun () ->
            let rect id = Week.blockRect window 5 periods lessons Week.start (lessons |> List.find (fun b -> b.Id = id))
            Expect.isTrue ((rect "english").X + (rect "english").W <= (rect "art").X) "apart"
        testCase "the arrows step over the pause, Shift takes the block along, Tab goes through a cell" <| fun () ->
            let key shift name s = Week.key window 5 periods lessons shift name s
            let moved k = match k with Week.Moved s -> s | _ -> Week.start
            let first = moved (key false "Down" Week.start)
            Expect.equal (first.Cursor, first.Selected) (Some(0, 0), Some "maths") "the first cell"
            Expect.equal (moved (key false "Down" first)).Cursor (Some(0, 2)) "over the pause"
            Expect.equal (key true "Right" first) (Week.Move("maths", 1, 0)) "moved"
            Expect.equal (key false "Enter" first) (Week.Open "maths") "opened"
            Expect.equal (key false "Enter" (moved (key false "Right" first))) (Week.Add(1, 0)) "added into the free cell"
            let shared = moved (key false "Down" (moved (key false "Right" first)))
            Expect.equal shared.Selected (Some "english") "the first of the cell"
            Expect.equal (moved (key false "Tab" shared)).Selected (Some "art") "then the other"
        testCase "a block dragged to another cell is moved there, and not where nothing can be changed" <| fun () ->
            let ui = mkUi ()
            let moves = ResizeArray<string * int * int>()
            let opened = ResizeArray<string>()
            let play (add: (int -> int -> unit) option) (path: (int * int) list) =
                let state = ref Week.start
                let scene () =
                    Week.view ui "week" "Timetable"
                        { Days = [ "Mo"; "Tu"; "We"; "Th"; "Fr" ]; Today = 0; Periods = periods; Blocks = lessons; State = state.Value; Size = window
                          OnState = (fun s -> state.Value <- s); OnMove = (fun b d r -> moves.Add((b, d, r))); OnOpen = opened.Add; OnAdd = add }
                let at (d, r) = centre (Week.cellRect window 5 periods Week.start d r)
                drag scene (at (0, 0)) (List.map at path)
            play (Some(fun _ _ -> ())) [ (2, 2); (3, 2) ]
            Expect.equal (List.ofSeq moves) [ "maths", 3, 2 ] "moved"
            moves.Clear()
            play None [ (3, 2) ]
            Expect.equal (moves.Count, opened.Count) (0, 0) "read only"
    ]

let suites : Test list = [ board; week; timeline; form; sheet; frameParts ]
