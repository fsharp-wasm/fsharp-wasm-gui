/// The tests of the board, the timeline, the record form, the key figures and the grouped navigation of the shell: their arithmetic, and a drag through the pointer router.
module FSharp.Gui.Tests.PlanningTests

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Gui
open FSharp.Wasm.Data
open Wasmecto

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

let private form =
    testList "Form" [
        testCase "Enter commits, Escape leaves, Tab goes to the next line" <| fun () ->
            let writing = Form.typed "Mwila" (Form.edit fields.Head)
            Expect.equal (Form.key fields false "Enter" writing) (Form.Commit("name", "Mwila", Form.start)) "typed over the selection"
            Expect.equal (Form.key fields false "Escape" writing) (Form.Stay Form.start) "left"
            match Form.key fields false "Tab" writing with
            | Form.Commit(_, _, next) -> Expect.equal (next.Editing |> Option.map fst) (Some "note") "the next line, past the choice"
            | _ -> failwith "Tab should commit"
        testCase "the fields are reported with their names and values" <| fun () ->
            let ui = mkUi ()
            let scene = Form.view ui "f" { Fields = fields; State = { Form.start with Open = Some "grade" }; Width = 300.0f; OnState = ignore; OnCommit = (fun _ _ -> ()); OnPick = ignore }
            let nodes = SemanticTree.walk scene
            Expect.isTrue (nodes |> Array.exists (fun s -> s.Id = "f/name" && s.Role = Role.TextBox && s.Value = "Chola")) "a line"
            Expect.equal (nodes |> Array.filter (fun s -> s.Role = Role.Option) |> Array.length) 2 "the open list"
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
        testCase "text is cut with an ellipsis to fit" <| fun () ->
            let ui = mkUi ()
            let long = "A very long name of a learner that does not fit"
            let cut = Ui.ellipsis ui 14.0f 120.0f long
            Expect.isTrue (cut.EndsWith "…" && Ui.textWidth ui 14.0f cut <= 120.0f) cut
            Expect.equal (Ui.ellipsis ui 14.0f 1000.0f long) long "fits"
            Expect.equal (Avatar.initials "mutinta grace banda", Avatar.initials "Chola", Avatar.initials "") ("MB", "C", "?") "initials"
    ]

let suites : Test list = [ board; timeline; form; frameParts ]
