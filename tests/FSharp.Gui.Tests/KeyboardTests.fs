/// An application driven by keys alone, through the host and the router that a canvas uses.
module FSharp.Gui.Tests.KeyboardTests

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Wasm.Edit
open Wasmecto
open FSharp.Gui

type private Model = { Page: string; Offset: float32; Pressed: string list; Form: Form.State; Kind: string; Keys: string list }

type private Msg =
    | Open of string
    | Scrolled of float32
    | Press of string
    | Written of Form.State
    | Chosen of string
    /// A key that reached the application.
    | Key of string
    | Gui of UiMsg

let private window = Vec2.create 400.0f 200.0f

/// A host over `view`, a key into it, and the node that has the focus.
let private driveIn (window: Vec2) (view: Ui<Msg> -> Model -> Scene) =
    let program : Program<Model, Msg> =
        { Update =
            fun m msg ->
                match msg with
                | Open page -> { m with Page = page }
                | Scrolled y -> { m with Offset = y }
                | Press name -> { m with Pressed = name :: m.Pressed }
                | Written s -> { m with Form = s }
                | Chosen kind -> { m with Kind = kind }
                | Key name -> { m with Keys = m.Keys @ [ name ] }
                | Gui _ -> m
          Lift = Gui
          Unlift = (function Gui u -> Some u | _ -> None)
          Focus = fun _ _ -> None
          Theme = fun _ _ -> Theme.dark
          Fit = fun _ _ -> None
          View = fun ui _ m -> Ui.root ui (fun k -> ui.Send(Key k)) (view ui m) }
    let host = Host<Model, Msg>(TextEngine.approximate, program, { Page = "a"; Offset = 0.0f; Pressed = []; Form = Form.start; Kind = "one"; Keys = [] }, fun () -> 0.0)
    let router = Hit.Dispatcher()
    let scene () = Resolve.resolve TextEngine.approximate 10000.0f (host.Build(0.0f, window))
    let press (key: string) = router.Handle(scene (), KeyDown key) |> ignore
    let focused () =
        let nodes = SemanticTree.collect (scene ())
        host.State.Focus |> Option.bind (fun id -> nodes |> Array.tryFind (fun n -> n.Info.Id = id))
    host, press, focused

let private drive view = driveIn window view

/// Tab until the focus is there; a test that never gets there fails instead of turning for ever.
let private tabTo (host: Host<Model, Msg>) (press: string -> unit) (id: string) =
    for _ in 1 .. 40 do
        if host.State.Focus <> Some id then press "Tab"
    Expect.equal (defaultArg host.State.Focus "nothing") id "reached by Tab"

let private tabs =
    testCase "the arrows walk a strip of tabs, and the focus goes with the choice" <| fun () ->
        let strip (ui: Ui<Msg>) (m: Model) =
            Tabs.viewNamed ui "strip" "Pages"
                { Tabs = [ for id in [ "a"; "b"; "c" ] -> { Id = id; Title = id; Closable = false } ]; Selected = m.Page; Width = 400.0f
                  OnSelect = (fun id -> ui.Send(Open id)); OnClose = ignore }
        let host, press, _ = drive strip
        press "Tab"
        let walked = [ for key in [ "Right"; "Down"; "Up"; "Left" ] -> press key; host.Model.Page ]
        Expect.equal (String.concat " " walked) "b c b a" "one a key, forwards to the right and downwards"

let private reveal =
    testCase "what the keyboard moves to is scrolled into view" <| fun () ->
        let list (ui: Ui<Msg>) (m: Model) =
            let buttons = [ for i in 1 .. 20 -> Scene.translate 0.0f (float32 i * 40.0f - 40.0f) (Button.view ui ("b" + string i) (Button.make ("Button " + string i) ignore)) ]
            ScrollView.viewNamed ui "list" "List" { Width = 400.0f; Height = 200.0f; Offset = m.Offset; OnScroll = fun y -> ui.Send(Scrolled y) } (Group buttons)
        let _, press, focused = drive list
        let unseen =
            [ for _ in 1 .. 20 do
                press "Tab"
                match focused () with
                | Some n when n.Visible && n.Bounds.H >= n.Laid.H - 0.5f -> ()
                | Some n -> yield n.Info.Id
                | None -> () ]
        Expect.equal (String.concat " " unseen) "" "every one in sight, down the list"
        press "Tab"
        Expect.equal (focused () |> Option.map (fun n -> n.Visible)) (Some true) "and at its top again"

let private form =
    testCase "a field is opened by Enter, and a choice turns under the arrows" <| fun () ->
        let fields (m: Model) =
            [ Form.field "name" "Name" Form.Line "Ada"; Form.field "kind" "Kind" (Form.Choice [ "one"; "two"; "three" ]) m.Kind ]
        let view (ui: Ui<Msg>) (m: Model) =
            Form.view ui "f"
                { Fields = fields m; State = m.Form; Width = 300.0f; OnState = (fun s -> ui.Send(Written s)); OnCommit = (fun _ v -> ui.Send(Chosen v)); OnPick = ignore }
        let host, press, _ = drive view
        press "Tab"
        press "Enter"
        Expect.equal (host.Model.Form.Editing |> Option.map fst) (Some "name") "written"
        host.Dispatch(Written Form.start)
        press "Tab"
        let turned = [ for key in [ "Down"; "Down"; "Down"; "Up" ] -> press key; host.Model.Kind ]
        Expect.equal (String.concat " " turned) "two three three two" "held at its ends"

let private written =
    testCase "a box that is written leaves Enter and Space to the application; one that is only read is opened by them" <| fun () ->
        let flow = TextFlow(TextEngine.approximate)
        let line (ui: Ui<Msg>) (id: string) (active: bool) =
            TextField.viewLine ui id id false "" "Ada" 3 active 200.0f (fun () -> ui.Send(Press id))
        let edit: TextField.EditProps = { Value = "Ada"; Placeholder = ""; Width = 200.0f; Height = 0.0f; Caret = 3; Anchor = 3; Active = true }
        let boxes (ui: Ui<Msg>) (_: Model) =
            // the ground: a key before any pointer has moved goes to what is at the origin
            Group [ rectangle { bounds 0.0f 0.0f 400.0f 200.0f; fill Color.Transparent }
                    line ui "written" true
                    Scene.translate 0.0f 40.0f (TextField.viewEditing ui "edited" "Edited" ignore (fun _ _ -> ()) edit)
                    Scene.translate 0.0f 80.0f (TextField.viewNamed ui "typed" "Typed" ignore { Value = "Ada"; Placeholder = ""; Width = 200.0f })
                    Scene.translate 0.0f 120.0f (CodeEditor.view ui "code" "Code" { CodeEditor.make flow (Buffer.create [| "Ada" |]) with Height = 40.0f })
                    Scene.translate 0.0f 160.0f (line ui "read" false) ]
        let host, press, _ = drive boxes
        for id in [ "written"; "edited"; "typed"; "code" ] do
            tabTo host press id
            press "Enter"
            press "Space"
        Expect.equal (String.concat " " host.Model.Keys) (String.replicate 4 "Enter Space " |> fun s -> s.TrimEnd()) "every one reaches the application"
        tabTo host press "read"
        press "Enter"
        press "Space"
        Expect.equal (host.Model.Pressed, host.Model.Keys.Length) ([ "read"; "read" ], 8) "opened, and the keys are the box's"

let private navigation =
    testCase "the navigation scrolls to the page the keyboard is on, and the arrows walk the columns of a board" <| fun () ->
        let items = [ for i in 1 .. 20 -> ({ Id = "p" + string i; Title = "Page " + string i; Icon = Empty; Hint = ""; Badge = None } : Shell.NavItem) ]
        let shell (ui: Ui<Msg>) (m: Model) =
            let frame =
                { Shell.make "App" items (if m.Page = "a" then "p1" else m.Page) (fun id -> ui.Send(Open id)) with Scroll = m.Offset; OnScroll = fun y -> ui.Send(Scrolled y) }
            Shell.view ui "shell" frame (Vec2.create 1400.0f window.Y) Empty
        let host, press, focused = driveIn (Vec2.create 1400.0f window.Y) shell
        tabTo host press "shell/nav/p1"
        for _ in 1 .. 19 do press "Down"
        Expect.equal (host.Model.Page, focused () |> Option.map (fun n -> n.Visible && n.Bounds.H >= n.Laid.H - 0.5f)) ("p20", Some true) "the last one, in sight"

        let columns : Board.Column list = [ for id in [ "one"; "two"; "three" ] -> { Id = id; Title = id; Limit = 0; Cards = [] } ]
        let board (ui: Ui<Msg>) (m: Model) =
            Board.view ui "b" "Board"
                { Columns = columns; State = { Board.start with Offset = Vec2.create m.Offset 0.0f }; Size = window; OnState = (fun s -> ui.Send(Scrolled s.Offset.X))
                  OnOpen = ignore; OnMove = (fun _ _ _ -> ()); OnAdd = Some(fun c -> ui.Send(Press c)) }
        let host, press, focused = drive board
        tabTo host press "b/add/one"
        press "Right"
        press "Right"
        press "Enter"
        Expect.equal (host.Model.Pressed, focused () |> Option.map (fun n -> n.Visible)) ([ "three" ], Some true) "added to the third column, which is in sight"

/// A program that holds a button, a line of text and, to `depth`, itself.
type private Nest = { Count: int; Heard: string list; Inner: Nest option }

type private NestMsg =
    | Count
    | Heard of string
    | Below of NestMsg
    | Toolkit of UiMsg

let rec private nest (depth: int) : Program<Nest, NestMsg> =
    { Update = update
      Lift = Toolkit
      Unlift = (function Toolkit u -> Some u | _ -> None)
      Focus = fun _ _ -> None
      Theme = fun _ _ -> Theme.dark
      Fit = fun _ _ -> None
      View =
        fun ui room m ->
            let button = Button.view ui "b" (Button.make "Count" (fun () -> ui.Send Count))
            let parts =
                match m.Inner with
                | Some inner -> [ button; Scene.translate 10.0f 50.0f (Area.view ui "in" "Inner" Below (nest (depth - 1)) (Vec2.create (room.X - 20.0f) (room.Y - 60.0f)) inner) ]
                | None -> [ button ]
            // a page has a ground: keys go to what is at the origin while no pointer is over the canvas
            let ground = rectangle { bounds 0.0f 0.0f room.X room.Y; fill Color.Transparent }
            Ui.rootText ui (fun k -> ui.Send(Heard k)) (fun t -> ui.Send(Heard t)) (Group(ground :: parts)) }

and private update (m: Nest) (msg: NestMsg) : Nest =
    match msg with
    | Count -> { m with Count = m.Count + 1 }
    | Heard what -> { m with Heard = m.Heard @ [ what ] }
    | Below inner -> { m with Inner = m.Inner |> Option.map (fun i -> update i inner) }
    | Toolkit _ -> m

let private areas =
    testCase "a program in a program in a program: focus, keys, text and the pointer reach the one they are in" <| fun () ->
        let rec start depth = { Count = 0; Heard = []; Inner = (if depth = 0 then None else Some(start (depth - 1))) }
        let host = Host<Nest, NestMsg>(TextEngine.approximate, nest 2, start 2, fun () -> 0.0)
        let router = Hit.Dispatcher()
        let scene () = Resolve.resolve TextEngine.approximate 10000.0f (host.Build(0.0f, window))
        let send (e: InputEvent) = router.Handle(scene (), e) |> ignore
        let press key = send (KeyDown key)
        let focused () = defaultArg host.State.Focus "nothing"
        let levels (m: Nest) =
            let rec go (m: Nest) = (m.Count, String.concat "" m.Heard) :: (match m.Inner with Some i -> go i | None -> [])
            go m |> List.map (fun (count, heard) -> string count + heard) |> String.concat " "
        let order = [ for _ in 1 .. 4 -> press "Tab"; focused () ]
        Expect.equal (String.concat " " order) "b in/b in/in/b b" "Tab walks into the areas and out again"
        press "Tab"
        press "Tab"
        press "Enter"
        press "x"
        send (TextInput "y")
        Expect.equal (levels host.Model) "0 0 1xy" "the innermost has the focus: its button, its keys, its text"
        press "Tab"
        press "z"
        Expect.equal (levels host.Model) "0z 0 1xy" "out again: the key is the outer program's"
        let node = SemanticTree.collect (scene ()) |> Array.find (fun n -> n.Info.Id = "in/b")
        let at = Vec2.create (node.Bounds.X + node.Bounds.W * 0.5f) (node.Bounds.Y + node.Bounds.H * 0.5f)
        send (PointerDown(at, 0))
        send (PointerUp(at, 0))
        press "w"
        Expect.equal (levels host.Model) "0z 1w 1xy" "a press in the middle one counts there and gives it the keys"
        let ringed = SemanticTree.collect (scene ()) |> Array.filter (fun n -> n.Info.Focused) |> Array.map (fun n -> n.Info.Id)
        Expect.equal (String.concat " " ringed) "in/b" "one element has the focus for a screen reader"

let suites : Test list = [ testList "Keyboard only" [ tabs; reveal; form; written; navigation; areas ] ]
