/// An application driven by keys alone, through the host and the router that a canvas uses.
module FSharp.Gui.Tests.KeyboardTests

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open Wasmecto
open FSharp.Gui

type private Model = { Page: string; Offset: float32; Pressed: string list; Form: Form.State; Kind: string }

type private Msg =
    | Open of string
    | Scrolled of float32
    | Press of string
    | Written of Form.State
    | Chosen of string
    | Gui of UiMsg

let private window = Vec2.create 400.0f 200.0f

/// A host over `view`, a key into it, and the node that has the focus.
let private drive (view: Ui<Msg> -> Model -> Scene) =
    let program : Program<Model, Msg> =
        { Update =
            fun m msg ->
                match msg with
                | Open page -> { m with Page = page }
                | Scrolled y -> { m with Offset = y }
                | Press name -> { m with Pressed = name :: m.Pressed }
                | Written s -> { m with Form = s }
                | Chosen kind -> { m with Kind = kind }
                | Gui _ -> m
          Lift = Gui
          Unlift = (function Gui u -> Some u | _ -> None)
          Focus = fun _ _ -> None
          Theme = fun _ _ -> Theme.dark
          Fit = fun _ _ -> None
          View = fun ui _ m -> Ui.root ui ignore (view ui m) }
    let host = Host<Model, Msg>(TextEngine.approximate, program, { Page = "a"; Offset = 0.0f; Pressed = []; Form = Form.start; Kind = "one" }, fun () -> 0.0)
    let router = Hit.Dispatcher()
    let scene () = Resolve.resolve TextEngine.approximate 10000.0f (host.Build(0.0f, window))
    let press (key: string) = router.Handle(scene (), KeyDown key) |> ignore
    let focused () =
        let nodes = SemanticTree.collect (scene ())
        host.State.Focus |> Option.bind (fun id -> nodes |> Array.tryFind (fun n -> n.Info.Id = id))
    host, press, focused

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

let suites : Test list = [ testList "Keyboard only" [ tabs; reveal; form ] ]
