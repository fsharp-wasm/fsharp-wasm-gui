/// The tests of FSharp.Gui.Screen: a screen as data (elements of kind `ui.*`) drawn by the widgets of the toolkit, with the id that the toolkit uses derived from the scope and the node id, and the events
/// of an element named, not held as functions.  Written with Wasmecto: run under .NET and as WebAssembly GC.
module FSharp.Gui.Tests.ScreenTests

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Gui
open FSharp.Wasm.Graph
open FSharp.Wasm.Info
open Wasmecto

let private ui (sent: ResizeArray<string>) : Ui<string> =
    { Theme = Theme.dark; Text = TextEngine.approximate; State = UiState.empty; Time = 0.0f; Lift = (fun _ -> "ui"); Send = (fun m -> sent.Add m) }

let private said (value: Atom) : string =
    match value with
    | Bool b -> if b then "true" else "false"
    | Num n -> string n
    | Atom.Text t -> t
    | _ -> "nothing"

let private bind (id: string) (event: string) (value: Atom) : string voption = ValueSome(id + " " + event + " " + said value)
let private draw (scope: string) (nodeId: int) (e: Element) (sent: ResizeArray<string>) : Scene = Screen.view Screen.standard (ui sent) bind scope nodeId e
let private resolved (s: Scene) = Resolve.resolve TextEngine.approximate 10000.0f s
let private bounds (s: Scene) : Rect = match Resolve.bounds (resolved s) with Some b -> b | None -> Rect.zero
let private find (id: string) (s: Scene) = SemanticTree.walk s |> Array.find (fun n -> n.Id = id)

let private one (kind: string) (props: (string * Atom) list) : Element = Element.leaf kind props

let tests =
    testList "Screen" [
        testCase "the id of the toolkit is the scope of the area and n and the node id" <| fun () ->
            Expect.equal (Screen.id "" 7) "n7" "in the window"
            Expect.equal (Screen.id "week" 7) "week/n7" "in an area"
            Expect.equal (Screen.id "a/b" 7) "a/b/n7" "in an area in an area"
        testCase "every standard kind draws something, and draws as the widget that it stands for" <| fun () ->
            let sent = ResizeArray<string>()
            let kinds =
                [ "ui.button", [ "text", Atom.Text "Save" ]
                  "ui.label", [ "text", Atom.Text "Hello" ]
                  "ui.heading", [ "text", Atom.Text "Title" ]
                  "ui.toggle", [ "text", Atom.Text "On" ]
                  "ui.check", [ "text", Atom.Text "Check" ]
                  "ui.slider", [ "w", Num 200.0; "value", Num 0.5 ]
                  "ui.text", [ "w", Num 200.0 ]
                  "ui.progress", [ "w", Num 200.0; "value", Num 0.4 ]
                  "ui.card", [ "text", Atom.Text "Card" ]
                  "ui.divider", [ "w", Num 120.0 ]
                  "ui.box", [ "w", Num 80.0; "h", Num 40.0; "tone", Num 2.0 ]
                  "ui.icon", [ "w", Num 32.0; "text", Atom.Text "shapes" ] ]
            for kind, props in kinds do
                let b = bounds (draw "" 1 (one kind props) sent)
                Expect.isTrue (b.W > 0.0f && b.H >= 0.0f) (kind + " has a width")
            Expect.equal (List.length kinds) 12 "twelve kinds"
        testCase "a button is the button of the toolkit: same size, same semantics, under the derived id" <| fun () ->
            let sent = ResizeArray<string>()
            let e = one "ui.button" [ "text", Atom.Text "Save"; "variant", Atom.Text "Danger"; "w", Num 150.0 ]
            let mine = draw "" 5 e sent
            let theirs = Button.view (ui sent) "n5" { Button.make "Save" ignore with Variant = Button.Danger; Width = ValueSome 150.0f }
            Expect.equal (bounds mine) (bounds theirs) "the same size"
            let n = find "n5" mine
            Expect.equal (n.Role, n.Name, n.Focusable) (Role.Button, "Save", true) "the semantics of a button"
        testCase "an area's screen has the ids of its scope" <| fun () ->
            let sent = ResizeArray<string>()
            let s = draw "week" 5 (one "ui.button" [ "text", Atom.Text "Go" ]) sent
            Expect.equal (find "week/n5" s).Name "Go" "found under the scope"
        testCase "an event of an element is a message of the program by its name, with the new value" <| fun () ->
            let sent = ResizeArray<string>()
            let toggle = find "n3" (draw "" 3 (one "ui.toggle" [ "text", Atom.Text "On" ]) sent)
            let button = find "n4" (draw "" 4 (one "ui.button" [ "text", Atom.Text "Save" ]) sent)
            toggle.Act SemanticAction.Activate
            button.Act SemanticAction.Activate
            Expect.equal (List.ofSeq sent) [ "n3 change true"; "n4 on nothing" ] "the toggle says its new value, the button that it was pressed"
        testCase "an element that a program does not bind sends nothing" <| fun () ->
            let sent = ResizeArray<string>()
            let s = Screen.view Screen.standard (ui sent) (fun _ _ _ -> ValueNone) "" 2 (one "ui.button" [ "text", Atom.Text "Save" ])
            (find "n2" s).Act SemanticAction.Activate
            Expect.equal sent.Count 0 "nothing was sent"
        testCase "a kind that nobody drew says so in the screen" <| fun () ->
            let sent = ResizeArray<string>()
            let s = draw "" 1 (one "ui.hologram" []) sent
            let texts = ResizeArray<string>()
            let rec walk (sc: Scene) =
                match sc with
                | Scene.Text(t, _) -> texts.Add t
                | Group items | Stack(_, items) -> List.iter walk items
                | Clip(_, c) | Padding(_, c) | Transform(_, c) | Opacity(_, c) | Reactive(_, c) | Semantic(_, c) | Cursor(_, c) | Animated(_, c) -> walk c
                | _ -> ()
            walk s
            Expect.isTrue (texts.Exists(fun t -> t.Contains "ui.hologram")) "the kind is named"
        testCase "an application adds a kind of its own to the table" <| fun () ->
            let sent = ResizeArray<string>()
            let kinds = Screen.standard |> Map.add "ui.tag" (fun ui _ _ e -> Label.view ui Label.Body ("#" + Element.str "text" e))
            let s = Screen.view kinds (ui sent) bind "" 1 (one "ui.tag" [ "text", Atom.Text "x" ])
            Expect.isTrue ((bounds s).W > 0.0f) "drawn"
        testCase "rotation and opacity are the element's, not the widget's" <| fun () ->
            let sent = ResizeArray<string>()
            let plain = draw "" 1 (one "ui.box" [ "w", Num 80.0; "h", Num 40.0 ]) sent
            let turned = draw "" 1 (one "ui.box" [ "w", Num 80.0; "h", Num 40.0; "rotation", Num 90.0 ]) sent
            Expect.notEqual (bounds plain) (bounds turned) "turned about its middle"
            match draw "" 1 (one "ui.box" [ "w", Num 80.0; "h", Num 40.0; "opacity", Num 0.5 ]) sent with
            | Opacity(a, _) -> Expect.equal a 0.5f "faded"
            | _ -> failwith "an element that is not opaque is in an Opacity"
    ]

let suites = [ tests ]
