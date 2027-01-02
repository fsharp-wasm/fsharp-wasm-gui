/// The module that becomes TreeFaces.wasm: the exports are what runtime/gfx.js (`mount`) calls, plus the probes that the page test reads (`sem*`: the semantic tree of the last frame, as a person's
/// assistive technology would read it: role, place, name).
module TreeFaces.Page

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.Canvas
open FSharp.Gui

type Model =
    { Mode: Tree.Mode
      Path: string list
      Selected: string
      Opened: string list
      Dropped: bool
      Window: Vec2
      Chosen: string }

type Msg =
    | Gui of UiMsg
    | Resized of Vec2
    | Select of string
    | Toggle of string
    | Enter of string
    | Jump of string list
    | Drop of bool
    | SetMode of Tree.Mode

/// A school: classes with their students, the staff, the money.
let roots : Tree.Node list =
    [ Tree.node "students" "Students" [
          Tree.node "f1" "Form 1" [ Tree.leaf "amina" "Amina Banda"; Tree.leaf "brian" "Brian Phiri"; Tree.leaf "chanda" "Chanda Mwale" ]
          Tree.node "f2" "Form 2" [ Tree.leaf "dalitso" "Dalitso Zulu"; Tree.leaf "esther" "Esther Tembo" ]
          Tree.node "f3" "Form 3" [ Tree.leaf "felix" "Felix Lungu" ] ]
      Tree.node "staff" "Staff" [ Tree.leaf "mrzulu" "Mr Zulu"; Tree.leaf "msbanda" "Ms Banda" ]
      Tree.node "fees" "Fees" [ Tree.leaf "term1" "Term 1"; Tree.leaf "term2" "Term 2" ]
      Tree.leaf "timetable" "Timetable" ]

/// What a search for this text finds.
[<Literal>]
let Query = "an"

let update (m: Model) (msg: Msg) : Model =
    match msg with
    | Gui _ -> m
    | Resized s -> { m with Window = s }
    | Select id -> { m with Selected = id; Chosen = id; Dropped = false }
    | Toggle id -> { m with Opened = (if List.contains id m.Opened then List.filter ((<>) id) m.Opened else id :: m.Opened) }
    | Enter id -> { m with Path = m.Path @ [ id ] }
    | Jump path -> { m with Path = path }
    | Drop d -> { m with Dropped = d }
    | SetMode mode -> { m with Mode = mode; Path = []; Dropped = false }

let view (ui: Ui<Msg>) (size: Vec2) (m: Model) : Scene =
    let props =
        { Tree.make roots m.Selected (fun id -> List.contains id m.Opened) (fun id -> ui.Send(Select id)) (fun id -> ui.Send(Toggle id)) with
            Mode = m.Mode; Path = m.Path; Query = Query; Dropped = m.Dropped; Width = size.X
            OnEnter = (fun id -> ui.Send(Enter id)); OnLeave = (fun () -> ui.Send(Jump(List.truncate (m.Path.Length - 1) m.Path)))
            OnJump = (fun p -> ui.Send(Jump p)); OnDrop = (fun d -> ui.Send(Drop d)) }
    // the root of the toolkit: Tab, the arrows and Enter reach the element that has the focus through it
    Ui.root ui ignore (Tree.view ui "t" "School" props)

let program : Program<Model, Msg> =
    { Update = update
      Lift = Gui
      Unlift = (function Gui u -> Some u | _ -> None)
      Focus = (fun _ _ -> None)
      Theme = (fun size _ -> if size.X < 560.0f then Theme.roomy Theme.light else Theme.light)
      Fit = (fun size m -> if size.X <> m.Window.X || size.Y <> m.Window.Y then Some(Resized size) else None)
      View = view }

/// All mutable state of the page, in one object (a module-level `let mutable` is a wasm global; this keeps it together).
type Page() =
    let text = CanvasTextEngine() :> ITextEngine
    let canvas = CanvasHost text
    let app = Host(text, program, { Mode = Tree.Outline; Path = []; Selected = ""; Opened = []; Dropped = false; Window = Vec2.zero; Chosen = "" }, Gfx.now)
    let mutable seen = -1
    let mutable last = Scene.Empty
    let mutable nodes : SemanticNode[] = [||]
    member _.App = app
    member _.Resize(w: float32, h: float32, r: float32) = canvas.Resize(w, h, r)
    member _.Input(e: InputEvent) = canvas.Input e |> ignore
    member _.Frame(nowMs: float) =
        if app.Version <> seen then
            seen <- app.Version
            canvas.Invalidate()
        canvas.Frame(nowMs, false, 0.0f, fun time size -> (let s = app.Build(time, size) in last <- s; nodes <- [||]; s))
    /// The semantic tree of the last frame, read once per frame.
    member _.Nodes =
        if nodes.Length = 0 then nodes <- SemanticTree.collect (Resolve.resolve text 10000.0f last)
        nodes

let private page = Page()

[<CompiledName("start")>]
let start () : unit = Gfx.init "gfx"

[<CompiledName("onResize")>]
let onResize (w: float) (h: float) (ratio: float) : unit = page.Resize(float32 w, float32 h, float32 ratio)

[<CompiledName("onPointer")>]
let onPointer (kind: int) (x: float) (y: float) (button: int) : unit =
    let p = Vec2.create (float32 x) (float32 y)
    page.Input(match kind with 0 -> PointerDown(p, button) | 1 -> PointerUp(p, button) | 2 -> PointerMove p | _ -> PointerLeave p)

[<CompiledName("onWheel")>]
let onWheel (dx: float) (dy: float) : unit = page.Input(Scroll(Vec2.create (float32 dx) (float32 dy)))

[<CompiledName("onKey")>]
let onKey (kind: int) : unit =
    let key = Gfx.pendingKey ()
    page.Input(if kind = 0 then KeyDown key else KeyUp key)

[<CompiledName("onText")>]
let onText () : unit = page.Input(TextInput(Gfx.pendingKey ()))

[<CompiledName("onChord")>]
let onChord () : unit = page.Input(KeyDown(Gfx.pendingKey ()))

[<CompiledName("frame")>]
let frame (nowMs: float) : unit = page.Frame nowMs

// ---- what the page test reads ---------------------------------------------------------------------------------------------------------------

/// The face: 0 outline, 1 drill-down, 2 breadcrumbs, 3 search, 4 columns, 5 drop-down.  Starts over at the top of the tree.
[<CompiledName("setMode")>]
let setMode (i: int) : unit =
    page.App.Dispatch(SetMode(match i with 1 -> Tree.Drill | 2 -> Tree.Crumbs | 3 -> Tree.Find | 4 -> Tree.Columns | 5 -> Tree.Menu | _ -> Tree.Outline))

[<CompiledName("depth")>]
let depth () : int = page.App.Model.Path.Length

[<CompiledName("dropped")>]
let dropped () : bool = page.App.Model.Dropped

/// A character of the id of what was chosen last (0 past its end).
[<CompiledName("chosenAt")>]
let chosenAt (j: int) : int = let c = page.App.Model.Chosen in if j < c.Length then int c.[j] else 0

[<CompiledName("semCount")>]
let semCount () : int = page.Nodes.Length

/// 1 tree item, 2 button, 3 combo box, 4 tree, 0 the rest.
[<CompiledName("semRole")>]
let semRole (i: int) : int =
    let r = page.Nodes.[i].Info.Role
    if r = Role.TreeItem then 1 elif r = Role.Button then 2 elif r = Role.ComboBox then 3 elif r = Role.Tree then 4 else 0

[<CompiledName("semX")>]
let semX (i: int) : float = float page.Nodes.[i].Bounds.X
[<CompiledName("semY")>]
let semY (i: int) : float = float page.Nodes.[i].Bounds.Y
[<CompiledName("semW")>]
let semW (i: int) : float = float page.Nodes.[i].Bounds.W
[<CompiledName("semH")>]
let semH (i: int) : float = float page.Nodes.[i].Bounds.H
[<CompiledName("semLevel")>]
let semLevel (i: int) : int = page.Nodes.[i].Info.Level
[<CompiledName("semSelected")>]
let semSelected (i: int) : bool = page.Nodes.[i].Info.Selected
[<CompiledName("semFocused")>]
let semFocused (i: int) : bool = page.App.State.Focus = Some page.Nodes.[i].Info.Id
[<CompiledName("semNameAt")>]
let semNameAt (i: int) (j: int) : int = let n = page.Nodes.[i].Info.Name in if j < n.Length then int n.[j] else 0

/// A character of the id of what has the keyboard focus (0 past its end, and when nothing has it).
[<CompiledName("focusAt")>]
let focusAt (j: int) : int = match page.App.State.Focus with Some f when j < f.Length -> int f.[j] | _ -> 0
