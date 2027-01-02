namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene

/// What an application tells the host that runs it.
type Program<'Model, 'Msg> =
    { /// how a message changes the model (a function of the model and the message: what has to happen outside is the host's)
      Update: 'Model -> 'Msg -> 'Model
      /// the toolkit's own messages (the pointer, the focus) as messages of the application: `Ui.Lift`
      Lift: UiMsg -> 'Msg
      /// the other way: the toolkit message that a message of the application carries.  The host holds the state of the pointer and the focus, one for everything on the canvas
      Unlift: 'Msg -> UiMsg option
      /// where the keyboard focus goes when a message has changed the mode of the model (a name that is typed, a question that is asked); `None` leaves it where it is
      Focus: 'Model -> 'Model -> string option
      /// the theme for a window of that size and a model (a touch theme for a phone, the dark or the light one the person chose)
      Theme: Vec2 -> 'Model -> Theme
      /// the message that tells the model that the window is another size now; `None` when it knows the size
      Fit: Vec2 -> 'Model -> 'Msg option
      /// the scene: what the user sees
      View: Ui<'Msg> -> Vec2 -> 'Model -> Scene }

/// Brings an element into view: every scroll region around it is moved by what is missing.
module private Reveal =
    [<Literal>]
    let private Margin = 8.0f

    /// How far a region that shows `view` has to scroll for `target`; a target larger than the view shows its top.
    let private by (view: Rect) (target: Rect) : float32 =
        if target.Y < view.Y then target.Y - view.Y - Margin
        elif target.Y + target.H > view.Y + view.H then min (target.Y + target.H - view.Y - view.H + Margin) (target.Y - view.Y)
        else 0.0f

    /// True when a region was asked to move.
    let run (text: ITextEngine) (id: string) (scene: Scene) : bool =
        let nodes = SemanticTree.collect (Resolve.resolve text 10000.0f scene)
        match nodes |> Array.tryFindIndex (fun n -> n.Info.Id = id) with
        | None -> false
        | Some at ->
            let rec out (target: Rect) (i: int) (moved: bool) =
                if i < 0 then moved
                else
                    let node = nodes.[i]
                    let region = node.Info
                    // whatever says how far it is scrolled and holds the element: a scroll region, the navigation of the shell
                    let delta = if region.Max > region.Min then by node.Laid target else 0.0f
                    let to' = Scalar.clamp region.Min (max region.Min region.Max) (region.Now + delta)
                    if delta = 0.0f || to' = region.Now then out target node.Parent moved
                    else
                        region.Act(SemanticAction.SetValue to')
                        out (Rect.create target.X (target.Y - (to' - region.Now)) target.W target.H) node.Parent true
            out nodes.[at].Laid nodes.[at].Parent false

/// Runs a program on a canvas: it holds the model, and the state of the pointer and the focus.  A scene's event handlers call `Dispatch`, which runs `Update` at once, so that what a click does is
/// on the screen in the next frame; `Build` draws the model.  `clock` reads milliseconds (the host's `Gfx.now` in a browser, a stopwatch under .NET).
type Host<'Model, 'Msg>(text: ITextEngine, program: Program<'Model, 'Msg>, init: 'Model, clock: unit -> float) =
    let mutable model = init
    let mutable uiState = UiState.empty
    let mutable version = 0
    let mutable lastMs = 0.0

    member _.Model = model
    member _.State = uiState

    /// Called after every message, when the model and the focus are settled: what a host over a core program (`Host.ofCore`) carries out the commands in, so that a command answered at once is a message after this one, not inside it.
    member val Settled : unit -> unit = ignore with get, set

    /// Counts the messages `Update` has seen: a host that draws only what changed compares it between frames.
    member _.Version = version

    /// What the last message cost, in milliseconds.
    member _.LastUpdateMs = lastMs

    member this.Dispatch(msg: 'Msg) =
        match program.Unlift msg with
        | Some u -> uiState <- UiState.update uiState u
        | None -> ()
        let t0 = clock ()
        let before = model
        model <- program.Update model msg
        lastMs <- clock () - t0
        match program.Focus before model with
        | Some id -> uiState <- UiState.update uiState (UiMsg.Focus id)
        | None -> ()
        version <- version + 1
        this.Settled()

    /// What points, as the platform says it: a finger, or a mouse or pen.  It is told before the event of that pointer, and the scene is to be built again before that event is delivered
    /// (a canvas host: `Invalidate`).
    member this.Finger(finger: bool) = this.Dispatch(program.Lift(UiMsg.Finger finger))

    /// Whether the person asked the system for less motion (a canvas host: what `onReducedMotion` of the glue says).
    member this.ReducedMotion(less: bool) = this.Dispatch(program.Lift(UiMsg.ReducedMotion less))

    /// The scene of the model for a canvas of `size`.  A canvas of another size is told to the model first: a page is held inside its window.
    member this.Build(time: float32, size: Vec2) : Scene =
        match program.Fit size model with
        | Some fit -> this.Dispatch fit
        | None -> ()
        // a finger has targets of its own size, whatever the program chose for the window: a tablet is as wide as a desk
        let theme = program.Theme size model
        let theme = if uiState.Finger = ValueSome true then Theme.touch theme else theme
        let scene () =
            program.View { Theme = theme; Text = text; State = uiState; Time = time; Lift = program.Lift; Send = this.Dispatch } size model
        let drawn = scene ()
        // where a key put the focus may be out of sight: the regions around it are moved, and the scene is what they show then
        match uiState.Reveal with
        | ValueNone -> drawn
        | ValueSome id ->
            uiState <- { uiState with Reveal = ValueNone }
            if Reveal.run text id drawn then scene () else drawn

module Host =
    /// A host over a core program (`FSharp.Wasm.Elmish`, docs/elmish.md of the core): its `Update` returns the commands that it asks, and `perform` carries them out, after the message is settled, with the host's own `Dispatch` to answer.  `shell` says what the toolkit needs
    /// (`Lift`, `Unlift`, `Focus`, `Theme`, `Fit`, `View`; its own `Update` is not used).  The `Emit`s of an update are applied at once, in order, inside that update, as `Program.step` does: they do not pass `Unlift`, so a toolkit message
    /// is not emitted.  What `Init` asked is performed when the host is made.
    let ofCore (text: ITextEngine) (shell: Program<'Model, 'Msg>) (core: FSharp.Wasm.Elmish.Program<'Model, 'Msg>) (perform: ('Msg -> unit) -> FSharp.Wasm.Elmish.Cmd<'Msg> -> unit) (clock: unit -> float) : Host<'Model, 'Msg> =
        let pending = System.Collections.Generic.Queue<FSharp.Wasm.Elmish.Cmd<'Msg>>()
        let update model msg =
            let model', asked = FSharp.Wasm.Elmish.Program.step core model [ msg ]
            asked |> List.iter pending.Enqueue
            model'
        let init, asked = FSharp.Wasm.Elmish.Program.init core
        let host = Host(text, { shell with Update = update }, init, clock)
        // a command is carried out once the message that asked it is settled; an answer that comes at once is the next message
        host.Settled <- fun () -> while pending.Count > 0 do perform host.Dispatch (pending.Dequeue())
        asked |> List.iter (perform host.Dispatch)
        host
