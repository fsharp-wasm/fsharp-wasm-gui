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

/// Runs a program on a canvas: it holds the model, and the state of the pointer and the focus.  A scene's event handlers call `Dispatch`, which runs `Update` at once, so that what a click does is
/// on the screen in the next frame; `Build` draws the model.  `clock` reads milliseconds (the host's `Gfx.now` in a browser, a stopwatch under .NET).
type Host<'Model, 'Msg>(text: ITextEngine, program: Program<'Model, 'Msg>, init: 'Model, clock: unit -> float) =
    let mutable model = init
    let mutable uiState = UiState.empty
    let mutable version = 0
    let mutable lastMs = 0.0

    member _.Model = model
    member _.State = uiState

    /// Counts the messages `Update` has seen: a host that draws only what changed compares it between frames.
    member _.Version = version

    /// What the last message cost, in milliseconds.
    member _.LastUpdateMs = lastMs

    member _.Dispatch(msg: 'Msg) =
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

    /// What points, as the platform says it: a finger, or a mouse or pen.  It is told before the event of that pointer, and the scene is to be built again before that event is delivered
    /// (a canvas host: `Invalidate`).
    member this.Finger(finger: bool) = this.Dispatch(program.Lift(UiMsg.Finger finger))

    /// The scene of the model for a canvas of `size`.  A canvas of another size is told to the model first: a page is held inside its window.
    member this.Build(time: float32, size: Vec2) : Scene =
        match program.Fit size model with
        | Some fit -> this.Dispatch fit
        | None -> ()
        // a finger has targets of its own size, whatever the program chose for the window: a tablet is as wide as a desk
        let theme = program.Theme size model
        let theme = if uiState.Finger = ValueSome true then Theme.touch theme else theme
        let ui : Ui<'Msg> = { Theme = theme; Text = text; State = uiState; Time = time; Lift = program.Lift; Send = this.Dispatch }
        program.View ui size model
