namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl

/// Two panes side by side and the divider between them, which is dragged with the pointer or walked with the arrows (a slider to assistive technology).  Each pane is given the size it has and is
/// clipped to it.
module SplitPane =

    type Props =
        { Width: float32
          Height: float32
          /// The share of the first pane, 0 to 1.
          Ratio: float32
          /// The least width of a pane, in pixels.
          Min: float32
          OnRatio: float32 -> unit
          First: Vec2 -> Scene
          Second: Vec2 -> Scene }

    [<Literal>]
    let Divider = 9.0f

    /// The ratio held so that neither pane is narrower than the least width (half each when the window is too narrow for that).
    let clamp (width: float32) (least: float32) (ratio: float32) : float32 =
        let room = max 1.0f (width - Divider)
        let lo = least / room
        if lo >= 0.5f then 0.5f else Scalar.clamp lo (1.0f - lo) ratio

    /// The widths of the two panes.
    let widths (width: float32) (least: float32) (ratio: float32) : float32 * float32 =
        let room = max 0.0f (width - Divider)
        let first = Scalar.floor (room * clamp width least ratio)
        first, room - first

    let view (ui: Ui<'m>) (id: string) (name: string) (p: Props) : Scene =
        let th = ui.Theme
        let first, second = widths p.Width p.Min p.Ratio
        let ratio = clamp p.Width p.Min p.Ratio
        let room = max 1.0f (p.Width - Divider)
        let set (r: float32) = p.OnRatio (clamp p.Width p.Min r)
        let active = Ui.isHover ui id || Ui.isPressed ui id || Ui.isFocused ui id
        let face =
            Group [ rectangle { bounds 0.0f 0.0f Divider p.Height; fill Color.Transparent }
                    rectangle { bounds (Scalar.floor (Divider * 0.5f)) 0.0f 1.0f p.Height; fill (if active then th.Focus else th.Border) }
                    rectangle { bounds (Divider * 0.5f - 2.0f) (p.Height * 0.5f - 14.0f) 4.0f 28.0f; radius 2.0f; fill (if active then th.Focus else th.Control) } ]
        // where the press was, and the ratio then: the dispatcher keeps the handler of the press until the release
        let drag : (float32 * float32) voption ref = ref ValueNone
        let reactive =
            Reactive(
                (fun e ->
                    match e with
                    | PointerEnter _ -> ui.Send(ui.Lift(UiMsg.Hover id)); true
                    | PointerLeave _ -> ui.Send(ui.Lift(UiMsg.Unhover id)); true
                    | PointerDown(pt, 0) ->
                        drag.Value <- ValueSome(pt.X, ratio)
                        ui.Send(ui.Lift(UiMsg.Press id))
                        ui.Send(ui.Lift(UiMsg.Focus id))
                        true
                    | PointerMove pt ->
                        match drag.Value with
                        | ValueSome(x0, r0) -> set (r0 + (pt.X - x0) / room); true
                        | ValueNone -> false
                    | PointerUp _ when drag.Value.IsSome ->
                        drag.Value <- ValueNone
                        ui.Send(ui.Lift UiMsg.Release)
                        true
                    | _ -> false),
                Cursor(CursorKind.ResizeEW, face))
        let act (a: SemanticAction) =
            match a with
            | SemanticAction.Increment -> set (ratio + 0.02f)
            | SemanticAction.Decrement -> set (ratio - 0.02f)
            | SemanticAction.First -> set 0.0f
            | SemanticAction.Last -> set 1.0f
            | SemanticAction.SetValue v -> set v
            | _ -> ()
        let divider =
            Ui.semantic ui id Role.Slider name (fun s -> { s with Now = ratio; Min = 0.0f; Max = 1.0f; Value = string (int (ratio * 100.0f)) + " %" }) act reactive
        let pane (w: float32) (content: Vec2 -> Scene) = Clip(Rect.create 0.0f 0.0f w p.Height, content (Vec2.create w p.Height))
        Group [ pane first p.First
                Scene.translate first 0.0f divider
                Scene.translate (first + Divider) 0.0f (pane second p.Second) ]
