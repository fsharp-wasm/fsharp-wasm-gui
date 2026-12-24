namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl

/// The window of a widget that draws only what it shows and scrolls itself: the wheel, the thumb of its bar, and a selection that scrolls on when the pointer is dragged past an edge.  What a press
/// and a drag mean is the widget's.  Places are those of the window; the scroll of the moment goes with them.
module Viewport =

    type Props =
        { Width: float32
          Height: float32
          /// The height of what is scrolled.
          Total: float32
          Scroll: float32
          /// What a notch of the wheel scrolls, and a step past an edge.
          Step: float32
          OnScroll: float32 -> unit
          /// A press on the content; true when a drag from it selects.
          OnPress: Vec2 -> float32 -> bool
          OnDrag: Vec2 -> float32 -> unit }

    /// The width that the bar takes from the content.
    [<Literal>]
    let BarWidth = 12.0f

    let clamp (height: float32) (total: float32) (scroll: float32) : float32 = Scalar.clamp 0.0f (max 0.0f (total - height)) scroll

    /// `content` draws what is seen at a scroll (it is given the scroll held inside the content).
    let view (ui: Ui<'m>) (id: string) (p: Props) (content: float32 -> Scene) : Scene =
        let th = ui.Theme
        let maxScroll = max 0.0f (p.Total - p.Height)
        let scroll = clamp p.Height p.Total p.Scroll
        let thumbH = if maxScroll > 0.0f then max 24.0f (p.Height * p.Height / p.Total) else 0.0f
        let thumbY (s: float32) = (p.Height - thumbH) * (s / maxScroll)
        let bar =
            if maxScroll > 0.0f then
                rectangle { bounds (p.Width - 8.0f) (thumbY scroll) 6.0f thumbH; radius 3.0f; fill (Color.withAlpha 0.55f th.TextMuted) }
            else Empty
        // the handler of the press keeps the pointer until the release: what it scrolls while it drags is its own
        let at = ref scroll
        let selecting = ref false
        let grabbed : float32 voption ref = ref ValueNone
        let scrollTo (v: float32) =
            at.Value <- clamp p.Height p.Total v
            p.OnScroll at.Value
        let reactive =
            Reactive(
                (fun e ->
                    match e with
                    | PointerDown(pt, 0) ->
                        ui.Send(ui.Lift(UiMsg.Press id))
                        ui.Send(ui.Lift(UiMsg.Focus id))
                        if maxScroll > 0.0f && pt.X >= p.Width - BarWidth then
                            let y = thumbY at.Value
                            let onThumb = pt.Y >= y && pt.Y <= y + thumbH
                            grabbed.Value <- ValueSome(if onThumb then pt.Y - y else thumbH * 0.5f)
                            if not onThumb then scrollTo ((pt.Y - thumbH * 0.5f) / (p.Height - thumbH) * maxScroll)
                        else selecting.Value <- p.OnPress pt at.Value
                        true
                    | PointerMove pt ->
                        match grabbed.Value with
                        | ValueSome grab -> scrollTo ((pt.Y - grab) / (p.Height - thumbH) * maxScroll); true
                        | ValueNone when selecting.Value ->
                            if pt.Y < 0.0f then scrollTo (at.Value - p.Step)
                            elif pt.Y > p.Height then scrollTo (at.Value + p.Step)
                            p.OnDrag pt at.Value
                            true
                        | ValueNone -> false
                    | PointerUp _ ->
                        selecting.Value <- false
                        grabbed.Value <- ValueNone
                        ui.Send(ui.Lift UiMsg.Release)
                        true
                    | Scroll d -> scrollTo (at.Value - d.Y * p.Step * 3.0f); true
                    | _ -> false),
                Group [ content scroll
                        Cursor(CursorKind.Default, bar)
                        Ui.focusRing ui id p.Width p.Height 2.0f ])
        reactive
