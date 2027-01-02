namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Graphics.Plot

/// The colours of a chart, taken from the theme of the page, so that a page has one look whichever library draws a part of it.
module ChartTheme =

    let private amber : Color = hex 0xF59E0B

    /// The series take the indicator colour first, then green, amber, violet, pink and cyan; the tones (up, down) are the theme's success and danger.
    let ofTheme (th: Theme) : FSharp.Graphics.Charts.Theme =
        { Font = th.Font; Background = th.Background; Plot = th.Surface; Grid = Color.withAlpha 0.16f th.TextMuted; Axis = th.Border
          Text = th.Text; Muted = th.TextMuted
          Palette = [| th.Indicator; th.Success; amber; hex 0xA78BFA; hex 0xEC4899; hex 0x06B6D4 |]
          Up = th.Success; Down = th.Danger; Tip = th.SurfaceRaised; TextPx = th.FontSize - 2.0f }

/// A chart or any other figure as a part of a page.  It keeps nothing of its own: what is switched off, what is selected and where the pointer is are the application's, as for every widget.
module Chart =

    /// The figure laid out for a box of `w` by `h`, and its scene with the pointer's card.  `text` measures the labels of the axes.
    let private laid (text: ITextEngine) (colors: FSharp.Graphics.Charts.Theme) (hidden: string list) (selected: string list) (pointer: Vec2 option) (figure: Figure) (w: float32) (h: float32) =
        let plan = figure.Layout { View.make w h colors with Text = text; Hidden = List.toArray hidden; Selected = List.toArray selected }
        plan, Plot.scene plan plan.Target pointer

    let private chart text colors hidden pointer onPointer onToggle (spec: Spec) w h : Scene =
        let plan, scene = laid text colors hidden [] pointer (Figure.ofSpec spec) w h
        Plot.interactive plan onPointer onToggle scene

    let private marked text colors hidden selected pointer onPointer onToggle onSelect figure w h : Scene =
        let plan, scene = laid text colors hidden selected pointer figure w h
        scene |> Plot.selecting plan (fun () -> plan.Target) onSelect |> Plot.interactive plan onPointer onToggle

    /// The chart of `spec` in a box of `w` by `h`, its labels measured by the page's text engine (which also sets them), in the colours given.  `hidden` are the names of the series that are
    /// switched off; the pointer is where it is over the chart (local to it: keep it in the model, and it lights what is under it and shows its card); `onPointer` hears it move and leave,
    /// `onToggle` the name of a legend item that was pressed.
    let viewIn (ui: Ui<'m>) (colors: FSharp.Graphics.Charts.Theme) (hidden: string list) (pointer: Vec2 option) (onPointer: Vec2 option -> unit) (onToggle: string -> unit) (spec: Spec) (w: float32) (h: float32) : Scene =
        chart ui.Text colors hidden pointer onPointer onToggle spec w h

    /// `viewIn` in the colours of the page's theme (a chart on a panel wants another ground: give `viewIn` the colours).
    let view (ui: Ui<'m>) (hidden: string list) (pointer: Vec2 option) (onPointer: Vec2 option -> unit) (onToggle: string -> unit) (spec: Spec) (w: float32) (h: float32) : Scene =
        viewIn ui (ChartTheme.ofTheme ui.Theme) hidden pointer onPointer onToggle spec w h

    /// A figure (of Plot, or of FSharp.Graphics.Figures: networks, flows, hierarchies, maps) as `viewIn` draws a chart, with its marks to be pressed: `onSelect` hears the names of the data a mark
    /// is about, and the marks of `selected` stay lit.
    let figureIn (ui: Ui<'m>) (colors: FSharp.Graphics.Charts.Theme) (hidden: string list) (selected: string list) (pointer: Vec2 option) (onPointer: Vec2 option -> unit) (onToggle: string -> unit) (onSelect: string[] -> unit) (figure: Figure) (w: float32) (h: float32) : Scene =
        marked ui.Text colors hidden selected pointer onPointer onToggle onSelect figure w h

    /// `viewIn` and `figureIn` without the page: the labels are measured by an estimate.  Kept for the applications that name them; a new caller has the `Ui` and uses the others.
    let viewWith (colors: FSharp.Graphics.Charts.Theme) (hidden: string list) (pointer: Vec2 option) (onPointer: Vec2 option -> unit) (onToggle: string -> unit) (spec: Spec) (w: float32) (h: float32) : Scene =
        chart FSharp.Graphics.Charts.Axis.estimate colors hidden pointer onPointer onToggle spec w h

    let figureWith (colors: FSharp.Graphics.Charts.Theme) (hidden: string list) (selected: string list) (pointer: Vec2 option) (onPointer: Vec2 option -> unit) (onToggle: string -> unit) (onSelect: string[] -> unit) (figure: Figure) (w: float32) (h: float32) : Scene =
        marked FSharp.Graphics.Charts.Axis.estimate colors hidden selected pointer onPointer onToggle onSelect figure w h
