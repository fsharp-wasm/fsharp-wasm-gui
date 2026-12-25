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

/// A chart as a part of a page.
module Chart =

    /// The chart of `spec` in a box of `w` by `h`, in the colours of the page's theme.  `hidden` are the names of the series that are switched off; the pointer is where it is over the chart (local to it:
    /// keep it in the model, and it lights what is under it and shows its card); `onPointer` hears it move and leave, `onToggle` the name of a legend item that was pressed.
    let viewWith (colors: FSharp.Graphics.Charts.Theme) (hidden: string list) (pointer: Vec2 option) (onPointer: Vec2 option -> unit) (onToggle: string -> unit) (spec: Spec) (w: float32) (h: float32) : Scene =
        let plan = Plot.plan { View.make w h colors with Hidden = List.toArray hidden } spec
        Plot.interactive plan onPointer onToggle (Plot.scene plan plan.Target pointer)

    /// `viewWith` in the colours of the page's theme (a chart on a panel wants another ground: give `viewWith` the colours).
    let view (ui: Ui<'m>) (hidden: string list) (pointer: Vec2 option) (onPointer: Vec2 option -> unit) (onToggle: string -> unit) (spec: Spec) (w: float32) (h: float32) : Scene =
        viewWith (ChartTheme.ofTheme ui.Theme) hidden pointer onPointer onToggle spec w h
