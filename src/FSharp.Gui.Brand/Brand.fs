namespace FSharp.Gui

open FSharp.Math
open FSharp.Wasm.Design
open FSharp.Graphics.Scene

/// The look of the platform on a canvas: the themes of the widgets from the roles of `FSharp.Wasm.Design`, so that an application, the site and an email show one set of colours.
module Brand =
    let private color (c: FSharp.Wasm.Ui.Color) : Color =
        match FSharp.Wasm.Ui.Color.toRgb c with
        | Some(r, g, b) -> Color.rgb (uint8 r) (uint8 g) (uint8 b)
        | None -> Color.Black

    let private theme (over: Theme) (t: Tokens) (ground: FSharp.Wasm.Ui.Color) (panel: FSharp.Wasm.Ui.Color) (danger: FSharp.Wasm.Ui.Color) : Theme =
        { over with
            Background = color ground; Surface = color panel; SurfaceRaised = color t.Raised; Border = color t.Line
            Text = color t.Text; TextMuted = color t.Muted
            Accent = color t.Primary; AccentHover = color t.PrimaryHover; AccentPressed = color t.PrimaryPressed; OnAccent = color t.OnPrimary
            Danger = color danger; Success = color t.Success
            Control = color t.Control; Focus = color t.Focus; Indicator = color t.Accent }

    /// White panels on the lightest ink.
    let light : Theme = theme Theme.light Tokens.light Tokens.light.Surface Tokens.light.Page Tokens.light.Danger

    /// The panels a step lighter than the page.  The fill of a dangerous button is darker than the red of a message: white has to be read on it.
    let dark : Theme = theme Theme.dark Tokens.dark Tokens.dark.Page Tokens.dark.Surface (Palette.colour Palette.danger 600)

/// The motion of the platform: the durations and curves of `FSharp.Wasm.Design` as transitions of the scene, for what opens, closes or changes (`Ease` of the scene graph).
module Tempo =
    /// `cubic-bezier(x1, y1, x2, y2)`, as the tokens say it to CSS.
    let private curve (css: string) : Easing =
        let from = css.IndexOf "(" + 1
        match css.Substring(from, css.Length - from - 1).Split(',') |> Array.map (fun s -> float32 (s.Trim())) with
        | [| x1; y1; x2; y2 |] -> CubicBezier(Vec2.create x1 y1, Vec2.create x2 y2)
        | _ -> Linear

    let private transition (name: string) (easing: string) : Transition =
        let _, ms = FSharp.Wasm.Design.Scale.duration |> List.find (fun (n, _) -> n = name)
        { Transition.linear ms with Easing = curve easing }

    /// Feedback: a press.
    let fast = transition "fast" FSharp.Wasm.Design.Scale.easeOut
    /// A change of state: a branch that unfolds.
    let change = transition "base" FSharp.Wasm.Design.Scale.easeOut
    /// Something that comes in: a sheet, a drawer.
    let enter = transition "slow" FSharp.Wasm.Design.Scale.easeOut
    /// Something that leaves: quicker than it came.
    let leave = transition "base" FSharp.Wasm.Design.Scale.easeIn

    /// For a person who asked for less motion the change is there at once.
    let respecting (reducedMotion: bool) (t: Transition) : Transition =
        if reducedMotion then { t with DurationMs = 0.0f; DelayMs = 0.0f } else t
