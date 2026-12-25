namespace FSharp.Gui

open FSharp.Math
open FSharp.Wasm.Design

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
