namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl

/// A person as a disc with their initials, on a colour that follows the name: the same person has the same colour wherever they appear.
module Avatar =

    /// The first letter of the first and of the last word.
    let initials (name: string) : string =
        match name.Split(' ') |> Array.filter (fun w -> w <> "") with
        | [||] -> "?"
        | [| one |] -> one.Substring(0, 1).ToUpperInvariant()
        | words -> (words.[0].Substring(0, 1) + words.[words.Length - 1].Substring(0, 1)).ToUpperInvariant()

    // white text is at least 4.5 : 1 on each
    let private colors = [| hex 0x1D4ED8; hex 0x6D28D9; hex 0xBE185D; hex 0x0F766E; hex 0x9A3412; hex 0x3F6212 |]

    let color (name: string) : Color =
        let mutable sum = 0
        for c in name do sum <- (sum * 31 + int c) % 65521
        colors.[sum % colors.Length]

    let view (ui: Ui<'m>) (side: float32) (name: string) : Scene =
        let px = side * 0.4f
        let text = initials name
        Semantic(Semantics.create "" SemanticRoles.staticText name,
                 Group [ circle { at (side * 0.5f) (side * 0.5f); radius (side * 0.5f); fill (color name) }
                         Scene.translate ((side - Ui.textWidth ui px text) * 0.5f) ((side - px * 1.2f) * 0.5f) (Text(text, Ui.textStyle ui px Color.White)) ])

/// A key figure of a dashboard: what it is, the value, a line under it, and optionally a trend or how far along something is.  A tile that leads somewhere is a button.
module Stat =

    type Props =
        { Label: string
          Value: string
          Caption: string
          /// colours the caption's dot: good, needs attention
          Tone: Shell.Tone
          /// the last values, oldest first: drawn as a line beside the value (two or more)
          Trend: float32 list
          /// 0 to 1: a bar at the foot
          Meter: float32 voption
          OnClick: (unit -> unit) option }

    let make (label: string) (value: string) : Props =
        { Label = label; Value = value; Caption = ""; Tone = Shell.Neutral; Trend = []; Meter = ValueNone; OnClick = None }

    let height : float32 = 118.0f

    /// The line through the values, scaled into a box of `w` x `h`.
    let private spark (color: Color) (w: float32) (h: float32) (values: float32 list) : Scene =
        match values with
        | [] | [ _ ] -> Empty
        | _ ->
            let low, high = List.min values, List.max values
            let span = if high > low then high - low else 1.0f
            let step = w / float32 (values.Length - 1)
            let points = values |> List.mapi (fun i v -> Vec2.create (float32 i * step) (h - (v - low) / span * h))
            let last = List.last points
            Group [ Group (points |> List.pairwise |> List.map (fun (a, b) -> Shape(Path(LineSdf(a, b, 2.0f), Solid color, None, None))))
                    circle { at last.X last.Y; radius 3.5f; fill color } ]

    let view (ui: Ui<'m>) (id: string) (width: float32) (p: Props) : Scene =
        let th = ui.Theme
        let inner = width - 32.0f
        let small = th.FontSize - 2.0f
        let big = th.FontSize + 14.0f
        let hot = p.OnClick.IsSome && Ui.isHover ui id
        let trendWidth = if p.Trend.Length > 1 then min 84.0f (inner * 0.36f) else 0.0f
        let body =
            Group [
                rectangle { bounds 0.0f 0.0f width height; radius 14.0f; fill (if hot then th.SurfaceRaised else th.Surface); stroke (if hot then th.Control else th.Border) 1.0f; shadow 0 6 18 (rgba 0 0 0 60) }
                Scene.translate 16.0f 14.0f (Text(Ui.ellipsis ui small inner p.Label, Ui.textStyle ui small th.TextMuted))
                Scene.translate 16.0f 36.0f (Text(Ui.ellipsis ui big (inner - trendWidth - 8.0f) p.Value, Ui.textStyle ui big th.Text))
                (if trendWidth > 0.0f then Scene.translate (width - 20.0f - trendWidth) 40.0f (spark th.Indicator trendWidth 26.0f p.Trend) else Empty)
                (if p.Caption = "" then Empty
                 else
                    let dot = p.Tone <> Shell.Neutral
                    let x = if dot then 30.0f else 16.0f
                    Group [ (if dot then circle { at 20.0f 89.0f; radius 4.0f; fill (Shell.toneAccent th p.Tone) } else Empty)
                            Scene.translate x 82.0f (Text(Ui.ellipsis ui small (width - x - 16.0f) p.Caption, Ui.textStyle ui small th.TextMuted)) ])
                (match p.Meter with
                 | ValueSome v ->
                    let v = Scalar.clamp 0.0f 1.0f v
                    let tone = if p.Tone = Shell.Neutral then th.Indicator else Shell.toneAccent th p.Tone
                    Group [ rectangle { bounds 16.0f 104.0f inner 5.0f; radius 2.5f; fill th.SurfaceRaised }
                            (if v > 0.0f then rectangle { bounds 16.0f 104.0f (max 5.0f (inner * v)) 5.0f; radius 2.5f; fill tone } else Empty) ]
                 | ValueNone -> Empty)
                Ui.focusRing ui id width height 14.0f ]
        let name = p.Label + ": " + p.Value + (if p.Caption = "" then "" else ", " + p.Caption)
        match p.OnClick with
        | None -> Semantic(Semantics.create id SemanticRoles.staticText name, body)
        | Some go ->
            Ui.semantic ui id Role.Button name (fun s -> s) (fun a -> match a with SemanticAction.Activate -> go () | _ -> ()) (Ui.interactive ui id go body)
