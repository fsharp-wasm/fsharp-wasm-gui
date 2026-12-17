namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl

/// The boxes of a terminal UI (the `Block` of Amano.Tui), drawn by the scene graph: seven kinds of line, a title and a footer that sit in the line and cut it, and the room the content
/// needs.  The kind says what a box is for: a plain one holds a group of values, a heavy one the alarm that is waiting, a dashed one a plan that is not yet released, corner brackets the object
/// under the cursor, a double line the page that is the operator's to act on.
module Box =
    type Style =
        /// One hairline, square corners.
        | Plain
        /// One hairline, round corners.
        | Rounded
        /// Two hairlines, a few pixels apart.
        | Double
        /// A thick line.
        | Heavy
        /// Short strokes with gaps (a stroke of the scene has no dash, so the strokes are rectangles).
        | Dashed
        /// The four corners only, an L at each.
        | Brackets
        /// Square corners cut at 45 degrees, the line of a nameplate.
        | Notched

    /// Where a title or a footer sits on its line.
    type Align =
        | Start
        | Middle
        | End

    type Props =
        { Style: Style
          /// Written in the top line, which it cuts; none when empty.
          Title: string
          TitleAlign: Align
          /// Written in the bottom line; none when empty.
          Footer: string
          FooterAlign: Align
          /// Between the line and the content.
          Padding: float32
          /// The colour of the line: the theme's `Control` (3 : 1 against its surfaces) when none.
          Line: Color voption
          /// The colour inside: the theme's `Surface` when none.
          Fill: Color voption
          /// The colour of what lies behind the box.  The half of a title that is outside the line is on it: the theme's `Background` when none.
          Behind: Color voption }

    let make (style: Style) : Props =
        { Style = style; Title = ""; TitleAlign = Start; Footer = ""; FooterAlign = End; Padding = 12.0f
          Line = ValueNone; Fill = ValueNone; Behind = ValueNone }

    let titled (title: string) (p: Props) : Props = { p with Title = title }
    let footed (footer: string) (p: Props) : Props = { p with Footer = footer }

    let private thickness (s: Style) : float32 =
        match s with
        | Heavy -> 3.0f
        | Brackets -> 2.0f
        | Dashed -> 1.5f
        | _ -> 1.0f

    /// The radius of a rounded corner, the cut of a notched one.
    let private corner (s: Style) : float32 =
        match s with
        | Rounded -> 10.0f
        | Notched -> 8.0f
        | _ -> 0.0f

    /// The gap between the two lines of a double box.
    let private doubleGap : float32 = 4.0f

    let private bar (x: float32) (y: float32) (w: float32) (h: float32) (c: Color) : Scene =
        rectangle { bounds x y w h; fill c }

    /// The line of width `t` along the inside of `r`.
    let private outline (r: Rect) (round: float32) (t: float32) (c: Color) : Scene =
        rectangle { bounds (r.X + t * 0.5f) (r.Y + t * 0.5f) (r.W - t) (r.H - t); radius (max 0.0f (round - t * 0.5f)); stroke c t }

    /// Dashes along a line of this length: whole dashes, the rest shared among the gaps, so that both ends are a dash.
    let private dashes (length: float32) : (float32 * float32) list =
        let dash, gap = 6.0f, 4.0f
        let n = max 1 (int ((length + gap) / (dash + gap)))
        let g = if n = 1 then 0.0f else (length - float32 n * dash) / float32 (n - 1)
        List.init n (fun i -> float32 i * (dash + g), min dash length)

    let private dashedOutline (r: Rect) (t: float32) (c: Color) : Scene =
        let across (y: float32) = dashes r.W |> List.map (fun (x, l) -> bar (r.X + x) y l t c)
        let down (x: float32) = dashes r.H |> List.map (fun (y, l) -> bar x (r.Y + y) t l c)
        Group (across r.Y @ across (r.Y + r.H - t) @ down r.X @ down (r.X + r.W - t))

    /// An L at each corner; (px, py) is the corner and (dx, dy) the way into the box.
    let private brackets (r: Rect) (t: float32) (c: Color) : Scene =
        let a = min 16.0f (min r.W r.H * 0.4f)
        let arm (px: float32) (py: float32) (dx: float32) (dy: float32) : Scene =
            Group [ bar (if dx > 0.0f then px else px - a) (if dy > 0.0f then py else py - t) a t c
                    bar (if dx > 0.0f then px else px - t) (if dy > 0.0f then py else py - a) t a c ]
        Group [ arm r.X r.Y 1.0f 1.0f; arm (r.X + r.W) r.Y -1.0f 1.0f; arm r.X (r.Y + r.H) 1.0f -1.0f; arm (r.X + r.W) (r.Y + r.H) -1.0f -1.0f ]

    /// The eight corners of `r` with its corners cut by `c`.
    let private notch (r: Rect) (c: float32) : Vec2 list =
        let x0, y0, x1, y1 = r.X, r.Y, r.X + r.W, r.Y + r.H
        [ x0 + c, y0; x1 - c, y0; x1, y0 + c; x1, y1 - c; x1 - c, y1; x0 + c, y1; x0, y1 - c; x0, y0 + c ]
        |> List.map (fun (x, y) -> Vec2.create x y)

    /// The fill and the line of a box whose edge is `r`.
    let private shape (s: Style) (r: Rect) (line: Color) (inside: Color) : Scene =
        let t = thickness s
        let panel = rectangle { bounds r.X r.Y r.W r.H; radius (corner s); fill inside }
        match s with
        | Plain | Rounded | Heavy -> Group [ panel; outline r (corner s) t line ]
        | Double ->
            let inner = Rect.create (r.X + doubleGap + t) (r.Y + doubleGap + t) (r.W - 2.0f * (doubleGap + t)) (r.H - 2.0f * (doubleGap + t))
            Group [ panel; outline r 0.0f t line; outline inner 0.0f t line ]
        | Dashed -> Group [ panel; dashedOutline r t line ]
        | Brackets -> Group [ panel; brackets r t line ]
        | Notched ->
            // the line is the cut polygon in the colour of the line with the same polygon, a little smaller, in the colour of the fill on it: the legs of a 45 degree cut shrink by 2 - sqrt 2 times the line
            let c = corner s
            let inner = Rect.create (r.X + t) (r.Y + t) (r.W - 2.0f * t) (r.H - 2.0f * t)
            Group [ polygon (notch r c) (Solid line); polygon (notch inner (max 0.0f (c - 0.586f * t))) (Solid inside) ]

    /// Room taken by the title and the footer above and below the line (half of their height each), and the offset of the content from the edge.
    let private metrics (th: Theme) (p: Props) : struct (float32 * float32 * float32 * float32) =
        let lh = (th.FontSize - 1.0f) * 1.2f
        let above = if p.Title = "" then 0.0f else lh * 0.5f
        let below = if p.Footer = "" then 0.0f else lh * 0.5f
        let t = thickness p.Style
        let offset = t + p.Padding + (if p.Style = Double then doubleGap + t else 0.0f)
        struct (lh, above, below, offset)

    /// Where the content goes, for a box of this size.
    let contentArea (ui: Ui<'m>) (p: Props) (width: float32) (height: float32) : Rect =
        let struct (_, above, below, offset) = metrics ui.Theme p
        Rect.create offset (above + offset) (max 0.0f (width - 2.0f * offset)) (max 0.0f (height - above - below - 2.0f * offset))

    /// A box of this size, with the content at the top left of its area.
    let viewSized (ui: Ui<'m>) (p: Props) (width: float32) (height: float32) (content: Scene) : Scene =
        let th = ui.Theme
        let line = defaultValueArg p.Line th.Control
        let inside = defaultValueArg p.Fill th.Surface
        let behind = defaultValueArg p.Behind th.Background
        let px = th.FontSize - 1.0f
        let struct (lh, above, below, _) = metrics th p
        let edge = Rect.create 0.0f above width (max 0.0f (height - above - below))
        let area = contentArea ui p width height
        // a title or a footer is written over the line with a patch behind it: the half outside the line is on the colour behind the box, the half inside on the colour of the fill
        let cut (text: string) (align: Align) (y0: float32) (outsideFirst: bool) : Scene =
            if text = "" then Empty
            else
                let tw = Ui.textWidth ui px text
                let reach = 14.0f + corner p.Style
                let x =
                    match align with
                    | Start -> reach
                    | Middle -> (width - tw) * 0.5f
                    | End -> width - reach - tw
                let first, second = if outsideFirst then behind, inside else inside, behind
                Group [ bar (x - 6.0f) y0 (tw + 12.0f) (lh * 0.5f) first
                        bar (x - 6.0f) (y0 + lh * 0.5f) (tw + 12.0f) (lh * 0.5f) second
                        shift x y0 (Text(text, Ui.textStyle ui px th.Text)) ]
        let body =
            Group [ shape p.Style edge line inside
                    shift area.X area.Y content
                    cut p.Title p.TitleAlign 0.0f true
                    cut p.Footer p.FooterAlign (height - lh) false ]
        if p.Title = "" then body else Semantic(Semantics.create "" Role.Region p.Title, body)

    /// A box that hugs its content.
    let view (ui: Ui<'m>) (p: Props) (content: Scene) : Scene =
        let inner, size = Ui.normalize ui content
        let struct (_, above, below, offset) = metrics ui.Theme p
        viewSized ui p (size.X + 2.0f * offset) (size.Y + above + below + 2.0f * offset) inner
