namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Wasm.Edit
open FSharp.Wasm.Info

/// The rendered document: scrolled, selected and marked like the source, because every character of it knows where it stands there.  Only the rows that are seen are drawn.
module DocumentView =

    type Props =
        { Page: DocumentPage
          Document: Element
          Source: string[]
          Width: float32
          Height: float32
          Scroll: float32
          Size: float32
          Marks: TextMark list
          /// The selection of the source, in order; empty when both ends are the same.
          Selection: Pos * Pos
          OnScroll: float32 -> unit
          /// A press (`false`) or a drag or Shift+press (`true`), as a place of the source.
          OnPlace: Pos -> bool -> unit
          OnMark: string -> unit
          /// A press on the box of a task of that source line.
          OnTask: int -> unit
          /// A press on a link to a part of this document (`#name`, see `Names`).
          OnLink: string -> unit }

    let make (page: DocumentPage) (document: Element) (source: string[]) : Props =
        { Page = page; Document = document; Source = source; Width = 400.0f; Height = 300.0f; Scroll = 0.0f; Size = 14.0f; Marks = []; Selection = (Pos.zero, Pos.zero)
          OnScroll = ignore; OnPlace = (fun _ _ -> ()); OnMark = ignore; OnTask = ignore; OnLink = ignore }

    [<Literal>]
    let private Pad = 14.0f

    let private inkColor (th: Theme) (ink: Ink) : Color =
        match ink with
        | Ink.Body | Ink.Strong | Ink.Code -> th.Text
        | Ink.Muted -> th.TextMuted
        | Ink.Link -> th.Focus

    let private checkBox (th: Theme) (r: Rect) (on: bool) : Scene =
        Group [ rectangle { bounds r.X r.Y r.W r.H; radius 3.0f; fill (if on then th.Accent else Color.Transparent); stroke th.Control 1.5f }
                if on then
                    Group [ rectangle { bounds (r.X + 3.0f) (r.Y + 6.0f) 8.0f 2.0f; fill th.OnAccent }
                            rectangle { bounds (r.X + 6.0f) (r.Y + 3.0f) 2.0f 8.0f; fill th.OnAccent } ]
                else Empty ]

    /// A box with the primitive of its form.  Its colours are those its author gave; on a dark ground a fill is thinned, so that the light text on it is still read.
    let private figure (th: Theme) (form: Flow.Form) (r: Rect) (paint: Flow.Paint) : Scene =
        let dark = int th.Text.R + int th.Text.G + int th.Text.B > 384
        let color (ink: Flow.Ink) =
            match ink with
            | Flow.Ink.Rgb c -> Color.hex (uint32 c)
            | _ -> th.Border
        let fill =
            match paint.Fill with
            | ValueSome ink -> Solid(if dark then Color.withAlpha 0.22f (color ink) else color ink)
            | ValueNone -> Solid Color.Transparent
        let line = match paint.Stroke with ValueSome ink -> Some(Stroke.create (Solid(color ink)) (float32 paint.Width)) | ValueNone -> None
        let centre = Vec2.create (r.X + r.W * 0.5f) (r.Y + r.H * 0.5f)
        Scene.Shape(
            match form with
            | Flow.Form.Rectangle radius -> Shapes.rectFull(r, CornerRadius.all (float32 radius), fill, line, None)
            | Flow.Form.Ellipse -> PrimitiveShape.Ellipse { Center = centre; RadiusX = r.W * 0.5f; RadiusY = r.H * 0.5f; Fill = fill; Stroke = line; Shadow = None }
            | Flow.Form.Diamond ->
                let corners = [| Vec2.create centre.X r.Y; Vec2.create (r.X + r.W) centre.Y; Vec2.create centre.X (r.Y + r.H); Vec2.create r.X centre.Y |]
                PrimitiveShape.Path(PolygonSdf corners, fill, line, None))

    let view (ui: Ui<'m>) (id: string) (name: string) (p: Props) : Scene =
        let th = ui.Theme
        let page = p.Page
        let inner = max 80.0f (p.Width - Pad * 2.0f - Viewport.BarWidth)
        page.Arrange(p.Document, p.Source, inner, p.Size)
        let total = page.Height + Pad * 2.0f
        let selFrom, selTo = p.Selection
        let content (scroll: float32) : Scene =
            let top = scroll - Pad
            let bottom = top + p.Height
            let seen (r: Rect) = r.Y + r.H >= top && r.Y <= bottom
            let under = ResizeArray<Scene>()
            let over = ResizeArray<Scene>()
            let box (r: Rect) (c: Color) = rectangle { bounds r.X r.Y r.W r.H; radius 4.0f; fill c }
            for d in page.Decorations do
                match d with
                | Panel r when seen r -> under.Add(box r th.Surface)
                | Bar r when seen r -> under.Add(box r th.Control)
                | Stroke r when seen r -> under.Add(box r th.Border)
                | CheckMark(r, on, _) when seen r -> over.Add(checkBox th r on)
                | Figure(form, r, paint) when seen r -> under.Add(figure th form r paint)
                | Arrow(way, _) when seen (Rect.boundsOf (List.ofArray way)) -> under.Add(FSharp.Graphics.Diagrams.Diagram.arrow th.TextMuted 1.2f way)
                | Picture(r, source, line, col) when seen r ->
                    over.Add(Scene.Image(Pictures.id source, r, 1.0f))
                    // a mark or the selection that holds the picture frames it
                    let at = { Line = line; Col = col }
                    let holds (a: Pos) (z: Pos) = not (Pos.before at a) && Pos.before at z
                    let frame =
                        p.Marks |> List.tryPick (fun m -> if holds m.From m.To then Some m.Color else None)
                        |> Option.orElse (if holds selFrom selTo then Some th.Focus else None)
                    match frame with
                    | Some c when line >= 0 -> over.Add(rectangle { bounds (r.X - 2.0f) (r.Y - 2.0f) (r.W + 4.0f) (r.H + 4.0f); radius 4.0f; fill Color.Transparent; stroke c 2.0f })
                    | _ -> ()
                | _ -> ()
            let all = page.Fragments
            let mutable i = page.From top
            while i < all.Length && all.[i].Y <= bottom do
                let f = all.[i]
                i <- i + 1
                if f.Y + f.H >= top then
                    let tint (a: Pos) (z: Pos) (c: Color) =
                        match page.Extent(f, a, z) with
                        | ValueSome(x0, x1) -> under.Add(rectangle { bounds x0 f.Y (x1 - x0) f.H; fill c })
                        | ValueNone -> ()
                    if f.Line >= 0 then
                        for m in p.Marks do
                            tint m.From m.To (Color.withAlpha (if m.Strong then 0.40f else 0.18f) m.Color)
                        if selFrom <> selTo then tint selFrom selTo (Color.withAlpha 0.35f th.Focus)
                    let w = (page.Offsets f).[f.Text.Length]
                    let color = inkColor th f.Ink
                    let style = { Ui.textStyle ui f.Size color with FontId = f.Font }
                    over.Add(Scene.translate f.X (f.Y + (f.H - f.Size * 1.2f) * 0.5f) (Text(f.Text, style)))
                    if f.Underline then over.Add(rectangle { bounds f.X (f.Y + f.H - 3.0f) w 1.0f; fill color })
                    if f.Strike then over.Add(rectangle { bounds f.X (f.Y + f.H * 0.5f) w 1.0f; fill color })
            Cursor(CursorKind.Text,
                   Group [ rectangle { bounds 0.0f 0.0f p.Width p.Height; fill th.Background }
                           Clip(Rect.create 0.0f 0.0f p.Width p.Height, Scene.translate Pad (Pad - scroll) (Group [ Group(List.ofSeq under); Group(List.ofSeq over) ])) ])
        let placeAt (pt: Vec2) (scroll: float32) = page.PosAt(pt.X - Pad, pt.Y - Pad + scroll)
        // a press on a task box ticks it; on a marked passage it also opens the mark
        let press (pt: Vec2) (scroll: float32) : bool =
            let at = Vec2.create (pt.X - Pad) (pt.Y - Pad + scroll)
            let task =
                page.Decorations
                |> Seq.tryPick (fun d -> match d with CheckMark(r, _, line) when Rect.contains at r -> Some line | _ -> None)
            match task with
            | Some line -> p.OnTask line; false
            | None ->
                let link = if ui.State.Shift then "" else page.LinkAt(at.X, at.Y)
                if link.StartsWith "#" then
                    p.OnLink link
                    false
                else
                match placeAt pt scroll with
                | Some pos ->
                    p.OnPlace pos ui.State.Shift
                    match p.Marks |> List.tryFind (fun m -> not (Pos.before pos m.From) && Pos.before pos m.To) with
                    | Some m -> p.OnMark m.Id
                    | None -> ()
                    true
                | None -> false
        let scrolled =
            Viewport.view ui id
                { Width = p.Width; Height = p.Height; Total = total; Scroll = p.Scroll; Step = page.RowHeight; OnScroll = p.OnScroll
                  OnPress = press; OnDrag = (fun pt scroll -> match placeAt pt scroll with Some pos -> p.OnPlace pos true | None -> ()) }
                content
        let off = Viewport.clamp p.Height total p.Scroll
        let act (a: SemanticAction) =
            match a with
            | SemanticAction.Increment -> p.OnScroll (Viewport.clamp p.Height total (off + page.RowHeight))
            | SemanticAction.Decrement -> p.OnScroll (Viewport.clamp p.Height total (off - page.RowHeight))
            | SemanticAction.First -> p.OnScroll 0.0f
            | SemanticAction.Last -> p.OnScroll (Viewport.clamp p.Height total total)
            | _ -> ()
        Ui.semantic ui id Role.Region name (fun s -> { s with Now = off; Min = 0.0f; Max = max 0.0f (total - p.Height) }) act scrolled
