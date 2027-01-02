namespace FSharp.Gui

open System
open System.Collections.Generic
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Wasm.Edit
open FSharp.Wasm.Graph
open FSharp.Wasm.Info

/// The layout of the scene's diagrams as the arrangement of a document's: `Flow.Host.Arrange` for a preview and for paper.
module DocumentDiagram =
    open FSharp.Graphics.Diagrams

    let arrange : Flow.Arrange =
        fun across sizes links ->
            let boxes = sizes |> Array.mapi (fun i (struct (w, h)) -> { Id = i; W = float32 w; H = float32 h })
            let spacing = { Layer = 36.0f; Box = 18.0f; Margin = 2.0f }
            let layout = Layered.layout (if across then LeftRight else TopDown) spacing boxes [| for struct (a, b) in links -> { From = a; To = b } |]
            let at = Array.zeroCreate<Flow.Point> sizes.Length
            for placed in layout.Boxes do
                at.[placed.Id] <- { X = float placed.Rect.X; Y = float placed.Rect.Y }
            // a link to itself and a second one between the same two boxes have no way of their own
            let ways = Dictionary<struct (int * int), Flow.Point[]>()
            for route in layout.Routes do
                ways.[struct (route.From, route.To)] <- route.Points |> Array.map (fun p -> ({ X = float p.X; Y = float p.Y } : Flow.Point))
            ValueSome
                { At = at
                  Ways =
                    links
                    |> Array.map (fun link ->
                        match ways.TryGetValue link with
                        | true, way ->
                            ways.Remove link |> ignore
                            way
                        | _ -> [||])
                  Width = float layout.Size.X
                  Height = float layout.Size.Y }

/// What colour a piece of a page has; the theme says which when it is drawn.
[<RequireQualifiedAccess>]
type Ink =
    | Body
    | Muted
    | Strong
    | Link
    | Code

/// Text of one face on a row of the page, and where it stands in the source: it starts at `Col` of line `Line` (-1: it is no text of the source, a bullet or a number).
[<Struct>]
type Fragment =
    { X: float32
      Y: float32
      H: float32
      Text: string
      Font: FontId
      Size: float32
      Ink: Ink
      Strike: bool
      Underline: bool
      /// Where a press leads, "" for text that is no link.
      Link: string
      Line: int
      Col: int }

/// What a page draws that is no text.
type Decoration =
    /// Behind a code block or the front matter.
    | Panel of Rect
    /// The bar of a quote.
    | Bar of Rect
    /// A rule, the line under a heading or a row of a table.
    | Stroke of Rect
    /// A task box, and the source line that holds it.
    | CheckMark of Rect * checked': bool * line: int
    /// A picture that is there, and where its description begins in the source.
    | Picture of Rect * source: string * line: int * col: int
    /// The outline of a box: its form, where it is and what it is painted with.
    | Figure of Flow.Form * Rect * Flow.Paint
    /// A link of a diagram: its way, the head at the last point.
    | Arrow of Vec2[] * Flow.Ink

/// A top-level block as it was set, from its own top and its first source line.
type private Laid = { Fragments: Fragment[]; Decorations: Decoration[]; Height: float32 }

/// A document of the information graph (`Element`: Markdown, or whatever else is read into elements) set at a width: fragments of text that know their place in the source, and decorations.  The
/// layout is `Flow` of the information graph, the one that paper is set by too; this keeps it for the screen: set once and drawn by the rows that are seen, a press on the page is a place in the
/// source, and a passage of the source is rectangles on the page.
///
/// Setting is kept block by block: after a change, only the blocks whose source reads differently are set again, and the others are moved to where they now stand.  A document without a source
/// (made in code, or read from a file that has no lines) is set whole.
///
/// A picture is set at its size, no wider than the row; until it is there (or when `pictures` does not fetch its address) its description stands in its place.
type DocumentPage(text: ITextEngine, ?pictures: IPictures) =
    let pictures = defaultArg pictures NoPictures.instance
    let mutable arrived = 0
    let metrics = TextMetrics text
    let fragments = ResizeArray<Fragment>()
    let decorations = ResizeArray<Decoration>()
    let mutable sorted : Fragment[] = [||]
    // the blocks of the document as set, by the source they were set from
    let mutable kept = Dictionary<string, Laid>()
    let mutable current : Element = Element.leaf Kind.Doc []
    let mutable source : string[] = [||]
    let mutable width = 0.0f
    let mutable size = 0.0f
    let mutable height = 0.0f

    let offsets (f: Fragment) : float32[] = metrics.Offsets(f.Text, f.Font, f.Size)

    let font (face: Flow.Face) = Face.make face.Bold face.Italic face.Mono

    /// What the layout cannot know itself: the widths of this screen's fonts, and the sizes of the pictures that are there.
    let host : Flow.Host =
        { // a chart is drawn live by the view, not as boxes of the page
          Draw = fun _ _ _ -> ValueNone
          Arrange = DocumentDiagram.arrange
          Advances = fun face px s -> metrics.Offsets(s, font face, float32 px) |> Array.map float
          Size =
            fun e ->
                match pictures.Size(Element.str "src" e) with
                | ValueSome(struct (w, h)) -> ValueSome(struct (float w, float h))
                | ValueNone -> ValueNone }

    let inkOf (ink: Flow.Ink) =
        match ink with
        | Flow.Ink.Muted -> Ink.Muted
        | Flow.Ink.Strong -> Ink.Strong
        | Flow.Ink.Link -> Ink.Link
        | Flow.Ink.Code -> Ink.Code
        | _ -> Ink.Body

    let rectOf (r: Flow.Rect) = Rect.create (float32 r.X) (float32 r.Y) (float32 r.W) (float32 r.H)

    let moveRect (dy: float32) (r: Rect) = Rect.create r.X (r.Y + dy) r.W r.H
    let move (dy: float32) (lines: int) (f: Fragment) = { f with Y = f.Y + dy; Line = (if f.Line < 0 then f.Line else f.Line + lines) }
    let moveDecoration (dy: float32) (lines: int) (d: Decoration) =
        match d with
        | Panel r -> Panel(moveRect dy r)
        | Bar r -> Bar(moveRect dy r)
        | Stroke r -> Stroke(moveRect dy r)
        | CheckMark(r, on, line) -> CheckMark(moveRect dy r, on, (if line < 0 then line else line + lines))
        | Picture(r, source, line, col) -> Picture(moveRect dy r, source, (if line < 0 then line else line + lines), col)
        | Figure(form, r, paint) -> Figure(form, moveRect dy r, paint)
        | Arrow(way, ink) -> Arrow(way |> Array.map (fun p -> Vec2.create p.X (p.Y + dy)), ink)

    /// Set one block at the top of the page, its lines relative to its first source line `from`.
    let lay (node: Element) (from: int) (first: bool) : Laid =
        let lineLength (line: int) = if line < source.Length then ValueSome source.[line].Length else ValueNone
        let block = Flow.block host (float size) lineLength (float width) first node
        let own = ResizeArray<Fragment>()
        let drawn = ResizeArray<Decoration>()
        for box in block.Boxes do
            match box with
            | Flow.Box.Run r ->
                own.Add
                    { X = float32 r.X; Y = float32 r.Y; H = float32 r.H; Text = r.Text; Font = font r.Face; Size = float32 r.Size; Ink = inkOf r.Ink; Strike = r.Strike
                      Underline = r.Link <> ""; Link = r.Link; Line = r.From.Line; Col = r.From.Col }
            | Flow.Fill(r, ink) ->
                drawn.Add(match ink with Flow.Ink.Panel -> Panel(rectOf r) | Flow.Ink.Bar -> Bar(rectOf r) | _ -> Stroke(rectOf r))
            | Flow.Object(r, e, at) when e.Kind = Kind.Image ->
                let r = rectOf r
                drawn.Add(Picture(r, Element.str "src" e, at.Line, at.Col))
                // an empty piece of text holds the place in the source, so that a press on the picture is a press on its description
                own.Add
                    { X = r.X; Y = r.Y; H = r.H; Text = ""; Font = FontId 0UL; Size = size; Ink = Ink.Muted; Strike = false; Underline = false; Link = Element.str "link" e; Line = at.Line; Col = at.Col }
            | Flow.Object(r, e, at) when e.Kind = Kind.Item -> drawn.Add(CheckMark(rectOf r, Element.flag "task" e, at.Line))
            // what has no drawing yet says what it is
            | Flow.Object(r, e, at) ->
                own.Add
                    { X = float32 r.X; Y = float32 r.Y; H = float32 r.H; Text = Element.str "alt" e; Font = font { Bold = false; Italic = true; Mono = false }; Size = size; Ink = Ink.Muted
                      Strike = false; Underline = false; Link = ""; Line = at.Line; Col = at.Col }
            | Flow.Figure(form, r, paint) -> drawn.Add(Figure(form, rectOf r, paint))
            | Flow.Arrow(way, ink) -> drawn.Add(Arrow(way |> Array.map (fun p -> Vec2.create (float32 p.X) (float32 p.Y)), ink))
            // paths are what a drawing is made of, and this host draws none
            | Flow.Shape _ -> ()
        // in reading order: blocks do not overlap, so the page is in order when each of them is
        { Fragments = own |> Seq.map (move 0.0f -from) |> Array.ofSeq |> Array.sortBy (fun f -> struct (f.Y, f.X))
          Decorations = drawn |> Seq.map (moveDecoration 0.0f -from) |> Array.ofSeq
          Height = float32 block.Height }

    /// What an embed shows is not in the lines of its block.
    let embeds (node: Element) = Element.fold (fun found e -> found || e.Kind = Kind.Embed) false node

    /// Set the blocks one under the other, each from what was kept when its source reads the same.
    let assemble (document: Element list) =
        let next = Dictionary<string, Laid>()
        let mutable at = 0.0f
        let mutable first = true
        for node in document do
            if not first then at <- at + float32 (Flow.gap (float size))
            let from, laid =
                match node.Origin with
                | ValueSome o when o.Last < source.Length && not (embeds node) ->
                    // the first block of a page has no space above a heading
                    let key = (if first then "^" else "") + String.Join("\n", Array.sub source o.Line (o.Last - o.Line + 1))
                    let laid =
                        match kept.TryGetValue key with
                        | true, found -> found
                        | _ ->
                            match next.TryGetValue key with
                            | true, found -> found
                            | _ -> lay node o.Line first
                    next.[key] <- laid
                    o.Line, laid
                | _ -> 0, lay node 0 first
            for f in laid.Fragments do fragments.Add(move at from f)
            for d in laid.Decorations do decorations.Add(moveDecoration at from d)
            at <- at + laid.Height
            first <- false
        kept <- next
        height <- at
        sorted <- fragments.ToArray()

    member _.Height = height
    member _.Fragments = sorted
    member _.Decorations = decorations
    member _.RowHeight : float32 = float32 (Flow.rowHeight (float size))

    /// Set the document at a width; the same document, width and size cost nothing.  `lines` is the source the elements were read from, empty when there is none.
    member _.Arrange(document: Element, lines: string[], w: float32, px: float32) =
        let now = pictures.Arrived
        if not (obj.ReferenceEquals(document, current) && obj.ReferenceEquals(lines, source) && w = width && px = size && now = arrived) then
            if metrics.Count > 20000 then metrics.Clear()
            if w <> width || px <> size || now <> arrived then kept.Clear()
            arrived <- now
            current <- document
            source <- lines
            width <- w
            size <- px
            fragments.Clear()
            decorations.Clear()
            assemble (if document.Kind = Kind.Doc then document.Kids else [ document ])

    /// The x of unit `i` of a fragment from the fragment's start.
    member _.Offsets(f: Fragment) : float32[] = offsets f

    /// The first fragment that reaches down to `y`.
    member _.From(y: float32) : int =
        // a row is never higher than this, so what starts above it cannot reach `y`
        let reach = y - size * 4.0f
        let mutable lo = 0
        let mutable hi = sorted.Length
        while lo < hi do
            let mid = (lo + hi) / 2
            if sorted.[mid].Y < reach then lo <- mid + 1 else hi <- mid
        lo

    /// The place of the source nearest to a place of the page.
    member _.PosAt(x: float32, y: float32) : Pos option =
        let mutable best = -1
        let mutable bestRow = Single.MaxValue
        let mutable bestCol = Single.MaxValue
        for i in 0 .. sorted.Length - 1 do
            let f = sorted.[i]
            if f.Line >= 0 then
                let dy = if y < f.Y then f.Y - y elif y >= f.Y + f.H then y - (f.Y + f.H) + 0.01f else 0.0f
                let right = f.X + (offsets f).[f.Text.Length]
                let dx = if x < f.X then f.X - x elif x > right then x - right else 0.0f
                if dy < bestRow || (dy = bestRow && dx < bestCol) then
                    best <- i
                    bestRow <- dy
                    bestCol <- dx
        if best < 0 then None
        else
            let f = sorted.[best]
            let xs = offsets f
            let target = x - f.X
            let mutable col = 0
            while col < f.Text.Length && target > (xs.[col] + xs.[col + 1]) * 0.5f do col <- col + 1
            Some { Line = f.Line; Col = f.Col + col }

    /// Where the link at a place of the page leads, "" where there is none.
    member _.LinkAt(x: float32, y: float32) : string =
        let mutable found = ""
        for f in sorted do
            if f.Link <> "" && y >= f.Y && y < f.Y + f.H && x >= f.X && x <= f.X + (offsets f).[f.Text.Length] then found <- f.Link
        for d in decorations do
            match d with
            | Picture(r, _, line, col) when Rect.contains (Vec2.create x y) r ->
                for f in sorted do
                    if f.Line = line && f.Col = col && f.Text = "" then found <- f.Link
            | _ -> ()
        found

    /// The part of the passage from `a` to `z` that is on a fragment, as x from and to on the page.
    member _.Extent(f: Fragment, a: Pos, z: Pos) : (float32 * float32) voption =
        if f.Line < a.Line || f.Line > z.Line then ValueNone
        else
            let from = if f.Line = a.Line then max 0 (a.Col - f.Col) else 0
            let upTo = if f.Line = z.Line then min f.Text.Length (z.Col - f.Col) else f.Text.Length
            if upTo <= from then ValueNone
            else
                let xs = offsets f
                ValueSome(f.X + xs.[from], f.X + xs.[upTo])

    /// Where the page shows the source line, for a preview that follows the editor.
    member _.YOf(line: int) : float32 =
        let mutable y = height
        let mutable i = 0
        while i < sorted.Length do
            let f = sorted.[i]
            if f.Line >= line then
                y <- f.Y
                i <- sorted.Length
            else i <- i + 1
        y
