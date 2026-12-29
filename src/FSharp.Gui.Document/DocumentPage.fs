namespace FSharp.Gui

open System
open System.Collections.Generic
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Wasm.Edit
open FSharp.Wasm.Graph
open FSharp.Wasm.Info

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

/// Text of one look as the page breaks it into rows; `Line` -1: it has no place in a source.
type private Piece =
    { Text: string
      Bold: bool
      Italic: bool
      Code: bool
      Strike: bool
      Link: string
      /// The address of a picture, "" for text; `Text` is then its description.
      Picture: string
      Line: int
      Col: int }

/// A top-level block as it was set, from its own top and its first source line.
type private Laid = { Fragments: Fragment[]; Decorations: Decoration[]; Height: float32 }

/// A document of the information graph (`Element`: Markdown, or whatever else is read into elements) set at a width: fragments of text that know their place in the source, and decorations.  Set
/// once and drawn by the rows that are seen; a press on the page is a place in the source, and a passage of the source is rectangles on the page.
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

    let rowHeight (px: float32) : float32 = Scalar.floor (px * 1.6f)

    /// The line and column an element was read at; line -1 when it was read nowhere.
    let placeOf (e: Element) : int * int =
        match e.Origin with
        | ValueSome o -> o.Line, o.Col
        | ValueNone -> -1, 0

    /// What stands in a paragraph, a heading or a cell, as pieces to set; a soft line end is a space, a hard one "\n".
    let pieces (kids: Element list) : Piece list =
        kids
        |> List.map (fun e ->
            let line, col = placeOf e
            let picture = if e.Kind = Kind.Image then Element.str "src" e else ""
            let words =
                if e.Kind = Kind.Break then (if Element.flag "hard" e then "\n" else " ")
                elif picture <> "" then Element.plainText e
                else Element.str "text" e
            { Text = words; Picture = picture; Bold = Element.flag "bold" e; Italic = Element.flag "italic" e; Code = Element.flag "code" e; Strike = Element.flag "strike" e
              Link = Element.str "link" e; Line = line; Col = col })

    /// How large a picture is set in a row of `w`; none while it is not there.
    let sizeOf (source: string) (w: float32) : struct (float32 * float32) voption =
        match pictures.Size source with
        | ValueSome(struct (nw, nh)) when nw > 0.0f && nh > 0.0f ->
            let pw = min nw w
            ValueSome(struct (pw, nh * pw / nw))
        | _ -> ValueNone

    /// Words and spaces of the pieces from `(x0, y0)` within `w`; returns the y under the last row.
    let flow (runs: Piece list) (x0: float32) (y0: float32) (w: float32) (px: float32) (bold: bool) (mono: bool) (ink: Ink) : float32 =
        let lh = rowHeight px
        let mutable x = x0
        let mutable y = y0
        // a picture makes its row as high as it is
        let mutable rowH = lh
        let newline () =
            x <- x0
            y <- y + rowH
            rowH <- lh
        let words (run: Piece) =
                let font = Face.make (bold || run.Bold) run.Italic (mono || run.Code)
                let ink = if run.Link <> "" then Ink.Link elif run.Picture <> "" then Ink.Muted elif run.Code then Ink.Code elif run.Bold then Ink.Strong else ink
                let s = run.Text
                let emit (from: int) (upTo: int) =
                    let piece = s.Substring(from, upTo - from)
                    let pw = (metrics.Offsets(piece, font, px)).[piece.Length]
                    let col = run.Col + from
                    let last = fragments.Count - 1
                    // the words of one run on one row are one piece of text
                    if last >= 0
                       && fragments.[last].Y = y && fragments.[last].Line = run.Line && fragments.[last].Font = font && fragments.[last].Size = px && fragments.[last].Ink = ink
                       && fragments.[last].Col + fragments.[last].Text.Length = col && fragments.[last].Strike = run.Strike && fragments.[last].Link = run.Link then
                        fragments.[last] <- { fragments.[last] with Text = fragments.[last].Text + piece }
                    else
                        fragments.Add
                            { X = x; Y = y; H = lh; Text = piece; Font = font; Size = px; Ink = ink; Strike = run.Strike; Underline = run.Link <> ""; Link = run.Link; Line = run.Line; Col = col }
                    x <- x + pw
                let mutable i = 0
                while i < s.Length do
                    let space = s.[i] = ' '
                    let mutable j = i + 1
                    while j < s.Length && (s.[j] = ' ') = space do j <- j + 1
                    let xs = metrics.Offsets(s.Substring(i, j - i), font, px)
                    let tokenW = xs.[j - i]
                    if space then
                        // the spaces that a wrap would put at the start of a row are dropped
                        if x > x0 || y = y0 then emit i j
                    else
                        if x > x0 && x + tokenW > x0 + w then newline ()
                        // a word that is wider than the row is cut, never inside a surrogate pair
                        let mutable a = i
                        while a < j do
                            let mutable b = a + 1
                            while b < j && (x + xs.[b + 1 - i] - xs.[a - i] <= x0 + w || Char.IsLowSurrogate s.[b]) do b <- b + 1
                            emit a b
                            a <- b
                            if a < j then newline ()
                    i <- j
        for run in runs do
            if run.Text = "\n" && run.Picture = "" then newline ()
            elif run.Picture = "" then words run
            else
                match sizeOf run.Picture w with
                | ValueSome(struct (pw, ph)) ->
                    if x > x0 && x + pw > x0 + w then newline ()
                    decorations.Add(Picture(Rect.create x y pw ph, run.Picture, run.Line, run.Col))
                    // an empty piece of text holds the place in the source, so that a press on the picture is a press on its description
                    fragments.Add
                        { X = x; Y = y; H = ph; Text = ""; Font = FontId 0UL; Size = px; Ink = Ink.Muted; Strike = false; Underline = false; Link = run.Link; Line = run.Line; Col = run.Col }
                    x <- x + pw
                    rowH <- max rowH ph
                | ValueNone -> words (if run.Text = "" then { run with Text = "image"; Line = -1 } else run)
        y + rowH

    let plain (line: int) (col: int) (s: string) : Piece = { Text = s; Bold = false; Italic = false; Code = false; Strike = false; Link = ""; Picture = ""; Line = line; Col = col }

    /// Lines as they are, in the monospace face on a panel.
    let pre (leaves: Element list) (x: float32) (y: float32) (w: float32) (px: float32) (ink: Ink) : float32 =
        let lines, firstLine =
            match leaves with
            | [] -> [||], 0
            | leaf :: _ -> (Element.str "text" leaf).Split('\n'), fst (placeOf leaf)
        let top = y
        let mutable at = y + 8.0f
        let mutable line = firstLine
        for s in lines do
            let col = if line >= 0 && line < source.Length then max 0 (source.[line].Length - s.Length) else 0
            at <- flow [ plain line col s ] (x + 10.0f) at (w - 20.0f) (px - 1.0f) false true ink
            if line >= 0 then line <- line + 1
        decorations.Add(Panel(Rect.create x top w (at + 8.0f - top)))
        at + 8.0f

    let naturalWidth (runs: Piece list) (px: float32) (bold: bool) : float32 =
        runs |> List.sumBy (fun r ->
            // in a table a picture asks for no more than a column of a reasonable width
            match (if r.Picture = "" then ValueNone else sizeOf r.Picture 240.0f) with
            | ValueSome(struct (pw, _)) -> pw
            | ValueNone ->
                let font = Face.make (bold || r.Bold) r.Italic r.Code
                (metrics.Offsets(r.Text, font, px)).[r.Text.Length])

    /// The first row is the header.
    let table (all: Element list) (x: float32) (y: float32) (w: float32) (px: float32) (ink: Ink) : float32 =
        match all |> List.map (fun r -> r.Kids |> List.map (fun cell -> pieces cell.Kids)) with
        | [] -> y
        | [] :: _ -> y
        | header :: rows ->
            let columns = header.Length
            let natural : float32[] = Array.create columns 24.0f
            let measure (bold: bool) (row: Piece list list) =
                row |> List.iteri (fun i cell -> if i < columns then natural.[i] <- max natural.[i] (naturalWidth cell px bold + 16.0f))
            measure true header
            rows |> List.iter (measure false)
            let total = Array.sum natural
            let widths = if total <= w then natural else natural |> Array.map (fun n -> max 40.0f (n * w / total))
            let tableW = Array.sum widths
            let row (bold: bool) (cells: Piece list list) (top: float32) : float32 =
                let mutable left = x
                let mutable bottom = top + rowHeight px + 8.0f
                cells |> List.iteri (fun i cell ->
                    if i < columns then
                        bottom <- max bottom (flow cell (left + 8.0f) (top + 4.0f) (widths.[i] - 16.0f) px bold false ink + 4.0f)
                        left <- left + widths.[i])
                decorations.Add(Stroke(Rect.create x bottom tableW 1.0f))
                bottom
            rows |> List.fold (fun top cells -> row false cells top) (row true header y)

    let rec blocks (list: Element list) (x: float32) (y: float32) (w: float32) (ink: Ink) : float32 =
        let mutable at = y
        let mutable first = true
        for node in list do
            if not first then at <- at + size * 0.7f
            at <- block node x at w ink first
            first <- false
        at

    and block (node: Element) (x: float32) (y: float32) (w: float32) (ink: Ink) (first: bool) : float32 =
        match node.Kind with
        | Kind.Heading ->
            let level = Element.int "level" 1 node
            let px = Scalar.floor (size * [| 1.9f; 1.55f; 1.3f; 1.15f; 1.0f; 0.95f |].[max 0 (min 5 (level - 1))])
            let top = if first then y else y + size * 0.6f
            let bottom = flow (pieces node.Kids) x top w px true false Ink.Strong
            if level <= 2 then
                decorations.Add(Stroke(Rect.create x (bottom + 2.0f) w 1.0f))
                bottom + 3.0f
            else bottom
        | Kind.Paragraph -> flow (pieces node.Kids) x y w size false false ink
        | Kind.Code -> pre node.Kids x y w size Ink.Code
        | Kind.FrontMatter -> pre node.Kids x y w size Ink.Muted
        | Kind.Quote ->
            let bottom = blocks node.Kids (x + 16.0f) y (w - 16.0f) Ink.Muted
            decorations.Add(Bar(Rect.create (x + 2.0f) y 4.0f (bottom - y)))
            bottom
        | Kind.List ->
            let start = Element.prop "start" node
            let mutable at = y
            node.Kids |> List.iteri (fun i item ->
                if i > 0 then at <- at + size * 0.2f
                let lh = rowHeight size
                match Element.prop "task" item with
                | Bool done' -> decorations.Add(CheckMark(Rect.create (x + 4.0f) (at + (lh - 14.0f) * 0.5f) 14.0f 14.0f, done', fst (placeOf item)))
                | _ ->
                    let marker = match start with Num n -> string (int n + i) + "." | _ -> "•"
                    fragments.Add
                        { X = x + 4.0f; Y = at; H = lh; Text = marker; Font = FontId 0UL; Size = size; Ink = Ink.Muted; Strike = false; Underline = false; Link = ""; Line = -1; Col = 0 }
                at <- if item.Kids.IsEmpty then at + lh else blocks item.Kids (x + 28.0f) at (w - 28.0f) ink)
            at
        | Kind.Table -> table node.Kids x y w size ink
        | Kind.Rule ->
            decorations.Add(Stroke(Rect.create x (y + 6.0f) w 2.0f))
            y + 14.0f
        | Kind.Text | Kind.Break | Kind.Image -> flow (pieces [ node ]) x y w size false false ink
        // a kind of an application's own: what it holds
        | _ -> blocks node.Kids x y w ink

    let moveRect (dy: float32) (r: Rect) = Rect.create r.X (r.Y + dy) r.W r.H
    let move (dy: float32) (lines: int) (f: Fragment) = { f with Y = f.Y + dy; Line = (if f.Line < 0 then f.Line else f.Line + lines) }
    let moveDecoration (dy: float32) (lines: int) (d: Decoration) =
        match d with
        | Panel r -> Panel(moveRect dy r)
        | Bar r -> Bar(moveRect dy r)
        | Stroke r -> Stroke(moveRect dy r)
        | CheckMark(r, on, line) -> CheckMark(moveRect dy r, on, (if line < 0 then line else line + lines))
        | Picture(r, source, line, col) -> Picture(moveRect dy r, source, (if line < 0 then line else line + lines), col)

    /// Set one block at the top of the page; its pieces are taken off again and kept relative to its first source line `from`.
    let lay (node: Element) (from: int) (first: bool) : Laid =
        let f0 = fragments.Count
        let d0 = decorations.Count
        let bottom = block node 0.0f 0.0f width Ink.Body first
        let own = Array.init (fragments.Count - f0) (fun i -> move 0.0f -from fragments.[f0 + i])
        let drawn = Array.init (decorations.Count - d0) (fun i -> moveDecoration 0.0f -from decorations.[d0 + i])
        fragments.RemoveRange(f0, fragments.Count - f0)
        decorations.RemoveRange(d0, decorations.Count - d0)
        // in reading order: blocks do not overlap, so the page is in order when each of them is
        { Fragments = own |> Array.sortBy (fun f -> struct (f.Y, f.X)); Decorations = drawn; Height = bottom }

    /// Set the blocks one under the other, each from what was kept when its source reads the same.
    let assemble (document: Element list) =
        let next = Dictionary<string, Laid>()
        let mutable at = 0.0f
        let mutable first = true
        for node in document do
            if not first then at <- at + size * 0.7f
            let from, laid =
                match node.Origin with
                | ValueSome o when o.Last < source.Length ->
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
    member _.RowHeight : float32 = rowHeight size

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
