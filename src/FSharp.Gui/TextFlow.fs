namespace FSharp.Gui

open System
open System.Collections.Generic
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Wasm.Edit

/// One visual row of a wrapped text: the UTF-16 units [From, To) of line `Line`.
[<Struct>]
type TextRow = { Line: int; From: int; To: int }

/// Where the units of the lines of a text are when it is set in one face and wrapped at a width: what an editor draws, hits and walks by rows.  Measured lines are kept, so a keystroke measures one
/// line; the object lives as long as the editor, the rows are those of the last `Arrange`.
type TextFlow(text: ITextEngine) =
    /// The x of every unit of a line and of its end.
    let measured = Dictionary<string, float32[]>()
    /// The unit that every row of a line starts at.
    let broken = Dictionary<string, int[]>()
    let mutable font = FontId 0UL
    let mutable size = 14.0f
    let mutable width = 1.0f
    let mutable lines : string[] = [||]
    let mutable rows : TextRow[] = [||]
    /// The first row of every line.
    let mutable first : int[] = [||]
    let mutable pressedAt = -1000.0f
    let mutable pressedOn = Pos.zero
    let mutable presses = 0

    let offsets (s: string) : float32[] =
        match measured.TryGetValue s with
        | true, x -> x
        | _ ->
            let style = { TextStyle.defaultStyle font with SizePx = size; Wrap = false }
            let l = text.Layout(s, style, 0.0f)
            let x : float32[] = Array.zeroCreate (s.Length + 1)
            // a shaper may join units into one glyph: the width is then shared among them
            if l.Glyphs.Length = s.Length && s.Length > 0 then
                for i in 0 .. s.Length - 1 do x.[i] <- l.Glyphs.[i].X
                let g = l.Glyphs.[s.Length - 1]
                x.[s.Length] <- g.X + g.AdvanceX
            else
                for i in 1 .. s.Length do x.[i] <- l.Width * float32 i / float32 s.Length
            measured.[s] <- x
            x

    /// The rows of a line: after the last space that fits, else inside the word, never inside a surrogate pair.
    let breaks (s: string) : int[] =
        match broken.TryGetValue s with
        | true, b -> b
        | _ ->
            let x = offsets s
            let starts = ResizeArray<int>()
            starts.Add 0
            let mutable start = 0
            let mutable space = -1
            let mutable i = 0
            while i < s.Length do
                if s.[i] <> ' ' && i > start && x.[i + 1] - x.[start] > width && not (Char.IsLowSurrogate s.[i]) then
                    start <- (if space >= start then space + 1 else i)
                    starts.Add start
                    space <- -1
                    i <- start
                else
                    if s.[i] = ' ' then space <- i
                    i <- i + 1
            let b = starts.ToArray()
            broken.[s] <- b
            b

    let arrange () =
        // every edit makes new strings: what no line holds any more goes when it outweighs what does
        if measured.Count > 4 * lines.Length + 512 then
            measured.Clear()
            broken.Clear()
        let out = ResizeArray<TextRow>(lines.Length)
        first <- Array.zeroCreate lines.Length
        for i in 0 .. lines.Length - 1 do
            first.[i] <- out.Count
            let s = lines.[i]
            let starts = breaks s
            for j in 0 .. starts.Length - 1 do
                out.Add { Line = i; From = starts.[j]; To = (if j + 1 < starts.Length then starts.[j + 1] else s.Length) }
        rows <- out.ToArray()

    member _.Font = font
    member _.Size = size
    member _.Lines = lines
    member _.Rows = rows
    member _.RowHeight : float32 = Scalar.floor (size * 1.6f)

    /// Set the text in a face and size, wrapped at `w` pixels.  The same text, face and width cost nothing.
    member _.Arrange(text': string[], face: FontId, px: float32, w: float32) =
        let restyled = face <> font || px <> size
        let rewrapped = restyled || w <> width
        if rewrapped || not (obj.ReferenceEquals(text', lines)) then
            if restyled then measured.Clear()
            if rewrapped then broken.Clear()
            font <- face
            size <- px
            width <- w
            lines <- text'
            arrange ()

    /// The text changed; the face and the width stay.
    member this.Reflow(text': string[]) = this.Arrange(text', font, size, width)

    /// The x of every unit of a line and of its end, from the start of the line.
    member _.Offsets(s: string) : float32[] = offsets s

    /// The x of unit `col` in the row.
    member _.Offset(row: TextRow, col: int) : float32 =
        let x = offsets lines.[row.Line]
        x.[col] - x.[row.From]

    /// The row that a position is on: a position at a wrap is at the start of the next row.
    member _.RowOf(p: Pos) : int =
        if rows.Length = 0 then 0
        else
            let p = Lines.clamp lines p
            let mutable r = first.[p.Line]
            while r + 1 < rows.Length && rows.[r + 1].Line = p.Line && rows.[r + 1].From <= p.Col do r <- r + 1
            r

    /// The position of the row nearest to `x`.
    member this.PosAt(row: int, x: float32) : Pos =
        let r = max 0 (min (rows.Length - 1) row)
        let tr = rows.[r]
        let xs = offsets lines.[tr.Line]
        // the end of a wrapped row is the start of the next one
        let last = if r + 1 < rows.Length && rows.[r + 1].Line = tr.Line then max tr.From (tr.To - 1) else tr.To
        let target = x + xs.[tr.From]
        let mutable col = tr.From
        while col < last && target > (xs.[col] + xs.[col + 1]) * 0.5f do col <- col + 1
        Lines.clamp lines { Line = tr.Line; Col = col }

    /// The position `delta` rows from `p`, at the x `goal`.
    member this.Vertical(p: Pos, goal: float32, delta: int) : Pos =
        let r = this.RowOf p + delta
        if r < 0 then Pos.zero
        elif r >= rows.Length then Lines.last lines
        else this.PosAt(r, goal)

    member this.X(p: Pos) : float32 =
        if rows.Length = 0 then 0.0f
        else
            let p = Lines.clamp lines p
            this.Offset(rows.[this.RowOf p], p.Col)

    /// The least scroll from `scroll` that shows the row of `p` in a window `height` high.
    member this.Reveal(p: Pos, scroll: float32, height: float32) : float32 =
        let h = this.RowHeight
        let y = float32 (this.RowOf p) * h
        if y < scroll then y
        elif y + h * 2.0f > scroll + height then max 0.0f (y + h * 2.0f - height)
        else scroll

    /// How many presses in a row (within 450 ms, on the same place) this one is: 1, 2 or 3.
    member _.Press(time: float32, p: Pos) : int =
        presses <- (if time - pressedAt < 450.0f && p = pressedOn then presses % 3 + 1 else 1)
        pressedAt <- time
        pressedOn <- p
        presses
