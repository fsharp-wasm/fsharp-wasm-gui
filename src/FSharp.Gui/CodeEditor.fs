namespace FSharp.Gui

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Wasm.Edit

/// The look of the units [From, To) of a line: its colour and its face, or what the editor writes with.  A face must keep the advances of the editor's font (a monospace face of the same size).
type TextSpan = { From: int; To: int; Color: Color voption; Font: FontId voption }

/// A passage that is marked: tinted behind the text, and a dot in the margin at its first line.  The strong one is the one the person is on.
type TextMark = { Id: string; From: Pos; To: Pos; Color: Color; Strong: bool }

/// A text of many lines that is edited: line numbers, soft wrap, selection, caret, marked passages and a scroll bar, drawing only the rows that are seen.  The text, the caret and the scroll are
/// the application's (`Edit.Buffer`); so are the keys (`Buffer.key`, and `TextFlow.Vertical` for Up, Down and the pages).
module CodeEditor =

    type Props =
        { Flow: TextFlow
          Buffer: Buffer
          Width: float32
          Height: float32
          Scroll: float32
          Font: FontId
          Size: float32
          Numbers: bool
          /// The looks of the units of a line, in order and apart.
          Spans: int -> TextSpan list
          Marks: TextMark list
          /// The keys go here: the caret is drawn and blinks.
          Active: bool
          OnScroll: float32 -> unit
          /// A press (`false`) or a drag or Shift+press (`true`) at a place of the text.
          OnPlace: Pos -> bool -> unit
          /// A word (two presses) or a line (three, or a press on its number).
          OnSelect: Pos -> Pos -> unit
          OnMark: string -> unit }

    let make (flow: TextFlow) (buffer: Buffer) : Props =
        { Flow = flow; Buffer = buffer; Width = 400.0f; Height = 300.0f; Scroll = 0.0f; Font = Face.make false false true; Size = 14.0f; Numbers = true
          Spans = (fun _ -> []); Marks = []; Active = false; OnScroll = ignore; OnPlace = (fun _ _ -> ()); OnSelect = (fun _ _ -> ()); OnMark = ignore }

    [<Literal>]
    let private Pad = 8.0f
    [<Literal>]
    let private BarWidth = 12.0f

    /// The word at a position: the letters, digits and underscores around it, or the one other unit that is there.
    let wordAt (lines: string[]) (p: Pos) : Pos * Pos =
        let s = lines.[p.Line]
        let word (c: char) = Char.IsLetterOrDigit c || c = '_' || Char.IsSurrogate c
        let mutable a = min p.Col (max 0 (s.Length - 1))
        let mutable z = a
        if s.Length > 0 && word s.[a] then
            while a > 0 && word s.[a - 1] do a <- a - 1
            while z < s.Length && word s.[z] do z <- z + 1
        else z <- min s.Length (a + 1)
        { p with Col = a }, { p with Col = z }

    /// The line with its end: from its start to the start of the next.
    let lineAt (lines: string[]) (line: int) : Pos * Pos =
        { Line = line; Col = 0 },
        (if line + 1 < lines.Length then { Line = line + 1; Col = 0 } else { Line = line; Col = lines.[line].Length })

    let private gutterWidth (ui: Ui<'m>) (p: Props) : float32 =
        if not p.Numbers then Pad
        else Scalar.ceil (Ui.textWidth ui p.Size (string (max 100 p.Buffer.Lines.Length))) + 30.0f

    let view (ui: Ui<'m>) (id: string) (name: string) (p: Props) : Scene =
        let th = ui.Theme
        let flow = p.Flow
        let lines = p.Buffer.Lines
        let gutter = gutterWidth ui p
        let left = gutter + Pad
        flow.Arrange(lines, p.Font, p.Size, max 40.0f (p.Width - left - BarWidth))
        let rows = flow.Rows
        let rh = flow.RowHeight
        let total = float32 rows.Length * rh + Pad * 2.0f
        let maxScroll = max 0.0f (total - p.Height)
        let scroll = Scalar.clamp 0.0f maxScroll p.Scroll
        let top = max 0 (int ((scroll - Pad) / rh))
        let bottom = min (rows.Length - 1) (int ((scroll - Pad + p.Height) / rh))
        let selFrom, selTo = Buffer.range p.Buffer
        let caret = p.Buffer.Caret
        let textDy = (rh - p.Size * 1.2f) * 0.5f
        let yOf (r: int) = Pad + float32 r * rh - scroll
        // the part of [a, z) on a row as x from and to; a passage that goes on into the next line shows a stub for the line end
        let extent (row: TextRow) (a: Pos) (z: Pos) : (float32 * float32) voption =
            if row.Line < a.Line || row.Line > z.Line then ValueNone
            else
                let from = if row.Line = a.Line then max row.From a.Col else row.From
                let upTo = if row.Line = z.Line then min row.To z.Col else row.To
                let goesOn = row.To = lines.[row.Line].Length && row.Line < z.Line
                if upTo < from || (upTo = from && not goesOn) then ValueNone
                else ValueSome(flow.Offset(row, from), flow.Offset(row, upTo) + (if goesOn then p.Size * 0.5f else 0.0f))
        let tint (row: TextRow) (y: float32) (a: Pos) (z: Pos) (color: Color) : Scene =
            match extent row a z with
            | ValueSome(x0, x1) -> rectangle { bounds (left + x0) y (x1 - x0) rh; fill color }
            | ValueNone -> Empty
        let written (row: TextRow) (y: float32) : Scene =
            let s = lines.[row.Line]
            let xs = flow.Offsets s
            let out = ResizeArray<Scene>()
            let piece (a: int) (z: int) (color: Color) (font: FontId) =
                let style = { Ui.textStyle ui p.Size color with FontId = font }
                out.Add(Scene.translate (left + xs.[a] - xs.[row.From]) (y + textDy) (Text(s.Substring(a, z - a), style)))
            let mutable at = row.From
            for span in p.Spans row.Line do
                let a = max at span.From
                let z = min row.To span.To
                if z > a then
                    if a > at then piece at a th.Text p.Font
                    piece a z (defaultValueArg span.Color th.Text) (defaultValueArg span.Font p.Font)
                    at <- z
            if row.To > at then piece at row.To th.Text p.Font
            Group(List.ofSeq out)
        let back = ResizeArray<Scene>()
        let front = ResizeArray<Scene>()
        let margin = ResizeArray<Scene>()
        for r in top .. bottom do
            let row = rows.[r]
            let y = yOf r
            if p.Active && row.Line = caret.Line then back.Add(rectangle { bounds gutter y (p.Width - gutter) rh; fill (Color.withAlpha 0.35f th.Surface) })
            for m in p.Marks do
                if row.Line >= m.From.Line && row.Line <= m.To.Line then
                    back.Add(tint row y m.From m.To (Color.withAlpha (if m.Strong then 0.40f else 0.18f) m.Color))
                    if m.Strong then
                        match extent row m.From m.To with
                        | ValueSome(x0, x1) -> back.Add(rectangle { bounds (left + x0) (y + rh - 2.0f) (x1 - x0) 2.0f; fill m.Color })
                        | ValueNone -> ()
            if selFrom <> selTo then back.Add(tint row y selFrom selTo (Color.withAlpha 0.35f th.Focus))
            front.Add(written row y)
            if row.From = 0 then
                if p.Numbers then
                    let n = string (row.Line + 1)
                    let color = if row.Line = caret.Line then th.Text else th.TextMuted
                    margin.Add(Scene.translate (gutter - 8.0f - Ui.textWidth ui p.Size n) (y + textDy) (Text(n, Ui.textStyle ui p.Size color)))
                let mutable dot = 0
                for m in p.Marks do
                    if m.From.Line = row.Line && dot < 3 then
                        let d = if m.Strong then 8.0f else 6.0f
                        margin.Add(rectangle { bounds (4.0f + float32 dot * 5.0f) (y + (rh - d) * 0.5f) d d; radius (d * 0.5f); fill m.Color })
                        dot <- dot + 1
        let caretBar =
            let r = flow.RowOf caret
            if p.Active && r >= top && r <= bottom then
                let x = left + flow.Offset(rows.[r], (Lines.clamp lines caret).Col)
                Animated({ Transition.loop (Transition.linear 1000) with Easing = Steps(2, JumpStart) },
                         (if int (ui.Time / 500.0f) % 2 = 0 then rectangle { bounds x (yOf r + 2.0f) 2.0f (rh - 4.0f); fill th.Focus } else Empty))
            else Empty
        let thumbH = if maxScroll > 0.0f then max 24.0f (p.Height * p.Height / total) else 0.0f
        let bar =
            if maxScroll > 0.0f then
                rectangle { bounds (p.Width - 8.0f) ((p.Height - thumbH) * (scroll / maxScroll)) 6.0f thumbH; radius 3.0f; fill (Color.withAlpha 0.55f th.TextMuted) }
            else Empty
        // the handler of the press keeps the pointer until the release: what it scrolls while it drags is its own
        let at = ref scroll
        let selecting = ref false
        let grabbed : float32 voption ref = ref ValueNone
        let scrollTo (v: float32) =
            at.Value <- Scalar.clamp 0.0f maxScroll v
            p.OnScroll at.Value
        let posOf (pt: Vec2) =
            let r = int (Scalar.floor ((pt.Y - Pad + at.Value) / rh))
            flow.PosAt(r, pt.X - left)
        let press (pt: Vec2) =
            ui.Send(ui.Lift(UiMsg.Press id))
            ui.Send(ui.Lift(UiMsg.Focus id))
            if pt.X >= p.Width - BarWidth && maxScroll > 0.0f then
                let y = (p.Height - thumbH) * (at.Value / maxScroll)
                grabbed.Value <- ValueSome(if pt.Y >= y && pt.Y <= y + thumbH then pt.Y - y else thumbH * 0.5f)
                if pt.Y < y || pt.Y > y + thumbH then scrollTo ((pt.Y - thumbH * 0.5f) / (p.Height - thumbH) * maxScroll)
            else
                let pos = posOf pt
                if pt.X < gutter then
                    match p.Marks |> List.tryFind (fun m -> m.From.Line = pos.Line) with
                    | Some m when pt.X < 20.0f -> p.OnMark m.Id
                    | _ ->
                        let a, z = lineAt lines pos.Line
                        p.OnSelect a z
                elif ui.State.Shift then
                    selecting.Value <- true
                    p.OnPlace pos true
                else
                    match flow.Press(ui.Time, pos) with
                    | 2 ->
                        let a, z = wordAt lines pos
                        p.OnSelect a z
                    | 3 ->
                        let a, z = lineAt lines pos.Line
                        p.OnSelect a z
                    | _ ->
                        selecting.Value <- true
                        p.OnPlace pos false
        let reactive =
            Reactive(
                (fun e ->
                    match e with
                    | PointerDown(pt, 0) -> press pt; true
                    | PointerMove pt ->
                        match grabbed.Value with
                        | ValueSome grab -> scrollTo ((pt.Y - grab) / (p.Height - thumbH) * maxScroll); true
                        | ValueNone when selecting.Value ->
                            if pt.Y < 0.0f then scrollTo (at.Value - rh)
                            elif pt.Y > p.Height then scrollTo (at.Value + rh)
                            p.OnPlace (posOf pt) true
                            true
                        | ValueNone -> false
                    | PointerUp _ when selecting.Value || grabbed.Value.IsSome ->
                        selecting.Value <- false
                        grabbed.Value <- ValueNone
                        ui.Send(ui.Lift UiMsg.Release)
                        true
                    | Scroll d -> scrollTo (at.Value - d.Y * rh * 3.0f); true
                    | _ -> false),
                Group [ Cursor(CursorKind.Text,
                               Group [ rectangle { bounds 0.0f 0.0f p.Width p.Height; fill th.Background }
                                       Clip(Rect.create gutter 0.0f (p.Width - gutter) p.Height,
                                            Group [ Group(List.ofSeq back); Group(List.ofSeq front); caretBar ]) ])
                        Cursor(CursorKind.Pointer,
                               Clip(Rect.create 0.0f 0.0f gutter p.Height,
                                    Group [ rectangle { bounds 0.0f 0.0f gutter p.Height; fill th.Background }; Group(List.ofSeq margin) ]))
                        Cursor(CursorKind.Default, bar)
                        Ui.focusRing ui id p.Width p.Height 2.0f ])
        let line = lines.[(Lines.clamp lines caret).Line]
        Ui.semantic ui id Role.TextBox name
            (fun s -> { s with Value = line; Description = "line " + string (caret.Line + 1) + " of " + string lines.Length })
            ignore reactive
