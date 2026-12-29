namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl

/// A grid of cells for tables that are far larger than the screen: a ledger, a pivot table, the lines behind a total.  It draws what is in the window and nothing else, so the
/// cost of a frame is the size of the window and not of the table, and it knows nothing of what the rows and columns are: they are lines with a label, a depth and a
/// caret (a line that is the total of the lines below it), and the cells are asked for as functions, when they are on screen.  Opening and folding is the application's
/// (it decides which lines there are); scrolling and the selection are `State`, which the application keeps.
///
/// A mouse drags a range of cells; a finger (`Ui.byFinger`) drags the table itself, and a tap does what a click does, when the finger is lifted.
///
/// The arithmetic is separate from the drawing (`hit`, `key`, `reveal`, `clamp` are plain functions), so that it is tested without a canvas.
module Grid =

    /// The header of a row or of a column.
    type Line =
        { Label: string
          /// How deep: a row's label is set in by it; a total of totals is a lower number than the totals it is made of.
          Level: int
          /// The line is the total of lines below it: it has a caret, and a click on it opens or folds it.
          Group: bool
          Open: bool }

    /// A cell: what it says, whether it is dimmed (a zero in a ledger is quiet) and whether it is set at the left (text) rather than the right (numbers).
    type Cell = { Text: string; Muted: bool; Left: bool }

    /// Sizes in pixels.  Rows and columns are of one size each, which is what lets any cell be found without looking at the others.
    type Metrics = { RowHeight: float32; HeaderHeight: float32; ColWidth: float32; HeaderWidth: float32 }

    let metrics : Metrics = { RowHeight = 28.0f; HeaderHeight = 32.0f; ColWidth = 112.0f; HeaderWidth = 240.0f }

    /// The size of the table and of the window it is seen through.
    type Frame = { Rows: int; Cols: int; Width: float32; Height: float32; Metrics: Metrics }

    /// Where the grid is scrolled to, and which cell is selected.
    /// `Selected` is the cell that has the cursor.  `Anchor` is the cell where a range started, when the selection is more than one cell: the range is the rectangle between the two.
    type State = { OffsetX: float32; OffsetY: float32; Selected: (int * int) option; Anchor: (int * int) option }

    let start : State = { OffsetX = 0.0f; OffsetY = 0.0f; Selected = None; Anchor = None }

    /// The selection as a rectangle, first row, first column, last row, last column (both included): the cursor's cell alone, or the cells between the anchor and the cursor.
    let span (s: State) : (int * int * int * int) option =
        s.Selected
        |> Option.map (fun (r, c) ->
            let ar, ac = defaultArg s.Anchor (r, c)
            min r ar, min c ac, max r ar, max c ac)

    /// How many cells the selection holds (0 when none is selected).
    let selectedCount (s: State) : int =
        match span s with
        | Some(r0, c0, r1, c1) -> (r1 - r0 + 1) * (c1 - c0 + 1)
        | None -> 0

    /// Whether a cell is in the selection.
    let contains (s: State) (r: int) (c: int) : bool =
        match span s with
        | Some(r0, c0, r1, c1) -> r >= r0 && r <= r1 && c >= c0 && c <= c1
        | None -> false

    let private bodyWidth (f: Frame) : float32 = Scalar.max' 0.0f (f.Width - f.Metrics.HeaderWidth)
    let private bodyHeight (f: Frame) : float32 = Scalar.max' 0.0f (f.Height - f.Metrics.HeaderHeight)
    let private maxOffsetX (f: Frame) : float32 = Scalar.max' 0.0f (float32 f.Cols * f.Metrics.ColWidth - bodyWidth f)
    let private maxOffsetY (f: Frame) : float32 = Scalar.max' 0.0f (float32 f.Rows * f.Metrics.RowHeight - bodyHeight f)

    /// The last line or column that is in the window, -1 when none is.  A window that ends exactly on a border does not show the next line.
    let private lastVisible (count: int) (offset: float32) (extent: float32) (size: float32) : int =
        if extent <= 0.0f then -1 else min (count - 1) (int ((offset + extent - 0.01f) / size))

    /// The state with its offsets inside the table: after a resize, after lines were folded away.
    let clamp (f: Frame) (s: State) : State =
        { s with OffsetX = Scalar.clamp 0.0f (maxOffsetX f) s.OffsetX; OffsetY = Scalar.clamp 0.0f (maxOffsetY f) s.OffsetY }

    /// Scrolled so that the cell (row, column) is in the window, by the least that does it.
    let reveal (f: Frame) (r: int) (c: int) (s: State) : State =
        let m = f.Metrics
        let top = float32 r * m.RowHeight
        let left = float32 c * m.ColWidth
        let y = if top < s.OffsetY then top elif top + m.RowHeight > s.OffsetY + bodyHeight f then top + m.RowHeight - bodyHeight f else s.OffsetY
        let x = if left < s.OffsetX then left elif left + m.ColWidth > s.OffsetX + bodyWidth f then left + m.ColWidth - bodyWidth f else s.OffsetX
        clamp f { s with OffsetX = x; OffsetY = y }

    /// What a point of the grid (in its own coordinates) is on.
    type Hit =
        | InBody of row: int * col: int
        | InRowHeader of row: int
        | InColHeader of col: int
        | Corner
        | Outside

    let hit (f: Frame) (s: State) (x: float32) (y: float32) : Hit =
        let m = f.Metrics
        if x < 0.0f || y < 0.0f || x >= f.Width || y >= f.Height then Outside
        elif x < m.HeaderWidth && y < m.HeaderHeight then Corner
        elif y < m.HeaderHeight then
            let c = int ((x - m.HeaderWidth + s.OffsetX) / m.ColWidth)
            if c < f.Cols then InColHeader c else Outside
        elif x < m.HeaderWidth then
            let r = int ((y - m.HeaderHeight + s.OffsetY) / m.RowHeight)
            if r < f.Rows then InRowHeader r else Outside
        else
            let r = int ((y - m.HeaderHeight + s.OffsetY) / m.RowHeight)
            let c = int ((x - m.HeaderWidth + s.OffsetX) / m.ColWidth)
            if r < f.Rows && c < f.Cols then InBody(r, c) else Outside

    /// What a key does to the grid.
    type Key =
        | Moved of State
        | ToggleRow of int
        | ToggleCol of int
        | Open of row: int * col: int
        | Ignored

    /// The keys of a grid, by the toolkit's names (`Ui.keyName`): the arrows, Page Up and Page Down, Home and End (the first and last column of the row) move the selection and
    /// scroll it into view, and with Shift they stretch it into a range from where it was; Enter opens the cell; Space opens or folds the row, with Shift the column.
    let key (f: Frame) (shift: bool) (name: string) (s: State) : Key =
        // Shift keeps the cell where the range started (or the cell the cursor was on), every other move leaves the range
        let go (r: int) (c: int) =
            let anchor = if shift then (match s.Anchor with Some _ -> s.Anchor | None -> s.Selected) else None
            Moved(reveal f r c { s with Selected = Some(r, c); Anchor = anchor })
        match s.Selected with
        | _ when f.Rows = 0 || f.Cols = 0 -> Ignored
        | None ->
            (match name with
             | "Up" | "Down" | "Left" | "Right" | "PageUp" | "PageDown" | "Home" | "End" -> go 0 0
             | _ -> Ignored)
        | Some(r, c) ->
            let page = max 1 (int (bodyHeight f / f.Metrics.RowHeight) - 1)
            (match name with
             | "Up" -> go (max 0 (r - 1)) c
             | "Down" -> go (min (f.Rows - 1) (r + 1)) c
             | "Left" -> go r (max 0 (c - 1))
             | "Right" -> go r (min (f.Cols - 1) (c + 1))
             | "PageUp" -> go (max 0 (r - page)) c
             | "PageDown" -> go (min (f.Rows - 1) (r + page)) c
             | "Home" -> go r 0
             | "End" -> go r (f.Cols - 1)
             | "Enter" -> Open(r, c)
             | "Space" -> if shift then ToggleCol c else ToggleRow r
             | _ -> Ignored)

    type Props<'m> =
        { Frame: Frame
          State: State
          /// the corner of the headers says what the rows and the columns are ("Account / Period")
          Corner: string
          Row: int -> Line
          Col: int -> Line
          Cell: int -> int -> Cell
          /// scrolled, or a cell selected
          OnState: State -> unit
          OnToggleRow: int -> unit
          OnToggleCol: int -> unit
          /// the selected cell is asked for again: it is opened
          OnOpen: int -> int -> unit }

    let private caret (isOpen: bool) (color: Color) (x: float32) (y: float32) : Scene =
        let a, b, c =
            if isOpen then Vec2.create (x - 1.0f) (y - 2.0f), Vec2.create (x + 3.0f) (y + 2.0f), Vec2.create (x + 7.0f) (y - 2.0f)
            else Vec2.create (x + 1.0f) (y - 4.0f), Vec2.create (x + 5.0f) y, Vec2.create (x + 1.0f) (y + 4.0f)
        Group [ Shape(Path(LineSdf(a, b, 1.6f), Solid color, None, None)); Shape(Path(LineSdf(b, c, 1.6f), Solid color, None, None)) ]

    /// The mark of the column the rows are sorted by: a chevron that points up when the rows go up.
    let private chevron (up: bool) (color: Color) (x: float32) (y: float32) : Scene =
        let a, b, c =
            if up then Vec2.create x (y + 2.0f), Vec2.create (x + 4.0f) (y - 2.0f), Vec2.create (x + 8.0f) (y + 2.0f)
            else Vec2.create x (y - 2.0f), Vec2.create (x + 4.0f) (y + 2.0f), Vec2.create (x + 8.0f) (y - 2.0f)
        Group [ Shape(Path(LineSdf(a, b, 1.6f), Solid color, None, None)); Shape(Path(LineSdf(b, c, 1.6f), Solid color, None, None)) ]

    let private hint = "Arrow keys move, Enter opens the cell, Space opens or folds the row, Shift and Space the column."

    /// The grid, as a region named `name` whose value is the selected cell.  Place it where it is to be; `p.Frame.Width` and `Height` are its size.
    /// `sort` is the column the rows are sorted by (its place, and whether they go up), marked in its header; a press on the header of a column that is no total is told to `onSort`.
    ///
    /// `mark` puts a dot of a colour before the text of a cell (a status).  `editor` is the cell that is being written, when one is: it is made at the size of the selected cell and drawn over it, scrolled and clipped with the body of the table, and takes the
    /// pointer where it is (a text field with a caret, `TextField.viewEditing`).  The cell's own text is not drawn under it.
    let viewMarked (ui: Ui<'m>) (id: string) (name: string) (sort: (int * bool) option) (onSort: int -> unit) (editor: (float32 -> float32 -> Scene) option)
                   (mark: int -> int -> Color voption) (p: Props<'m>) : Scene =
        let th = ui.Theme
        let f = p.Frame
        let m = f.Metrics
        let s = p.State
        let bw = bodyWidth f
        let bh = bodyHeight f
        let fs = th.FontSize
        // a cell is one line: what does not fit is cut at a character and ends with an ellipsis (a word dropped without a sign reads as another name)
        let lineH = fs * (Ui.textStyle ui fs th.Text).LineHeight
        let oneLine (room: float32) (style: TextStyle) (text: string) : Scene =
            let room = Scalar.max' 0.0f room
            Clip(Rect.create 0.0f 0.0f room lineH, Text(Ui.ellipsis ui fs room text, style))
        let ty = (m.RowHeight - fs * 1.2f) * 0.5f
        // the lines and columns that are in the window, and where they start
        let r0 = int (s.OffsetY / m.RowHeight)
        let r1 = lastVisible f.Rows s.OffsetY bh m.RowHeight
        let c0 = int (s.OffsetX / m.ColWidth)
        let c1 = lastVisible f.Cols s.OffsetX bw m.ColWidth
        let nr = max 0 (r1 - r0 + 1)
        let nc = max 0 (c1 - c0 + 1)
        let rows = Array.init nr (fun i -> p.Row(r0 + i))
        let cols = Array.init nc (fun j -> p.Col(c0 + j))
        let rowY (i: int) : float32 = float32 i * m.RowHeight + float32 r0 * m.RowHeight - s.OffsetY
        let colX (j: int) : float32 = float32 j * m.ColWidth + float32 c0 * m.ColWidth - s.OffsetX
        let quiet = Color.withAlpha 0.55f th.SurfaceRaised
        let selRow = (match s.Selected with Some(r, _) -> r | None -> -1)
        let selCol = (match s.Selected with Some(_, c) -> c | None -> -1)
        let tint = Color.withAlpha 0.18f th.Accent
        let spanned = span s
        let inRows (r: int) = (match spanned with Some(a, _, b, _) -> r >= a && r <= b | None -> false)
        let inCols (c: int) = (match spanned with Some(_, a, _, b) -> c >= a && c <= b | None -> false)
        let right (color: Color) : TextStyle = { Ui.textStyle ui fs color with Wrap = true; Align = TextAlign.Right }
        let left (color: Color) : TextStyle = { Ui.textStyle ui fs color with Wrap = true }

        // what the first line in the window says of each column, for its header
        let textColumn : bool array = Array.zeroCreate nc
        let body =
            Group [
                for j in 0 .. nc - 1 do
                    if cols.[j].Group then yield rectangle { bounds (colX j) 0.0f m.ColWidth bh; fill quiet }
                for i in 0 .. nr - 1 do
                    let y = rowY i
                    if rows.[i].Group then yield rectangle { bounds 0.0f y bw m.RowHeight; fill quiet }
                    yield rectangle { bounds 0.0f (y + m.RowHeight - 1.0f) bw 1.0f; fill th.Border }
                    for j in 0 .. nc - 1 do
                        let cell = p.Cell (r0 + i) (c0 + j)
                        if i = 0 then textColumn.[j] <- cell.Left
                        if cell.Text.Length > 0 && not (editor.IsSome && r0 + i = selRow && c0 + j = selCol) then
                            // a marked cell starts with a dot of its colour; the text keeps its ink, so the colour is never the only sign
                            let dot = mark (r0 + i) (c0 + j)
                            let inset = if dot.IsSome then 14.0f else 0.0f
                            if dot.IsSome then
                                yield rectangle { bounds (colX j + 9.0f) (y + m.RowHeight * 0.5f - 4.0f) 8.0f 8.0f; radius 4.0f; fill dot.Value }
                            yield shift (colX j + 8.0f + inset) (y + ty) (oneLine (m.ColWidth - 16.0f - inset) ((if cell.Left then left else right) (if cell.Muted then th.TextMuted else th.Text)) cell.Text)
                for j in 0 .. nc - 1 do
                    yield rectangle { bounds (colX j + m.ColWidth - 1.0f) 0.0f 1.0f bh; fill th.Border }
                // a range: the part of it that is in the window, tinted and framed; the cell with the cursor is drawn over it
                match spanned with
                | Some(a, b, z, y) when selectedCount s > 1 ->
                    let ra, rz, ca, cy = max a r0, min z r1, max b c0, min y c1
                    if ra <= rz && ca <= cy then
                        yield rectangle { bounds (colX (ca - c0) + 1.0f) (rowY (ra - r0) + 1.0f) (float32 (cy - ca + 1) * m.ColWidth - 2.0f) (float32 (rz - ra + 1) * m.RowHeight - 2.0f); fill tint; stroke th.Focus 1.0f }
                | _ -> ()
                if selRow >= r0 && selRow <= r1 && selCol >= c0 && selCol <= c1 then
                    yield rectangle { bounds (colX (selCol - c0) + 1.0f) (rowY (selRow - r0) + 1.0f) (m.ColWidth - 2.0f) (m.RowHeight - 2.0f); fill tint; stroke th.Focus 2.0f }
                    match editor with
                    | Some make -> yield shift (colX (selCol - c0)) (rowY (selRow - r0)) (make m.ColWidth m.RowHeight)
                    | None -> ()
            ]

        let rowHeader =
            Group [
                for i in 0 .. nr - 1 do
                    let y = rowY i
                    let line = rows.[i]
                    if line.Group then yield rectangle { bounds 0.0f y m.HeaderWidth m.RowHeight; fill quiet }
                    if inRows (r0 + i) then yield rectangle { bounds 0.0f y m.HeaderWidth m.RowHeight; fill tint }
                    yield rectangle { bounds 0.0f (y + m.RowHeight - 1.0f) m.HeaderWidth 1.0f; fill th.Border }
                    let indent = 10.0f + float32 line.Level * 16.0f
                    if line.Group then yield caret line.Open th.Text (indent) (y + m.RowHeight * 0.5f)
                    let at = indent + 16.0f
                    yield shift at (y + ty) (oneLine (m.HeaderWidth - at - 8.0f) (left th.Text) line.Label)
                yield rectangle { bounds (m.HeaderWidth - 1.0f) 0.0f 1.0f bh; fill th.Border }
            ]

        let colHeader =
            Group [
                for j in 0 .. nc - 1 do
                    let x = colX j
                    let line = cols.[j]
                    if line.Group then yield rectangle { bounds x 0.0f m.ColWidth m.HeaderHeight; fill quiet }
                    if inCols (c0 + j) then yield rectangle { bounds x 0.0f m.ColWidth m.HeaderHeight; fill tint }
                    if line.Group then yield caret line.Open th.Text (x + 8.0f) (m.HeaderHeight * 0.5f)
                    let sortedUp = (match sort with Some(sc, up) when sc = c0 + j -> ValueSome up | _ -> ValueNone)
                    // a header stands where its column's cells stand: over text at the left, over figures at the right
                    let atLeft = not line.Group && textColumn.[j]
                    if sortedUp.IsSome then yield chevron sortedUp.Value th.Text (x + (if atLeft then m.ColWidth - 16.0f else 8.0f)) (m.HeaderHeight * 0.5f)
                    let hy = (m.HeaderHeight - fs * 1.2f) * 0.5f
                    // the room of a mark is kept only where there is one
                    let marked = sortedUp.IsSome || line.Group
                    let room = m.ColWidth - (if marked then 32.0f else 16.0f)
                    yield shift (x + (if marked && not atLeft then 24.0f else 8.0f)) hy (oneLine room ((if atLeft then left else right) th.Text) line.Label)
                    yield rectangle { bounds (x + m.ColWidth - 1.0f) 0.0f 1.0f m.HeaderHeight; fill th.Border }
                yield rectangle { bounds 0.0f (m.HeaderHeight - 1.0f) bw 1.0f; fill th.Border }
            ]

        let corner =
            Group [
                rectangle { bounds 0.0f 0.0f m.HeaderWidth m.HeaderHeight; fill th.SurfaceRaised }
                shift 10.0f ((m.HeaderHeight - fs * 1.2f) * 0.5f) (oneLine (m.HeaderWidth - 20.0f) (left th.TextMuted) p.Corner)
                rectangle { bounds 0.0f (m.HeaderHeight - 1.0f) m.HeaderWidth 1.0f; fill th.Border }
                rectangle { bounds (m.HeaderWidth - 1.0f) 0.0f 1.0f m.HeaderHeight; fill th.Border }
            ]

        let bars =
            let maxY = maxOffsetY f
            let maxX = maxOffsetX f
            let thumb = Color.withAlpha 0.55f th.TextMuted
            Group [
                if maxY > 0.0f then
                    let content = float32 f.Rows * m.RowHeight
                    let h = Scalar.max' 24.0f (bh * bh / content)
                    yield rectangle { bounds (f.Width - 7.0f) (m.HeaderHeight + (bh - h) * (s.OffsetY / maxY)) 4.0f h; radius 2.0f; fill thumb }
                if maxX > 0.0f then
                    let content = float32 f.Cols * m.ColWidth
                    let w = Scalar.max' 24.0f (bw * bw / content)
                    yield rectangle { bounds (m.HeaderWidth + (bw - w) * (s.OffsetX / maxX)) (f.Height - 7.0f) w 4.0f; radius 2.0f; fill thumb }
            ]

        // the headers and the lit cells are square: paint what lies outside the rounded corners in the colour of the page behind (a ring as wide as the radius, cut at the frame)
        let corners =
            let r = th.Radius
            Clip(Rect.create 0.0f 0.0f f.Width f.Height, rectangle { bounds (-0.5f * r) (-0.5f * r) (f.Width + r) (f.Height + r); radius (1.5f * r); stroke th.Background r })
        let drawn =
            Group [
                rectangle { bounds 0.0f 0.0f f.Width f.Height; radius th.Radius; fill th.Surface }
                Clip(Rect.create m.HeaderWidth m.HeaderHeight bw bh, shift m.HeaderWidth m.HeaderHeight body)
                Clip(Rect.create 0.0f m.HeaderHeight m.HeaderWidth bh, shift 0.0f m.HeaderHeight rowHeader)
                Clip(Rect.create m.HeaderWidth 0.0f bw m.HeaderHeight, shift m.HeaderWidth 0.0f colHeader)
                corner
                bars
                corners
                rectangle { bounds 0.5f 0.5f (f.Width - 1.0f) (f.Height - 1.0f); radius th.Radius; stroke th.Border 1.0f }
                Ui.focusRing ui id f.Width f.Height th.Radius
            ]

        // the state as a drag has left it: the press and every move that follows are one gesture on the closure that took the press (the router keeps it until the release), so the range
        // is built on this and not on `s`, which is the state of the frame that was drawn when the button went down
        let drag : State option ref = ref None
        // what a press does: at once under a mouse, at the release under a finger, which may turn out to scroll the table
        let press (pt: Vec2) =
            match hit f s pt.X pt.Y with
            | InBody(r, c) ->
                if ui.State.Shift && s.Selected.IsSome then
                    // Shift+click stretches the selection from where it started
                    let next = reveal f r c { s with Selected = Some(r, c); Anchor = (match s.Anchor with Some _ -> s.Anchor | None -> s.Selected) }
                    drag.Value <- Some next
                    p.OnState next
                elif s.Selected = Some(r, c) && s.Anchor.IsNone then p.OnOpen r c
                else
                    let next = reveal f r c { s with Selected = Some(r, c); Anchor = None }
                    drag.Value <- Some next
                    p.OnState next
            | InRowHeader r ->
                if (p.Row r).Group then p.OnToggleRow r
                else p.OnState(reveal f r (max 0 selCol) { s with Selected = Some(r, max 0 selCol); Anchor = None })
            | InColHeader c -> if (p.Col c).Group then p.OnToggleCol c else onSort c
            | Corner | Outside -> ()
        let finger = Ui.byFinger ui
        // a finger's press, and whether it has become a scroll
        let held : (Vec2 * bool) voption ref = ref ValueNone
        let handle (e: InputEvent) : bool =
            match e with
            | Scroll d ->
                // the wheel in notches, positive Y up and positive X right (see `InputEvent`): up is toward the top of the table, right toward its last column; with Shift the wheel
                // scrolls sideways, as in a spreadsheet
                let dx = d.X * 36.0f - (if ui.State.Shift then d.Y * 36.0f else 0.0f)
                let dy = if ui.State.Shift then 0.0f else -d.Y * 36.0f
                p.OnState(clamp f { s with OffsetX = s.OffsetX + dx; OffsetY = s.OffsetY + dy })
                true
            | PointerDown(pt, 0) ->
                ui.Send(ui.Lift(UiMsg.Focus id))
                if finger then held.Value <- ValueSome(pt, false) else press pt
                true
            | PointerMove pt when held.Value.IsSome ->
                let p0, scrolling = held.Value.Value
                if scrolling || Scalar.max' (abs (pt.X - p0.X)) (abs (pt.Y - p0.Y)) > ScrollView.slop then
                    held.Value <- ValueSome(p0, true)
                    p.OnState(clamp f { s with OffsetX = s.OffsetX + p0.X - pt.X; OffsetY = s.OffsetY + p0.Y - pt.Y })
                true
            | PointerUp _ when held.Value.IsSome ->
                let p0, scrolling = held.Value.Value
                held.Value <- ValueNone
                if not scrolling then
                    press p0
                    drag.Value <- None
                true
            | PointerMove pt when drag.Value.IsSome ->
                let cur = drag.Value.Value
                (match hit f cur pt.X pt.Y with
                 | InBody(r, c) when cur.Selected <> Some(r, c) ->
                    let next = { cur with Selected = Some(r, c); Anchor = (match cur.Anchor with Some _ -> cur.Anchor | None -> cur.Selected) }
                    drag.Value <- Some next
                    p.OnState next
                 | _ -> ())
                true
            | PointerUp _ when drag.Value.IsSome -> drag.Value <- None; true
            | _ -> false

        let describe =
            if selRow >= 0 && selRow < f.Rows && selCol >= 0 && selCol < f.Cols then
                (p.Row selRow).Label + ", " + (p.Col selCol).Label + ": " + (p.Cell selRow selCol).Text
                + (match spanned with Some(a, b, z, y) when selectedCount s > 1 -> sprintf " (%d rows by %d columns selected)" (z - a + 1) (y - b + 1) | _ -> "")
            else ""
        let act (a: SemanticAction) =
            match a with
            | SemanticAction.Activate -> if selRow >= 0 && selCol >= 0 then p.OnOpen selRow selCol
            | _ -> ()
        // the area the region answers for is below what is drawn, as in a scroll view
        let reactive = Reactive(handle, drawn)
        Ui.semantic ui id Role.Grid name (fun sem -> { sem with Value = describe; Description = hint }) act reactive

    /// The grid with a sort, and `editor` over the selected cell when that is being written.
    let viewEdited (ui: Ui<'m>) (id: string) (name: string) (sort: (int * bool) option) (onSort: int -> unit) (editor: (float32 -> float32 -> Scene) option) (p: Props<'m>) : Scene =
        viewMarked ui id name sort onSort editor (fun _ _ -> ValueNone) p

    /// The grid with a sort and no cell being written.
    let viewSorted (ui: Ui<'m>) (id: string) (name: string) (sort: (int * bool) option) (onSort: int -> unit) (p: Props<'m>) : Scene = viewEdited ui id name sort onSort None p

    /// The grid without a sort.
    let view (ui: Ui<'m>) (id: string) (name: string) (p: Props<'m>) : Scene = viewSorted ui id name None ignore p
