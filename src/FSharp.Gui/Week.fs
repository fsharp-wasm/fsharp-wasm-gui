namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Graphics.Interact

/// A week as a grid: the days across, the periods down, and in the cells the blocks that stand there (lessons, shifts, bookings).  A block is dragged to another cell with the pointer or moved with
/// Shift and the arrows; an empty cell is pressed to put something there.  Two blocks of one cell stand side by side.  Blocks, days and periods are the application's, given again for every frame;
/// the cursor, what is selected, what is being dragged and where it is scrolled are `State`, which the application keeps.
///
/// The arithmetic is separate from the drawing (`cellRect`, `blockRect`, `hit`, `key` are plain functions), so that it is tested without a canvas.
module Week =

    type Period =
        { Title: string
          /// the time it runs, under the title
          Caption: string
          /// a pause: a narrow row that holds nothing
          Break: bool }

    type Block =
        { Id: string
          Day: int
          Period: int
          Title: string
          Caption: string
          Colour: Color
          /// colours its border: a conflict, a cover (`Neutral`: none)
          Tone: Shell.Tone }

    type State =
        { Offset: Vec2
          /// the cell the keys are at
          Cursor: (int * int) option
          Selected: string option
          Drag: Session<string> }

    let start : State = { Offset = Vec2.Zero; Cursor = None; Selected = None; Drag = Idle }

    let headerHeight : float32 = 38.0f
    let labelWidth : float32 = 92.0f
    let private periodHeight : float32 = 66.0f
    let private breakHeight : float32 = 28.0f
    let private dayLeast : float32 = 118.0f

    /// The days share the width beside the labels, down to a least; narrower grids scroll.
    let dayWidth (size: Vec2) (days: int) : float32 = max dayLeast ((size.X - labelWidth) / float32 (max 1 days))

    let private heightOf (p: Period) : float32 = if p.Break then breakHeight else periodHeight
    let private top (periods: Period list) (row: int) : float32 = periods |> List.truncate row |> List.sumBy heightOf

    let private contentSize (size: Vec2) (days: int) (periods: Period list) : Vec2 =
        Vec2.create (labelWidth + float32 days * dayWidth size days) (headerHeight + top periods periods.Length)

    let clamp (size: Vec2) (days: int) (periods: Period list) (s: State) : State =
        let content = contentSize size days periods
        { s with Offset = Vec2.create (Scalar.clamp 0.0f (max 0.0f (content.X - size.X)) s.Offset.X) (Scalar.clamp 0.0f (max 0.0f (content.Y - size.Y)) s.Offset.Y) }

    /// Where the cell is, in the coordinates of the widget.
    let cellRect (size: Vec2) (days: int) (periods: Period list) (s: State) (day: int) (row: int) : Rect =
        let w = dayWidth size days
        Rect.create (labelWidth + float32 day * w - s.Offset.X) (headerHeight + top periods row - s.Offset.Y) w (heightOf (List.item row periods))

    let private inCell (blocks: Block list) (day: int) (row: int) : Block list = blocks |> List.filter (fun b -> b.Day = day && b.Period = row)

    /// Where a block is: its share of its cell.
    let blockRect (size: Vec2) (days: int) (periods: Period list) (blocks: Block list) (s: State) (block: Block) : Rect =
        let cell = cellRect size days periods s block.Day block.Period
        let there = inCell blocks block.Day block.Period
        let n = float32 (max 1 there.Length)
        let i = float32 (there |> List.tryFindIndex (fun b -> b.Id = block.Id) |> Option.defaultValue 0)
        let w = (cell.W - 6.0f) / n
        Rect.create (cell.X + 3.0f + i * w) (cell.Y + 3.0f) (w - (if n > 1.0f then 2.0f else 0.0f)) (cell.H - 6.0f)

    type Hit =
        | OnBlock of string
        | OnCell of day: int * period: int
        | Outside

    let private cellAt (size: Vec2) (days: int) (periods: Period list) (s: State) (p: Vec2) : (int * int) option =
        if p.X < labelWidth || p.Y < headerHeight || p.X >= size.X || p.Y >= size.Y then None
        else
            let day = int (floor ((p.X - labelWidth + s.Offset.X) / dayWidth size days))
            let y = p.Y - headerHeight + s.Offset.Y
            let rec row (i: int) (from: float32) (rest: Period list) =
                match rest with
                | [] -> None
                | period :: others -> if y < from + heightOf period then (if period.Break then None else Some i) else row (i + 1) (from + heightOf period) others
            if day < 0 || day >= days then None else row 0 0.0f periods |> Option.map (fun r -> day, r)

    let hit (size: Vec2) (days: int) (periods: Period list) (blocks: Block list) (s: State) (p: Vec2) : Hit =
        match cellAt size days periods s p with
        | None -> Outside
        | Some(day, row) ->
            match inCell blocks day row |> List.tryFind (fun b -> Rect.contains p (blockRect size days periods blocks s b)) with
            | Some b -> OnBlock b.Id
            | None -> OnCell(day, row)

    /// Scrolled so that the cell is in view, by the least that does it.
    let private reveal (size: Vec2) (days: int) (periods: Period list) (day: int) (row: int) (s: State) : State =
        let r = cellRect size days periods s day row
        let dx = if r.X < labelWidth then r.X - labelWidth elif r.X + r.W > size.X then min (r.X - labelWidth) (r.X + r.W - size.X) else 0.0f
        let dy = if r.Y < headerHeight then r.Y - headerHeight elif r.Y + r.H > size.Y then min (r.Y - headerHeight) (r.Y + r.H - size.Y) else 0.0f
        clamp size days periods { s with Offset = Vec2.create (s.Offset.X + dx) (s.Offset.Y + dy) }

    type Key =
        | Moved of State
        /// Shift and an arrow: the selected block goes to that cell
        | Move of block: string * day: int * period: int
        | Open of block: string
        | Add of day: int * period: int
        | Ignored

    /// The arrows go from cell to cell (over the pauses), Shift and an arrow take the selected block along, Enter opens it or puts something into an empty cell, Tab goes to the next block of a cell.
    let key (size: Vec2) (days: int) (periods: Period list) (blocks: Block list) (shift: bool) (name: string) (s: State) : Key =
        let teaching = periods |> List.indexed |> List.choose (fun (i, p) -> if p.Break then None else Some i)
        let at (day: int) (row: int) =
            let state = { s with Cursor = Some(day, row); Selected = inCell blocks day row |> List.tryHead |> Option.map (fun b -> b.Id) }
            Moved(reveal size days periods day row state)
        match s.Cursor, teaching with
        | _, [] -> Ignored
        | None, first :: _ -> (match name with "Up" | "Down" | "Left" | "Right" -> at 0 first | _ -> Ignored)
        | Some(day, row), _ ->
            let i = teaching |> List.tryFindIndex (fun r -> r = row) |> Option.defaultValue 0
            let target =
                match name with
                | "Up" when i > 0 -> Some(day, teaching.[i - 1])
                | "Down" when i < teaching.Length - 1 -> Some(day, teaching.[i + 1])
                | "Left" when day > 0 -> Some(day - 1, row)
                | "Right" when day < days - 1 -> Some(day + 1, row)
                | _ -> None
            match name, target with
            | _, Some(d, r) ->
                match shift, s.Selected with
                | true, Some id -> Move(id, d, r)
                | _ -> at d r
            | "Enter", _ -> (match s.Selected with Some id -> Open id | None -> Add(day, row))
            | "Tab", _ ->
                let there = inCell blocks day row
                match there |> List.tryFindIndex (fun b -> Some b.Id = s.Selected) with
                | Some k when k + 1 < there.Length -> Moved { s with Selected = Some there.[k + 1].Id }
                | _ -> Ignored
            | _ -> Ignored

    type Props =
        { Days: string list
          /// the day that is today, -1 none
          Today: int
          Periods: Period list
          Blocks: Block list
          State: State
          Size: Vec2
          OnState: State -> unit
          /// a block was dropped or moved to a cell
          OnMove: string -> int -> int -> unit
          /// the selected block was pressed again, or Enter
          OnOpen: string -> unit
          /// an empty cell was pressed again, or Enter; `None`: nothing can be added or moved
          OnAdd: (int -> int -> unit) option }

    let private face (ui: Ui<'m>) (w: float32) (h: float32) (selected: bool) (lifted: bool) (b: Block) : Scene =
        let th = ui.Theme
        let small = th.FontSize - 2.0f
        let inner = w - 14.0f
        let edge = if b.Tone = Shell.Neutral then (if selected || lifted then th.Focus else th.Border) else Shell.toneAccent th b.Tone
        Group [ rectangle { bounds 0.0f 0.0f w h; radius 8.0f; fill th.SurfaceRaised; stroke edge (if selected || lifted || b.Tone <> Shell.Neutral then 2.0f else 1.0f) }
                Opacity(0.22f, rectangle { bounds 0.0f 0.0f w h; radius 8.0f; fill b.Colour })
                rectangle { bounds 0.0f 6.0f 4.0f (h - 12.0f); radius 2.0f; fill b.Colour }
                Clip(Rect.create 0.0f 0.0f w h,
                     Group [ Scene.translate 10.0f 8.0f (Text(Ui.ellipsis ui th.FontSize inner b.Title, Ui.textStyle ui th.FontSize th.Text))
                             Scene.translate 10.0f 31.0f (Text(Ui.ellipsis ui small inner b.Caption, Ui.textStyle ui small th.TextMuted)) ]) ]

    let private hint = "Arrow keys go from lesson to lesson, Shift and an arrow move the selected one, Enter opens it or adds one."

    /// The week, as a grid named `name`.
    let view (ui: Ui<'m>) (id: string) (name: string) (p: Props) : Scene =
        let th = ui.Theme
        let win = p.Size
        let days = p.Days.Length
        let s = clamp win days p.Periods p.State
        let w = dayWidth win days
        let small = th.FontSize - 2.0f
        let dragged = Drag.payload s.Drag
        let dayHeads =
            p.Days |> List.mapi (fun d title ->
                let x = labelWidth + float32 d * w - s.Offset.X
                Scene.translate x 0.0f
                    (Group [ (if d = p.Today then rectangle { bounds 8.0f (headerHeight - 4.0f) (w - 16.0f) 3.0f; radius 1.5f; fill th.Indicator } else Empty)
                             Scene.translate 10.0f 10.0f (Text(Ui.ellipsis ui th.FontSize (w - 16.0f) title, Ui.textStyle ui th.FontSize (if d = p.Today then th.Text else th.TextMuted))) ]))
        let labels =
            p.Periods |> List.mapi (fun r period ->
                let y = headerHeight + top p.Periods r - s.Offset.Y
                Scene.translate 0.0f y
                    (if period.Break then
                        Scene.translate 12.0f 6.0f (Text(Ui.ellipsis ui small (labelWidth - 14.0f) period.Title, Ui.textStyle ui small th.TextMuted))
                     else
                        Group [ Scene.translate 12.0f 14.0f (Text(Ui.ellipsis ui th.FontSize (labelWidth - 14.0f) period.Title, Ui.textStyle ui th.FontSize th.Text))
                                Scene.translate 12.0f 36.0f (Text(Ui.ellipsis ui small (labelWidth - 14.0f) period.Caption, Ui.textStyle ui small th.TextMuted)) ]))
        let cells =
            [ for r, period in List.indexed p.Periods do
                if period.Break then
                    let y = headerHeight + top p.Periods r - s.Offset.Y
                    yield rectangle { bounds labelWidth (y + 2.0f) (float32 days * w - s.Offset.X) (breakHeight - 4.0f); radius 6.0f; fill th.Surface }
                else
                    for d in 0 .. days - 1 do
                        let c = cellRect win days p.Periods s d r
                        let cursor = s.Cursor = Some(d, r)
                        yield rectangle { bounds (c.X + 2.0f) (c.Y + 2.0f) (c.W - 4.0f) (c.H - 4.0f); radius 9.0f; fill th.Surface; stroke (if cursor then th.Focus else th.Border) (if cursor then 2.0f else 1.0f) } ]
        let blocks =
            p.Blocks |> List.map (fun b ->
                let r = blockRect win days p.Periods p.Blocks s b
                let drawn = face ui r.W r.H (s.Selected = Some b.Id) false b
                let label = b.Title + ", " + b.Caption + ", " + (List.item b.Day p.Days) + " " + (List.item b.Period p.Periods).Title
                let described =
                    Semantic({ Semantics.create (id + "/block/" + b.Id) Role.Option label with
                                 Selected = (s.Selected = Some b.Id)
                                 Act = (fun a -> match a with SemanticAction.Activate -> p.OnOpen b.Id | _ -> ()) }, drawn)
                Scene.translate r.X r.Y (if dragged = Some b.Id then Opacity(0.3f, described) else described))
        let ghost =
            match s.Drag with
            | Dragging(block, _, at, _) ->
                match p.Blocks |> List.tryFind (fun b -> b.Id = block) with
                | Some b ->
                    let r = blockRect win days p.Periods p.Blocks s b
                    Group [ (match cellAt win days p.Periods s at with
                             | Some(d, row) ->
                                let c = cellRect win days p.Periods s d row
                                rectangle { bounds (c.X + 2.0f) (c.Y + 2.0f) (c.W - 4.0f) (c.H - 4.0f); radius 9.0f; fill Color.Transparent; stroke th.Indicator 2.0f }
                             | None -> Empty)
                            Scene.translate (at.X - r.W * 0.5f) (at.Y - r.H * 0.5f) (face ui r.W r.H true true b) ]
                | None -> Empty
            | _ -> Empty
        // what scrolls is cut off at the labels and the day heads, which stay
        let drawn =
            Group [ rectangle { bounds 0.0f 0.0f win.X win.Y; fill Color.Transparent }
                    Clip(Rect.create labelWidth headerHeight (max 0.0f (win.X - labelWidth)) (max 0.0f (win.Y - headerHeight)), Group(cells @ blocks))
                    Clip(Rect.create labelWidth 0.0f (max 0.0f (win.X - labelWidth)) headerHeight, Group dayHeads)
                    Clip(Rect.create 0.0f headerHeight labelWidth (max 0.0f (win.Y - headerHeight)), Group labels)
                    ghost
                    Ui.focusRing ui id win.X win.Y 12.0f ]

        // as in the grid, a gesture builds on the state it left itself, not on the one of the frame the button went down in
        let session : (State * bool) voption ref = ref ValueNone
        let pan : (Vec2 * Vec2) voption ref = ref ValueNone
        let handle (e: InputEvent) : bool =
            match e with
            | Scroll d ->
                let dx = d.X * 48.0f - (if ui.State.Shift then d.Y * 48.0f else 0.0f)
                let dy = if ui.State.Shift then 0.0f else -d.Y * 48.0f
                p.OnState(clamp win days p.Periods { s with Offset = Vec2.create (s.Offset.X + dx) (s.Offset.Y + dy) })
                true
            | PointerDown(pt, 0) ->
                ui.Send(ui.Lift(UiMsg.Focus id))
                (match hit win days p.Periods p.Blocks s pt with
                 | OnBlock block ->
                    let b = p.Blocks |> List.find (fun b -> b.Id = block)
                    let next =
                        { s with Selected = Some block; Cursor = Some(b.Day, b.Period); Drag = (if p.OnAdd.IsSome then Drag.press block pt else Idle) }
                    session.Value <- ValueSome(next, (s.Selected = Some block))
                    p.OnState next
                 | OnCell(day, row) ->
                    let again = s.Cursor = Some(day, row) && s.Selected = None
                    p.OnState { s with Cursor = Some(day, row); Selected = None }
                    pan.Value <- ValueSome(pt, s.Offset)
                    if again then p.OnAdd |> Option.iter (fun add -> add day row)
                 | Outside -> pan.Value <- ValueSome(pt, s.Offset))
                true
            | PointerMove pt ->
                match session.Value, pan.Value with
                | ValueSome(current, again), _ ->
                    let moved = { current with Drag = Drag.move [] pt current.Drag }
                    session.Value <- ValueSome(moved, again)
                    if Drag.isDragging moved.Drag then p.OnState moved
                    true
                | ValueNone, ValueSome(origin, offset) ->
                    p.OnState(clamp win days p.Periods { s with Offset = Vec2.create (offset.X + origin.X - pt.X) (offset.Y + origin.Y - pt.Y) })
                    true
                | _ -> false
            | PointerUp(pt, _) ->
                pan.Value <- ValueNone
                match session.Value with
                | ValueSome(current, again) ->
                    session.Value <- ValueNone
                    p.OnState { current with Drag = Idle }
                    (match current.Drag with
                     | Dragging(block, _, _, _) ->
                        match cellAt win days p.Periods current pt, p.Blocks |> List.tryFind (fun b -> b.Id = block) with
                        | Some(day, row), Some b when (day, row) <> (b.Day, b.Period) -> p.OnMove block day row
                        | _ -> ()
                     | _ -> if again then current.Selected |> Option.iter p.OnOpen)
                    true
                | ValueNone -> true
            | _ -> false

        let selected =
            s.Selected
            |> Option.bind (fun block -> p.Blocks |> List.tryFind (fun b -> b.Id = block))
            |> Option.map (fun b -> b.Title + ", " + b.Caption)
        let act (a: SemanticAction) =
            match a with
            | SemanticAction.Activate -> s.Selected |> Option.iter p.OnOpen
            | _ -> ()
        Ui.semantic ui id Role.Grid name (fun x -> { x with Value = defaultArg selected ""; Description = hint }) act (Reactive(handle, drawn))
