namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Wasm.Data

/// Bars over calendar days (a Gantt chart): a plan with its tasks and milestones.  A bar is moved by dragging it, lengthened by dragging its end; the keys do the same.  Days are day numbers
/// (`Dates.days`).  The rows are the application's; the window onto them and the selection are `State`.
module Timeline =

    type Bar =
        { Id: string
          Title: string
          /// the first and the last day, both included
          First: int
          Last: int
          /// 0 to 1
          Progress: float32
          Tone: Shell.Tone
          /// drawn as a diamond on its first day
          Milestone: bool }

    /// `Preview` is where a bar that is being dragged would be: its id, first and last day.
    type State = { Start: float32; DayWidth: float32; ScrollY: float32; Selected: string option; Preview: (string * int * int) option }

    /// The window starts at a day, `dayWidth` pixels a day.
    let start (day: int) : State = { Start = float32 day; DayWidth = 18.0f; ScrollY = 0.0f; Selected = None; Preview = None }

    let headerHeight : float32 = 48.0f
    let rowHeight : float32 = 36.0f
    /// The width of the titles at the left.
    let labelWidth (win: Vec2) : float32 = Scalar.clamp 140.0f 300.0f (win.X * 0.28f)

    let zoom (factor: float32) (s: State) : State = { s with DayWidth = Scalar.clamp 3.0f 48.0f (s.DayWidth * factor) }

    let clamp (win: Vec2) (bars: Bar list) (s: State) : State =
        let most = max 0.0f (float32 bars.Length * rowHeight - (win.Y - headerHeight))
        { s with ScrollY = Scalar.clamp 0.0f most s.ScrollY }

    /// The x of the start of a day.
    let dayX (win: Vec2) (s: State) (day: float32) : float32 = labelWidth win + (day - s.Start) * s.DayWidth

    let private barRect (win: Vec2) (s: State) (i: int) (b: Bar) : Rect =
        let y = headerHeight + float32 i * rowHeight - s.ScrollY + 7.0f
        let x = dayX win s (float32 b.First)
        if b.Milestone then Rect.create (x + s.DayWidth * 0.5f - 11.0f) y 22.0f 22.0f
        else Rect.create x y (max 6.0f (float32 (b.Last - b.First + 1) * s.DayWidth)) 22.0f

    type Hit =
        | OnBar of int
        /// the right end of a bar: dragging it changes the last day
        | OnEnd of int
        | OnRow of int
        | Outside

    let hit (win: Vec2) (bars: Bar list) (s: State) (p: Vec2) : Hit =
        let i = int (floor ((p.Y - headerHeight + s.ScrollY) / rowHeight))
        if p.X < 0.0f || p.X >= win.X || p.Y < headerHeight || p.Y >= win.Y || i < 0 || i >= bars.Length then Outside
        elif p.X < labelWidth win then OnRow i
        else
            let b = List.item i bars
            let r = barRect win s i b
            if p.X < r.X - 2.0f || p.X > r.X + r.W + 6.0f then OnRow i
            elif not b.Milestone && p.X > r.X + r.W - 6.0f then OnEnd i
            else OnBar i

    type Key =
        | Moved of State
        /// the bar `id` now runs from `first` to `last`
        | Changed of id: string * first: int * last: int
        | Open of string
        | Ignored

    /// Up and Down select a bar, Left and Right move it a day (with Shift: its end), Enter opens it, Page Up and Page Down go two weeks back and on, `+` and `-` zoom.
    let key (win: Vec2) (bars: Bar list) (shift: bool) (name: string) (s: State) : Key =
        let index = s.Selected |> Option.bind (fun id -> bars |> List.tryFindIndex (fun b -> b.Id = id))
        let select (i: int) =
            let i = max 0 (min (bars.Length - 1) i)
            let b = List.item i bars
            let top = float32 i * rowHeight
            let room = win.Y - headerHeight
            let y = if top < s.ScrollY then top elif top + rowHeight > s.ScrollY + room then top + rowHeight - room else s.ScrollY
            let span = (win.X - labelWidth win) / s.DayWidth
            let start = if float32 b.First < s.Start || float32 b.First > s.Start + span - 1.0f then float32 b.First - 3.0f else s.Start
            Moved(clamp win bars { s with Selected = Some b.Id; ScrollY = y; Start = start })
        let shifted (by: int) =
            match index with
            | Some i ->
                let b = List.item i bars
                if shift then (if b.Milestone || b.Last + by < b.First then Ignored else Changed(b.Id, b.First, b.Last + by))
                else Changed(b.Id, b.First + by, b.Last + by)
            | None -> Ignored
        match name with
        | "PageUp" -> Moved { s with Start = s.Start - 14.0f }
        | "PageDown" -> Moved { s with Start = s.Start + 14.0f }
        | "+" -> Moved(zoom 1.3f s)
        | "-" -> Moved(zoom (1.0f / 1.3f) s)
        | _ when bars.IsEmpty -> Ignored
        | "Up" -> select (match index with Some i -> i - 1 | None -> 0)
        | "Down" -> select (match index with Some i -> i + 1 | None -> 0)
        | "Left" -> shifted -1
        | "Right" -> shifted 1
        | "Enter" -> (match s.Selected with Some id -> Open id | None -> Ignored)
        | _ -> Ignored

    type Props =
        { Bars: Bar list
          State: State
          Size: Vec2
          Today: int
          OnState: State -> unit
          /// a bar was dragged or keyed to these days: once for a gesture
          OnChange: string -> int -> int -> unit
          OnOpen: string -> unit }

    let private hint = "Up and Down select, Left and Right move by a day, with Shift the end; Page Up and Page Down scroll, plus and minus zoom."

    let view (ui: Ui<'m>) (id: string) (name: string) (p: Props) : Scene =
        let th = ui.Theme
        let win = p.Size
        let s = clamp win p.Bars p.State
        let left = labelWidth win
        let small = th.FontSize - 3.0f
        let firstDay = int (floor s.Start)
        let lastDay = firstDay + int ((win.X - left) / s.DayWidth) + 2
        let x (day: int) = dayX win s (float32 day)
        let body = max 0.0f (win.Y - headerHeight)
        let ruler =
            Group [
                for d in firstDay .. lastDay do
                    let _, month, dom = Dates.civil d
                    if s.DayWidth >= 12.0f && Dates.isWeekend d then
                        yield rectangle { bounds (x d) headerHeight s.DayWidth body; fill (Color.withAlpha 0.35f th.SurfaceRaised) }
                    // the month the window starts in is named too, unless the next month's name is close by
                    let year, _, _ = Dates.civil d
                    let _, later, _ = Dates.civil (d + int (90.0f / s.DayWidth))
                    if dom = 1 || (d = firstDay && later = month) then
                        yield Scene.translate (max left (x d) + 6.0f) 7.0f (Text(Dates.monthNames.[month - 1] + " " + string year, Ui.textStyle ui small th.Text))
                    if dom = 1 then yield rectangle { bounds (x d) 0.0f 1.0f win.Y; fill th.Border }
                    elif Dates.weekday d = 0 then yield rectangle { bounds (x d) 28.0f 1.0f (win.Y - 28.0f); fill (Color.withAlpha 0.5f th.Border) }
                    // numbers of days where they fit, else of Mondays
                    if s.DayWidth >= 20.0f || (Dates.weekday d = 0 && s.DayWidth >= 4.0f) then
                        yield Scene.translate (x d + 3.0f) 29.0f (Text(string dom, Ui.textStyle ui small th.TextMuted))
                if p.Today >= firstDay && p.Today <= lastDay then
                    let tx = x p.Today + s.DayWidth * 0.5f
                    yield rectangle { bounds (tx - 1.0f) 26.0f 2.0f (win.Y - 26.0f); fill th.Danger } ]
        let rows = p.Bars |> List.mapi (fun i b -> i, b) |> List.filter (fun (i, _) ->
                        let top = float32 i * rowHeight - s.ScrollY
                        top + rowHeight > 0.0f && top < body)
        let barScene (i: int, b: Bar) : Scene =
            let b =
                match s.Preview with
                | Some(id, first, last) when id = b.Id -> { b with First = first; Last = last }
                | _ -> b
            let r = barRect win s i b
            let tone = if b.Tone = Shell.Neutral then th.Indicator else Shell.toneAccent th b.Tone
            let chosen = s.Selected = Some b.Id
            let drawn =
                if b.Milestone then
                    let cx, cy = r.X + 11.0f, r.Y + 11.0f
                    let line (a: float32 * float32) (z: float32 * float32) =
                        Shape(Path(LineSdf(Vec2.create (fst a) (snd a), Vec2.create (fst z) (snd z), (if chosen then 3.5f else 2.5f)), Solid (if chosen then th.Focus else tone), None, None))
                    Group [ rectangle { bounds (cx - 5.0f) (cy - 5.0f) 10.0f 10.0f; radius 2.0f; fill tone }
                            line (cx, cy - 9.0f) (cx + 9.0f, cy); line (cx + 9.0f, cy) (cx, cy + 9.0f); line (cx, cy + 9.0f) (cx - 9.0f, cy); line (cx - 9.0f, cy) (cx, cy - 9.0f) ]
                else
                    let done' = r.W * Scalar.clamp 0.0f 1.0f b.Progress
                    Group [ rectangle { bounds r.X r.Y r.W r.H; radius 6.0f; fill (Color.withAlpha 0.32f tone); stroke (if chosen then th.Focus else tone) (if chosen then 2.0f else 1.0f) }
                            (if done' > 0.0f then rectangle { bounds r.X r.Y (max 6.0f done') r.H; radius 6.0f; fill tone } else Empty) ]
            Semantic({ Semantics.create (id + "/bar/" + b.Id) Role.Option (b.Title + ", " + Dates.long b.First + " to " + Dates.long b.Last) with Selected = chosen }, drawn)
        let labels =
            Group (rows |> List.map (fun (i, b) ->
                let y = headerHeight + float32 i * rowHeight - s.ScrollY
                Group [ rectangle { bounds 0.0f y left rowHeight; fill (if s.Selected = Some b.Id then th.SurfaceRaised else th.Surface) }
                        Scene.translate 14.0f (y + (rowHeight - th.FontSize * 1.2f) * 0.5f) (Text(Ui.ellipsis ui th.FontSize (left - 24.0f) b.Title, Ui.textStyle ui th.FontSize th.Text))
                        rectangle { bounds 0.0f (y + rowHeight - 1.0f) win.X 1.0f; fill (Color.withAlpha 0.6f th.Border) } ]))
        let drawn =
            Group [
                rectangle { bounds 0.0f 0.0f win.X win.Y; radius th.Radius; fill th.Surface }
                Clip(Rect.create left 0.0f (max 0.0f (win.X - left)) win.Y, ruler)
                Clip(Rect.create 0.0f headerHeight win.X body, labels)
                Clip(Rect.create left headerHeight (max 0.0f (win.X - left)) body, Group (rows |> List.map barScene))
                rectangle { bounds 0.0f (headerHeight - 1.0f) win.X 1.0f; fill th.Border }
                rectangle { bounds (left - 1.0f) 0.0f 1.0f win.Y; fill th.Border }
                rectangle { bounds 0.5f 0.5f (win.X - 1.0f) (win.Y - 1.0f); radius th.Radius; stroke th.Border 1.0f }
                Ui.focusRing ui id win.X win.Y th.Radius ]

        // a drag of a bar, of its end, or of the empty chart (which scrolls).  The handler of the press frame hears every move, so what it was given is what was there at the press: a change
        // is the whole distance from there, shown as a preview and told once, at the release
        let drag : (Vec2 * State * Hit) voption ref = ref ValueNone
        let preview : (string * int * int) option ref = ref None
        let handle (e: InputEvent) : bool =
            match e with
            | Scroll d ->
                if ui.State.Shift || d.X <> 0.0f then p.OnState { s with Start = s.Start + (d.X - d.Y) * 3.0f }
                else p.OnState(clamp win p.Bars { s with ScrollY = s.ScrollY - d.Y * 36.0f })
                true
            | PointerDown(pt, 0) ->
                ui.Send(ui.Lift(UiMsg.Focus id))
                let h = hit win p.Bars s pt
                (match h with
                 | OnBar i | OnEnd i | OnRow i ->
                    let b = List.item i p.Bars
                    if s.Selected = Some b.Id && h = OnRow i && pt.X < left then p.OnOpen b.Id
                    else p.OnState { s with Selected = Some b.Id }
                    drag.Value <- ValueSome(pt, { s with Selected = Some b.Id }, h)
                 | Outside -> drag.Value <- ValueSome(pt, s, h))
                true
            | PointerMove pt ->
                match drag.Value with
                | ValueNone -> false
                | ValueSome(origin, at, h) ->
                    let days = int (floor ((pt.X - origin.X) / at.DayWidth + 0.5f))
                    let show (b: Bar) (first: int) (last: int) =
                        let next = if first = b.First && last = b.Last then None else Some(b.Id, first, last)
                        if next <> preview.Value then
                            preview.Value <- next
                            p.OnState { at with Preview = next }
                    (match h with
                     | OnBar i ->
                        let b = List.item i p.Bars
                        show b (b.First + days) (b.Last + days)
                     | OnEnd i ->
                        let b = List.item i p.Bars
                        show b b.First (max b.First (b.Last + days))
                     | OnRow _ | Outside -> p.OnState(clamp win p.Bars { at with Start = at.Start - (pt.X - origin.X) / at.DayWidth; ScrollY = at.ScrollY - (pt.Y - origin.Y) }))
                    true
            | PointerUp _ when drag.Value.IsSome ->
                (match drag.Value, preview.Value with
                 | ValueSome(_, at, _), Some(bar, first, last) ->
                    p.OnState { at with Preview = None }
                    p.OnChange bar first last
                 | _ -> ())
                drag.Value <- ValueNone
                preview.Value <- None
                true
            | _ -> false

        let selected =
            s.Selected |> Option.bind (fun i -> p.Bars |> List.tryFind (fun b -> b.Id = i))
            |> Option.map (fun b -> b.Title + ", " + Dates.long b.First + " to " + Dates.long b.Last)
        let act (a: SemanticAction) =
            match a with
            | SemanticAction.Activate -> s.Selected |> Option.iter p.OnOpen
            | _ -> ()
        Ui.semantic ui id Role.Grid name (fun x -> { x with Value = defaultArg selected ""; Description = hint }) act (Reactive(handle, drawn))
