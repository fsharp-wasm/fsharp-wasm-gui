namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Graphics.Interact

/// A board of columns and cards: the stages of a pipeline, a sprint.  A card is dragged to another place with the pointer, or moved with Shift and the arrows.  The columns and cards
/// are the application's, given again for every frame; where the board is scrolled, what is selected and what is being dragged are `State`, which the application keeps.  What a move
/// does to the data is the application's too: it is told the card, the column and the place among the other cards.
///
/// The arithmetic is separate from the drawing (`cardRect`, `hit`, `slots`, `target`, `key` are plain functions), so that it is tested without a canvas.
module Board =

    type Card =
        { Id: string
          Title: string
          Caption: string
          Tags: Shell.Chip list
          /// whose it is: an avatar at the foot ("" none)
          Who: string
          /// an estimate or a figure at the foot ("" none)
          Points: string
          /// colours the edge of the card: overdue, at risk (`Neutral`: no edge)
          Tone: Shell.Tone }

    /// `Limit` is how many cards the column should hold at most (0: no limit); one that holds more says so.
    type Column = { Id: string; Title: string; Limit: int; Cards: Card list }

    type State = { Offset: Vec2; Selected: string option; Drag: Session<string> }

    let start : State = { Offset = Vec2.Zero; Selected = None; Drag = Idle }

    let gap : float32 = 12.0f
    let headerHeight : float32 = 46.0f
    let cardHeight : float32 = 108.0f
    let private cardGap : float32 = 8.0f
    let private inset : float32 = 8.0f

    /// The columns share the width of the board, between a least and a most; narrower boards scroll.
    let columnWidth (win: Vec2) (columns: Column list) : float32 =
        let n = float32 (max 1 columns.Length)
        Scalar.clamp 220.0f 340.0f ((win.X - (n - 1.0f) * gap) / n)

    let private contentSize (win: Vec2) (columns: Column list) : Vec2 =
        let w = columnWidth win columns
        let n = float32 columns.Length
        let longest = columns |> List.fold (fun most c -> max most c.Cards.Length) 0
        Vec2.create (n * w + max 0.0f (n - 1.0f) * gap) (headerHeight + float32 (longest + 1) * (cardHeight + cardGap) + inset)

    /// The state with its offset inside the board: after a resize, after cards went.
    let clamp (win: Vec2) (columns: Column list) (s: State) : State =
        let content = contentSize win columns
        { s with Offset = Vec2.create (Scalar.clamp 0.0f (max 0.0f (content.X - win.X)) s.Offset.X) (Scalar.clamp 0.0f (max 0.0f (content.Y - win.Y)) s.Offset.Y) }

    let private columnX (win: Vec2) (columns: Column list) (s: State) (c: int) : float32 = float32 c * (columnWidth win columns + gap) - s.Offset.X

    /// Where the card `i` of the column `c` is, in the board's coordinates.
    let cardRect (win: Vec2) (columns: Column list) (s: State) (c: int) (i: int) : Rect =
        Rect.create (columnX win columns s c + inset) (headerHeight + float32 i * (cardHeight + cardGap) - s.Offset.Y)
                    (columnWidth win columns - 2.0f * inset) cardHeight

    /// The column and the place of a card.
    let find (columns: Column list) (id: string) : (int * int) option =
        columns
        |> List.mapi (fun c col -> col.Cards |> List.tryFindIndex (fun k -> k.Id = id) |> Option.map (fun i -> c, i))
        |> List.tryPick (fun x -> x)

    type Hit =
        | OnCard of column: int * index: int
        | OnColumn of column: int
        | Outside

    let hit (win: Vec2) (columns: Column list) (s: State) (p: Vec2) : Hit =
        let w = columnWidth win columns
        let c = int (floor ((p.X + s.Offset.X) / (w + gap)))
        if p.X < 0.0f || p.Y < 0.0f || p.X >= win.X || p.Y >= win.Y || c < 0 || c >= columns.Length || p.X - columnX win columns s c >= w then Outside
        else
            let n = (List.item c columns).Cards.Length
            let i = int (floor ((p.Y - headerHeight + s.Offset.Y) / (cardHeight + cardGap)))
            if p.Y >= headerHeight && i >= 0 && i < n && Rect.contains p (cardRect win columns s c i) then OnCard(c, i) else OnColumn c

    // a slot's id names a column and a place in it
    let private stride = 100000

    /// Where a card can be dropped: before and after every card, and in the room under the last one.
    let slots (win: Vec2) (columns: Column list) (s: State) : Slot list =
        columns
        |> List.mapi (fun c col ->
            let cards = col.Cards |> List.mapi (fun i _ -> { Id = c * stride + i; Bounds = cardRect win columns s c i; Flow = Down; Nests = false })
            let below = cardRect win columns s c col.Cards.Length
            let rest = { Id = c * stride + col.Cards.Length; Bounds = Rect.create below.X below.Y below.W (max cardHeight (win.Y - below.Y)); Flow = Down; Nests = false }
            cards @ [ rest ])
        |> List.concat

    /// What a drop means for a card: the column, and the place counted among the other cards of that column.
    let target (columns: Column list) (card: string) (drop: Drop) : (string * int) option =
        let c, i = drop.Target / stride, drop.Target % stride
        List.tryItem c columns
        |> Option.map (fun col ->
            let at = min col.Cards.Length (if drop.Position = After then i + 1 else i)
            let held = col.Cards |> List.tryFindIndex (fun k -> k.Id = card)
            col.Id, (match held with Some k when k < at -> at - 1 | _ -> at))

    /// Scrolled so that the card is in view, by the least that does it.
    let reveal (win: Vec2) (columns: Column list) (id: string) (s: State) : State =
        match find columns id with
        | None -> s
        | Some(c, i) ->
            let r = cardRect win columns s c i
            let w = columnWidth win columns
            let left = r.X - inset
            let dx = if left < 0.0f then left elif left + w > win.X then min left (left + w - win.X) else 0.0f
            let dy = if r.Y < headerHeight then r.Y - headerHeight elif r.Y + r.H > win.Y then r.Y + r.H + inset - win.Y else 0.0f
            clamp win columns { s with Offset = Vec2.create (s.Offset.X + dx) (s.Offset.Y + dy) }

    type Key =
        | Moved of State
        /// Shift and an arrow: the card goes to that column and place
        | Move of card: string * column: string * index: int
        | Open of string
        | Ignored

    /// The keys of a board: the arrows move the selection from card to card and column to column, with Shift they move the card; Enter opens it.
    let key (win: Vec2) (columns: Column list) (shift: bool) (name: string) (s: State) : Key =
        let cardsOf (c: int) = (List.item c columns).Cards
        let select (c: int) (i: int) =
            let cards = cardsOf c
            let id = (List.item (max 0 (min (cards.Length - 1) i)) cards).Id
            Moved(reveal win columns id { s with Selected = Some id })
        // the next column, in the direction of `by`, that holds a card
        let rec neighbour (c: int) (by: int) =
            let n = c + by
            if n < 0 || n >= columns.Length then None elif (cardsOf n).IsEmpty then neighbour n by else Some n
        match s.Selected |> Option.bind (fun id -> find columns id |> Option.map (fun at -> id, at)) with
        | None ->
            match name, columns |> List.tryFindIndex (fun c -> not c.Cards.IsEmpty) with
            | ("Up" | "Down" | "Left" | "Right"), Some c -> select c 0
            | _ -> Ignored
        | Some(id, (c, i)) ->
            let to' (column: int) (index: int) = Move(id, (List.item column columns).Id, index)
            match name with
            | "Up" when shift -> if i > 0 then to' c (i - 1) else Ignored
            | "Down" when shift -> if i < (cardsOf c).Length - 1 then to' c (i + 1) else Ignored
            | "Left" when shift -> if c > 0 then to' (c - 1) (cardsOf (c - 1)).Length else Ignored
            | "Right" when shift -> if c < columns.Length - 1 then to' (c + 1) (cardsOf (c + 1)).Length else Ignored
            | "Up" -> select c (i - 1)
            | "Down" -> select c (i + 1)
            | "Left" -> (match neighbour c -1 with Some n -> select n i | None -> Ignored)
            | "Right" -> (match neighbour c 1 with Some n -> select n i | None -> Ignored)
            | "Enter" -> Open id
            | _ -> Ignored

    type Props =
        { Columns: Column list
          State: State
          Size: Vec2
          OnState: State -> unit
          /// a card was dropped or moved: the column, and the place among the other cards
          OnMove: string -> string -> int -> unit
          /// the selected card was pressed again, or Enter
          OnOpen: string -> unit
          /// a button at the head of each column that adds a card to it
          OnAdd: (string -> unit) option }

    let private face (ui: Ui<'m>) (width: float32) (selected: bool) (lifted: bool) (k: Card) : Scene =
        let th = ui.Theme
        let inner = width - 28.0f
        let small = th.FontSize - 2.0f
        let tags, _ =
            k.Tags |> List.fold (fun (placed, x) chip ->
                let s, w = Shell.pill ui chip
                // tags that do not fit beside the avatar are left out
                if x + w > inner - 34.0f then placed, x else Scene.translate (14.0f + x) 74.0f s :: placed, x + w + 6.0f) ([], 0.0f)
        let points = if k.Points = "" then 0.0f else Ui.textWidth ui small k.Points + 8.0f
        Group [
            (if lifted then rectangle { bounds 0.0f 0.0f width cardHeight; radius 10.0f; fill th.SurfaceRaised; stroke th.Focus 1.5f; shadow 0 14 30 (rgba 0 0 0 130) }
             else rectangle { bounds 0.0f 0.0f width cardHeight; radius 10.0f; fill th.SurfaceRaised; stroke (if selected then th.Focus else th.Border) (if selected then 2.0f else 1.0f); shadow 0 2 6 (rgba 0 0 0 50) })
            (if k.Tone = Shell.Neutral then Empty else rectangle { bounds 0.0f 12.0f 3.0f (cardHeight - 24.0f); radius 1.5f; fill (Shell.toneAccent th k.Tone) })
            Scene.translate 14.0f 11.0f (Text(Ui.ellipsis ui th.FontSize inner k.Title, Ui.textStyle ui th.FontSize th.Text))
            Scene.translate 14.0f 34.0f (Text(Ui.ellipsis ui small inner k.Caption, Ui.textStyle ui small th.TextMuted))
            Group tags
            (if k.Points = "" then Empty
             else Scene.translate (width - 14.0f - points - (if k.Who = "" then 0.0f else 32.0f)) 79.0f (Text(k.Points, Ui.textStyle ui small th.TextMuted)))
            (if k.Who = "" then Empty else Scene.translate (width - 38.0f) 74.0f (Avatar.view ui 24.0f k.Who)) ]

    let private hint = "Arrow keys select a card, Shift and an arrow move it, Enter opens it."

    /// The board, as a grid named `name`.
    let view (ui: Ui<'m>) (id: string) (name: string) (p: Props) : Scene =
        let th = ui.Theme
        let win = p.Size
        let s = clamp win p.Columns p.State
        let w = columnWidth win p.Columns
        let dragged = Drag.payload s.Drag
        // the "+" of the columns are one stop of Tab, as the tools of a toolbar are: the one the keyboard is on, else the column of the selected card, else the first in view
        let ids = p.Columns |> List.map (fun c -> c.Id)
        let addId (column: string) = id + "/add/" + column
        let inView (c: int) = columnX win p.Columns s c >= 0.0f && columnX win p.Columns s c + w <= win.X + 1.0f
        let tabbable =
            ids |> List.tryFindIndex (fun c -> Ui.isFocused ui (addId c))
            |> Option.orElseWith (fun () -> s.Selected |> Option.bind (find p.Columns) |> Option.map fst |> Option.filter inView)
            |> Option.defaultWith (fun () -> ids |> List.indexed |> List.tryFind (fun (c, _) -> inView c) |> Option.map fst |> Option.defaultValue 0)
        let goAdd (c: int) =
            match List.tryItem c ids with
            | Some column ->
                let left = float32 c * (w + gap)
                let offset = if left < s.Offset.X then left elif left + w > s.Offset.X + win.X then left + w - win.X else s.Offset.X
                Ui.focusOn ui (addId column)
                p.OnState(clamp win p.Columns { s with Offset = Vec2.create offset s.Offset.Y })
            | None -> ()
        let columns =
            p.Columns |> List.mapi (fun c col ->
                let x = columnX win p.Columns s c
                if x + w < 0.0f || x > win.X then Empty
                else
                    let count = col.Cards.Length
                    let over = col.Limit > 0 && count > col.Limit
                    let tally, tallyWidth =
                        Shell.pill ui { Text = (if col.Limit > 0 then string count + " / " + string col.Limit else string count); Tone = (if over then Shell.Warn else Shell.Neutral) }
                    let add =
                        match p.OnAdd with
                        | None -> Empty
                        | Some add ->
                            let aid = addId col.Id
                            let act (a: SemanticAction) =
                                match a with
                                | SemanticAction.Activate -> add col.Id
                                | SemanticAction.Decrement -> goAdd (c - 1)
                                | SemanticAction.Increment -> goAdd (c + 1)
                                | SemanticAction.First -> goAdd 0
                                | SemanticAction.Last -> goAdd (ids.Length - 1)
                                | _ -> ()
                            let plus =
                                Group [ rectangle { bounds 0.0f 0.0f 28.0f 28.0f; radius 8.0f; fill (if Ui.isHover ui aid then th.SurfaceRaised else Color.Transparent) }
                                        rectangle { bounds 8.0f 13.0f 12.0f 2.0f; radius 1.0f; fill th.Text }
                                        rectangle { bounds 13.0f 8.0f 2.0f 12.0f; radius 1.0f; fill th.Text }
                                        Ui.focusRing ui aid 28.0f 28.0f 8.0f ]
                            Scene.translate (w - 36.0f) 9.0f
                                (Ui.semantic ui aid Role.Button ("Add to " + col.Title) (fun x -> { x with Focusable = (c = tabbable) }) act
                                    (Ui.interactive ui aid (fun () -> add col.Id) plus))
                    let cards =
                        col.Cards |> List.mapi (fun i k ->
                            let r = cardRect win p.Columns s c i
                            if r.Y + r.H < headerHeight || r.Y > win.Y then Empty
                            else
                                let drawn = face ui r.W (s.Selected = Some k.Id) false k
                                let described = Semantic({ Semantics.create (id + "/card/" + k.Id) Role.Option (k.Title + ", " + k.Caption) with
                                                             Selected = (s.Selected = Some k.Id)
                                                             Act = (fun a -> match a with SemanticAction.Activate -> p.OnOpen k.Id | _ -> ()) }, drawn)
                                Scene.translate r.X r.Y (if dragged = Some k.Id then Opacity(0.3f, described) else described))
                    Semantic(Semantics.create (id + "/column/" + col.Id) Role.ListBox (col.Title + ", " + string count + " cards"),
                             Group [ Scene.translate x 0.0f
                                        (Group [ rectangle { bounds 0.0f 0.0f w win.Y; radius 14.0f; fill th.Surface; stroke (if over then Shell.toneAccent th Shell.Warn else th.Border) 1.0f }
                                                 Scene.translate 16.0f 13.0f (Text(Ui.ellipsis ui th.FontSize (w - tallyWidth - 76.0f) col.Title, Ui.textStyle ui th.FontSize th.Text))
                                                 Scene.translate (w - tallyWidth - (if p.OnAdd.IsSome then 42.0f else 12.0f)) 11.0f tally
                                                 add ])
                                     Clip(Rect.create 0.0f headerHeight win.X (max 0.0f (win.Y - headerHeight - 4.0f)), Group cards) ]))
        let ghost =
            match s.Drag with
            | Dragging(card, origin, at, over) ->
                match find p.Columns card with
                | Some(c, i) ->
                    let k = List.item i (List.item c p.Columns).Cards
                    let r = cardRect win p.Columns s c i
                    Group [ (match over with
                             | Some d -> rectangle { bounds d.Mark.X (d.Mark.Y - (if d.Position = After then -cardGap * 0.5f else cardGap * 0.5f)) d.Mark.W d.Mark.H; radius 1.5f; fill th.Indicator }
                             | None -> Empty)
                            Scene.translate (at.X - (origin.X - r.X)) (at.Y - (origin.Y - r.Y)) (face ui r.W true true k) ]
                | None -> Empty
            | _ -> Empty
        let drawn =
            Group [ rectangle { bounds 0.0f 0.0f win.X win.Y; fill Color.Transparent }
                    (if p.OnAdd.IsSome then Semantic(Semantics.create (id + "/add") Role.Toolbar "Add a card", Empty) else Empty)
                    Clip(Rect.create 0.0f 0.0f win.X win.Y, Group (columns @ [ ghost ]))
                    Ui.focusRing ui id win.X win.Y 14.0f ]

        // as in the grid, a gesture builds on the state it left itself, not on the one of the frame the button went down in
        let session : (State * bool) voption ref = ref ValueNone
        let pan : (Vec2 * Vec2) voption ref = ref ValueNone
        let handle (e: InputEvent) : bool =
            match e with
            | Scroll d ->
                let dx = d.X * 48.0f - (if ui.State.Shift then d.Y * 48.0f else 0.0f)
                let dy = if ui.State.Shift then 0.0f else -d.Y * 48.0f
                p.OnState(clamp win p.Columns { s with Offset = Vec2.create (s.Offset.X + dx) (s.Offset.Y + dy) })
                true
            | PointerDown(pt, 0) ->
                ui.Send(ui.Lift(UiMsg.Focus id))
                (match hit win p.Columns s pt with
                 | OnCard(c, i) ->
                    let card = (List.item i (List.item c p.Columns).Cards).Id
                    let next = { s with Selected = Some card; Drag = Drag.press card pt }
                    session.Value <- ValueSome(next, (s.Selected = Some card))
                    p.OnState next
                 | OnColumn _ | Outside -> pan.Value <- ValueSome(pt, s.Offset))
                true
            | PointerMove pt ->
                match session.Value, pan.Value with
                | ValueSome(current, again), _ ->
                    let moved = { current with Drag = Drag.move (slots win p.Columns current) pt current.Drag }
                    session.Value <- ValueSome(moved, again)
                    if Drag.isDragging moved.Drag then p.OnState moved
                    true
                | ValueNone, ValueSome(origin, offset) ->
                    p.OnState(clamp win p.Columns { s with Offset = Vec2.create (offset.X + origin.X - pt.X) (offset.Y + origin.Y - pt.Y) })
                    true
                | _ -> false
            | PointerUp _ ->
                pan.Value <- ValueNone
                match session.Value with
                | ValueSome(current, again) ->
                    session.Value <- ValueNone
                    p.OnState { current with Drag = Idle }
                    (match Drag.release current.Drag with
                     | Some(card, drop) ->
                        match target p.Columns card drop with
                        | Some(column, index) when find p.Columns card |> Option.map (fun (c, i) -> (List.item c p.Columns).Id, i) <> Some(column, index) -> p.OnMove card column index
                        | _ -> ()
                     | None -> if again && not (Drag.isDragging current.Drag) then current.Selected |> Option.iter p.OnOpen)
                    true
                | ValueNone -> true
            | _ -> false

        let selected =
            s.Selected
            |> Option.bind (fun card -> find p.Columns card |> Option.map (fun (c, i) -> (List.item i (List.item c p.Columns).Cards).Title + ", in " + (List.item c p.Columns).Title))
        let act (a: SemanticAction) =
            match a with
            | SemanticAction.Activate -> s.Selected |> Option.iter p.OnOpen
            | _ -> ()
        Ui.semantic ui id Role.Grid name (fun x -> { x with Value = defaultArg selected ""; Description = hint }) act (Reactive(handle, drawn))
