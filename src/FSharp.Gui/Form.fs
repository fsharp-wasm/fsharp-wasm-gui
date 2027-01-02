namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Wasm.Data
open FSharp.Wasm.Edit

/// The fields of a record, in as many columns as the width holds (one on a phone, up to three), in sections and with the rarely needed ones behind "More": lines of text edited in place with a caret, choices that open a list, dates picked from a month or typed, switches, and links that the application picks.  The values are the
/// application's; which field is written or which list is open is `State`.  The application hands the keys and the typed text to `key` and `typed` while a field is written.
module Form =

    type Kind =
        | Line
        /// one of these; "" (none) can be chosen too when the list holds it
        | Choice of options: string list
        | Flag
        /// the application asks for the value (a link to another record); the field is a button
        | Pick
        /// a date, "" or `yyyy-mm-dd`: picked from a month (which `today` marks) or typed; the application reads what was typed
        | Day of today: int
        | ReadOnly

    type Field =
        { Id: string
          Label: string
          Value: string
          Kind: Kind
          /// said under the field when there is no error: the format, what it is for
          Hint: string
          /// why the value is not accepted ("" it is)
          Error: string
          /// a section begins at this field, under this heading; "" none
          Heading: string
          /// rarely needed: behind "More" until that is pressed (a field with an error is shown all the same)
          More: bool }

    let field (id: string) (label: string) (kind: Kind) (value: string) : Field =
        { Id = id; Label = label; Value = value; Kind = kind; Hint = ""; Error = ""; Heading = ""; More = false }

    type State =
        { Editing: (string * TextBuf) option
          /// the choice whose list, or the date whose calendar, is open
          Open: string option
          /// the month the open calendar was paged to (its first day); none: the month of the date
          Month: int option
          /// the rarely needed fields are shown
          More: bool }

    let start : State = { Editing = None; Open = None; Month = None; More = false }

    let private shown (s: State) (f: Field) : bool = s.More || not f.More || f.Error <> ""

    let private written (kind: Kind) : bool =
        match kind with
        | Line | Day _ -> true
        | _ -> false

    type Key =
        | Stay of State
        /// the text of a field is finished: the application takes it (and may refuse it with an `Error`)
        | Commit of field: string * value: string * State
        | Ignored

    /// Write the field `f` next: with all of its text selected, so that typing replaces it.  A date is written beside its open calendar.
    let edit (f: Field) : State =
        { start with Editing = Some(f.Id, TextBuf.selectedAll f.Value); Open = (match f.Kind with Day _ -> Some f.Id | _ -> None) }

    /// The keys while a field is written or a list is open: Enter finishes, Escape leaves it as it was, Tab (with Shift: back) finishes and writes the next line.
    let key (fields: Field list) (shift: bool) (name: string) (s: State) : Key =
        // what is shown stays shown
        let keep (next: State) = { next with More = s.More }
        match s.Editing, s.Open with
        | Some(id, buf), _ ->
            match name with
            | "Escape" -> Stay(keep start)
            | "Enter" -> Commit(id, buf.Text, keep start)
            | "Tab" ->
                let lines = fields |> List.filter (fun f -> written f.Kind && shown s f)
                let next =
                    match lines |> List.tryFindIndex (fun f -> f.Id = id) with
                    | Some i -> List.tryItem (i + (if shift then -1 else 1)) lines
                    | None -> None
                Commit(id, buf.Text, keep (match next with Some f -> edit f | None -> start))
            | _ ->
                match TextBuf.key shift name buf with
                | Some b -> Stay { s with Editing = Some(id, b) }
                | None -> Ignored
        | None, Some _ -> if name = "Escape" then Stay(keep start) else Ignored
        | None, None -> Ignored

    let typed (text: string) (s: State) : State =
        match s.Editing with
        | Some(id, buf) -> { s with Editing = Some(id, TextBuf.typed text buf) }
        | None -> s

    type Props =
        { Fields: Field list
          State: State
          Width: float32
          OnState: State -> unit
          OnCommit: string -> string -> unit
          OnPick: string -> unit }

    let private optionHeight : float32 = 30.0f

    let private button (ui: Ui<'m>) (fid: string) (name: string) (role: Role) (selected: bool) (onPress: unit -> unit) (face: Scene) (value: string) : Scene =
        // a field that looks like a text box here is one that is not written yet
        let shown (x: Semantics) = let x = { x with Value = value; Selected = selected } in if role = Role.TextBox then Ui.closed x else x
        Ui.semantic ui fid role name shown (fun a -> match a with SemanticAction.Activate -> onPress () | _ -> ())
            (Ui.interactive ui fid onPress face)

    let private stroked (a: float32 * float32) (b: float32 * float32) (color: Color) : Scene =
        Shape(Path(LineSdf(Vec2.create (fst a) (snd a), Vec2.create (fst b) (snd b), 1.8f), Solid color, None, None))

    let private weeks = 6
    let private weekdayHeight : float32 = 20.0f
    /// The calendar's height with rows of `h`: the paging line, the names of the days, six weeks and the line under them.
    let private calendarHeight (h: float32) : float32 = h * float32 (weeks + 2) + weekdayHeight + 8.0f

    /// A month to pick a day from, paged by months and years; the chosen day is filled, today is framed.
    let private calendar (ui: Ui<'m>) (fid: string) (p: Props) (f: Field) (today: int) (chosen: int option) : Scene =
        let th = ui.Theme
        let h = th.ControlHeight
        let month = p.State.Month |> Option.defaultValue (Dates.monthStart (defaultArg chosen today))
        let year, m, _ = Dates.civil month
        let width = p.Width - 8.0f
        let cell = width / 7.0f
        let label (rid: string) (name: string) (selected: bool) (framed: bool) (w: float32) (text: string) (press: unit -> unit) =
            let hot = Ui.isHover ui rid
            button ui rid name Role.Button selected press
                (Group [ rectangle { bounds 1.0f 1.0f (w - 2.0f) (h - 2.0f); radius 6.0f
                                     fill (if selected then th.Accent elif hot then th.SurfaceRaised else Color.Transparent)
                                     stroke (if framed then th.Control else Color.Transparent) 1.0f }
                         Scene.translate ((w - Ui.textWidth ui th.FontSize text) * 0.5f) ((h - th.FontSize * 1.2f) * 0.5f) (Text(text, Ui.textStyle ui th.FontSize (if selected then th.OnAccent else th.Text))) ]) ""
        let page (months: int) = fun () -> p.OnState { p.State with Month = Some(Dates.addMonths months month) }
        let pick (value: string) = fun () ->
            p.OnState { start with More = p.State.More }
            p.OnCommit f.Id value
        let title = Dates.monthNames.[m - 1] + " " + string year
        let header =
            Group [ label (fid + "/year-back") "A year back" false false cell "«" (page -12)
                    Scene.translate cell 0.0f (label (fid + "/back") "Month before" false false cell "‹" (page -1))
                    Scene.translate ((width - Ui.textWidth ui th.FontSize title) * 0.5f) ((h - th.FontSize * 1.2f) * 0.5f) (Text(title, Ui.textStyle ui th.FontSize th.Text))
                    Scene.translate (width - 2.0f * cell) 0.0f (label (fid + "/next") "Month after" false false cell "›" (page 1))
                    Scene.translate (width - cell) 0.0f (label (fid + "/year-next") "A year on" false false cell "»" (page 12)) ]
        let names =
            [ for i in 0 .. 6 ->
                let name = Dates.weekdayNames.[i]
                Scene.translate (float32 i * cell + 6.0f) (h + 3.0f) (Text(name, Ui.textStyle ui (th.FontSize - 3.0f) th.TextMuted)) ]
        let lead = Dates.weekday month
        let days =
            [ for d in 0 .. Dates.daysInMonth month - 1 ->
                let day = month + d
                let at = lead + d
                Scene.translate (float32 (at % 7) * cell) (h + weekdayHeight + float32 (at / 7) * h)
                    (label (fid + "/day/" + string (d + 1)) (Dates.long day) (chosen = Some day) (day = today) cell (string (d + 1)) (pick (Dates.iso day))) ]
        let foot =
            let y = h + weekdayHeight + float32 weeks * h
            Group [ Scene.translate 0.0f y (label (fid + "/today") "Today" false false (cell * 2.0f) "Today" (pick (Dates.iso today)))
                    Scene.translate (width - cell * 2.0f) y (label (fid + "/clear") "Clear" false false (cell * 2.0f) "Clear" (pick "")) ]
        Semantic(Semantics.create (fid + "/calendar") Role.ListBox f.Label,
                 Group [ rectangle { bounds 0.0f 0.0f p.Width (calendarHeight h); radius th.Radius; fill th.Surface; stroke th.Control 1.0f; shadow 0 10 24 (rgba 0 0 0 130) }
                         Scene.translate 4.0f 4.0f (Group (header :: foot :: names @ days)) ])

    let view (ui: Ui<'m>) (id: string) (p: Props) : Scene =
        let th = ui.Theme
        let small = th.FontSize - 2.0f
        let h = th.ControlHeight
        let textY = (h - th.FontSize * 1.2f) * 0.5f
        // nothing written and nothing open, and what was shown still shown
        let fresh = { start with More = p.State.More }
        let writeNext (f: Field) = { edit f with More = p.State.More }
        // leaving a field that is written takes its text
        let settle (next: State) =
            (match p.State.Editing with
             | Some(at, buf) when next.Editing |> Option.map fst <> Some at -> p.OnCommit at buf.Text
             | _ -> ())
            p.OnState next
        let button (fid: string) (name: string) (role: Role) (onPress: unit -> unit) (face: Scene) (value: string) =
            button ui fid name role false onPress face value
        let box (w: float32) (fid: string) (value: string) (muted: bool) (mark: Scene) =
            Group [ rectangle { bounds 0.0f 0.0f w h; radius th.Radius; fill th.Background; stroke (if Ui.isHover ui fid then th.Text else th.Control) 1.0f }
                    Scene.translate 10.0f textY (Text(Ui.ellipsis ui th.FontSize (w - 44.0f) value, Ui.textStyle ui th.FontSize (if muted then th.TextMuted else th.Text)))
                    mark
                    Ui.focusRing ui fid w h th.Radius ]
        let chevron (w: float32) =
            let y = h * 0.5f
            Group [ stroked (w - 24.0f, y - 2.0f) (w - 19.0f, y + 3.0f) th.TextMuted; stroked (w - 19.0f, y + 3.0f) (w - 14.0f, y - 2.0f) th.TextMuted ]
        let leaf (w: float32) =
            // a sheet of a calendar: a frame, its head line and the two rings
            let x, y = w - 27.0f, h * 0.5f - 7.0f
            Group [ rectangle { bounds x (y + 1.0f) 15.0f 14.0f; radius 3.0f; fill Color.Transparent; stroke th.TextMuted 1.5f }
                    stroked (x + 1.0f, y + 6.0f) (x + 14.0f, y + 6.0f) th.TextMuted
                    stroked (x + 4.0f, y - 1.0f) (x + 4.0f, y + 2.0f) th.TextMuted
                    stroked (x + 11.0f, y - 1.0f) (x + 11.0f, y + 2.0f) th.TextMuted ]
        let writing (w: float32) (f: Field) (fid: string) (buf: TextBuf) =
            TextField.viewEditing ui fid f.Label (fun t -> p.OnState { p.State with Editing = Some(f.Id, TextBuf.create t) })
                (fun i extend -> p.OnState { p.State with Editing = Some(f.Id, TextBuf.moveTo i extend buf) })
                { Value = buf.Text; Placeholder = f.Hint; Width = w; Height = 0.0f; Caret = buf.Caret; Anchor = buf.Anchor; Active = true }
        // a month needs a width of its own
        let monthWidth (w: float32) = min p.Width (max w 280.0f)
        let month (w: float32) (fid: string) (f: Field) = calendar ui fid { p with Width = monthWidth w } f
        let control (w: float32) (f: Field) : Scene * Scene =
            let fid = id + "/" + f.Id
            match f.Kind with
            | ReadOnly ->
                Semantic(Semantics.create fid SemanticRoles.staticText (f.Label + ": " + f.Value),
                         Group [ Scene.translate 0.0f textY (Text(Ui.ellipsis ui th.FontSize w (if f.Value = "" then "—" else f.Value), Ui.textStyle ui th.FontSize th.Text)) ]), Empty
            | Flag ->
                Toggle.view ui fid (if f.Value = "Yes" then "Yes" else "No") (f.Value = "Yes") (fun v -> settle fresh; p.OnCommit f.Id (if v then "Yes" else "No")), Empty
            | Pick ->
                button fid f.Label Role.Button (fun () -> settle fresh; p.OnPick f.Id) (box w fid (if f.Value = "" then "Choose…" else f.Value) (f.Value = "") (chevron w)) f.Value, Empty
            | Choice options ->
                let opened = p.State.Open = Some f.Id
                let toggle () = settle { fresh with Open = (if opened then None else Some f.Id) }
                // the arrows turn the choice where it stands, as they do in a select of the platform
                let turn (by: int) () =
                    let at = options |> List.tryFindIndex (fun o -> o = f.Value) |> Option.defaultValue (if by > 0 then -1 else options.Length)
                    match List.tryItem (at + by) options with
                    | Some o -> p.OnCommit f.Id o
                    | None -> ()
                let act (a: SemanticAction) =
                    match a with
                    | SemanticAction.Activate -> toggle ()
                    | SemanticAction.Increment -> turn 1 ()
                    | SemanticAction.Decrement -> turn -1 ()
                    | _ -> ()
                let head =
                    Ui.semantic ui fid Role.ComboBox f.Label (fun x -> { x with Value = f.Value }) act
                        (Ui.interactive ui fid toggle (box w fid (if f.Value = "" then "—" else f.Value) (f.Value = "") (chevron w)))
                let list =
                    if not opened then Empty
                    else
                        let rows =
                            options |> List.mapi (fun i o ->
                                let rid = fid + "/" + string i
                                let hot = Ui.isHover ui rid
                                let pick () =
                                    p.OnState fresh
                                    p.OnCommit f.Id o
                                let row =
                                    Group [ rectangle { bounds 0.0f 0.0f (w - 8.0f) optionHeight; radius 6.0f; fill (if hot then th.Accent elif o = f.Value then th.SurfaceRaised else Color.Transparent) }
                                            Scene.translate 10.0f 6.0f (Text((if o = "" then "—" else o), Ui.textStyle ui th.FontSize (if hot then th.OnAccent else th.Text))) ]
                                Scene.translate 4.0f (4.0f + float32 i * optionHeight) (button rid o Role.Option pick row ""))
                        let height = float32 options.Length * optionHeight + 8.0f
                        Semantic(Semantics.create (fid + "/list") Role.ListBox f.Label,
                                 Group [ rectangle { bounds 0.0f 0.0f w height; radius th.Radius; fill th.Surface; stroke th.Control 1.0f; shadow 0 10 24 (rgba 0 0 0 130) }
                                         Group rows ])
                head, list
            | Line ->
                match p.State.Editing with
                | Some(at, buf) when at = f.Id -> writing w f fid buf, Empty
                | _ ->
                    let press () = settle (writeNext f)
                    Cursor(CursorKind.Text, button fid f.Label Role.TextBox press (box w fid f.Value false Empty) f.Value), Empty
            | Day today ->
                let opened = p.State.Open = Some f.Id
                match p.State.Editing with
                | Some(at, buf) when at = f.Id -> writing w f fid buf, month w fid f today (Dates.tryParse buf.Text)
                | _ ->
                    // the first press opens the calendar (no screen keyboard), a second one writes
                    let press () = settle (if opened then writeNext f else { fresh with Open = Some f.Id })
                    let chosen = Dates.tryParse f.Value
                    let text = match chosen with Some d -> Dates.long d | None -> (if f.Value = "" then "Choose a date" else f.Value)
                    button fid f.Label Role.TextBox press (box w fid text (f.Value = "") (leaf w)) f.Value,
                    (if opened then month w fid f today chosen else Empty)
        // The fields go into columns as the width holds them, one by one: a field takes as many as its label and value need, and a heading begins a row.
        let gap = 14.0f
        let columns = max 1 (min 3 (int ((p.Width + gap) / (11.5f * th.FontSize + gap))))
        let column = (p.Width - gap * float32 (columns - 1)) / float32 columns
        let listHeight (f: Field) =
            match f.Kind with
            | Choice options when p.State.Open = Some f.Id -> float32 options.Length * optionHeight + 8.0f
            | Day _ when p.State.Open = Some f.Id -> calendarHeight h
            | _ -> 0.0f
        // placed (newest first), the open list and where it ends, the next column, the row's top and height, the heading still to be said
        let placed, overlay, below, _, top, rowHeight, _ =
            p.Fields |> List.fold (fun (placed, overlay, below: float32, col: int, y: float32, high: float32, heading: string) (f: Field) ->
                let heading = if f.Heading <> "" then f.Heading else heading
                if not (shown p.State f) then placed, overlay, below, col, y, high, heading
                else
                    // the value stands inside a box that keeps room for its mark
                    let need = max (Ui.textWidth ui small f.Label) (Ui.textWidth ui th.FontSize f.Value + 44.0f)
                    let span = max 1 (min columns (int (ceil ((need + gap) / (column + gap)))))
                    let col, y, high = if col > 0 && (heading <> "" || col + span > columns) then 0, y + high, 0.0f else col, y, high
                    let placed, y =
                        if heading = "" then placed, y
                        else
                            let title = Semantic(Semantics.create (id + "/section/" + f.Id) (Role.Heading 3) heading, Text(heading, Ui.textStyle ui th.FontSize th.Text))
                            Scene.translate 0.0f (y + 6.0f) title :: placed, y + 6.0f + th.FontSize * 1.2f + 12.0f
                    let x = float32 col * (column + gap)
                    let w = column * float32 span + gap * float32 (span - 1)
                    let drawn, list = control w f
                    let note = if f.Error <> "" then f.Error elif written f.Kind && (p.State.Editing |> Option.map fst) = Some f.Id then f.Hint else ""
                    let noteHeight = if note = "" then 0.0f else 18.0f
                    let cell =
                        Group [ Text(Ui.ellipsis ui small w f.Label, Ui.textStyle ui small th.TextMuted)
                                Scene.translate 0.0f 19.0f drawn
                                (if note = "" then Empty
                                 else Scene.translate 0.0f (22.0f + h) (Text(Ui.ellipsis ui small w note, Ui.textStyle ui small (if f.Error <> "" then Shell.toneAccent th Shell.Alert else th.TextMuted)))) ]
                    let overlay, below =
                        match list with
                        | Empty -> overlay, below
                        | _ ->
                            // a month is wider than a column and stays inside the form
                            let left = match f.Kind with Day _ -> min x (p.Width - monthWidth w) | _ -> x
                            Scene.translate left (y + 19.0f + h + 4.0f) list, y + 19.0f + h + 4.0f + listHeight f
                    Scene.translate x y cell :: placed, overlay, below, col + span, y, max high (19.0f + h + noteHeight + 12.0f), "") ([], Empty, 0.0f, 0, 0.0f, 0.0f, "")
        let bottom = top + rowHeight
        let hidden = p.Fields |> List.filter (fun f -> not (shown p.State f)) |> List.length
        let more, bottom =
            if hidden = 0 && not (p.State.More && p.Fields |> List.exists (fun f -> f.More)) then Empty, bottom
            else
                let text = if p.State.More then "Less" else "More (" + string hidden + ")"
                let button =
                    Button.view ui (id + "/more")
                        { Button.make text (fun () -> settle { fresh with More = not p.State.More }) with Variant = Button.Ghost; Width = ValueSome p.Width }
                Scene.translate 0.0f bottom button, bottom + h + 8.0f
        // the room under the last field holds an open list, so that a scrolled form can reach all of it
        Group [ rectangle { bounds 0.0f 0.0f p.Width (max bottom (below + 4.0f)); fill Color.Transparent }
                Group (List.rev placed)
                more
                overlay ]
