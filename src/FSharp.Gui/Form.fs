namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Wasm.Edit

/// The fields of a record, one under the other: lines of text edited in place with a caret, choices that open a list, switches, and links that the application picks.  The values are the
/// application's; which field is written or which list is open is `State`.  The application hands the keys and the typed text to `key` and `typed` while a field is written.
module Form =

    type Kind =
        | Line
        /// one of these; "" (none) can be chosen too when the list holds it
        | Choice of options: string list
        | Flag
        /// the application asks for the value (a link to another record); the field is a button
        | Pick
        | ReadOnly

    type Field =
        { Id: string
          Label: string
          Value: string
          Kind: Kind
          /// said under the field when there is no error: the format, what it is for
          Hint: string
          /// why the value is not accepted ("" it is)
          Error: string }

    let field (id: string) (label: string) (kind: Kind) (value: string) : Field =
        { Id = id; Label = label; Value = value; Kind = kind; Hint = ""; Error = "" }

    type State =
        { Editing: (string * TextBuf) option
          /// the choice whose list is open
          Open: string option }

    let start : State = { Editing = None; Open = None }

    type Key =
        | Stay of State
        /// the text of a field is finished: the application takes it (and may refuse it with an `Error`)
        | Commit of field: string * value: string * State
        | Ignored

    /// Write the field `f` next: with all of its text selected, so that typing replaces it.
    let edit (f: Field) : State = { Editing = Some(f.Id, TextBuf.selectedAll f.Value); Open = None }

    /// The keys while a field is written or a list is open: Enter finishes, Escape leaves it as it was, Tab (with Shift: back) finishes and writes the next line.
    let key (fields: Field list) (shift: bool) (name: string) (s: State) : Key =
        match s.Editing, s.Open with
        | Some(id, buf), _ ->
            match name with
            | "Escape" -> Stay start
            | "Enter" -> Commit(id, buf.Text, start)
            | "Tab" ->
                let lines = fields |> List.filter (fun f -> f.Kind = Line)
                let next =
                    match lines |> List.tryFindIndex (fun f -> f.Id = id) with
                    | Some i -> List.tryItem (i + (if shift then -1 else 1)) lines
                    | None -> None
                Commit(id, buf.Text, (match next with Some f -> edit f | None -> start))
            | _ ->
                match TextBuf.key shift name buf with
                | Some b -> Stay { s with Editing = Some(id, b) }
                | None -> Ignored
        | None, Some _ -> if name = "Escape" then Stay start else Ignored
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

    let view (ui: Ui<'m>) (id: string) (p: Props) : Scene =
        let th = ui.Theme
        let small = th.FontSize - 2.0f
        let h = th.ControlHeight
        let textY = (h - th.FontSize * 1.2f) * 0.5f
        // leaving a field that is written takes its text
        let settle (next: State) =
            (match p.State.Editing with
             | Some(at, buf) when next.Editing |> Option.map fst <> Some at -> p.OnCommit at buf.Text
             | _ -> ())
            p.OnState next
        let button (fid: string) (name: string) (role: Role) (onPress: unit -> unit) (face: Scene) (value: string) =
            Ui.semantic ui fid role name (fun x -> { x with Value = value }) (fun a -> match a with SemanticAction.Activate -> onPress () | _ -> ())
                (Ui.interactive ui fid onPress face)
        let box (fid: string) (value: string) (muted: bool) (mark: Scene) =
            Group [ rectangle { bounds 0.0f 0.0f p.Width h; radius th.Radius; fill th.Background; stroke (if Ui.isHover ui fid then th.Text else th.Control) 1.0f }
                    Scene.translate 10.0f textY (Text(Ui.ellipsis ui th.FontSize (p.Width - 44.0f) value, Ui.textStyle ui th.FontSize (if muted then th.TextMuted else th.Text)))
                    mark
                    Ui.focusRing ui fid p.Width h th.Radius ]
        let chevron =
            let y = h * 0.5f
            let line (ax: float32, ay: float32) (bx: float32, by: float32) = Shape(Path(LineSdf(Vec2.create ax ay, Vec2.create bx by, 1.8f), Solid th.TextMuted, None, None))
            Group [ line (p.Width - 24.0f, y - 2.0f) (p.Width - 19.0f, y + 3.0f); line (p.Width - 19.0f, y + 3.0f) (p.Width - 14.0f, y - 2.0f) ]
        let control (f: Field) : Scene * Scene =
            let fid = id + "/" + f.Id
            match f.Kind with
            | ReadOnly ->
                Semantic(Semantics.create fid SemanticRoles.staticText (f.Label + ": " + f.Value),
                         Group [ Scene.translate 0.0f textY (Text(Ui.ellipsis ui th.FontSize p.Width (if f.Value = "" then "—" else f.Value), Ui.textStyle ui th.FontSize th.Text)) ]), Empty
            | Flag ->
                Toggle.view ui fid (if f.Value = "Yes" then "Yes" else "No") (f.Value = "Yes") (fun v -> settle start; p.OnCommit f.Id (if v then "Yes" else "No")), Empty
            | Pick ->
                button fid f.Label Role.Button (fun () -> settle start; p.OnPick f.Id) (box fid (if f.Value = "" then "Choose…" else f.Value) (f.Value = "") chevron) f.Value, Empty
            | Choice options ->
                let opened = p.State.Open = Some f.Id
                let toggle () = settle { Editing = None; Open = (if opened then None else Some f.Id) }
                let head = button fid f.Label Role.ComboBox toggle (box fid (if f.Value = "" then "—" else f.Value) (f.Value = "") chevron) f.Value
                let list =
                    if not opened then Empty
                    else
                        let rows =
                            options |> List.mapi (fun i o ->
                                let rid = fid + "/" + string i
                                let hot = Ui.isHover ui rid
                                let pick () =
                                    p.OnState start
                                    p.OnCommit f.Id o
                                let row =
                                    Group [ rectangle { bounds 0.0f 0.0f (p.Width - 8.0f) optionHeight; radius 6.0f; fill (if hot then th.Accent elif o = f.Value then th.SurfaceRaised else Color.Transparent) }
                                            Scene.translate 10.0f 6.0f (Text((if o = "" then "—" else o), Ui.textStyle ui th.FontSize (if hot then th.OnAccent else th.Text))) ]
                                Scene.translate 4.0f (4.0f + float32 i * optionHeight) (button rid o Role.Option pick row ""))
                        let height = float32 options.Length * optionHeight + 8.0f
                        Semantic(Semantics.create (fid + "/list") Role.ListBox f.Label,
                                 Group [ rectangle { bounds 0.0f 0.0f p.Width height; radius th.Radius; fill th.Surface; stroke th.Control 1.0f; shadow 0 10 24 (rgba 0 0 0 130) }
                                         Group rows ])
                head, list
            | Line ->
                match p.State.Editing with
                | Some(at, buf) when at = f.Id ->
                    TextField.viewEditing ui fid f.Label (fun t -> p.OnState { p.State with Editing = Some(f.Id, TextBuf.create t) })
                        (fun i extend -> p.OnState { p.State with Editing = Some(f.Id, TextBuf.moveTo i extend buf) })
                        { Value = buf.Text; Placeholder = f.Hint; Width = p.Width; Height = 0.0f; Caret = buf.Caret; Anchor = buf.Anchor; Active = true }, Empty
                | _ ->
                    let press () = settle (edit f)
                    Cursor(CursorKind.Text, button fid f.Label Role.TextBox press (box fid f.Value false Empty) f.Value), Empty
        // the fields are placed from the top; an open list is drawn last, over what is below it
        let placed, overlay, bottom =
            p.Fields |> List.fold (fun (placed, overlay, y) (f: Field) ->
                let drawn, list = control f
                let note = if f.Error <> "" then f.Error elif f.Kind = Line && (p.State.Editing |> Option.map fst) = Some f.Id then f.Hint else ""
                let noteHeight = if note = "" then 0.0f else 18.0f
                let row =
                    Group [ Scene.translate 0.0f y (Text(f.Label, Ui.textStyle ui small th.TextMuted))
                            Scene.translate 0.0f (y + 19.0f) drawn
                            (if note = "" then Empty
                             else Scene.translate 0.0f (y + 22.0f + h) (Text(Ui.ellipsis ui small p.Width note, Ui.textStyle ui small (if f.Error <> "" then Shell.toneAccent th Shell.Alert else th.TextMuted)))) ]
                let overlay = match list with Empty -> overlay | _ -> Scene.translate 0.0f (y + 19.0f + h + 4.0f) list
                row :: placed, overlay, y + 19.0f + h + noteHeight + 12.0f) ([], Empty, 0.0f)
        // the room under the last field holds an open list, so that a scrolled form can reach all of it
        let room =
            match p.State.Open |> Option.bind (fun o -> p.Fields |> List.tryFind (fun f -> f.Id = o)) with
            | Some { Kind = Choice options } -> float32 options.Length * optionHeight + 12.0f
            | _ -> 0.0f
        Group [ rectangle { bounds 0.0f 0.0f p.Width (bottom + room); fill Color.Transparent }
                Group (List.rev placed)
                overlay ]
