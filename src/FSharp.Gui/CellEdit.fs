namespace FSharp.Gui

open FSharp.Graphics.Scene
open FSharp.Wasm.Edit

/// A table that is written where it is read: one flow for the tables of every application.  The application keeps a `CellEdit.State option` beside its `Grid.State`, says what a
/// cell takes, and does what a step comes back with: `Write` is one step of its history, and there is none where nothing was changed.
///
/// A cell is named by the application's own key (`'at`: a record and a field, an account and a period), so that a line is written where it was opened even when the rows have
/// moved meanwhile; row and column say where it stands.
///
/// Closed, the grid has the keys (`Grid.key`, whose `Open` is `opened`; F2 is `amended`, a typed character `typedOn`); written, the line has them (`key`, `typed`).  Where the
/// pointer moves the selection away, the line is taken (`follow`).
module CellEdit =

    /// What a cell takes when it is opened.
    type Takes =
        | Nothing
        /// a line of text, also for a number, an amount or a date: the application reads it, and may refuse it
        | Line
        /// opening it takes the next of these: yes and no, a status
        | Turn of options: string list
        /// the application asks elsewhere, e.g. for a record of another table
        | Elsewhere

    /// The cell that is written, where it stands, the text it had, and the line.
    type State<'at> = { At: 'at; Row: int; Col: int; Was: string; Buf: TextBuf }

    /// What comes of a step: the line that is written now, where the grid stands, and what the application is to do.
    type Step<'at> =
        { Editing: State<'at> option
          Grid: Grid.State
          Write: ('at * string) option
          /// the cell that is chosen elsewhere
          Ask: 'at option }

    let private still (grid: Grid.State) (editing: State<'at> option) : Step<'at> = { Editing = editing; Grid = grid; Write = None; Ask = None }

    /// Take the line, if one is written.
    let commit (grid: Grid.State) (editing: State<'at> option) : Step<'at> =
        { still grid None with Write = editing |> Option.bind (fun s -> if s.Buf.Text = s.Was then None else Some(s.At, s.Buf.Text)) }

    let private start (line: string -> TextBuf) (takes: Takes) (value: string) (at: 'at) (row: int, col: int) (grid: Grid.State) : Step<'at> =
        match takes with
        | Line -> still grid (Some { At = at; Row = row; Col = col; Was = value; Buf = line value })
        | Turn(first :: _ as options) ->
            let next = match List.tryFindIndex ((=) value) options with Some i -> List.item ((i + 1) % options.Length) options | None -> first
            { still grid None with Write = Some(at, next) }
        | Elsewhere -> { still grid None with Ask = Some at }
        | Turn [] | Nothing -> still grid None

    /// Enter, or a press on the selected cell: all of the text is selected, so that typing replaces it.
    let opened (takes: Takes) (value: string) (at: 'at) (cell: int * int) (grid: Grid.State) : Step<'at> = start TextBuf.selectedAll takes value at cell grid

    /// F2: the caret stands behind the text.
    let amended (takes: Takes) (value: string) (at: 'at) (cell: int * int) (grid: Grid.State) : Step<'at> = start TextBuf.create takes value at cell grid

    /// A character typed on a selected cell writes it anew, as in a spreadsheet.  Only a line is written by typing; Space stays the grid's.
    let typedOn (takes: Takes) (value: string) (at: 'at) (row: int, col: int) (text: string) (grid: Grid.State) : Step<'at> =
        match takes with
        | Line when text <> " " -> still grid (Some { At = at; Row = row; Col = col; Was = value; Buf = TextBuf.typed text TextBuf.empty })
        | _ -> still grid None

    /// Text typed into the line.
    let typed (text: string) (s: State<'at>) : State<'at> = { s with Buf = TextBuf.typed text s.Buf }

    /// The keys of the line: Enter keeps it and goes down (with Shift up), Tab goes right (with Shift left), Up and Down keep it and go there, Escape leaves the cell as it
    /// was, and the others work the line.
    let key (frame: Grid.Frame) (shift: bool) (name: string) (grid: Grid.State) (s: State<'at>) : Step<'at> =
        let go (down: int) (across: int) =
            let row = max 0 (min (frame.Rows - 1) (s.Row + down))
            let col = max 0 (min (frame.Cols - 1) (s.Col + across))
            commit (Grid.reveal frame row col { grid with Selected = Some(row, col); Anchor = None }) (Some s)
        let on = if shift then -1 else 1
        match name with
        | "Escape" -> still grid None
        | "Enter" -> go on 0
        | "Tab" -> go 0 on
        | "Up" -> go -1 0
        | "Down" -> go 1 0
        | _ -> still grid (Some(match TextBuf.key shift name s.Buf with Some buf -> { s with Buf = buf } | None -> s))

    /// The grid was moved by the pointer: a line whose cell is no longer the selected one is taken; a scroll keeps it.
    let follow (grid: Grid.State) (editing: State<'at> option) : Step<'at> =
        match editing with
        | Some s when grid.Selected <> Some(s.Row, s.Col) -> commit grid editing
        | _ -> still grid editing

    /// The line drawn over its cell: the `editor` of `Grid.viewEdited` and `Grid.viewMarked`.
    let editor (ui: Ui<'m>) (id: string) (name: string) (onState: State<'at> -> unit) (s: State<'at>) (width: float32) (height: float32) : Scene =
        TextField.viewEditing ui id name (fun t -> onState { s with Buf = TextBuf.create t }) (fun i extend -> onState { s with Buf = TextBuf.moveTo i extend s.Buf })
            { Value = s.Buf.Text; Placeholder = ""; Width = width; Height = height; Caret = s.Buf.Caret; Anchor = s.Buf.Anchor; Active = true }
