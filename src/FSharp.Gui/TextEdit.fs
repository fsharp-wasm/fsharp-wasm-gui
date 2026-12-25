namespace FSharp.Gui

open FSharp.Wasm.Edit

/// A text of several lines that is being edited, as a `CodeEditor` shows it: the buffer, the scroll, and the x that Up and Down keep.
type Editing = { Buffer: Buffer; Scroll: float32; Goal: float32 voption }

module Editing =

    let start (lines: string[]) : Editing = { Buffer = Buffer.create lines; Scroll = 0.0f; Goal = ValueNone }

    /// The same, with the caret behind the last character.
    let atEnd (lines: string[]) : Editing =
        let e = start lines
        { e with Buffer = Buffer.moveTo (Lines.last e.Buffer.Lines) false e.Buffer }

    let text (e: Editing) : string = Lines.toText e.Buffer.Lines

    /// What `Buffer` says of a key or a text, as the next state and the splice it made.
    let apply (e: Editing) (keyed: Keyed) : Editing * Splice voption =
        match keyed with
        | Moved b -> { e with Buffer = b; Goal = ValueNone }, ValueNone
        | Changed(b, s) -> { e with Buffer = b; Goal = ValueNone }, ValueSome s

    /// A key in an editor: Up, Down and the pages walk the rows the text is wrapped into, every other key is the buffer's.  `None` is a key that is no editing key.
    let key (flow: TextFlow) (page: int) (shift: bool) (name: string) (e: Editing) : (Editing * Splice voption) option =
        let vertical (delta: int) =
            let goal = match e.Goal with ValueSome g -> g | ValueNone -> flow.X e.Buffer.Caret
            Some({ e with Buffer = Buffer.moveTo (flow.Vertical(e.Buffer.Caret, goal, delta)) shift e.Buffer; Goal = ValueSome goal }, ValueNone)
        match name with
        | "Up" -> vertical -1
        | "Down" -> vertical 1
        | "PageUp" -> vertical -page
        | "PageDown" -> vertical page
        | _ -> Buffer.key shift name e.Buffer |> Option.map (apply e)

    /// Where a place of the text is after splices that someone else made.
    let carry (splices: Splice list) (p: Pos) : Pos = splices |> List.fold (fun p s -> Splice.move false s p) p

    /// The text was changed by someone else (undo, a revision): the caret goes to where the first change ends.
    let follow (lines: string[]) (e: Editing) : Editing =
        let caret =
            match List.tryLast (Diff.splices e.Buffer.Lines lines) with
            | Some s -> Splice.endOf s.From s.Text
            | None -> e.Buffer.Caret
        { e with Buffer = Buffer.moveTo caret false (Buffer.create lines); Goal = ValueNone }
