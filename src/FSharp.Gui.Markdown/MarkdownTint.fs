namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Wasm.Markdown

/// The colours of Markdown source in the code editor, read from the parsed document, so that they are what the preview shows: what a run holds is text (bold, italic, code, a link), what a block
/// spends on its markers is muted, a heading is strong, code is its own colour.
module MarkdownTint =

    type private Look =
        | Marker
        | Plain
        | Bold
        | Italic
        | BoldItalic
        | Mono
        | Linked
        | Title
        | Fenced
        | Meta

    let private lookOf (s: Style) : Look =
        if s.Code then Mono
        elif s.Link <> "" then Linked
        elif s.Bold && s.Italic then BoldItalic
        elif s.Bold then Bold
        elif s.Italic then Italic
        else Plain

    /// The look of every unit of every line of the source that a block holds.
    let private looks (nodes: Node list) (source: string[]) : Look[][] =
        let out : Look[][] = source |> Array.map (fun s -> Array.create s.Length Plain)
        let fill (line: int) (from: int) (upTo: int) (look: Look) =
            if line >= 0 && line < out.Length then
                for c in max 0 from .. min out.[line].Length upTo - 1 do out.[line].[c] <- look
        let runs (heading: bool) (list: Run list) =
            for r in list do fill r.Line r.Col (r.Col + r.Text.Length) (if heading && not r.Style.Code then Title else lookOf r.Style)
        let rec node (n: Node) =
            match n.Block with
            | Heading(_, text) ->
                for l in n.First .. n.Last do fill l 0 System.Int32.MaxValue Marker
                runs true text
            | Paragraph text ->
                for l in n.First .. n.Last do fill l 0 System.Int32.MaxValue Marker
                runs false text
            | Block.Code _ ->
                for l in n.First .. n.Last do fill l 0 System.Int32.MaxValue Fenced
            | FrontMatter _ ->
                for l in n.First .. n.Last do fill l 0 System.Int32.MaxValue Meta
            | Quote children
            | Div(_, children) ->
                for l in n.First .. n.Last do fill l 0 System.Int32.MaxValue Marker
                List.iter node children
            | Block.List(_, items) ->
                for l in n.First .. n.Last do fill l 0 System.Int32.MaxValue Marker
                for item in items do List.iter node item.Children
            | Table(_, header, rows) ->
                for l in n.First .. n.Last do fill l 0 System.Int32.MaxValue Marker
                List.iter (runs true) header
                List.iter (List.iter (runs false)) rows
            | Rule ->
                for l in n.First .. n.Last do fill l 0 System.Int32.MaxValue Marker
        List.iter node nodes
        out

    /// The spans of every line, for `CodeEditor.Props.Spans`: read the document once, draw from it until the text changes.
    let spans (th: Theme) (nodes: Node list) (source: string[]) : int -> TextSpan list =
        let all = looks nodes source
        let span (from: int) (upTo: int) (look: Look) : TextSpan option =
            let colored (c: Color) (face: FontId voption) = Some { From = from; To = upTo; Color = ValueSome c; Font = face }
            match look with
            | Plain -> None
            | Marker | Meta -> colored th.TextMuted ValueNone
            | Bold -> colored th.Text (ValueSome(Face.make true false true))
            | Italic -> colored th.Text (ValueSome(Face.make false true true))
            | BoldItalic -> colored th.Text (ValueSome(Face.make true true true))
            | Mono | Fenced -> colored th.Success ValueNone
            | Linked -> colored th.Focus ValueNone
            | Title -> colored th.Focus (ValueSome(Face.make true false true))
        fun line ->
            if line < 0 || line >= all.Length then []
            else
                let row = all.[line]
                let mutable out = []
                let mutable stop = row.Length
                for c in row.Length - 1 .. -1 .. 0 do
                    if c = 0 || row.[c - 1] <> row.[c] then
                        match span c stop row.[c] with
                        | Some s -> out <- s :: out
                        | None -> ()
                        stop <- c
                out
