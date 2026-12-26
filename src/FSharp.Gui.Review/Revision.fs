/// The way to a model of language and back: what a review is handed out as, and what came back, checked comment by comment before any of it is applied.
namespace FSharp.Gui.Review

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Gui
open FSharp.Wasm.Edit
open FSharp.Wasm.Review

/// The forms a review is handed out in.
type Output =
    | Bundle
    | Instructions
    | Annotated
    | Markdown
    | Backup

module Outputs =

    let all = [ Bundle; Instructions; Annotated; Markdown; Backup ]

    let title (o: Output) : string =
        match o with
        | Bundle -> "Instructions + text"
        | Instructions -> "Instructions"
        | Annotated -> "Marked text"
        | Markdown -> "Markdown"
        | Backup -> "Review file"

    /// The name of the file, its type and its text.
    let render (o: Output) (s: Snapshot) : string * string * string =
        let stem = if s.Name.EndsWith ".md" then s.Name.Substring(0, s.Name.Length - 3) else s.Name
        match o with
        | Bundle -> stem + "-review.md", "text/markdown", Export.bundle s
        | Instructions -> stem + "-instructions.md", "text/markdown", Export.instructions s
        | Annotated -> stem + "-annotated.md", "text/markdown", Export.annotated s
        | Markdown -> stem + ".md", "text/markdown", Lines.toText s.Lines
        | Backup -> stem + ".review.json", "application/json", Codec.encode s

/// The page that hands a review out.
module ExportPage =

    [<Literal>]
    let private Pad = 16.0f

    type Props =
        { Picked: Output
          /// the text of the picked output, as lines
          Lines: string[]
          Flow: TextFlow
          Scroll: float32
          OnPick: Output -> unit
          OnScroll: float32 -> unit
          OnCopy: unit -> unit
          OnSave: unit -> unit
          OnPaste: unit -> unit
          OnFile: unit -> unit }

    let view (ui: Ui<'m>) (p: Props) (width: float32) (height: float32) : Scene =
        let th = ui.Theme
        let inner = width - Pad * 2.0f
        let button (id: string) (variant: Button.Variant) (text: string) (click: unit -> unit) = id, { Button.make text click with Variant = variant }
        let kinds, kindsHeight =
            Button.wrap ui inner
                [ for o in Outputs.all ->
                    button ("export/" + Outputs.title o) (if o = p.Picked then Button.Primary else Button.Secondary) (Outputs.title o) (fun () -> p.OnPick o) ]
        let actions, actionsHeight =
            Button.wrap ui inner
                [ button "export/copy" Button.Primary "Copy" p.OnCopy
                  button "export/save" Button.Secondary "Download" p.OnSave
                  button "export/paste" Button.Secondary "Paste the AI's answer" p.OnPaste
                  button "export/file" Button.Ghost "Answer from a file…" p.OnFile ]
        let top = 48.0f + kindsHeight + 12.0f
        let room = max 40.0f (height - top - actionsHeight - 24.0f)
        let body =
            CodeEditor.view ui "output" "Export"
                { CodeEditor.make p.Flow (Buffer.create p.Lines) with
                    Width = inner; Height = room; Size = 13.0f; Numbers = false; Scroll = p.Scroll; OnScroll = p.OnScroll }
        Group [ shift Pad 16.0f (Text("Export the review", Ui.textStyle ui 18.0f th.Text))
                shift Pad 48.0f kinds
                shift Pad top (Group [ body; rectangle { bounds 0.0f 0.0f inner room; radius 4.0f; stroke th.Border 1.0f; fill Color.Transparent } ])
                shift Pad (top + room + 12.0f) actions ]

/// The revision of a model, before any of it is applied.
module RevisionDialog =

    let private verdict (th: Theme) (o: Outcome) : string * Color =
        match o with
        | Outcome.Applied -> "applied", th.Success
        | Answered -> "answered", th.Indicator
        | Untouched -> "untouched", th.TextMuted
        | Violated -> "violated", th.Danger

    let view (ui: Ui<'m>) (window: Vec2) (review: Review) (r: Response) (onApply: bool -> unit) (onDiscard: unit -> unit) : Scene =
        let th = ui.Theme
        let label (px: float32) (color: Color) (s: string) = Text(s, Ui.textStyle ui px color)
        let button (id: string) (variant: Button.Variant) (text: string) (click: unit -> unit) = id, { Button.make text click with Variant = variant }
        let rowH = 24.0f
        let lines = review.Lines
        let oneLine (t: string) = t.Replace("\n", " ↵ ")
        let verdicts =
            [ for v in r.Verdicts ->
                let word, color = verdict th v.Outcome
                let body = match review.TryComment v.Id with Some c -> oneLine c.Body | None -> ""
                color, "C" + string v.Number + "  " + word, body ]
        // whole lines, not the characters that differ: that is what a person can judge
        let unrequested =
            [ for x in r.Unrequested ->
                let after, _ = Lines.apply x lines
                let line (of': string[]) = if x.From.Line < of'.Length then of'.[x.From.Line] else ""
                th.Danger, "line " + string (x.From.Line + 1), "“" + line lines + "” → “" + line after + "”" ]
        let rows = verdicts @ unrequested
        let shown = max 1 (min rows.Length (int ((window.Y - 200.0f) / rowH)))
        let height = 140.0f + float32 shown * rowH + (if rows.Length > shown then rowH else 0.0f)
        let plural (n: int) (word: string) = string n + " " + word + (if n = 1 then "" else "s")
        Dialog.view ui window "The revision of the AI" 640.0f height (fun () -> ()) (fun w ->
            let row (i: int) (color: Color, head: string, body: string) =
                shift 20.0f (76.0f + float32 i * rowH)
                    (Group [ rectangle { bounds 0.0f 4.0f 8.0f 8.0f; radius 4.0f; fill color }
                             shift 16.0f 0.0f (label 13.0f th.Text head)
                             shift 140.0f 0.0f (label 13.0f th.TextMuted (Ui.ellipsis ui 13.0f (w - 180.0f) body)) ])
            let actions, _ =
                Button.wrap ui (w - 40.0f)
                    [ button "answer/all" Button.Primary "Apply all" (fun () -> onApply false)
                      if not r.Unrequested.IsEmpty then button "answer/requested" Button.Secondary "Apply only what was asked" (fun () -> onApply true)
                      button "answer/discard" Button.Ghost "Discard" onDiscard ]
            Group [ shift 20.0f 16.0f (label 18.0f th.Text "The revision of the AI")
                    shift 20.0f 46.0f
                        (label 13.0f (if r.Unrequested.IsEmpty then th.TextMuted else th.Danger)
                            (plural r.Splices.Length "change" + " · " + plural r.Unrequested.Length "change" + " nobody asked for"))
                    Group(rows |> List.truncate shown |> List.mapi row)
                    (if rows.Length > shown then shift 36.0f (76.0f + float32 shown * rowH) (label 13.0f th.TextMuted ("and " + string (rows.Length - shown) + " more")) else Empty)
                    shift 20.0f (height - th.ControlHeight - 16.0f) actions ])
