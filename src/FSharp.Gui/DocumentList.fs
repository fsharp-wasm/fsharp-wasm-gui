namespace FSharp.Gui

open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl

/// The documents of a person: a heading, what can be done, and a list.  One press picks, a press on the picked one opens.
module DocumentList =

    type Row =
        { Id: string
          Title: string
          /// at the right: a count, a date
          Detail: string }

    type Props =
        { Heading: string
          Rows: Row list
          Picked: string
          /// each with its id
          Actions: (string * Button.Props) list
          Width: float32
          Height: float32
          OnPick: string -> unit
          OnOpen: string -> unit }

    let private Pad = 16.0f

    let view (ui: Ui<'m>) (id: string) (p: Props) : Scene =
        let th = ui.Theme
        let actions, actionsHeight = Button.wrap ui (p.Width - Pad * 2.0f) p.Actions
        let top = 48.0f + actionsHeight + 12.0f
        let count = max 1 (int ((p.Height - top) / Tree.rowHeight ui))
        let nodes =
            [ for r in p.Rows -> { Tree.leaf r.Id (Ui.ellipsis ui th.FontSize (p.Width - 320.0f) r.Title) with Detail = r.Detail } ]
        let first = Tree.reveal 0 count (p.Rows |> List.tryFindIndex (fun r -> r.Id = p.Picked) |> Option.defaultValue 0)
        let list =
            Tree.view ui id p.Heading
                { Tree.make nodes p.Picked (fun _ -> false) (fun row -> if row = p.Picked then p.OnOpen row else p.OnPick row) ignore
                  with First = first; Count = count; Width = max 200.0f (p.Width - Pad * 2.0f) }
        Group [ shift Pad 16.0f (Text(p.Heading, Ui.textStyle ui 18.0f th.Text))
                shift Pad 48.0f actions
                shift Pad top list ]
