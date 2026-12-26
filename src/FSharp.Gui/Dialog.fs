namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl

/// What lies over the application and waits for the person.
module Dialog =
    /// A box in the middle of the window, over a backdrop that closes it.  `content` is given the width of the box.
    let view (ui: Ui<'m>) (window: Vec2) (name: string) (width: float32) (height: float32) (onClose: unit -> unit) (content: float32 -> Scene) : Scene =
        let th = ui.Theme
        let w = min width (window.X - 24.0f)
        let h = min height (window.Y - 24.0f)
        Group [ Reactive((fun e -> match e with PointerDown _ -> onClose (); true | _ -> false), rectangle { bounds 0.0f 0.0f window.X window.Y; fill (rgba 0 0 0 140) })
                shift ((window.X - w) * 0.5f) ((window.Y - h) * 0.5f)
                    (Semantic(Semantics.create ("dialog/" + name) Role.Region name,
                              Group [ Reactive((fun e -> match e with PointerDown _ -> true | _ -> false),
                                               rectangle { bounds 0.0f 0.0f w h; radius 12.0f; fill th.Surface; stroke th.Border 1.0f; shadow 0 14 40 (rgba 0 0 0 190) })
                                      Clip(Rect.create 0.0f 0.0f w h, content w) ])) ]

/// The keys of an application, read from its commands: one sheet in two columns.
module Shortcuts =
    let view (ui: Ui<'m>) (window: Vec2) (groups: string list) (all: Command<'model, 'msg> list) (onClose: unit -> unit) : Scene =
        let th = ui.Theme
        let rowH = 20.0f
        let text (size: float32) (color: Color) (s: string) = Text(s, Ui.textStyle ui size color)
        // the groups go into the shorter column
        let left, lh, right, rh =
            Commands.help groups all
            |> List.filter (fun (_, cs) -> not cs.IsEmpty)
            |> List.fold (fun (left, lh: float32, right, rh: float32) (name, cs) ->
                let h = 26.0f + float32 cs.Length * rowH + 10.0f
                if lh <= rh then (name, cs, lh) :: left, lh + h, right, rh
                else left, lh, (name, cs, rh) :: right, rh + h) ([], 0.0f, [], 0.0f)
        Dialog.view ui window "Keyboard shortcuts" 760.0f (max lh rh + 68.0f) onClose (fun w ->
            let column (x: float32) (items: (string * Command<'model, 'msg> list * float32) list) =
                let cw = w * 0.5f - 28.0f
                Group
                    [ for name, cs, y in items ->
                        shift x (52.0f + y)
                            (Group [ yield text 13.0f th.Focus name
                                     for i, c in List.indexed cs do
                                        // "Undo" and "Redo" are the names the glue gives to chords that are listed already
                                        let keys = c.Keys |> List.filter (fun k -> k <> "Undo" && k <> "Redo") |> String.concat "  "
                                        let at = 22.0f + float32 i * rowH
                                        yield shift 0.0f at (text 12.0f th.Text (Ui.ellipsis ui 12.0f (cw - 140.0f) c.Title))
                                        yield shift (cw - Ui.textWidth ui 12.0f keys) at (text 12.0f th.TextMuted keys) ]) ]
            Group [ shift 20.0f 16.0f (text 18.0f th.Text "Keyboard shortcuts")
                    column 20.0f left
                    column (w * 0.5f + 8.0f) right ])
