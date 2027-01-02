/// A program drawn inside another (docs/composition.md of the core, fsharp-wasm-gui#20), to any depth.  The child keeps its own model of what is seen and is an ordinary `Program`;
/// the one pointer and focus of the host serve all of them.  The parent keeps the child's model and gives its messages to the child's `Update`; the toolkit's messages (pointer, focus,
/// Shift) are the host's and do not reach it.
namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl

module Area =
    /// The child's view in a box of `room`, as the area `id` of the parent.  Its messages reach the parent as `wrap msg`; what it tells the toolkit goes to the host with its ids under `id`.
    let view (ui: Ui<'m>) (id: string) (name: string) (wrap: 'c -> 'm) (child: Program<'cm, 'c>) (room: Vec2) (model: 'cm) : Scene =
        let keys = Keyboard.create true
        ui.State.Keys |> ValueOption.iter (fun parent -> parent.Areas.Add(struct (id, keys)))
        let send (msg: 'c) =
            match child.Unlift msg with
            | Some u -> ui.Send(ui.Lift(UiMsg.under id u))
            | None -> ui.Send(wrap msg)
        let inner = { Theme = ui.Theme; Text = ui.Text; State = UiState.within id keys ui.State; Time = ui.Time; Lift = child.Lift; Send = send }
        let content = child.View inner room model
        Semantic(
            { Semantics.create id Role.Region name with Scopes = true },
            Group [ rectangle { bounds 0.0f 0.0f room.X room.Y; fill Color.Transparent }; Clip(Rect.create 0.0f 0.0f room.X room.Y, content) ])

    /// The child's `Focus` as the parent's: where the focus goes when a message of the child has changed its mode.
    let focus (id: string) (child: Program<'cm, 'c>) (before: 'cm) (after: 'cm) : string option =
        child.Focus before after |> Option.map (fun f -> id + "/" + f)
