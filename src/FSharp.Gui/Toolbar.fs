namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl

/// A row of icon buttons: what a pane can do with what is selected in it (new, rename, delete, move).  It owns nothing: whether a tool is on and what it does are the application's.  The
/// keyboard is the one of the ARIA toolbar: the row is one stop of Tab, Left and Right walk the tools that are on, Home and End go to the ends.
module Toolbar =

    /// One tool: a name for people who do not see the picture, the picture, and what it does.
    type Tool =
        { Id: string
          /// what it does, said as a person would ("New project"): its accessible name
          Label: string
          /// the picture, 18 by 18 pixels, in the colour it is asked for (the text colour, or the muted one when the tool is off)
          Icon: Color -> Scene
          Enabled: bool
          OnClick: unit -> unit }

    type Entry =
        | Item of Tool
        /// a thin line between two groups of tools
        | Separator

    let item (id: string) (label: string) (icon: Color -> Scene) (enabled: bool) (onClick: unit -> unit) : Entry =
        Item { Id = id; Label = label; Icon = icon; Enabled = enabled; OnClick = onClick }

    let iconSize : float32 = 18.0f
    let private separatorWidth : float32 = 13.0f
    let private spacing : float32 = 2.0f

    /// The side of a tool: a target a finger hits, and never less than a control is high.
    let toolSize (ui: Ui<'m>) : float32 = Scalar.max' ui.Theme.ControlHeight ui.Theme.Target

    /// Where each entry starts, and how wide it is.
    let layout (ui: Ui<'m>) (entries: Entry list) : (Entry * float32 * float32) list =
        let side = toolSize ui
        let _, placed =
            entries |> List.fold (fun (x, acc) e ->
                let w = (match e with Item _ -> side | Separator -> separatorWidth)
                (x + w + (match e with Item _ -> spacing | Separator -> 0.0f), (e, x, w) :: acc)) (0.0f, [])
        List.rev placed

    /// How wide the row is: a pane puts it where its own width allows.
    let width (ui: Ui<'m>) (entries: Entry list) : float32 =
        match List.rev (layout ui entries) with
        | (_, x, w) :: _ -> x + w
        | [] -> 0.0f

    /// The toolbar, named `name` (what it is for: "Projects").  `id` prefixes the ids of its tools.
    let view (ui: Ui<'m>) (id: string) (name: string) (entries: Entry list) : Scene =
        let th = ui.Theme
        let side = toolSize ui
        let placed = layout ui entries
        let on = placed |> List.choose (fun (e, _, _) -> match e with Item t when t.Enabled -> Some t.Id | _ -> None)
        // one tool is in the order of Tab: the focused one, else the first that is on
        let tabbable = (match on |> List.tryFind (fun i -> Ui.isFocused ui (id + "/" + i)) with Some i -> Some i | None -> List.tryHead on)
        let go (k: int) = match List.tryItem k on with Some target -> Ui.focusOn ui (id + "/" + target) | None -> ()
        let toolScene (t: Tool) : Scene =
            let tid = id + "/" + t.Id
            let hover, pressed = Ui.isHover ui tid, Ui.isPressed ui tid
            let ink = if t.Enabled then th.Text else th.TextMuted
            let at = (side - iconSize) * 0.5f
            let face =
                Group [ rectangle { bounds 0.0f 0.0f side side; radius th.Radius; fill (if t.Enabled && pressed then th.Border elif t.Enabled && hover then th.SurfaceRaised else Color.Transparent) }
                        shift at at (t.Icon ink)
                        (if t.Enabled then Ui.focusRing ui tid side side th.Radius else Empty) ]
            if not t.Enabled then
                Ui.semantic ui tid Role.Button t.Label (fun s -> { s with Disabled = true; Focusable = false }) ignore (Cursor(CursorKind.NotAllowed, Opacity(0.45f, face)))
            else
                let i = on |> List.findIndex (fun x -> x = t.Id)
                let act (a: SemanticAction) =
                    match a with
                    | SemanticAction.Activate -> t.OnClick ()
                    | SemanticAction.Increment -> go (i + 1)
                    | SemanticAction.Decrement -> go (i - 1)
                    | SemanticAction.First -> go 0
                    | SemanticAction.Last -> go (on.Length - 1)
                    | _ -> ()
                Ui.semantic ui tid Role.Button t.Label (fun s -> { s with Focusable = (tabbable = Some t.Id) }) act (Ui.interactive ui tid t.OnClick (Ui.reach ui side side face))
        let drawn =
            placed |> List.map (fun (e, x, _) ->
                match e with
                | Item t -> shift x 0.0f (toolScene t)
                | Separator -> rectangle { bounds (x + (separatorWidth - 1.0f) * 0.5f) (side * 0.2f) 1.0f (side * 0.6f); fill th.Border })
        Semantic(Semantics.create id Role.Toolbar name, Group drawn)

    /// The tooltip of the tool the pointer is on: its name and, after it, what `hint` says of it (the key that does it).  In the coordinates of the toolbar, below it, and held left of `right`: an
    /// application draws it above its page, so that nothing clips it.
    let tooltip (ui: Ui<'m>) (id: string) (right: float32) (hint: string -> string) (entries: Entry list) : Scene =
        let th = ui.Theme
        let px = th.FontSize - 2.0f
        layout ui entries
        |> List.tryPick (fun (e, x, _) ->
            match e with
            | Item t when Ui.isHover ui (id + "/" + t.Id) -> Some(t, x)
            | _ -> None)
        |> Option.map (fun (t, x) ->
            let keys = hint t.Id
            let name = Ui.textWidth ui px t.Label
            let gap = if keys = "" then 0.0f else 14.0f
            let w = name + gap + (if keys = "" then 0.0f else Ui.textWidth ui px keys) + 20.0f
            let h = px * 1.2f + 12.0f
            Scene.translate (Scalar.max' 0.0f (min x (right - w))) (toolSize ui + 6.0f)
                (Group [ rectangle { bounds 0.0f 0.0f w h; radius th.Radius; fill th.SurfaceRaised; stroke th.Border 1.0f; shadow 0 6 16 (rgba 0 0 0 120) }
                         Scene.translate 10.0f 6.0f (Text(t.Label, Ui.textStyle ui px th.Text))
                         Scene.translate (10.0f + name + gap) 6.0f (Text(keys, Ui.textStyle ui px th.TextMuted)) ]))
        |> Option.defaultValue Empty
