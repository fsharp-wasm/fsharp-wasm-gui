namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Wasm.Data
open FSharp.Wasm.Accounts

/// The words of a form: its title, what to know, and what stands on its button.
type AccountWords =
    { Title: string
      About: string list
      Action: string }

/// The people of a space, and what may be asked for them.
type AccountPeople<'r> =
    { Accounts: Account<'r> list
      /// the login of who is looking
      Me: string
      RoleTitle: 'r -> string
      /// logins the server has not taken yet
      Pending: string list
      ChangeOwn: unit -> unit
      Reset: string -> unit
      SetDisabled: string -> bool -> unit }

module AccountViews =
    let private line (ui: Ui<'m>) (size: float32) (color: Color) (width: float32) (s: string) : Scene = Text(Ui.ellipsis ui size width s, Ui.textStyle ui size color)

    let private buttons (ui: Ui<'m>) (items: (string * string * Button.Variant * (unit -> unit)) list) : Scene * float32 =
        Button.row ui [ for id, label, variant, onClick in items -> id, { Button.make label onClick with Variant = variant } ]

    /// The form in the middle of the window, over a backdrop.  `cancel` is `None` for a form that cannot be left (`Session.forced`).
    let form (ui: Ui<'m>) (window: Vec2) (words: AccountWords) (state: AccountForm) (change: AccountForm -> unit) (submit: unit -> unit) (cancel: (unit -> unit) option) : Scene =
        let th = ui.Theme
        let w = min 460.0f (window.X - 24.0f)
        let row' = th.ControlHeight + 30.0f
        let inner = w - 40.0f
        let about = words.About |> List.collect (Fit.lines ui (th.FontSize - 1.0f) inner)
        let top = 62.0f + float32 about.Length * 19.0f
        let h = top + float32 state.Inputs.Length * row' + th.ControlHeight + 46.0f
        let x, y = (window.X - w) * 0.5f, max 8.0f ((window.Y - h) * 0.4f)
        let fields =
            state.Inputs |> List.mapi (fun i input ->
                let focus () = change { state with Focus = i }
                let id = "dialog-" + input.Key
                let field =
                    if input.Secret then
                        TextField.viewSecret ui id input.Label state.Revealed input.Text.Text input.Text.Caret (state.Focus = i) inner focus (fun () ->
                            change { state with Focus = i; Revealed = not state.Revealed })
                    elif input.Options.IsEmpty then TextField.viewLine ui id input.Label false "" input.Text.Text input.Text.Caret (state.Focus = i) inner focus
                    else
                        let turn (by: int) () =
                            change { state with Focus = i; Inputs = state.Inputs |> List.mapi (fun k x -> if k = i then AccountForm.turned by x else x) }
                        let back, backWidth = buttons ui [ id + "/back", "‹", Button.Secondary, turn -1 ]
                        let more, moreWidth = buttons ui [ id + "/next", "›", Button.Secondary, turn 1 ]
                        Group [ back
                                Scene.translate (backWidth + 12.0f) ((th.ControlHeight - th.FontSize * 1.2f) * 0.5f)
                                    (line ui th.FontSize (if state.Focus = i then th.Focus else th.Text) (inner - backWidth - moreWidth - 24.0f) input.Text.Text)
                                Scene.translate (inner - moreWidth) 0.0f more ]
                Scene.translate 0.0f (float32 i * row')
                    (Group [ Text(input.Label, Ui.textStyle ui (th.FontSize - 2.0f) th.TextMuted); Scene.translate 0.0f 18.0f field ]))
        let row, rowWidth =
            buttons ui
                [ match cancel with
                  | Some cancel -> yield "dialog-cancel", "Cancel", Button.Secondary, cancel
                  | None -> ()
                  yield "dialog-ok", (if state.Busy then "Working…" else words.Action), Button.Primary, submit ]
        Group [ Reactive((fun e -> match e with PointerDown _ -> true | _ -> false), rectangle { bounds 0.0f 0.0f window.X window.Y; fill (rgba 0 0 0 150) })
                Scene.translate x y
                    (Semantic(Semantics.create "dialog" Role.Region words.Title,
                              Group [ rectangle { bounds 0.0f 0.0f w h; radius 14.0f; fill th.Surface; stroke th.Border 1.0f; shadow 0 18 48 (rgba 0 0 0 190) }
                                      Scene.translate 20.0f 18.0f (line ui (th.FontSize + 4.0f) th.Text inner words.Title)
                                      Group(about |> List.mapi (fun i s -> Scene.translate 20.0f (50.0f + float32 i * 19.0f) (line ui (th.FontSize - 1.0f) th.TextMuted inner s)))
                                      Scene.translate 20.0f top (Group fields)
                                      Scene.translate 20.0f (h - th.ControlHeight - 42.0f) (line ui (th.FontSize - 1.0f) (Shell.toneAccent th Shell.Warn) inner state.Error)
                                      Scene.translate (w - 20.0f - rowWidth) (h - th.ControlHeight - 16.0f) row ])) ]

    /// Text and buttons stand side by side while this much is left for the text; else the buttons go below it (a phone).
    let private stacked (width: float32) (buttonsWidth: float32) : bool = width - buttonsWidth - 48.0f < 240.0f

    let private buttonsWidth (ui: Ui<'m>) (actions: (string * string * Button.Variant * (unit -> unit)) list) : float32 = snd (buttons ui actions)

    /// The height of the card of a space where the buttons stand beside the code.
    let spaceHeight : float32 = 96.0f

    /// The height of the card of a space at this width.
    let spaceHeightAt (ui: Ui<'m>) (width: float32) (about: string) (actions: (string * string * Button.Variant * (unit -> unit)) list) : float32 =
        if not (stacked width (buttonsWidth ui actions)) then spaceHeight
        else
            let size = ui.Theme.FontSize - 2.0f
            72.0f + ui.Theme.ControlHeight + float32 (Fit.lines ui size (width - 36.0f) about).Length * size * 1.4f + 12.0f

    /// The space and the code other devices join it with.
    let space (ui: Ui<'m>) (panel: Panel.Props) (width: float32) (caption: string) (code: string) (about: string)
              (actions: (string * string * Button.Variant * (unit -> unit)) list) : Scene =
        let th = ui.Theme
        let row, rowWidth = buttons ui actions
        let below = stacked width rowWidth
        let beside = if below then width - 36.0f else width - rowWidth - 48.0f
        Group [ Panel.ground ui panel width (spaceHeightAt ui width about actions)
                Scene.translate 18.0f 14.0f (line ui (th.FontSize - 2.0f) th.TextMuted beside caption)
                Scene.translate 18.0f 34.0f (line ui (th.FontSize + 1.0f) th.Text beside code)
                (if below then Scene.translate 18.0f (72.0f + th.ControlHeight) (Paragraph.view ui (th.FontSize - 2.0f) th.TextMuted (width - 36.0f) about)
                 else Scene.translate 18.0f 66.0f (line ui (th.FontSize - 2.0f) th.TextMuted (width - 36.0f) about))
                (if below then Scene.translate 18.0f 62.0f row else Scene.translate (width - rowWidth - 18.0f) 20.0f row) ]

    let private rowHeight = 56.0f
    let private rowGap = 8.0f

    /// The height of the list of `count` people, their buttons beside them.
    let peopleHeight (count: int) : float32 = float32 count * (rowHeight + rowGap)

    let private actionsOf (list: AccountPeople<'r>) (a: Account<'r>) =
        if a.Login = list.Me then [ "account/own", "Change password", Button.Secondary, list.ChangeOwn ]
        else
            [ "account/reset/" + a.Login, "Role & password", Button.Secondary, (fun () -> list.Reset a.Login)
              "account/disable/" + a.Login, (if a.Disabled then "Enable" else "Disable"), Button.Secondary, (fun () -> list.SetDisabled a.Login (not a.Disabled)) ]

    /// Where each person's row starts and how high it is, in the order shown.
    let private placed (ui: Ui<'m>) (width: float32) (list: AccountPeople<'r>) =
        list.Accounts
        |> List.sortBy (fun a -> a.Name)
        |> List.mapFold (fun (top: float32) a ->
            let actions = actionsOf list a
            let below = stacked width (buttonsWidth ui actions)
            let height = if below then rowHeight + ui.Theme.ControlHeight + 12.0f else rowHeight
            (a, actions, below, top, height), top + height + rowGap) 0.0f

    /// The height of the list of people at this width.
    let peopleHeightAt (ui: Ui<'m>) (width: float32) (list: AccountPeople<'r>) : float32 = snd (placed ui width list)

    /// The people of the space, by name: who they are, their role and state, and what may be done.
    let people (ui: Ui<'m>) (panel: Panel.Props) (width: float32) (list: AccountPeople<'r>) : Scene =
        let th = ui.Theme
        let row (a: Account<'r>, actions, below: bool, top: float32, height: float32) =
            let buttonsRow, rowWidth = buttons ui actions
            let state =
                if a.Disabled then "disabled"
                elif a.Temporary then "password not changed yet"
                elif List.contains a.Login list.Pending then "not sent yet"
                else ""
            let room = max 0.0f (if below then width - 36.0f else width - rowWidth - 48.0f)
            let name = a.Name + "  ·  " + a.Login
            let caption = list.RoleTitle a.Role + (if a.Link = "" then "" else "  ·  " + a.Link) + (if state = "" then "" else "  ·  " + state)
            Scene.translate 0.0f top
                (Semantic(Semantics.create ("account/" + a.Login) Role.Region (name + ", " + caption),
                          Group [ Panel.ground ui panel width height
                                  Scene.translate 18.0f 10.0f (line ui th.FontSize (if a.Disabled then th.TextMuted else th.Text) room name)
                                  Scene.translate 18.0f 32.0f (line ui (th.FontSize - 2.0f) th.TextMuted room caption)
                                  (if below then Scene.translate 18.0f rowHeight buttonsRow
                                   else Scene.translate (width - rowWidth - 14.0f) ((rowHeight - th.ControlHeight) * 0.5f) buttonsRow) ]))
        Group(fst (placed ui width list) |> List.map row)

    /// Day and time (UTC) of milliseconds since 1970.
    let private moment (at: int64) : string =
        let minutes = int (at / 60000L % 1440L)
        let two (n: int) = (string n).PadLeft(2, '0')
        Dates.iso (int (at / 86400000L)) + "  " + two (minutes / 60) + ":" + two (minutes % 60)

    /// The newest entries a log shows.
    [<Literal>]
    let private Shown = 400

    /// The audit log, the newest first: who, when and what.  Of a long log only the rows in the view (`offset` and `height` of the scrolling page) are drawn.
    let trail (ui: Ui<'m>) (width: float32) (offset: float32) (height: float32) (steps: Step<'c> list) : Scene =
        let th = ui.Theme
        let newest = steps |> List.sortByDescending (fun s -> s.At) |> List.truncate Shown
        let narrow = width < 560.0f
        let h = if narrow then 46.0f else 30.0f
        let first = max 0 (int (offset / h) - 2)
        let count = int (height / h) + 6
        let rows =
            newest |> List.indexed |> List.filter (fun (i, _) -> i >= first && i < first + count)
            |> List.map (fun (i, s) ->
                let who = line ui (th.FontSize - 1.0f) th.TextMuted (if narrow then width - 24.0f else 280.0f) (moment s.At + "  ·  " + s.By)
                let what = line ui th.FontSize th.Text (if narrow then width - 24.0f else width - 320.0f) s.What
                Scene.translate 0.0f (float32 i * h)
                    (Semantic(Semantics.create "" Role.StaticText (moment s.At + " " + s.By + " " + s.What),
                              Group [ rectangle { bounds 0.0f (h - 1.0f) width 1.0f; fill th.Border }
                                      Scene.translate 8.0f 7.0f who
                                      (if narrow then Scene.translate 8.0f 24.0f what else Scene.translate 300.0f 6.0f what) ])))
        Group [ Group rows
                rectangle { bounds 0.0f (float32 newest.Length * h) 1.0f 8.0f; fill Color.Transparent } ]
