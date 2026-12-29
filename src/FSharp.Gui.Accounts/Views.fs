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
        let top = 62.0f + float32 words.About.Length * 19.0f
        let h = top + float32 state.Inputs.Length * row' + 80.0f
        let x, y = (window.X - w) * 0.5f, max 8.0f ((window.Y - h) * 0.4f)
        let inner = w - 40.0f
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
                                      Group(words.About |> List.mapi (fun i s -> Scene.translate 20.0f (50.0f + float32 i * 19.0f) (line ui (th.FontSize - 1.0f) th.TextMuted inner s)))
                                      Scene.translate 20.0f top (Group fields)
                                      Scene.translate 20.0f (h - 76.0f) (line ui (th.FontSize - 1.0f) (Shell.toneAccent th Shell.Warn) inner state.Error)
                                      Scene.translate (w - 20.0f - rowWidth) (h - 50.0f) row ])) ]

    /// The height of the card of a space.
    let spaceHeight : float32 = 96.0f

    /// The space and the code other devices join it with.
    let space (ui: Ui<'m>) (panel: Panel.Props) (width: float32) (caption: string) (code: string) (about: string)
              (actions: (string * string * Button.Variant * (unit -> unit)) list) : Scene =
        let th = ui.Theme
        let row, rowWidth = buttons ui actions
        let beside = width - rowWidth - 48.0f
        Group [ Panel.ground ui panel width spaceHeight
                Scene.translate 18.0f 14.0f (line ui (th.FontSize - 2.0f) th.TextMuted beside caption)
                Scene.translate 18.0f 34.0f (line ui (th.FontSize + 1.0f) th.Text beside code)
                Scene.translate 18.0f 66.0f (line ui (th.FontSize - 2.0f) th.TextMuted (width - 36.0f) about)
                Scene.translate (width - rowWidth - 18.0f) 20.0f row ]

    let private rowHeight = 56.0f

    /// The height of the list of `count` people.
    let peopleHeight (count: int) : float32 = float32 count * (rowHeight + 8.0f)

    /// The people of the space, by name: who they are, their role and state, and what may be done.
    let people (ui: Ui<'m>) (panel: Panel.Props) (width: float32) (list: AccountPeople<'r>) : Scene =
        let th = ui.Theme
        let row (i: int) (a: Account<'r>) =
            let actions =
                if a.Login = list.Me then [ "account/own", "Change password", Button.Secondary, list.ChangeOwn ]
                else
                    [ "account/reset/" + a.Login, "Role & password", Button.Secondary, (fun () -> list.Reset a.Login)
                      "account/disable/" + a.Login, (if a.Disabled then "Enable" else "Disable"), Button.Secondary, (fun () -> list.SetDisabled a.Login (not a.Disabled)) ]
            let buttonsRow, buttonsWidth = buttons ui actions
            let state =
                if a.Disabled then "disabled"
                elif a.Temporary then "password not changed yet"
                elif List.contains a.Login list.Pending then "not sent yet"
                else ""
            let room = max 0.0f (width - buttonsWidth - 48.0f)
            let name = a.Name + "  ·  " + a.Login
            let caption = list.RoleTitle a.Role + (if a.Link = "" then "" else "  ·  " + a.Link) + (if state = "" then "" else "  ·  " + state)
            Scene.translate 0.0f (float32 i * (rowHeight + 8.0f))
                (Semantic(Semantics.create ("account/" + a.Login) Role.Region (name + ", " + caption),
                          Group [ Panel.ground ui panel width rowHeight
                                  Scene.translate 18.0f 10.0f (line ui th.FontSize (if a.Disabled then th.TextMuted else th.Text) room name)
                                  Scene.translate 18.0f 32.0f (line ui (th.FontSize - 2.0f) th.TextMuted room caption)
                                  Scene.translate (width - buttonsWidth - 14.0f) ((rowHeight - th.ControlHeight) * 0.5f) buttonsRow ]))
        Group(list.Accounts |> List.sortBy (fun a -> a.Name) |> List.mapi row)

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
