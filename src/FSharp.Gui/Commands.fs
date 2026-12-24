namespace FSharp.Gui

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Wasm.Edit

/// Something an application can do, once.  The toolbar, the context menu, the palette, the help and the keyboard are all read from the list of them, so that an action is as reachable by
/// the keys as by the mouse, shows the key that does it wherever it is offered, and a new one is one entry.  `'model` is the application's model, `'msg` what its update takes.
type Command<'model, 'msg> =
    { Id: string
      Title: string
      /// What the palette and the help sort it under.
      Group: string
      /// The ways to press it, the first one is shown: "Ctrl+C", "Delete", a typed "g".
      Keys: string list
      /// How its icon is drawn at a size and a colour (the application's icon set: the gui has none), or no icon.
      Icon: (float32 -> Color -> Scene) option
      /// The message for the model that does it (it may depend on the model, the selection).
      Run: 'model -> 'msg
      /// Whether it can be done now (a copy needs something selected).
      Enabled: 'model -> bool
      /// Whether it is switched on, for the ones that are switches (the grid, the rulers).
      Active: 'model -> bool }

module Commands =

    let make (id: string) (group: string) (title: string) (keys: string list) (run: 'model -> 'msg) : Command<'model, 'msg> =
        { Id = id; Title = title; Group = group; Keys = keys; Icon = None; Run = run; Enabled = (fun _ -> true); Active = (fun _ -> false) }

    let withIcon (icon: float32 -> Color -> Scene) (c: Command<'m, 'a>) : Command<'m, 'a> = { c with Icon = Some icon }
    let whenEnabled (enabled: 'm -> bool) (c: Command<'m, 'a>) : Command<'m, 'a> = { c with Enabled = enabled }
    let whenActive (active: 'm -> bool) (c: Command<'m, 'a>) : Command<'m, 'a> = { c with Active = active }

    /// A key as it is shown: a letter in capitals (the key is `l`, the cap says L), a chord or a named key as it is.
    let showKey (key: string) : string = if key.Length = 1 then key.ToUpperInvariant() else key

    /// The key to show for a command: the first of its ways.
    let shortcut (c: Command<'m, 'a>) : string =
        match c.Keys with
        | k :: _ -> showKey k
        | [] -> ""

    /// The message that a key or a chord stands for, when its command can be done now.
    let resolve (all: Command<'m, 'a> list) (model: 'm) (key: string) : 'a option =
        all
        |> List.tryFind (fun c -> List.contains key c.Keys)
        |> Option.bind (fun c -> if c.Enabled model then Some(c.Run model) else None)

    /// The commands whose group, title or id contain every word of the query, the ones that can be done now first.
    let search (all: Command<'m, 'a> list) (model: 'm) (query: string) : Command<'m, 'a> list =
        let words = query.ToLowerInvariant().Split([| ' ' |], StringSplitOptions.RemoveEmptyEntries) |> Array.toList
        let hay (c: Command<'m, 'a>) = (c.Group + " " + c.Title + " " + c.Id).ToLowerInvariant()
        let hits = all |> List.filter (fun c -> words |> List.forall (fun w -> (hay c).Contains w))
        (hits |> List.filter (fun c -> c.Enabled model)) @ (hits |> List.filter (fun c -> not (c.Enabled model)))

    /// The groups of the help, in the order given, with their commands that have a key.
    let help (groups: string list) (all: Command<'m, 'a> list) : (string * Command<'m, 'a> list) list =
        groups |> List.map (fun g -> g, all |> List.filter (fun c -> c.Group = g && not c.Keys.IsEmpty))

/// The palette: a search over every command, with its key.  Type to narrow, Up and Down to move, Enter to do it, Escape to leave.  The state is the query (a line of text with a caret) and
/// which hit is lit; the application keeps it as `Palette option` in its model.
type PaletteState = { Query: TextBuf; Index: int }

/// What a key does to an open palette.
[<RequireQualifiedAccess>]
type PaletteOutcome<'msg> =
    /// the palette stays open, in this state
    | Stay of PaletteState
    | Close
    /// close it and do this
    | Do of 'msg

/// How the palette looks beyond what its commands give it: what the empty query says, what an empty list says, and the icon of the search (the gui has no icon set of its own: an application
/// draws it from its own).
type PaletteLook =
    { Placeholder: string
      NoMatch: string
      Search: (float32 -> Color -> Scene) option }

module Palette =

    /// The look of a palette that says `placeholder` when its query is empty, says "No command matches." when nothing is found and has no icon of search.
    let look (placeholder: string) : PaletteLook = { Placeholder = placeholder; NoMatch = "No command matches."; Search = None }

    let start : PaletteState = { Query = TextBuf.empty; Index = 0 }

    /// The id of the palette in the scene.  An application that opens it asks for this focus (and gives the focus back when it closes it): the toolkit hands a key to the widget that has the
    /// focus before the application sees it (Space and Enter on a tree row, the arrows on a tree), and the palette's keys are the palette's.
    let id : string = "palette"

    /// How many hits are listed at once.
    let rows : int = 9

    /// The commands listed for the query, and which is lit (its index is kept inside the list).
    let hits (all: Command<'m, 'a> list) (model: 'm) (p: PaletteState) : Command<'m, 'a> list * int =
        let found = Commands.search all model p.Query.Text
        found, max 0 (min (found.Length - 1) p.Index)

    /// What a key does to an open palette short of running a command: Escape leaves (`None`), Up and Down move the light (a light that goes past the list is kept inside it by `hits`), and every
    /// other key is the query's (the keys of `TextBuf`; one that is not the line's changes nothing).  Enter is not here: running the lit command needs the commands, see `key`.  An application whose
    /// model is made before its commands (it cannot name them) takes its keys with this.
    let step (shift: bool) (k: string) (p: PaletteState) : PaletteState option =
        match k with
        | "Escape" -> None
        | "Up" -> Some { p with Index = max 0 (p.Index - 1) }
        | "Down" -> Some { p with Index = p.Index + 1 }
        | _ ->
            match TextBuf.key shift k p.Query with
            | Some q -> Some { Query = q; Index = 0 }
            | None -> Some p

    /// What a key does while the palette is open: Escape leaves, Enter does the lit command when it can be done, the others are `step`.
    let key (shift: bool) (all: Command<'m, 'a> list) (model: 'm) (k: string) (p: PaletteState) : PaletteOutcome<'a> =
        match k with
        | "Enter" ->
            let found, lit = hits all model p
            (match List.tryItem lit found with
             | Some c when c.Enabled model -> PaletteOutcome.Do(c.Run model)
             | _ -> PaletteOutcome.Close)
        | _ ->
            match step shift k p with
            | Some next -> PaletteOutcome.Stay next
            | None -> PaletteOutcome.Close

    /// A text the platform typed (an umlaut, `@` of AltGr) goes into the query.
    let text (t: string) (p: PaletteState) : PaletteState = { Query = TextBuf.typed t p.Query; Index = 0 }

    /// The palette over a window of size `win`: a backdrop that closes it when pressed, the query with its caret, the hits with their icons, groups and keys, and what each key does at the foot.
    /// `onClose` and `onRun` are what the application does when a backdrop or a row is pressed.  `look` says what the empty query and an empty list say, and draws the icon of the search.
    let view (ui: Ui<'ui>) (all: Command<'m, 'a> list) (model: 'm) (p: PaletteState) (win: Vec2) (look: PaletteLook) (onClose: unit -> unit) (onRun: 'a -> unit) : Scene =
        let th = ui.Theme
        let found, lit = hits all model p
        let w = min 580.0f (win.X - 32.0f)
        let rowH = 34.0f
        let first = max 0 (min (found.Length - rows) (lit - rows + 1))
        let visible = found |> List.skip first |> List.truncate rows
        let h = 58.0f + float32 (max 1 visible.Length) * rowH + 40.0f
        let x, y = (win.X - w) * 0.5f, max 24.0f (win.Y * 0.14f)
        let row (i: int) (c: Command<'m, 'a>) : Scene =
            let index = first + i
            let id = "palette-" + c.Id
            let on = index = lit
            let enabled = c.Enabled model
            let ink = if on then th.OnAccent elif enabled then th.Text else th.TextMuted
            let keys = Commands.shortcut c
            let icon = (match c.Icon with Some draw -> shift 10.0f 8.0f (draw 18.0f ink) | None -> Empty)
            let body =
                Group [ rectangle { bounds 0.0f 0.0f (w - 16.0f) rowH; radius 6.0f; fill (if on then th.Accent elif Ui.isHover ui id then th.SurfaceRaised else Color.Transparent) }
                        icon
                        shift (if c.Icon.IsSome then 38.0f else 12.0f) 9.0f (Text(c.Title, Ui.textStyle ui 13.0f ink))
                        shift (w - 16.0f - Ui.textWidth ui 11.0f c.Group - 14.0f - (if keys = "" then 0.0f else Ui.textWidth ui 11.0f keys + 18.0f)) 11.0f
                              (Text(c.Group, Ui.textStyle ui 11.0f (if on then th.OnAccent else th.TextMuted)))
                        (if keys = "" then Empty
                         else shift (w - 16.0f - Ui.textWidth ui 11.0f keys - 12.0f) 11.0f (Text(keys, Ui.textStyle ui 11.0f (if on then th.OnAccent else th.Focus)))) ]
            shift 8.0f (58.0f + float32 i * rowH) (Ui.interactive ui id (fun () -> onClose (); (if enabled then onRun (c.Run model))) body)
        let query =
            if p.Query.Text = "" then Text(look.Placeholder, Ui.textStyle ui 15.0f th.TextMuted)
            else
                let before = Ui.textWidth ui 15.0f (p.Query.Text.Substring(0, p.Query.Caret))
                // the caret is a thin bar the size of the glyph ▏ at this size of letters (the palette drew that glyph at the end of the query before it had a caret that moves)
                Group [ Text(p.Query.Text, Ui.textStyle ui 15.0f th.Text)
                        rectangle { bounds (before - 0.32f) 0.72f 1.54f 17.58f; fill th.Text } ]
        Group [ Reactive((fun e -> match e with PointerDown _ -> onClose (); true | _ -> false), rectangle { bounds 0.0f 0.0f win.X win.Y; fill (rgba 0 0 0 130) })
                shift x y
                    (Semantic(Semantics.create id Role.StaticText ("Command palette, " + string found.Length + " commands"),
                              Group [ rectangle { bounds 0.0f 0.0f w h; radius 12.0f; fill th.Surface; stroke th.Border 1.0f; shadow 0 14 40 (rgba 0 0 0 190) }
                                      (match look.Search with Some draw -> shift 18.0f 17.0f (draw 20.0f th.TextMuted) | None -> Empty)
                                      shift (if look.Search.IsSome then 50.0f else 18.0f) 17.0f query
                                      rectangle { bounds 0.0f 52.0f w 1.0f; fill th.Border }
                                      Group(visible |> List.mapi row)
                                      (if found.IsEmpty then shift 20.0f 70.0f (Text(look.NoMatch, Ui.textStyle ui 13.0f th.TextMuted)) else Empty)
                                      shift 18.0f (h - 26.0f)
                                          (Text(sprintf "%d of %d   ·   ↑ ↓ move   Enter do it   Esc close" (if found.IsEmpty then 0 else lit + 1) found.Length, Ui.textStyle ui 11.0f th.TextMuted)) ])) ]
