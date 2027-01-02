namespace FSharp.Gui

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl

/// What the keys of one program go to: its own root, and the areas it draws (`Area`).  The host makes a new one for every scene.
type Keyboard =
    { /// drawn in an area of another program: its `root` hands its keys to that area and is no target of its own
      Nested: bool
      mutable Root: (InputEvent -> unit) voption
      Areas: ResizeArray<struct (string * Keyboard)> }

module Keyboard =
    let create (nested: bool) : Keyboard = { Nested = nested; Root = ValueNone; Areas = ResizeArray() }

    /// The root of the area that the focus is in, of those that this program draws; `ValueNone` while the focus is the program's own.
    let focused (focus: string option) (k: Keyboard) : (InputEvent -> unit) voption =
        match focus with
        | None -> ValueNone
        | Some f ->
            let mutable found = ValueNone
            let mutable length = 0
            for struct (id, inner) in k.Areas do
                if id.Length > length && f.StartsWith(id + "/") then
                    found <- inner.Root
                    length <- id.Length
            found

/// Transient interaction state shared by all widgets. Lives in the application model.
type UiState =
    { Hover: string option
      Pressed: string option
      Focus: string option
      /// the widget that has the focus because it was pressed, not because a key moved the focus there
      Tapped: string option
      /// the widget a key (or the application) has just moved the focus to: the host scrolls it into view before the next scene
      Reveal: string voption
      Shift: bool
      /// what points, where the platform says it (`Host.Finger`): a finger, or a mouse or pen
      Finger: bool voption
      /// where the keys of the scene being built go; `ValueNone` outside a host, where areas hear none
      Keys: Keyboard voption }

[<RequireQualifiedAccess>]
type UiMsg =
    | Hover of string
    | Unhover of string
    | Press of string
    | Release
    | Focus of string
    | Blur
    | Shift of bool
    | Finger of bool

module UiState =
    let empty = { Hover = None; Pressed = None; Focus = None; Tapped = None; Reveal = ValueNone; Shift = false; Finger = ValueNone; Keys = ValueNone }

    let update (s: UiState) (m: UiMsg) : UiState =
        match m with
        | UiMsg.Hover id   -> { s with Hover = Some id }
        | UiMsg.Unhover id -> if s.Hover = Some id then { s with Hover = None } else s
        | UiMsg.Press id   -> { s with Pressed = Some id }
        | UiMsg.Release    -> { s with Pressed = None }
        | UiMsg.Focus id   ->
            let tapped = s.Pressed = Some id
            { s with Focus = Some id; Tapped = (if tapped then Some id else None); Reveal = (if tapped then ValueNone else ValueSome id) }
        | UiMsg.Blur       -> { s with Focus = None; Tapped = None }
        | UiMsg.Shift v    -> { s with Shift = v }
        | UiMsg.Finger v   -> { s with Finger = ValueSome v }

    /// The state as a program in the area `id` sees it: the ids that are under the area's, without it.
    let within (id: string) (keys: Keyboard) (s: UiState) : UiState =
        let prefix = id + "/"
        let own (at: string option) =
            match at with
            | Some f when f.StartsWith prefix -> Some(f.Substring prefix.Length)
            | _ -> None
        { s with
            Hover = own s.Hover
            Pressed = own s.Pressed
            Focus = own s.Focus
            Tapped = own s.Tapped
            Reveal = (match s.Reveal with ValueSome f when f.StartsWith prefix -> ValueSome(f.Substring prefix.Length) | _ -> ValueNone)
            Keys = ValueSome keys }

    /// Tab / Shift+Tab over an explicit focus order.
    let cycleFocus (order: string list) (backwards: bool) (s: UiState) : UiState =
        match order with
        | [] -> s
        | _ ->
            let arr = Array.ofList order
            let n = arr.Length
            let next =
                match s.Focus |> Option.bind (fun f -> Array.tryFindIndex ((=) f) arr) with
                | Some i -> arr.[((if backwards then i - 1 else i + 1) % n + n) % n]
                | None -> if backwards then arr.[n - 1] else arr.[0]
            { s with Focus = Some next }

module UiMsg =
    /// A message of a program in the area `id` as the host's: its ids are under the area's.
    let under (id: string) (m: UiMsg) : UiMsg =
        match m with
        | UiMsg.Hover e -> UiMsg.Hover(id + "/" + e)
        | UiMsg.Unhover e -> UiMsg.Unhover(id + "/" + e)
        | UiMsg.Press e -> UiMsg.Press(id + "/" + e)
        | UiMsg.Focus e -> UiMsg.Focus(id + "/" + e)
        | other -> other

/// Everything a widget needs to draw and to talk back to the application.
/// `Lift` wraps widget-level messages into the app's message type, `Send` dispatches.
type Ui<'Msg> =
    { Theme: Theme
      Text: ITextEngine
      State: UiState
      Time: float32
      Lift: UiMsg -> 'Msg
      Send: 'Msg -> unit }

module Ui =
    let inline private emit (ui: Ui<'m>) (m: UiMsg) = ui.Send(ui.Lift m)

    let isHover (ui: Ui<'m>) id = ui.State.Hover = Some id
    let isPressed (ui: Ui<'m>) id = ui.State.Pressed = Some id
    let isFocused (ui: Ui<'m>) id = ui.State.Focus = Some id

    /// Whether what a person works with is a finger: as the platform says, and where it says nothing as the theme is meant (a touch theme).  A mouse selects by dragging, a finger moves
    /// what it drags; a ring around what was tapped is for a keyboard.
    let byFinger (ui: Ui<'m>) : bool = ui.State.Finger |> ValueOption.defaultValue (Theme.isTouch ui.Theme)

    /// Move the keyboard focus to the element `id`: for a widget that walks its own parts with the arrows (a tree).
    let focusOn (ui: Ui<'m>) (id: string) : unit = emit ui (UiMsg.Focus id)

    let textStyle (ui: Ui<'m>) (size: float32) (color: Color) : TextStyle =
        { TextStyle.defaultStyle ui.Theme.Font with SizePx = size; Color = color; Wrap = false }

    /// Natural size of arbitrary content (runs real layout + text shaping).
    let measure (ui: Ui<'m>) (s: Scene) : Rect =
        match Resolve.bounds (Resolve.resolve ui.Text Single.MaxValue s) with
        | Some b -> b
        | None -> Rect.zero

    let textWidth (ui: Ui<'m>) (size: float32) (s: string) : float32 =
        if s.Length = 0 then 0.0f else (ui.Text.Layout(s, textStyle ui size Color.Black, 0.0f)).Width

    /// The text as it fits `width`: whole, or cut at a character with an ellipsis.
    let ellipsis (ui: Ui<'m>) (size: float32) (width: float32) (s: string) : string =
        if textWidth ui size s <= width then s
        else
            // the longest start that fits, found by halving: a long note is measured a few times, not once a character
            let mutable lo = 0
            let mutable hi = s.Length - 1
            while lo < hi do
                let mid = (lo + hi + 1) / 2
                if textWidth ui size (s.Substring(0, mid) + "…") <= width then lo <- mid else hi <- mid - 1
            let cut = if lo > 0 && Char.IsHighSurrogate s.[lo - 1] then lo - 1 else lo
            s.Substring(0, cut).TrimEnd() + "…"

    /// Move content so its natural top-left is the origin.
    let normalize (ui: Ui<'m>) (s: Scene) : Scene * Vec2 =
        let b = measure ui s
        (if b.X = 0.0f && b.Y = 0.0f then s else Scene.translate (-b.X) (-b.Y) s), Vec2.create b.W b.H

    /// The smallest target a pointer or a finger has to hit (WCAG 2.5.8): widgets are at least this high and wide.
    [<Literal>]
    let MinTarget = 24.0f

    /// A control of `w` x `h` that is smaller than the theme's `Target` keeps a hit area of that size: a transparent rectangle, centred on it, grows the bounds that a pointer hits and that assistive technology reports, and
    /// moves nothing that is drawn.  With the default target (24) nothing of the toolkit is smaller, so a wide window draws what it drew.
    let reach (ui: Ui<'m>) (w: float32) (h: float32) (content: Scene) : Scene =
        let t = ui.Theme.Target
        if w >= t && h >= t then content
        else
            let (rw, rh) = (max w t, max h t)
            Group [ rectangle { bounds ((w - rw) * 0.5f) ((h - rh) * 0.5f) rw rh; fill Color.Transparent }; content ]

    /// What is drawn in the band of the least target (24 px), centred in the taller band of a touch theme.  In the default theme the parts are returned as they are, so that a wide window draws the scene it drew.
    let inBand (th: Theme) (parts: Scene list) : Scene list =
        let dy = (th.Target - MinTarget) * 0.5f
        if dy <= 0.0f then parts else [ Scene.translate 0.0f dy (Group parts) ]

    /// The focus ring of a widget of `w` x `h`: 2 px inside its box, in the theme's `Focus` colour, only while it has the
    /// focus.  Inside, so that focusing never changes the layout.
    let focusRing (ui: Ui<'m>) (id: string) (w: float32) (h: float32) (corner: float32) : Scene =
        // on a touch screen a ring that stays behind a finger is noise: there it shows where the keyboard is, not what was tapped
        if isFocused ui id && not (ui.State.Tapped = Some id && byFinger ui) then
            rectangle { bounds 1.0f 1.0f (w - 2.0f) (h - 2.0f); radius corner; stroke ui.Theme.Focus 2.0f }
        else Empty

    /// A text box that is only shown: Enter and Space open it (`Activate`).  One that is written is not marked, and keeps both for the application.
    let closed (s: Semantics) : Semantics = { s with Expanded = ValueSome false }

    /// Describes a widget to assistive technology.  The keyboard focus of the platform and the toolkit's follow each other
    /// through `Focus` / `Blur`; `act` handles the rest (`Activate`, `Increment`, …).
    let semantic (ui: Ui<'m>) (id: string) (role: Role) (name: string) (configure: Semantics -> Semantics)
                 (act: SemanticAction -> unit) (content: Scene) : Scene =
        let focused = isFocused ui id
        let act' (a: SemanticAction) =
            match a with
            | SemanticAction.Focus -> if not focused then emit ui (UiMsg.Focus id)
            | SemanticAction.Blur -> if focused then emit ui UiMsg.Blur
            | other -> act other
        Semantic(configure { Semantics.create id role name with Focusable = true; Focused = focused; Act = act' }, content)

    /// Standard pointer behaviour: hover / press / focus bookkeeping + a click callback.
    let interactive (ui: Ui<'m>) (id: string) (onClick: unit -> unit) (content: Scene) : Scene =
        Cursor(CursorKind.Pointer, Reactive(
            (fun e ->
                match e with
                | PointerEnter _ -> emit ui (UiMsg.Hover id); true
                | PointerLeave _ -> emit ui (UiMsg.Unhover id); true
                | PointerDown(_, 0) -> emit ui (UiMsg.Press id); emit ui (UiMsg.Focus id); true
                | PointerUp(p, 0) ->
                    emit ui UiMsg.Release
                    // pointer positions are local to this widget: activate only if released over it
                    if Rect.contains p (measure ui content) then onClick ()
                    true
                | _ -> false),
            content))

    /// The toolkit's name of a key: a browser says `ArrowLeft` and `" "`, a desktop host (Silk.NET) `Left` and `Space`.
    let keyName (key: string) : string =
        match key with
        | "ArrowLeft" -> "Left"
        | "ArrowRight" -> "Right"
        | "ArrowUp" -> "Up"
        | "ArrowDown" -> "Down"
        | " " -> "Space"
        | other -> other

    /// The keys the toolkit handles for every application: Tab and Shift+Tab over the focusable widgets (in the order of the
    /// scene), Enter and Space on the focused button / check box / switch / combo box / tree node, the arrows, Home and End on a
    /// slider, a scrollable region or a tree (Up and Down walk its rows, Right and Left open and close a node), Escape on an open combo box.  True when it took the key.
    let private handleKey (ui: Ui<'m>) (content: Scene) (key: string) : bool =
        let nodes = SemanticTree.walk content
        let order = SemanticTree.focusOrder nodes
        let focused = ui.State.Focus |> Option.bind (fun f -> nodes |> Array.tryFind (fun s -> s.Id = f))
        let act (a: SemanticAction) =
            match focused with
            | Some s when not s.Disabled -> s.Act a; true
            | _ -> false
        let isRole (r: Role) = match focused with Some s -> s.Role = r | None -> false
        // a button of a toolbar: its id is the toolbar's id and its own (`Toolbar.view`, as the nodes of a tree and the tabs of a strip are named); Left and Right walk the tools, as the arrows walk a strip of tabs
        let inToolbar =
            match focused with
            | Some s when s.Role = Role.Button -> nodes |> Array.exists (fun t -> t.Role = Role.Toolbar && s.Id.StartsWith(t.Id + "/"))
            | _ -> false
        match key with
        | "Tab" when order.Length > 0 ->
            let n = order.Length
            let at = ui.State.Focus |> Option.bind (fun f -> order |> Array.tryFindIndex (fun s -> s.Id = f))
            let next =
                match at with
                | Some i -> order.[((if ui.State.Shift then i - 1 else i + 1) % n + n) % n]
                | None -> if ui.State.Shift then order.[n - 1] else order.[0]
            emit ui (UiMsg.Focus next.Id)
            true
        | "Enter" | "Space" ->
            // of the text boxes only a closed one (`closed`): a box that is written types a space and ends or breaks its line with them, which is the application's to do
            let opens = isRole Role.TextBox && focused |> Option.exists (fun s -> s.Expanded = ValueSome false)
            if opens || isRole Role.Button || isRole Role.CheckBox || isRole Role.Switch || isRole Role.Option || isRole Role.ComboBox || isRole Role.Tab || isRole Role.TreeItem
            then act SemanticAction.Activate
            else false
        | "Down" when isRole Role.TreeItem -> act SemanticAction.Increment
        | "Up" when isRole Role.TreeItem -> act SemanticAction.Decrement
        | "Right" when isRole Role.TreeItem -> act SemanticAction.Expand
        | "Left" when isRole Role.TreeItem -> act SemanticAction.Collapse
        | "Left" when inToolbar -> act SemanticAction.Decrement
        | "Right" when inToolbar -> act SemanticAction.Increment
        | "Left" | "Right" | "Up" | "Down" ->
            // a slider grows to the right and upwards; a list, a strip of tabs and a region are read to the right and downwards
            let forward = key = "Right" || key = (if isRole Role.Slider then "Up" else "Down")
            if isRole Role.Slider || isRole Role.ComboBox || isRole Role.Region || isRole Role.Tab then
                act (if forward then SemanticAction.Increment else SemanticAction.Decrement)
            else false
        | "Home" -> if isRole Role.Slider || isRole Role.Region || isRole Role.Tab || isRole Role.TreeItem || inToolbar then act SemanticAction.First else false
        | "End" -> if isRole Role.Slider || isRole Role.Region || isRole Role.Tab || isRole Role.TreeItem || inToolbar then act SemanticAction.Last else false
        | "Escape" ->
            match focused with
            | Some s when s.Expanded = ValueSome true -> act SemanticAction.Dismiss
            | _ -> false
        | _ -> false

    /// Wrap the whole UI once: delivers key events to the app (the pointer is always "over" the
    /// root, so the hover chain always contains it) and clears focus on background clicks.  Keys the toolkit handles
    /// itself (see `handleKey`) do not reach `onKey`; the others do, under the toolkit's key names (`keyName`).
    ///
    /// `rootText` is the same for a host that has a text event (`TextInput`): what was typed reaches `onText` as the platform made it, and `onKey` only gets the keys that are not text
    /// (Backspace, Enter, the arrows, Space for the widgets that take it).  `root` does not hear text: an app that edits text takes `rootText`.
    ///
    /// `claims` names the keys the application takes itself now, before the toolkit (a code editor that has the focus takes Tab to indent).
    let rootClaiming (claims: string -> bool) (ui: Ui<'m>) (onKey: string -> unit) (onText: string -> unit) (content: Scene) : Scene =
        // the area that has the focus, of those in `content`: its keys and its text are its own
        let area () =
            match ui.State.Keys with
            | ValueSome k -> Keyboard.focused ui.State.Focus k
            | ValueNone -> ValueNone
        let hear (e: InputEvent) : bool =
            match e with
            | KeyDown ("ShiftLeft" | "ShiftRight" | "Shift") -> emit ui (UiMsg.Shift true); true
            | KeyUp ("ShiftLeft" | "ShiftRight" | "Shift") -> emit ui (UiMsg.Shift false); true
            | KeyDown k ->
                let k' = keyName k
                if claims k' then onKey k'
                else
                    match area () with
                    // Tab walks the whole focus order, into an area and out of it; every other key is the area's
                    | ValueSome inner when k' <> "Tab" -> inner e
                    | _ -> if not (handleKey ui content k') then onKey k'
                true
            | TextInput t ->
                match area () with
                | ValueSome inner -> inner e
                | ValueNone -> onText t
                true
            | PointerDown _ -> emit ui UiMsg.Blur; false
            | _ -> false
        match ui.State.Keys with
        // in an area: the program around hands the keys down, and the pointer is not what says whose they are
        | ValueSome k when k.Nested ->
            k.Root <- ValueSome(fun e -> hear e |> ignore)
            content
        | _ -> Reactive(hear, content)

    let rootText (ui: Ui<'m>) (onKey: string -> unit) (onText: string -> unit) (content: Scene) : Scene = rootClaiming (fun _ -> false) ui onKey onText content

    let root (ui: Ui<'m>) (onKey: string -> unit) (content: Scene) : Scene = rootText ui onKey ignore content

module Fit =
    /// The text broken at spaces into lines of at most `width`; a word that is wider than that is cut.
    let lines (ui: Ui<'m>) (size: float32) (width: float32) (s: string) : string list =
        let full, last =
            s.Split(' ')
            |> Array.fold (fun (full: string list, line: string) word ->
                let longer = if line = "" then word else line + " " + word
                if line = "" || Ui.textWidth ui size longer <= width then full, longer else line :: full, word) ([], "")
        List.rev (last :: full) |> List.map (Ui.ellipsis ui size width)

/// Minimal single-line text editing for hosts that only deliver key *names*
/// (Silk.NET style: "A", "Space", "Number1", "Backspace"). Caret is always at the end.
module TextEdit =
    /// The character a punctuation key name types.
    let private punct (key: string) : string option =
        match key with
        | "Space" -> Some " "
        | "Period" -> Some "."
        | "Comma" -> Some ","
        | "Minus" -> Some "-"
        | "Slash" -> Some "/"
        | "Semicolon" -> Some ";"
        | "Apostrophe" -> Some "'"
        | "Equal" -> Some "="
        | "Underscore" -> Some "_"
        | _ -> None

    /// The character a character types while Shift is held (US layout), for the keys that are not letters.
    let private shifted (c: string) : string option =
        match c with
        | "1" -> Some "!"
        | "2" -> Some "@"
        | "3" -> Some "#"
        | "4" -> Some "$"
        | "5" -> Some "%"
        | "6" -> Some "^"
        | "7" -> Some "&"
        | "8" -> Some "*"
        | "9" -> Some "("
        | "0" -> Some ")"
        | "-" -> Some "_"
        | "=" -> Some "+"
        | ";" -> Some ":"
        | "'" -> Some "\""
        | "," -> Some "<"
        | "." -> Some ">"
        | "/" -> Some "?"
        | _ -> None

    let keyChar (shift: bool) (key: string) : string option =
        // A single character that is not a letter or a digit is the character itself, as a browser names a key (".", "?", "@", "\"", with the layout and Shift already applied); the names of a
        // desktop host are words ("Period", "Number1"), so nothing is lost.  It used to be dropped: only letters, digits, a space and the US names of the punctuation could be typed.
        if key.Length = 1 && not (Char.IsLetterOrDigit key.[0]) && not (Char.IsControl key.[0]) then Some key else
        let plain =
            if key.Length = 1 && Char.IsLetterOrDigit key.[0] then Some (key.ToLowerInvariant())
            elif (key.StartsWith "Number" || key.StartsWith "Keypad") && key.Length = 7 && Char.IsDigit key.[6] then Some (key.Substring 6)
            else punct key
        match plain with
        | Some c when shift -> (match shifted c with Some u -> Some u | None -> Some (c.ToUpperInvariant()))
        | other -> other

    /// Text a host that has a text event delivers (`TextInput`): appended as it is, because the platform has applied the layout, Shift and Caps Lock.  A control character is not text.
    let typed (text: string) (value: string) : string =
        if text.Length = 0 || Char.IsControl text.[0] then value else value + text

    /// Apply one key to the text (`shift` = Shift currently held, tracked in `UiState.Shift`).
    let apply (shift: bool) (key: string) (value: string) : string =
        match key with
        | "Backspace" -> if value.Length > 0 then value.Substring(0, value.Length - 1) else value
        | k -> match keyChar shift k with Some c -> value + c | None -> value
