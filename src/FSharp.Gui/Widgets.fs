namespace FSharp.Gui

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl

/// Every widget is a pure function `(ui, id, props) -> Scene`. The scene's natural top-left is
/// the origin, so widgets drop straight into `column { }` / `row { }`.

/// The roles of the scene's semantics, reachable where a module defines a `Role` of its own (`Label`).
module internal SemanticRoles =
    let heading (level: int) : Role = Role.Heading level
    let staticText : Role = Role.StaticText

module Label =
    type Role = Body | Muted | Caption | Heading | Title

    /// The text of a role with the size of its letters set: what the property "font size" of an editor says; the colour and the semantics stay the role's.
    let viewSized (ui: Ui<'m>) (role: Role) (fontSize: float32 voption) (s: string) : Scene =
        let th = ui.Theme
        let size, color =
            match role with
            | Body -> th.FontSize, th.Text
            | Muted -> th.FontSize, th.TextMuted
            | Caption -> th.FontSize - 2.0f, th.TextMuted
            | Heading -> th.FontSize + 4.0f, th.Text
            | Title -> th.FontSize + 10.0f, th.Text
        let size = defaultValueArg fontSize size
        let semantics =
            match role with
            | Title -> SemanticRoles.heading 1
            | Heading -> SemanticRoles.heading 2
            | _ -> SemanticRoles.staticText
        Semantic(Semantics.create "" semantics s, Text(s, Ui.textStyle ui size color))

    let view (ui: Ui<'m>) (role: Role) (s: string) : Scene = viewSized ui role ValueNone s

module Divider =
    let horizontal (ui: Ui<'m>) (width: float32) : Scene =
        rectangle { bounds 0.0f 0.0f width 1.0f; fill ui.Theme.Border }
    let vertical (ui: Ui<'m>) (height: float32) : Scene =
        rectangle { bounds 0.0f 0.0f 1.0f height; fill ui.Theme.Border }

module Panel =
    type Props = { Padding: float32; Radius: float32; Fill: Color voption; Border: bool; Shadow: bool }

    let card : Props = { Padding = 14.0f; Radius = 10.0f; Fill = ValueNone; Border = true; Shadow = true }

    /// The ground of a card of this size.
    let ground (ui: Ui<'m>) (p: Props) (w: float32) (h: float32) : Scene =
        let th = ui.Theme
        let fillColor = defaultValueArg p.Fill th.Surface
        let bg =
            rectangle {
                bounds 0.0f 0.0f w h
                radius p.Radius
                fill fillColor
            }
        let bg =
            match bg with
            | Shape sh ->
                let sh1 = if p.Border then Shapes.withStroke (Stroke.solid th.Border 1.0f) sh else sh
                let sh2 = if p.Shadow then Shapes.withShadow (Shadow.simple 0.0f 6.0f 18.0f (Color.rgba 0uy 0uy 0uy 90uy)) sh1 else sh1
                Shape sh2
            | other -> other
        bg

    /// Background that hugs the (measured) content.
    let view (ui: Ui<'m>) (p: Props) (content: Scene) : Scene =
        let inner, size = Ui.normalize ui content
        Group [ ground ui p (size.X + p.Padding * 2.0f) (size.Y + p.Padding * 2.0f); Scene.translate p.Padding p.Padding inner ]

    /// A card of this size with a heading, and below it the content, which is given the room inside.
    let titled (ui: Ui<'m>) (p: Props) (picture: Scene) (title: string) (w: float32) (h: float32) (content: float32 -> float32 -> Scene) : Scene =
        let th = ui.Theme
        let size = th.FontSize + 2.0f
        let top = max 0.0f (p.Padding - 4.0f)
        let below = top + 30.0f
        let inner = max 0.0f (w - 2.0f * p.Padding)
        let picture, mark = Ui.normalize ui picture
        let lead = if mark.X > 0.0f then mark.X + 8.0f else 0.0f
        let heading = Text(Ui.ellipsis ui size (inner - lead) title, Ui.textStyle ui size th.Text)
        Group [ ground ui p w h
                Scene.translate p.Padding (top + (size * 1.2f - mark.Y) * 0.5f) picture
                Scene.translate (p.Padding + lead) top (Semantic(Semantics.create "" (Role.Heading 2) title, heading))
                Scene.translate p.Padding below (content inner (max 0.0f (h - below - top))) ]

    /// `titled` without a picture.
    let section (ui: Ui<'m>) (p: Props) = titled ui p Empty

module Button =
    type Variant = Primary | Secondary | Danger | Ghost

    type Props =
        { Text: string
          Variant: Variant
          Disabled: bool
          Width: float32 voption
          OnClick: unit -> unit }

    let make (text: string) (onClick: unit -> unit) : Props =
        { Text = text; Variant = Primary; Disabled = false; Width = ValueNone; OnClick = onClick }

    /// How wide a button is drawn.
    let width (ui: Ui<'m>) (p: Props) : float32 =
        match p.Width with
        | ValueSome w -> w
        | ValueNone -> Ui.textWidth ui ui.Theme.FontSize p.Text + ui.Theme.PadX * 2.0f

    let view (ui: Ui<'m>) (id: string) (p: Props) : Scene =
        let th = ui.Theme
        let hover, pressed = Ui.isHover ui id, Ui.isPressed ui id
        // every label colour is at least 4.5 : 1 on its fill, in every state (the tests check the pairs)
        let bg, fg =
            match p.Variant with
            | Primary -> (if pressed then th.AccentPressed elif hover then th.AccentHover else th.Accent), th.OnAccent
            | Danger -> (if pressed then hex 0x991B1B elif hover then hex 0xB91C1C else th.Danger), th.OnAccent
            | Secondary -> (if pressed then th.Border elif hover then th.SurfaceRaised else th.Surface), th.Text
            | Ghost -> (if pressed then th.SurfaceRaised elif hover then th.Surface else Color.Transparent), th.Text
        let tw = Ui.textWidth ui th.FontSize p.Text
        let w = width ui p
        let h = th.ControlHeight
        let th_ = th.FontSize * 1.2f
        let body =
            Group [
                (let r = rectangle { bounds 0.0f 0.0f w h; radius th.Radius; fill bg }
                 match r with
                 | Shape sh when p.Variant = Secondary -> Shape (Shapes.withStroke (Stroke.solid th.Control 1.0f) sh)
                 | other -> other)
                Scene.translate ((w - tw) * 0.5f) ((h - th_) * 0.5f) (Text(p.Text, Ui.textStyle ui th.FontSize fg))
                (if p.Disabled then Empty else Ui.focusRing ui id w h th.Radius)
            ]
        let act (a: SemanticAction) = match a with SemanticAction.Activate -> p.OnClick () | _ -> ()
        let described = Ui.semantic ui id Role.Button p.Text (fun s -> { s with Disabled = p.Disabled }) act
        if p.Disabled then described (Cursor(CursorKind.NotAllowed, Opacity(0.45f, body))) else described (Ui.interactive ui id p.OnClick (Ui.reach ui w h body))

    /// Buttons side by side from the origin, each with its id, and how wide they are together.
    let row (ui: Ui<'m>) (buttons: (string * Props) list) : Scene * float32 =
        let gap = ui.Theme.Gap
        let placed, ends =
            buttons |> List.fold (fun (acc, x) (id, p) -> Scene.translate x 0.0f (view ui id p) :: acc, x + width ui p + gap) ([], 0.0f)
        Group(List.rev placed), max 0.0f (ends - gap)

    /// Buttons from the left, going on to the next line where the width ends: the scene and its height.  Each comes with its id.  Tighter than a form's, so that a row of actions stays one row in a
    /// narrow column.
    let wrap (ui: Ui<'m>) (width: float32) (buttons: (string * Props) list) : Scene * float32 =
        let ui = { ui with Theme = { ui.Theme with PadX = min ui.Theme.PadX 11.0f } }
        let gap = 6.0f
        let h = ui.Theme.ControlHeight
        let placed, _, y =
            buttons
            |> List.fold (fun (acc, x, y) (id, p: Props) ->
                let w = Ui.textWidth ui ui.Theme.FontSize p.Text + ui.Theme.PadX * 2.0f
                let x, y = if x > 0.0f && x + w > width then 0.0f, y + h + gap else x, y
                Scene.translate x y (view ui id p) :: acc, x + w + gap, y) ([], 0.0f, 0.0f)
        Group(List.rev placed), (if buttons.IsEmpty then 0.0f else y + h)

module CheckBox =
    /// A box and its label, one target of at least 24 px (WCAG 2.5.8); the label is the accessible name.
    let view (ui: Ui<'m>) (id: string) (label: string) (value: bool) (onChange: bool -> unit) : Scene =
        let th = ui.Theme
        let hover = Ui.isHover ui id
        let w = 28.0f + Ui.textWidth ui th.FontSize label + 6.0f
        let h = max Ui.MinTarget th.Target
        let box =
            rectangle {
                bounds 0.0f 3.0f 18.0f 18.0f
                radius 5.0f
                fill (if value then th.Indicator elif hover then th.SurfaceRaised else th.Surface)
                stroke (if value then th.Indicator else th.Control) 1.5f
            }
        let tick =
            if value then
                Group [ Shape(Path(LineSdf(Vec2.create 4.5f 12.5f, Vec2.create 7.5f 15.5f, 2.0f), Solid th.OnAccent, None, None))
                        Shape(Path(LineSdf(Vec2.create 7.5f 15.5f, Vec2.create 13.5f 8.5f, 2.0f), Solid th.OnAccent, None, None)) ]
            else Empty
        let text = Scene.translate 28.0f 3.0f (Text(label, Ui.textStyle ui th.FontSize th.Text))
        let content =
            Group ([ rectangle { bounds 0.0f 0.0f w h; fill Color.Transparent } ] @ Ui.inBand th [ box; tick; text ] @ [ Ui.focusRing ui id w h 6.0f ])
        let toggle () = onChange (not value)
        Ui.semantic ui id Role.CheckBox label (fun s -> { s with Checked = ValueSome value })
            (fun a -> match a with SemanticAction.Activate -> toggle () | _ -> ())
            (Ui.interactive ui id toggle content)

module Toggle =
    /// A switch and its label; same target and naming rules as the check box.
    let view (ui: Ui<'m>) (id: string) (label: string) (value: bool) (onChange: bool -> unit) : Scene =
        let th = ui.Theme
        let hover = Ui.isHover ui id
        let w = 48.0f + Ui.textWidth ui th.FontSize label + 6.0f
        let h = max Ui.MinTarget th.Target
        let track =
            rectangle {
                bounds 0.0f 2.0f 38.0f 20.0f
                radius 10.0f
                fill (if value then (if hover then th.AccentHover else th.Indicator) else (if hover then th.Border else th.SurfaceRaised))
                stroke (if value then th.Indicator else th.Control) 1.5f
            }
        let knob =
            circle {
                at (if value then 28.0f else 10.0f) 12.0f
                radius 7.0f
                fill (if value then th.OnAccent else th.Control)
            }
        let text = Scene.translate 48.0f 3.0f (Text(label, Ui.textStyle ui th.FontSize th.Text))
        let content =
            Group ([ rectangle { bounds 0.0f 0.0f w h; fill Color.Transparent } ] @ Ui.inBand th [ track; knob; text ] @ [ Ui.focusRing ui id w h 6.0f ])
        let toggle () = onChange (not value)
        Ui.semantic ui id Role.Switch label (fun s -> { s with Checked = ValueSome value })
            (fun a -> match a with SemanticAction.Activate -> toggle () | _ -> ())
            (Ui.interactive ui id toggle content)

module ProgressBar =
    /// A bar of `width`; `name` says what progresses (the accessible name).
    let viewNamed (ui: Ui<'m>) (name: string) (width: float32) (value: float32) : Scene =
        let th = ui.Theme
        let v = Scalar.clamp 0.0f 1.0f value
        let bar =
            Group [
                rectangle { bounds 0.0f 0.0f width 8.0f; radius 4.0f; fill th.SurfaceRaised; stroke th.Control 1 }
                (if v > 0.0f then rectangle { bounds 0.0f 0.0f (width * v) 8.0f; radius 4.0f; fill th.Indicator } else Empty)
            ]
        Semantic({ Semantics.create "" Role.ProgressBar name with
                     Min = 0.0f; Max = 1.0f; Now = v; Value = sprintf "%d%%" (int (v * 100.0f)) }, bar)

    let view (ui: Ui<'m>) (width: float32) (value: float32) : Scene = viewNamed ui "Progress" width value

module Slider =
    type Props = { Min: float32; Max: float32; Value: float32; Width: float32; OnChange: float32 -> unit }

    /// Pointer positions arrive in the slider's own local space, so the track maps directly to the
    /// value: clicking jumps, dragging follows the pointer (captured until release).  Keyboard: arrows step by 5 % of the
    /// range, Home and End jump to the ends.  `name` is the accessible name.
    let viewNamed (ui: Ui<'m>) (id: string) (name: string) (p: Props) : Scene =
        let th = ui.Theme
        let range = Scalar.max' (p.Max - p.Min) 1e-6f
        let t = Scalar.clamp 0.0f 1.0f ((p.Value - p.Min) / range)
        let usable = p.Width - 16.0f
        let thumbX = 8.0f + usable * t
        let hover, pressed = Ui.isHover ui id, Ui.isPressed ui id
        let h = max Ui.MinTarget th.Target
        let body =
            Group ([ // the hit area is the whole band (24 px, WCAG 2.5.8; the target of a touch theme)
                     rectangle { bounds 0.0f 0.0f p.Width h; fill Color.Transparent } ]
                   @ Ui.inBand th [
                       rectangle { bounds 0.0f 10.0f p.Width 4.0f; radius 2.0f; fill th.Control }
                       rectangle { bounds 0.0f 10.0f thumbX 4.0f; radius 2.0f; fill th.Indicator }
                       circle {
                           at thumbX 12.0f
                           radius (if pressed then 9.0f else 8.0f)
                           fill (if hover || pressed then th.AccentHover else th.Indicator)
                           stroke th.Background 2
                       } ]
                   @ [ Ui.focusRing ui id p.Width h 12.0f ])
        let dragging = ref false
        let valueAt (x: float32) = Scalar.clamp p.Min p.Max (p.Min + (x - 8.0f) / Scalar.max' usable 1.0f * range)
        let step = range * 0.05f
        let act (a: SemanticAction) =
            match a with
            | SemanticAction.Increment -> p.OnChange (Scalar.clamp p.Min p.Max (p.Value + step))
            | SemanticAction.Decrement -> p.OnChange (Scalar.clamp p.Min p.Max (p.Value - step))
            | SemanticAction.First -> p.OnChange p.Min
            | SemanticAction.Last -> p.OnChange p.Max
            | SemanticAction.SetValue v -> p.OnChange (Scalar.clamp p.Min p.Max v)
            | _ -> ()
        let reactive =
            Reactive(
                (fun e ->
                    match e with
                    | PointerEnter _ -> ui.Send(ui.Lift(UiMsg.Hover id)); true
                    | PointerLeave _ -> ui.Send(ui.Lift(UiMsg.Unhover id)); true
                    | PointerDown(pt, 0) ->
                        dragging.Value <- true
                        ui.Send(ui.Lift(UiMsg.Press id))
                        ui.Send(ui.Lift(UiMsg.Focus id))
                        p.OnChange (valueAt pt.X)          // click on the track jumps there
                        true
                    | PointerMove pt when dragging.Value -> p.OnChange (valueAt pt.X); true
                    | PointerUp _ when dragging.Value ->
                        dragging.Value <- false
                        ui.Send(ui.Lift UiMsg.Release)
                        true
                    | _ -> false),
                Cursor(CursorKind.Grab, body))
        Ui.semantic ui id Role.Slider name
            (fun s -> { s with Min = p.Min; Max = p.Max; Now = p.Value; Value = sprintf "%d%%" (int (t * 100.0f)) }) act reactive

    /// The slider named after its id; prefer `viewNamed`.
    let view (ui: Ui<'m>) (id: string) (p: Props) : Scene = viewNamed ui id id p

module TextField =
    type Props = { Value: string; Placeholder: string; Width: float32 }

    /// `trailing` is the room at the right end that the text leaves free.
    let private line (ui: Ui<'m>) (id: string) (name: string) (secret: bool) (hidden: bool) (placeholder: string) (value: string) (caret: int) (active: bool) (width: float32) (trailing: float32) (onPress: unit -> unit) : Scene =
        let th = ui.Theme
        let h = th.ControlHeight
        let shown = if hidden then System.String('•', value.Length) else value
        let inner = width - 24.0f - trailing
        let caretAt = Ui.textWidth ui th.FontSize (shown.Substring(0, min caret shown.Length))
        // the text moves left so that the caret stays in the box
        let offset = max 0.0f (caretAt - inner)
        let text (color: Color) (s: string) = Text(s, Ui.textStyle ui th.FontSize color)
        let ty = (h - th.FontSize * 1.2f) * 0.5f
        let border = if active then th.Focus elif Ui.isHover ui id then th.Text else th.Control
        let face =
            Group [ rectangle { bounds 0.0f 0.0f width h; radius th.Radius; fill th.Background; stroke border (if active then 2.0f else 1.0f) }
                    Scene.translate 12.0f 0.0f
                        (Clip(Rect.create 0.0f 0.0f (inner + 2.0f) h,
                              Group [ (if shown = "" then Scene.translate 0.0f ty (text th.TextMuted (Ui.ellipsis ui th.FontSize inner placeholder))
                                       else Scene.translate (-offset) ty (text th.Text shown))
                                      (if active then rectangle { bounds (caretAt - offset) 8.0f 1.5f (h - 16.0f); fill th.Text } else Empty) ])) ]
        let act (a: SemanticAction) = match a with SemanticAction.Activate -> onPress () | _ -> ()
        Cursor(CursorKind.Text,
               Ui.semantic ui id Role.TextBox name (fun s -> let s = { s with Value = (if secret then "" else value) } in if active then s else Ui.closed s) act (Ui.interactive ui id onPress face))

    /// A line that the application writes by keys alone, as a form of accounts does: the box, the text or one bullet for each of its characters, and the caret.  `name` is said to a
    /// screen reader; the value of a secret is not.  Where text is selected or the platform's own input element edits it, `viewEditing` is the field.
    let viewLine (ui: Ui<'m>) (id: string) (name: string) (secret: bool) (placeholder: string) (value: string) (caret: int) (active: bool) (width: float32) (onPress: unit -> unit) : Scene =
        line ui id name secret secret placeholder value caret active width 0.0f onPress

    /// A secret line with a button at its end that shows what is typed and hides it again.
    let viewSecret (ui: Ui<'m>) (id: string) (name: string) (revealed: bool) (value: string) (caret: int) (active: bool) (width: float32) (onPress: unit -> unit) (onReveal: unit -> unit) : Scene =
        let h = ui.Theme.ControlHeight
        let toggle, taken =
            Button.row ui [ id + "/reveal", { Button.make (if revealed then "Hide" else "Show") onReveal with Variant = Button.Ghost } ]
        Group [ line ui id name true (not revealed) "" value caret active width taken onPress
                Scene.translate (width - taken - 2.0f) 0.0f toggle ]

    /// A field whose caret and selection are the application's: `Caret` is where typing goes and `Anchor` where the selection began (equal: none), both positions between the UTF-16 units of
    /// `Value` (the model is `TextBuf` of FSharp.Wasm.Edit; the gui is told the positions and does not depend on it).
    /// `Height` 0 is the height of a control of the theme (a cell of a table gives its own); `Active`: being written now, so it is drawn as the focus is in it whatever the toolkit says (the keys
    /// of a canvas go to the application, not to a field).
    type EditProps = { Value: string; Placeholder: string; Width: float32; Height: float32; Caret: int; Anchor: int; Active: bool }

    /// The text field of an application that holds the caret itself: the selection is drawn behind the text, the caret blinks at its place, and the text is scrolled to keep the caret in
    /// view.  A press places the caret (`onCaret index false`) and a drag extends the selection (`onCaret index true`); the index is the character boundary nearest to the pointer.
    /// `name` is the accessible name; `onChange` receives the text when the platform's own input element edits it (a browser: the overlay's `<input>`).
    let viewEditing (ui: Ui<'m>) (id: string) (name: string) (onChange: string -> unit) (onCaret: int -> bool -> unit) (p: EditProps) : Scene =
        let th = ui.Theme
        let focused = p.Active || Ui.isFocused ui id
        let h = if p.Height > 0.0f then p.Height else th.ControlHeight
        let box =
            rectangle {
                bounds 0.0f 0.0f p.Width h
                radius th.Radius
                fill th.Background
                stroke (if focused then th.Focus else th.Control) (if focused then 2.0f else 1.0f)
            }
        let fs = th.FontSize
        let caret, anchor = max 0 (min p.Value.Length p.Caret), max 0 (min p.Value.Length p.Anchor)
        let lo, hi = min caret anchor, max caret anchor
        let widthTo (i: int) : float32 = if i <= 0 then 0.0f else Ui.textWidth ui fs (p.Value.Substring(0, i))
        let inner = p.Width - 20.0f
        // scrolled just far enough that the caret is in view
        let scroll = Scalar.max' 0.0f (widthTo caret + 2.0f - inner)
        let ty = (h - fs * 1.2f) * 0.5f
        let shown = if p.Value.Length = 0 then p.Placeholder else p.Value
        let color = if p.Value.Length = 0 then th.TextMuted else th.Text
        let label = Scene.translate (10.0f - scroll) ty (Text(shown, Ui.textStyle ui fs color))
        let highlight =
            if hi > lo then
                let x0, x1 = widthTo lo, widthTo hi
                rectangle { bounds (10.0f - scroll + x0 - 1.0f) (ty - 1.0f) (x1 - x0 + 2.0f) (fs * 1.2f + 2.0f); radius 2.0f; fill (Color.withAlpha 0.35f th.Focus) }
            else Empty
        let caretOn = focused && (int (ui.Time / 500.0f)) % 2 = 0
        let caretBar =
            if caretOn then rectangle { bounds (10.0f - scroll + widthTo caret) (ty - 1.0f) 1.5f (fs * 1.2f + 2.0f); fill th.Text }
            else Empty
        // the caret depends on the clock, in steps of 500 ms (see `caretOn`): say so, and a host that draws only what changed wakes up at each step and sleeps in between
        let blinking = if focused then Animated({ Transition.loop (Transition.linear 1000) with Easing = Steps(2, JumpStart) }, caretBar) else Empty
        let clipped = Clip(Rect.create 0.0f 0.0f p.Width h, Group [ highlight; label; blinking ])
        // the character boundary nearest to a pointer at `x` (local to the field), never inside a surrogate pair
        let indexAt (x: float32) : int =
            let target = x - 10.0f + scroll
            let insidePair (i: int) = i > 0 && i < p.Value.Length && p.Value.[i] >= '\uDC00' && p.Value.[i] <= '\uDFFF'
            let mutable best = 0
            let mutable bestDist = abs target
            for i in 1 .. p.Value.Length do
                if not (insidePair i) then
                    let d = abs (widthTo i - target)
                    if d < bestDist then
                        best <- i
                        bestDist <- d
            best
        let dragging = ref false
        let reactive =
            Reactive(
                (fun e ->
                    match e with
                    | PointerEnter _ -> ui.Send(ui.Lift(UiMsg.Hover id)); true
                    | PointerLeave _ -> ui.Send(ui.Lift(UiMsg.Unhover id)); true
                    | PointerDown(pt, 0) ->
                        dragging.Value <- true
                        ui.Send(ui.Lift(UiMsg.Press id))
                        ui.Send(ui.Lift(UiMsg.Focus id))
                        onCaret (indexAt pt.X) false
                        true
                    | PointerMove pt when dragging.Value -> onCaret (indexAt pt.X) true; true
                    | PointerUp _ when dragging.Value ->
                        dragging.Value <- false
                        ui.Send(ui.Lift UiMsg.Release)
                        true
                    | _ -> false),
                Cursor(CursorKind.Text, Ui.reach ui p.Width h (Group [ box; clipped ])))
        let act (a: SemanticAction) = match a with SemanticAction.SetText t -> onChange t | _ -> ()
        Ui.semantic ui id Role.TextBox name (fun s -> { s with Value = p.Value; Description = p.Placeholder }) act reactive

    /// `name` is the accessible name (the placeholder disappears when typing and is no name); `onChange` receives the text
    /// when the platform's own input element edits it (a browser: the overlay's `<input>`).  `selected`: the whole text is selected (a name that has just been asked for, which the first
    /// character typed replaces): it is drawn with a highlight behind it.  The caret is at the end of the text; for a caret that moves, `viewEditing`.
    let viewSelected (ui: Ui<'m>) (id: string) (name: string) (onChange: string -> unit) (selected: bool) (p: Props) : Scene =
        viewEditing ui id name onChange (fun _ _ -> ())
            { Value = p.Value; Placeholder = p.Placeholder; Width = p.Width; Height = 0.0f; Caret = p.Value.Length; Anchor = (if selected then 0 else p.Value.Length); Active = false }

    let viewNamed (ui: Ui<'m>) (id: string) (name: string) (onChange: string -> unit) (p: Props) : Scene = viewSelected ui id name onChange false p

    /// The text field named after its placeholder or id; prefer `viewNamed`.
    let view (ui: Ui<'m>) (id: string) (p: Props) : Scene = viewNamed ui id (if p.Placeholder = "" then id else p.Placeholder) ignore p

module ScrollView =
    type Props = { Width: float32; Height: float32; Offset: float32; OnScroll: float32 -> unit }

    /// How far a pressed pointer goes up or down before the press is a drag of the page and no longer a tap on what it is on.
    let slop : float32 = 10.0f

    /// A press that a widget takes never reaches the region around it, so every handler of the content is told to give it up to the region once it has gone `slop` pixels
    /// up or down (and more up or down than aside: a slider and a text field keep their drags).  A grid keeps every drag: it selects a range with one, or scrolls itself under a finger.
    let private draggable (press: Vec2 voption ref) (dragging: bool ref) (drag: float32 -> unit) : Scene -> Scene =
        let handler (h: InputEvent -> bool) (e: InputEvent) : bool =
            match e with
            | PointerDown(p, 0) ->
                press.Value <- ValueSome p
                dragging.Value <- false
                h e
            | PointerMove p when press.Value.IsSome ->
                let p0 = press.Value.Value
                let dx, dy = p.X - p0.X, p.Y - p0.Y
                if dragging.Value || (abs dy > slop && abs dy > abs dx) then
                    dragging.Value <- true
                    drag dy
                    true
                else h e
            | PointerUp _ ->
                press.Value <- ValueNone
                // what was dragged was not tapped
                if dragging.Value then (dragging.Value <- false; true) else h e
            | _ -> h e
        let rec walk (s: Scene) : Scene =
            match s with
            | Reactive(h, c) -> Reactive(handler h, walk c)
            | Semantic(i, _) when i.Role = Role.Grid -> s
            | Semantic(i, c) -> Semantic(i, walk c)
            | Group cs -> Group(List.map walk cs)
            | Stack(p, cs) -> Stack(p, List.map walk cs)
            | Padding(i, c) -> Padding(i, walk c)
            | Transform(m, c) -> Transform(m, walk c)
            | Clip(r, c) -> Clip(r, walk c)
            | Opacity(a, c) -> Opacity(a, walk c)
            | Cursor(k, c) -> Cursor(k, walk c)
            | Animated(t, c) -> Animated(t, walk c)
            | Blur(s, c) -> Blur(s, walk c)
            | ColorFilter(m, c) -> ColorFilter(m, walk c)
            | BlendMode(b, c) -> BlendMode(b, walk c)
            | Mask(m, c) -> Mask(m, walk c)
            | other -> other
        walk

    /// A scrollable region: the wheel, a drag of the pointer or of a finger on what is not a widget, and from the keyboard the arrows (36 px), Home and End once it has the focus.  `name` says
    /// what is in it.
    let viewNamed (ui: Ui<'m>) (id: string) (name: string) (p: Props) (content: Scene) : Scene =
        let th = ui.Theme
        let inner, size = Ui.normalize ui content
        let maxOff = Scalar.max' 0.0f (size.Y - p.Height)
        let off = Scalar.clamp 0.0f maxOff p.Offset
        let bar =
            if maxOff > 0.0f then
                let barH = Scalar.max' 24.0f (p.Height * p.Height / size.Y)
                let barY = (p.Height - barH) * (off / maxOff)
                rectangle { bounds (p.Width - 6.0f) barY 4.0f barH; radius 2.0f; fill (Color.withAlpha 0.55f th.TextMuted) }
            else Empty
        let content =
            if maxOff <= 0.0f then inner
            else
                draggable (ref ValueNone) (ref false) (fun dy ->
                    ui.Send(ui.Lift UiMsg.Release)
                    p.OnScroll (Scalar.clamp 0.0f maxOff (off - dy))) inner
        let body =
            Group [
                // the area the region answers for (a press on it focuses it, the wheel scrolls it) is BELOW the content: a picked shape hides what is under it, so above the
                // content it would take every press and the widgets inside could not be reached
                rectangle { bounds 0.0f 0.0f p.Width p.Height; fill Color.Transparent }
                // wider than the region by the outline of a widget at its edge (half of a 2 px stroke lies outside the box it belongs to)
                Clip(Rect.create -2.0f -2.0f (p.Width + 4.0f) (p.Height + 2.0f), Scene.translate 0.0f (-off) content)
                bar
                Ui.focusRing ui id p.Width p.Height 4.0f
            ]
        let act (a: SemanticAction) =
            match a with
            | SemanticAction.Increment -> p.OnScroll (Scalar.clamp 0.0f maxOff (off + 36.0f))
            | SemanticAction.Decrement -> p.OnScroll (Scalar.clamp 0.0f maxOff (off - 36.0f))
            | SemanticAction.First -> p.OnScroll 0.0f
            | SemanticAction.Last -> p.OnScroll maxOff
            | SemanticAction.SetValue at -> p.OnScroll (Scalar.clamp 0.0f maxOff at)
            | _ -> ()
        // a finger (or a mouse) that is pressed on the region and moves drags the content with it.  The press and the offset it began at are kept in the handler of the frame the press was in, which the
        // dispatcher keeps until the release; a press that a widget in the content takes (a button, a row) is that widget's and does not scroll
        let drag : (float32 * float32) voption ref = ref ValueNone
        let reactive =
            Reactive(
                (fun e ->
                    match e with
                    | Scroll d -> p.OnScroll (Scalar.clamp 0.0f maxOff (off - d.Y * 36.0f)); true
                    | PointerDown(pt, 0) ->
                        drag.Value <- ValueSome(pt.Y, off)
                        ui.Send(ui.Lift(UiMsg.Focus id))
                        true
                    | PointerMove pt ->
                        match drag.Value with
                        | ValueSome(y0, off0) ->
                            p.OnScroll (Scalar.clamp 0.0f maxOff (off0 - (pt.Y - y0)))
                            true
                        | ValueNone -> false
                    | PointerUp _ when drag.Value.IsSome ->
                        drag.Value <- ValueNone
                        true
                    | _ -> false),
                body)
        Ui.semantic ui id Role.Region name (fun s -> { s with Now = off; Min = 0.0f; Max = maxOff }) act reactive

    /// A scroll region named "Scrollable content"; prefer `viewNamed` (and an id of your own when there are several).
    let view (ui: Ui<'m>) (p: Props) (content: Scene) : Scene = viewNamed ui "scroll" "Scrollable content" p content

module Dropdown =
    type Props =
        { Options: string list
          Selected: int
          Open: bool
          Width: float32
          OnToggle: unit -> unit
          OnSelect: int -> unit }

    /// The open menu is drawn below the header; place the dropdown late in its parent `Group`
    /// so the menu paints (and hit-tests) above siblings.  `name` is the accessible name of the combo box; the arrows change
    /// the selection, Enter and Space open and close it, Escape closes it.
    let viewNamed (ui: Ui<'m>) (id: string) (name: string) (p: Props) : Scene =
        let th = ui.Theme
        let h = th.ControlHeight
        let ty = (h - th.FontSize * 1.2f) * 0.5f
        let current = match List.tryItem p.Selected p.Options with Some s -> s | None -> ""
        let focused = Ui.isFocused ui id
        let header =
            Group [
                rectangle { bounds 0.0f 0.0f p.Width h; radius th.Radius; fill th.Background
                            stroke (if p.Open || focused then th.Focus else th.Control) (if focused then 2.0f else 1.5f) }
                // the chosen one ends before the chevron, however long it is
                shift 10.0f ty (Text(Ui.ellipsis ui th.FontSize (p.Width - 36.0f) current, Ui.textStyle ui th.FontSize th.Text))
                // chevron
                Group [ Shape(Path(LineSdf(Vec2.create (p.Width - 22.0f) (h * 0.5f - 2.0f), Vec2.create (p.Width - 16.0f) (h * 0.5f + 3.0f), 1.8f), Solid th.Control, None, None))
                        Shape(Path(LineSdf(Vec2.create (p.Width - 16.0f) (h * 0.5f + 3.0f), Vec2.create (p.Width - 10.0f) (h * 0.5f - 2.0f), 1.8f), Solid th.Control, None, None)) ]
            ]
        let n = List.length p.Options
        let act (a: SemanticAction) =
            match a with
            | SemanticAction.Activate -> p.OnToggle ()
            | SemanticAction.Dismiss -> if p.Open then p.OnToggle ()
            | SemanticAction.Increment -> if p.Selected < n - 1 then p.OnSelect (p.Selected + 1)
            | SemanticAction.Decrement -> if p.Selected > 0 then p.OnSelect (p.Selected - 1)
            | _ -> ()
        let menu =
            if not p.Open then Empty
            else
                // a row is as high as what is hit must be
                let rowH = Scalar.max' 30.0f th.Target
                let rows =
                    p.Options
                    |> List.mapi (fun i o ->
                        let rid = sprintf "%s/%d" id i
                        let hot = Ui.isHover ui rid
                        let row =
                            Group [
                                rectangle { bounds 0.0f 0.0f (p.Width - 8.0f) rowH; radius 6.0f
                                            fill (if hot then th.Accent elif i = p.Selected then th.SurfaceRaised else Color.Transparent) }
                                shift 10.0f ((rowH - 20.0f) * 0.5f) (Text(Ui.ellipsis ui th.FontSize (p.Width - 28.0f) o, Ui.textStyle ui th.FontSize (if hot then th.OnAccent else th.Text)))
                            ]
                        let optionInfo =
                            { Semantics.create rid Role.Option o with
                                Selected = (i = p.Selected)
                                Act = (fun a -> match a with SemanticAction.Activate -> p.OnSelect i | _ -> ()) }
                        let described = Semantic(optionInfo, Ui.interactive ui rid (fun () -> p.OnSelect i) row)
                        shift 4.0f (4.0f + float32 i * rowH) described)
                let mh = float32 p.Options.Length * rowH + 8.0f
                shift 0.0f (h + 4.0f)
                    (Semantic(Semantics.create (id + "/list") Role.ListBox name,
                              Group [ rectangle { bounds 0.0f 0.0f p.Width mh; radius th.Radius; fill th.Surface
                                                  stroke th.Control 1; shadow 0 8 18 (rgba 0 0 0 110) }
                                      Group rows ]))
        Group [
            Ui.semantic ui id Role.ComboBox name
                (fun s -> { s with Value = current; Expanded = ValueSome p.Open }) act (Ui.interactive ui id p.OnToggle (Ui.reach ui p.Width h header))
            menu
        ]

    /// The combo box named after its id; prefer `viewNamed`.
    let view (ui: Ui<'m>) (id: string) (p: Props) : Scene = viewNamed ui id id p
