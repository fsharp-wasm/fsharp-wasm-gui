namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl

/// What a thumb works: rows that are tapped whole, choices side by side, a counter, the steps of a process.  Sizes come from the theme (`Theme.roomy` for an application on a phone);
/// every one of them says what it is to assistive technology and is worked from the keyboard.
module Flow =
    /// Side by side, going to the next line where the width ends.
    let view (ui: Ui<'m>) (between: float32) (width: float32) (items: Scene list) : Scene =
        let _, _, _, placed =
            items
            |> List.fold (fun (x: float32, y: float32, line: float32, placed) item ->
                let scene, extent = Ui.normalize ui item
                let x, y, line = if x > 0.0f && x + extent.X > width then 0.0f, y + line + between, 0.0f else x, y, line
                x + extent.X + between, y, max line extent.Y, shift x y scene :: placed) (0.0f, 0.0f, 0.0f, [])
        Group(List.rev placed)

module Fit =
    /// The text broken at spaces into lines of at most `width`; a word that is wider than that is cut.
    let lines (ui: Ui<'m>) (size: float32) (width: float32) (s: string) : string list =
        let full, last =
            s.Split(' ')
            |> Array.fold (fun (full: string list, line: string) word ->
                let longer = if line = "" then word else line + " " + word
                if line = "" || Ui.textWidth ui size longer <= width then full, longer else line :: full, word) ([], "")
        List.rev (last :: full) |> List.map (Ui.ellipsis ui size width)

/// Text that goes on in the next line where the width ends.
module Paragraph =
    let view (ui: Ui<'m>) (size: float32) (color: Color) (width: float32) (s: string) : Scene =
        let line = size * 1.4f
        Semantic(Semantics.create "" Role.StaticText s,
                 Group(Fit.lines ui size width s |> List.mapi (fun i t -> shift 0.0f (float32 i * line) (Text(t, Ui.textStyle ui size color)))))

/// What has just happened, said over the page until it is tapped away: dark for what went well, the colour of danger for what did not.
module Toast =
    let view (ui: Ui<'m>) (id: string) (width: float32) (failed: bool) (message: string) (onClose: unit -> unit) : Scene =
        let th = ui.Theme
        let size = th.FontSize
        let lines = Fit.lines ui size (width - 2.0f * th.PadX) message
        let height = max th.Target (float32 lines.Length * size * 1.4f + 2.0f * th.Gap)
        let top = (height - float32 lines.Length * size * 1.4f) * 0.5f + size * 0.1f
        let face =
            Group ([ rectangle { bounds 0.0f 0.0f width height; radius th.Radius; fill (if failed then th.Danger else th.Text) } ]
                   @ (lines |> List.mapi (fun i t -> shift th.PadX (top + float32 i * size * 1.4f) (Text(t, Ui.textStyle ui size (if failed then th.OnAccent else th.Surface)))))
                   @ [ Ui.focusRing ui id width height th.Radius ])
        let act (a: SemanticAction) = match a with SemanticAction.Activate -> onClose () | _ -> ()
        Ui.semantic ui id Role.Button message (fun s -> s) act (Ui.interactive ui id onClose face)

    /// A line in passing, that goes by itself (see `Timer`): a pill as wide as its text, at most `room`.  It takes no press of its own.  The scene and its width.
    let pill (ui: Ui<'m>) (room: float32) (message: string) : Scene * float32 =
        let th = ui.Theme
        let text = Ui.ellipsis ui th.FontSize (room - 32.0f) message
        let w = Ui.textWidth ui th.FontSize text + 32.0f
        Group [ rectangle { bounds 0.0f 0.0f w 38.0f; radius 19.0f; fill th.SurfaceRaised; stroke th.Border 1.0f; shadow 0 8 24 (rgba 0 0 0 150) }
                shift 16.0f 11.0f (Text(text, Ui.textStyle ui th.FontSize th.Text)) ], w

    /// How long a passing line has stood.  A host asks on every frame; `life` in milliseconds.
    type Timer(life: float32) =
        let mutable seen : (string * float32) voption = ValueNone

        /// Whether the line that is shown now has had its time.  Another line starts anew.
        member _.Expired(message: string voption, time: float32) : bool =
            match message, seen with
            | ValueSome m, ValueSome(m', at) when m = m' -> time - at > life
            | ValueSome m, _ ->
                seen <- ValueSome(m, time)
                false
            | ValueNone, _ ->
                seen <- ValueNone
                false

/// A panel as wide as it is told, around what it holds.
module Surface =
    let view (ui: Ui<'m>) (width: float32) (body: Scene) : Scene =
        let th = ui.Theme
        let scene, extent = Ui.normalize ui body
        Group [ rectangle { bounds 0.0f 0.0f width (extent.Y + 2.0f * th.PadX); radius (th.Radius + 4.0f); fill th.Surface; stroke th.Border 1.0f }
                shift th.PadX th.PadX scene ]

/// One thing in a list: what it is, a line about it, and at the right an amount and a pill that says how it stands.  The whole card is the button.
module Card =
    type Props =
        { Title: string
          Detail: string
          /// at the right, large: an amount, a quantity
          Value: string
          Chip: Shell.Chip option
          /// none: the card only shows
          OnClick: (unit -> unit) option }

    let make (title: string) : Props = { Title = title; Detail = ""; Value = ""; Chip = None; OnClick = None }

    let view (ui: Ui<'m>) (id: string) (width: float32) (p: Props) : Scene =
        let th = ui.Theme
        let pad = th.PadX
        let large = th.FontSize + 2.0f
        let small = th.FontSize - 1.0f
        let pill = p.Chip |> Option.map (Shell.pill ui)
        let valueW = if p.Value = "" then 0.0f else Ui.textWidth ui large p.Value
        let rightW = max valueW (match pill with Some(_, w) -> w | None -> 0.0f)
        let arrow = if p.OnClick.IsSome then 16.0f else 0.0f
        let textW = max 0.0f (width - 2.0f * pad - arrow - (if rightW > 0.0f then rightW + 12.0f else 0.0f))
        let leftH = large * 1.2f + (if p.Detail = "" then 0.0f else 6.0f + small * 1.2f)
        let rightH = (if p.Value = "" then 0.0f else large * 1.2f) + (match pill with Some _ -> (if p.Value = "" then 24.0f else 30.0f) | None -> 0.0f)
        let height = max th.Target (max leftH rightH + 2.0f * pad)
        let edge = width - pad - arrow
        let line (size: float32) (color: Color) (s: string) = Text(Ui.ellipsis ui size textW s, Ui.textStyle ui size color)
        let face =
            Group [
                rectangle { bounds 0.0f 0.0f width height; radius (th.Radius + 4.0f)
                            fill (if p.OnClick.IsSome && (Ui.isHover ui id || Ui.isPressed ui id) then th.SurfaceRaised else th.Surface); stroke th.Border 1.0f }
                shift pad ((height - leftH) * 0.5f) (line large th.Text p.Title)
                (if p.Detail = "" then Empty else shift pad ((height - leftH) * 0.5f + large * 1.2f + 6.0f) (line small th.TextMuted p.Detail))
                (if p.Value = "" then Empty else shift (edge - valueW) ((height - rightH) * 0.5f) (Text(p.Value, Ui.textStyle ui large th.Text)))
                (match pill with
                 | Some(scene, w) -> shift (edge - w) ((height - rightH) * 0.5f + rightH - 24.0f) scene
                 | None -> Empty)
                (if p.OnClick.IsSome then shift (width - pad - 6.0f) (height * 0.5f - large * 0.6f) (Text("›", Ui.textStyle ui large th.TextMuted)) else Empty)
                Ui.focusRing ui id width height (th.Radius + 4.0f) ]
        // the name says all that is seen, in the order it is read
        let name =
            [ p.Title; p.Detail; p.Value; (match p.Chip with Some c -> c.Text | None -> "") ] |> List.filter (fun s -> s <> "") |> String.concat ", "
        match p.OnClick with
        | Some click ->
            let act (a: SemanticAction) = match a with SemanticAction.Activate -> click () | _ -> ()
            Ui.semantic ui id Role.Button name (fun s -> s) act (Ui.interactive ui id click face)
        | None -> Semantic(Semantics.create id Role.ListItem name, face)

/// One of a few, all of them in sight: a choice that needs one tap, not two.
module Choice =
    let view (ui: Ui<'m>) (id: string) (name: string) (width: float32) (options: string list) (selected: int) (onSelect: int -> unit) : Scene =
        let th = ui.Theme
        let h = th.ControlHeight
        let chip (i: int) (text: string) : Scene =
            let cid = id + "/" + string i
            let on = (i = selected)
            let w = min width (Ui.textWidth ui th.FontSize text + 2.0f * th.PadX)
            let ground = if on then th.Accent elif Ui.isHover ui cid then th.SurfaceRaised else th.Surface
            let face =
                Group [ rectangle { bounds 0.0f 0.0f w h; radius (h * 0.5f); fill ground; stroke (if on then th.Accent else th.Control) 1.0f }
                        shift th.PadX ((h - th.FontSize * 1.2f) * 0.5f) (Text(Ui.ellipsis ui th.FontSize (w - 2.0f * th.PadX) text, Ui.textStyle ui th.FontSize (if on then th.OnAccent else th.Text)))
                        Ui.focusRing ui cid w h (h * 0.5f) ]
            let act (a: SemanticAction) = match a with SemanticAction.Activate -> onSelect i | _ -> ()
            Ui.semantic ui cid Role.Option text (fun s -> { s with Selected = on }) act (Ui.interactive ui cid (fun () -> onSelect i) (Ui.reach ui w h face))
        Semantic(Semantics.create id Role.ListBox name, Flow.view ui 8.0f width (options |> List.mapi chip))

/// A number between two buttons: less and more.  What is between them is the application's: a text, or a field that takes a large number at once.
module Stepper =
    let view (ui: Ui<'m>) (id: string) (name: string) (middle: Scene) (onLess: unit -> unit) (onMore: unit -> unit) : Scene =
        let th = ui.Theme
        let side = th.ControlHeight
        let scene, extent = Ui.normalize ui middle
        let button (part: string) (says: string) (sign: string) (click: unit -> unit) =
            let bid = id + "/" + part
            let face =
                Group [ rectangle { bounds 0.0f 0.0f side side; radius th.Radius; fill (if Ui.isPressed ui bid then th.SurfaceRaised else th.Surface); stroke th.Control 1.0f }
                        shift ((side - Ui.textWidth ui (th.FontSize + 8.0f) sign) * 0.5f) ((side - (th.FontSize + 8.0f) * 1.2f) * 0.5f) (Text(sign, Ui.textStyle ui (th.FontSize + 8.0f) th.Text))
                        Ui.focusRing ui bid side side th.Radius ]
            let act (a: SemanticAction) = match a with SemanticAction.Activate -> click () | _ -> ()
            Ui.semantic ui bid Role.Button says (fun s -> s) act (Ui.interactive ui bid click (Ui.reach ui side side face))
        Group [ button "less" ("Less " + name) "−" onLess
                shift (side + 8.0f) ((side - extent.Y) * 0.5f) scene
                shift (side + 8.0f + extent.X + 8.0f) 0.0f (button "more" ("More " + name) "+" onMore) ]

/// Where a process stands: a bar in as many parts as it has steps, filled up to the one reached, and its name under it.
module Steps =
    let view (ui: Ui<'m>) (width: float32) (names: string list) (reached: int) : Scene =
        let th = ui.Theme
        let n = max 1 names.Length
        let part = (width - float32 (n - 1) * 4.0f) / float32 n
        let now = match List.tryItem reached names with Some s -> s | None -> ""
        let said = "Step " + string (reached + 1) + " of " + string n + ": " + now
        Semantic(Semantics.create "" Role.StaticText said,
                 Group ([ for i in 0 .. n - 1 -> rectangle { bounds (float32 i * (part + 4.0f)) 0.0f part 6.0f; radius 3.0f; fill (if i <= reached then th.Indicator else th.Border) } ]
                        @ [ shift 0.0f 14.0f (Text(said, Ui.textStyle ui (th.FontSize - 1.0f) th.TextMuted)) ]))
