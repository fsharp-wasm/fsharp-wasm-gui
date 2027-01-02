namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl

/// A person as a disc with their initials, on a colour that follows the name: the same person has the same colour wherever they appear.
module Avatar =

    /// The first letter of the first and of the last word.
    let initials (name: string) : string =
        match name.Split(' ') |> Array.filter (fun w -> w <> "") with
        | [||] -> "?"
        | [| one |] -> one.Substring(0, 1).ToUpperInvariant()
        | words -> (words.[0].Substring(0, 1) + words.[words.Length - 1].Substring(0, 1)).ToUpperInvariant()

    // white text is at least 4.5 : 1 on each
    let private colors = [| hex 0x1D4ED8; hex 0x6D28D9; hex 0xBE185D; hex 0x0F766E; hex 0x9A3412; hex 0x3F6212 |]

    let color (name: string) : Color =
        let mutable sum = 0
        for c in name do sum <- (sum * 31 + int c) % 65521
        colors.[sum % colors.Length]

    let view (ui: Ui<'m>) (side: float32) (name: string) : Scene =
        let px = side * 0.4f
        let text = initials name
        Semantic(Semantics.create "" SemanticRoles.staticText name,
                 Group [ circle { at (side * 0.5f) (side * 0.5f); radius (side * 0.5f); fill (color name) }
                         Scene.translate ((side - Ui.textWidth ui px text) * 0.5f) ((side - px * 1.2f) * 0.5f) (Text(text, Ui.textStyle ui px Color.White)) ])

/// A key figure of a dashboard: what it is, the value, a line under it, and optionally a trend or how far along something is.  A tile that leads somewhere is a button.
module Stat =

    type Props =
        { Label: string
          Value: string
          Caption: string
          /// colours the caption's dot: good, needs attention
          Tone: Shell.Tone
          /// the last values, oldest first: drawn as a line beside the value (two or more)
          Trend: float32 list
          /// 0 to 1: a bar at the foot
          Meter: float32 voption
          OnClick: (unit -> unit) option
          /// at the top right: what the figure is about (a small icon); `Scene.Empty` for none
          Icon: Scene }

    let make (label: string) (value: string) : Props =
        { Label = label; Value = value; Caption = ""; Tone = Shell.Neutral; Trend = []; Meter = ValueNone; OnClick = None; Icon = Empty }

    let height : float32 = 118.0f

    /// The line through the values, scaled into a box of `w` x `h`.
    let private spark (color: Color) (w: float32) (h: float32) (values: float32 list) : Scene =
        match values with
        | [] | [ _ ] -> Empty
        | _ ->
            let low, high = List.min values, List.max values
            let span = if high > low then high - low else 1.0f
            let step = w / float32 (values.Length - 1)
            let points = values |> List.mapi (fun i v -> Vec2.create (float32 i * step) (h - (v - low) / span * h))
            let last = List.last points
            Group [ Group (points |> List.pairwise |> List.map (fun (a, b) -> Shape(Path(LineSdf(a, b, 2.0f), Solid color, None, None))))
                    circle { at last.X last.Y; radius 3.5f; fill color } ]

    let view (ui: Ui<'m>) (id: string) (width: float32) (p: Props) : Scene =
        let th = ui.Theme
        let inner = width - 32.0f
        let small = th.FontSize - 2.0f
        let big = th.FontSize + 14.0f
        let hot = p.OnClick.IsSome && Ui.isHover ui id
        let trendWidth = if p.Trend.Length > 1 then min 84.0f (inner * 0.36f) else 0.0f
        let icon, mark = Ui.normalize ui p.Icon
        let body =
            Group [
                rectangle { bounds 0.0f 0.0f width height; radius 14.0f; fill (if hot then th.SurfaceRaised else th.Surface); stroke (if hot then th.Control else th.Border) 1.0f; shadow 0 6 18 (rgba 0 0 0 60) }
                Scene.translate 16.0f 14.0f (Text(Ui.ellipsis ui small (inner - (if mark.X > 0.0f then mark.X + 8.0f else 0.0f)) p.Label, Ui.textStyle ui small th.TextMuted))
                Scene.translate (width - 16.0f - mark.X) 12.0f icon
                Scene.translate 16.0f 36.0f (Text(Ui.ellipsis ui big (inner - trendWidth - 8.0f) p.Value, Ui.textStyle ui big th.Text))
                (if trendWidth > 0.0f then Scene.translate (width - 20.0f - trendWidth) 40.0f (spark th.Indicator trendWidth 26.0f p.Trend) else Empty)
                (if p.Caption = "" then Empty
                 else
                    let dot = p.Tone <> Shell.Neutral
                    let x = if dot then 30.0f else 16.0f
                    Group [ (if dot then circle { at 20.0f 89.0f; radius 4.0f; fill (Shell.toneAccent th p.Tone) } else Empty)
                            Scene.translate x 82.0f (Text(Ui.ellipsis ui small (width - x - 16.0f) p.Caption, Ui.textStyle ui small th.TextMuted)) ])
                (match p.Meter with
                 | ValueSome v ->
                    let v = Scalar.clamp 0.0f 1.0f v
                    let tone = if p.Tone = Shell.Neutral then th.Indicator else Shell.toneAccent th p.Tone
                    Group [ rectangle { bounds 16.0f 104.0f inner 5.0f; radius 2.5f; fill th.SurfaceRaised }
                            (if v > 0.0f then rectangle { bounds 16.0f 104.0f (max 5.0f (inner * v)) 5.0f; radius 2.5f; fill tone } else Empty) ]
                 | ValueNone -> Empty)
                Ui.focusRing ui id width height 14.0f ]
        let name = p.Label + ": " + p.Value + (if p.Caption = "" then "" else ", " + p.Caption)
        match p.OnClick with
        | None -> Semantic(Semantics.create id SemanticRoles.staticText name, body)
        | Some go ->
            Ui.semantic ui id Role.Button name (fun s -> s) (fun a -> match a with SemanticAction.Activate -> go () | _ -> ()) (Ui.interactive ui id go body)

/// Items of one height in as many columns as fit: the figures and the charts of a dashboard.
module TileGrid =

    type Props =
        { /// the room across
          Width: float32
          /// no item is narrower than this (unless the room is)
          Least: float32
          /// no more columns than this
          Most: int
          Height: float32
          Gap: float32 }

    let columns (p: Props) (count: int) : int = max 1 (min p.Most (min count (int ((p.Width + p.Gap) / (p.Least + p.Gap)))))

    /// The items, each given its width, and how high they came out.
    let view (p: Props) (items: (float32 -> Scene) list) : Scene * float32 =
        match items.Length with
        | 0 -> Empty, 0.0f
        | count ->
            let across = columns p count
            let w = (p.Width - float32 (across - 1) * p.Gap) / float32 across
            let place (i: int) (item: float32 -> Scene) =
                Scene.translate (float32 (i % across) * (w + p.Gap)) (float32 (i / across) * (p.Height + p.Gap)) (item w)
            let rows = (count + across - 1) / across
            Group(List.mapi place items), float32 rows * (p.Height + p.Gap) - p.Gap

/// What stands where there is nothing yet: a picture, what is missing, and what can be done about it.
module EmptyState =

    type Props =
        { /// drawn in a square of `PictureSize`; `Scene.Empty` for none
          Picture: Scene
          PictureSize: float32
          Title: string
          About: string
          Actions: (string * Button.Props) list }

    /// Centred in the room, its middle a little above the middle of the room.  What it says goes on in the next line where the room or a comfortable measure ends.
    let view (ui: Ui<'m>) (width: float32) (height: float32) (p: Props) : Scene =
        let th = ui.Theme
        let big = th.FontSize + 4.0f
        let mid (w: float32) = max 0.0f ((width - w) * 0.5f)
        let line (size: float32) (color: Color) (y: float32) (s: string) =
            let s = Ui.ellipsis ui size width s
            Scene.translate (mid (Ui.textWidth ui size s)) y (Text(s, Ui.textStyle ui size color))
        // the actions side by side while there is room, then in the next line (a phone): each line centred
        let room = width - 24.0f
        let rows =
            p.Actions
            |> List.fold (fun (rows: (string * Button.Props) list list, used: float32) (id, b) ->
                let w = Button.width ui b
                match rows with
                | row :: rest when used + th.Gap + w <= room -> (row @ [ id, b ]) :: rest, used + th.Gap + w
                | _ -> [ id, b ] :: rows, w) ([], 0.0f)
            |> fst
            |> List.rev
        let y = max 8.0f (height * 0.5f - 90.0f)
        let about = Fit.lines ui th.FontSize (min 440.0f (max 0.0f (width - 32.0f))) p.About
        let step = th.FontSize * 1.4f
        Group [ Scene.translate (mid p.PictureSize) y p.Picture
                line big th.Text (y + p.PictureSize + 16.0f) p.Title
                Group(about |> List.mapi (fun i s -> line th.FontSize th.TextMuted (y + p.PictureSize + 46.0f + float32 i * step) s))
                Scene.translate 0.0f (y + p.PictureSize + 82.0f + float32 (about.Length - 1) * step)
                    (Group(rows |> List.mapi (fun i actions ->
                        let row, rowWidth = Button.row ui actions
                        Scene.translate (mid rowWidth) (float32 i * (th.ControlHeight + th.Gap)) row))) ]

/// What waits for somebody, one line each, the most pressing first: a dot of its tone, what it is, and why it is there.  A line is a button.
module Notices =

    type Notice =
        { Id: string
          Title: string
          Note: string
          Tone: Shell.Tone
          Open: unit -> unit }

    let private step = 34.0f

    /// As many lines as the room holds; when there are more, the last line says how many.  A line starts with the picture that `mark` gives it (16 px), where it is `Scene.Empty` with a dot of its tone.
    let viewWith (mark: Notice -> Scene) (ui: Ui<'m>) (width: float32) (height: float32) (notices: Notice list) : Scene =
        let th = ui.Theme
        let small = th.FontSize - 2.0f
        let room = max 0 (int (height / step))
        let count = notices.Length
        let shown = if count <= room then count else max 0 (room - 1)
        let line (i: int) (n: Notice) : Scene =
            let h = step - 2.0f
            let noteWidth = Ui.textWidth ui small n.Note
            let face =
                Group [ rectangle { bounds 0.0f 0.0f width h; radius 7.0f; fill (if Ui.isHover ui n.Id then th.SurfaceRaised else Color.Transparent) }
                        (match mark n with
                         | Empty -> circle { at 10.0f 16.0f; radius 4.0f; fill (Shell.toneAccent th n.Tone) }
                         | picture ->
                            let picture, size = Ui.normalize ui picture
                            Scene.translate (10.0f - size.X * 0.5f) ((h - size.Y) * 0.5f) picture)
                        Scene.translate 24.0f 8.0f (Text(Ui.ellipsis ui th.FontSize (width - noteWidth - 44.0f) n.Title, Ui.textStyle ui th.FontSize th.Text))
                        Scene.translate (width - noteWidth - 8.0f) 9.0f (Text(n.Note, Ui.textStyle ui small th.TextMuted))
                        Ui.focusRing ui n.Id width h 7.0f ]
            let act (a: SemanticAction) = match a with SemanticAction.Activate -> n.Open() | _ -> ()
            Scene.translate 0.0f (float32 i * step) (Ui.semantic ui n.Id Role.Button (n.Title + ", " + n.Note) id act (Ui.interactive ui n.Id n.Open (Ui.reach ui width h face)))
        let rest =
            if shown = count || room = 0 then Empty
            else Scene.translate 24.0f (float32 shown * step + 8.0f) (Text("and " + string (count - shown) + " more", Ui.textStyle ui small th.TextMuted))
        Group((notices |> List.truncate shown |> List.mapi line) @ [ rest ])

    let view (ui: Ui<'m>) = viewWith (fun _ -> Empty) ui

