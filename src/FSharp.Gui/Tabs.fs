namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl

/// A strip of tabs.  The strip is only the strip: the panel under it is the application's (wrap it in `Tabs.panel`), so that a tab can hold anything, a grid among it.
module Tabs =

    type Tab = { Id: string; Title: string; Closable: bool }

    type Props =
        { Tabs: Tab list
          Selected: string
          /// the room the strip has: the line under it runs this far, and tabs that need more move under it (0: as wide as the tabs are)
          Width: float32
          OnSelect: string -> unit
          OnClose: string -> unit }

    let make (tabs: Tab list) (selected: string) (onSelect: string -> unit) : Props =
        { Tabs = tabs; Selected = selected; Width = 0.0f; OnSelect = onSelect; OnClose = ignore }

    /// The height of the strip.
    let height (ui: Ui<'m>) : float32 = ui.Theme.ControlHeight + 4.0f

    let private closeSize = 18.0f

    let private tabWidth (ui: Ui<'m>) (t: Tab) : float32 =
        let th = ui.Theme
        th.PadX * 2.0f + Ui.textWidth ui th.FontSize t.Title + (if t.Closable then closeSize + 6.0f else 0.0f)

    /// Where each tab starts and how wide it is (a panel can line up with it, a test can click in it).
    let layout (ui: Ui<'m>) (tabs: Tab list) : (Tab * float32 * float32) list =
        let _, placed = tabs |> List.fold (fun (x, acc) t -> let w = tabWidth ui t in (x + w, (t, x, w) :: acc)) (0.0f, [])
        List.rev placed

    /// How far a strip that is wider than its room has moved under it.  The selected tab is kept in the middle, so that what is beside it shows at both sides and is one tap away: a strip
    /// is walked to its ends by tapping, and no state is kept for it.
    let offset (ui: Ui<'m>) (p: Props) : float32 =
        let items = layout ui p.Tabs
        let total = items |> List.sumBy (fun (_, _, w) -> w)
        match items |> List.tryFind (fun (t, _, _) -> t.Id = p.Selected) with
        | Some(_, x, w) when p.Width > 0.0f && total > p.Width -> Scalar.clamp 0.0f (total - p.Width) (x + (w - p.Width) * 0.5f)
        | _ -> 0.0f

    /// What is under the strip: the panel of the selected tab, named after it.
    let panel (id: string) (name: string) (content: Scene) : Scene =
        Semantic(Semantics.create (id + "/panel") Role.TabPanel name, content)

    /// The strip, as a tab list named `name`.  A tab is activated by a click, Enter or Space; with a tab focused the arrows move to the neighbour, Home and End to the ends.
    let viewNamed (ui: Ui<'m>) (id: string) (name: string) (p: Props) : Scene =
        let th = ui.Theme
        let h = height ui
        let items = layout ui p.Tabs
        let total = items |> List.sumBy (fun (_, _, w) -> w)
        let ids = items |> List.map (fun (t, _, _) -> t.Id)
        let at = ids |> List.tryFindIndex (fun i -> i = p.Selected)
        let go (i: int) = match List.tryItem i ids with Some target -> Ui.focusOn ui (id + "/" + target); p.OnSelect target | None -> ()
        let ty = (h - 3.0f - th.FontSize * 1.2f) * 0.5f
        let tabScene (i: int) ((t: Tab), (x: float32), (w: float32)) : Scene =
            let tid = id + "/" + t.Id
            let selected = (t.Id = p.Selected)
            let hot = Ui.isHover ui tid
            let face =
                Group [
                    rectangle { bounds 0.0f 0.0f w (h - 1.0f); fill (if selected then th.Surface elif hot then th.SurfaceRaised else Color.Transparent) }
                    shift th.PadX ty (Text(t.Title, Ui.textStyle ui th.FontSize (if selected then th.Text else th.TextMuted)))
                    (if selected then rectangle { bounds 0.0f (h - 3.0f) w 3.0f; fill th.Indicator } else Empty)
                    Ui.focusRing ui tid w (h - 1.0f) 0.0f
                ]
            let act (a: SemanticAction) =
                match a with
                | SemanticAction.Activate -> p.OnSelect t.Id
                | SemanticAction.Increment -> go (i + 1)
                | SemanticAction.Decrement -> go (i - 1)
                | SemanticAction.First -> go 0
                | SemanticAction.Last -> go (ids.Length - 1)
                | _ -> ()
            // only the selected tab is in the order of Tab: the arrows are the way to the others
            let tab = Ui.semantic ui tid Role.Tab t.Title (fun s -> { s with Selected = selected; Focusable = selected }) act (Ui.interactive ui tid (fun () -> p.OnSelect t.Id) (Ui.reach ui w (h - 1.0f) face))
            let close =
                if not t.Closable then Empty
                else
                    let cid = id + "/close/" + t.Id
                    let c = if Ui.isHover ui cid then th.Text else th.TextMuted
                    let cx = w - closeSize - th.PadX * 0.5f
                    let cy = (h - 1.0f - closeSize) * 0.5f
                    let cross =
                        Group [
                            rectangle { bounds 0.0f 0.0f closeSize closeSize; radius 4.0f; fill (if Ui.isHover ui cid then th.SurfaceRaised else Color.Transparent) }
                            Shape(Path(LineSdf(Vec2.create 5.5f 5.5f, Vec2.create 12.5f 12.5f, 1.6f), Solid c, None, None))
                            Shape(Path(LineSdf(Vec2.create 12.5f 5.5f, Vec2.create 5.5f 12.5f, 1.6f), Solid c, None, None))
                        ]
                    shift cx cy (Ui.semantic ui cid Role.Button ("Close " + t.Title) (fun s -> { s with Focusable = false }) (fun a -> match a with SemanticAction.Activate -> p.OnClose t.Id | _ -> ()) (Ui.interactive ui cid (fun () -> p.OnClose t.Id) cross))
            shift x 0.0f (Group [ tab; close ])
        let room = if p.Width > 0.0f then p.Width else total
        let line = rectangle { bounds 0.0f (h - 1.0f) room 1.0f; fill th.Border }
        let strip = Group(items |> List.mapi tabScene)
        let placed = if total > room then Clip(Rect.create 0.0f 0.0f room h, shift -(offset ui p) 0.0f strip) else strip
        Semantic(Semantics.create id Role.TabList name, Group [ line; placed ])

    /// The strip named "Tabs"; prefer `viewNamed`.
    let view (ui: Ui<'m>) (id: string) (p: Props) : Scene = viewNamed ui id "Tabs" p

/// Choices of which one is taken, side by side in one frame: a view, a period, a language.  For panels with a strip of tabs, `Tabs`; for the value of a form on a
/// touch screen, `Choice`.
module Segmented =

    type Item = { Text: string; Chosen: bool; Choose: unit -> unit }

    let private inset = 3.0f
    let private between = 2.0f

    /// The control named `name`, and how wide it is.
    let view (ui: Ui<'m>) (id: string) (name: string) (items: Item list) : Scene * float32 =
        let th = ui.Theme
        let h = th.ControlHeight
        let face = h - 2.0f * inset
        let radius' = max 0.0f (th.Radius - 1.0f)
        let part (i: int, x: float32) (item: Item) : Scene * (int * float32) =
            let sid = id + "/" + string i
            let w = Ui.textWidth ui th.FontSize item.Text + 24.0f
            let fillColor = if item.Chosen then th.Accent elif Ui.isHover ui sid then th.SurfaceRaised else Color.Transparent
            let drawn =
                Group [ rectangle { bounds 0.0f 0.0f w face; radius radius'; fill fillColor }
                        Scene.translate 12.0f ((face - th.FontSize * 1.2f) * 0.5f) (Text(item.Text, Ui.textStyle ui th.FontSize (if item.Chosen then th.OnAccent else th.Text)))
                        Ui.focusRing ui sid w face radius' ]
            let act (a: SemanticAction) = match a with SemanticAction.Activate -> item.Choose() | _ -> ()
            let choice =
                Ui.semantic ui sid Role.Tab item.Text (fun s -> { s with Selected = item.Chosen }) act (Ui.interactive ui sid item.Choose (Ui.reach ui w face drawn))
            Scene.translate x inset choice, (i + 1, x + w + between)
        let parts, (_, ends) = List.mapFold part (0, inset) items
        let width = max (2.0f * inset) (ends - between + inset)
        let frame = rectangle { bounds 0.0f 0.0f width h; radius (th.Radius + 2.0f); fill th.Surface; stroke th.Border 1.0f }
        Semantic(Semantics.create id Role.TabList name, Group(frame :: parts)), width
