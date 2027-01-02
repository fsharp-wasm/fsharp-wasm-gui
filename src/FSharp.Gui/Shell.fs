namespace FSharp.Gui

open System
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl

/// The frame that an application is made in: a header with the name of the application and what the operator has to know at a glance, an optional banner under it (an alarm banner), a
/// navigation on the left whose items can carry a count, the page, and a status bar.  It draws the frame and places the page; what is on the page, and what a click on an item does, is the
/// application's: the control room of a plant, a software service and the workbench of a project are three applications of one shell.
module Shell =

    /// What a chip, a badge or a status item says by its colour.
    type Tone =
        | Neutral
        | Good
        | Info
        | Warn
        | Alert

    /// A short text in a pill: the user, the shift, the state of the connection.
    type Chip = { Text: string; Tone: Tone }

    /// A count on a navigation item (the alarms of an area waiting for a person): none when the count is 0.
    type Badge = { Count: int; Tone: Tone }

    /// An item of the navigation: where it leads (`Id`), what it is called, a picture of 24 by 24 pixels, a hint of the key that opens it, and the badge it wears.
    type NavItem = { Id: string; Title: string; Icon: Scene; Hint: string; Badge: Badge option }

    type Frame =
        { /// The name of the application.
          Title: string
          /// What it is working on: the plant, the workspace.
          Subtitle: string
          /// The mark at the left of the header, 28 by 28 pixels.
          Brand: Scene
          /// The pills at the right of the header.
          Header: Chip list
          Items: NavItem list
          Selected: string
          OnSelect: string -> unit
          /// Only the pictures of the items, and their badges as dots: the page gets the room.
          Collapsed: bool
          /// The application's own navigation (a `Tree`, say) in the place of the list of items, asked for at a width: the scene and its height.  The shell scrolls it, beside the page and in
          /// the drawer; the application closes the drawer when its choice is made.  A collapsed navigation and the bar of a phone keep the items.
          Nav: (float32 -> Scene * float32) option
          /// A strip under the header, over the navigation too; `Empty` for none.
          Banner: Scene
          BannerHeight: float32
          /// The status bar: what is on the left and what is on the right.
          Left: Chip list
          Right: Chip list
          /// What a screen reader is told, politely, when it changes: a message about what just happened ("Saved", "Signed in").  It is not the chips of the status bar, which may hold a clock that
          /// changes every second and would be read out every second.  The live region is in the scene with or without the text and with or without the status bar (a phone has none): a region has to be
          /// there before its text changes for the change to be heard.
          Announce: string
          /// On a narrow window: the items are a bar at the foot of the window, where the thumb is, instead of a drawer behind a menu button.  For five items at the most, or name four of them in `Tabs`.
          TabBar: bool
          /// The ids of the items on the bar, in its order; every item that is not named is behind a tab "More" that opens the drawer.  Empty: every item is a tab.
          Tabs: string list
          /// On a narrow window (see `compactBelow`) the navigation is a drawer that the menu button opens: whether it is open, and what opening and closing it does.
          DrawerOpen: bool
          OnDrawer: bool -> unit
          /// Headings over groups of items: the id of the item a heading stands above, and what it says.  A collapsed navigation draws a line in its place.
          Headings: (string * string) list
          /// How far the navigation is scrolled, when its items are more than the window holds (`reveal` keeps one in view), and what the wheel over it asks for.
          Scroll: float32
          OnScroll: float32 -> unit }

    let make (title: string) (items: NavItem list) (selected: string) (onSelect: string -> unit) : Frame =
        { Title = title; Subtitle = ""; Brand = Empty; Header = []; Items = items; Selected = selected; OnSelect = onSelect
          Collapsed = false; Nav = None; Banner = Empty; BannerHeight = 0.0f; Left = []; Right = []; Announce = ""; TabBar = false; Tabs = []; DrawerOpen = false; OnDrawer = ignore; Headings = []; Scroll = 0.0f; OnScroll = ignore }

    let headerHeight : float32 = 52.0f
    let statusHeight : float32 = 28.0f
    let navWidth : float32 = 224.0f
    let navWidthCollapsed : float32 = 64.0f
    let itemHeight : float32 = 44.0f

    /// A window narrower than this is a phone held upright: the navigation is a drawer, the status bar is in it, and the page has the whole width.
    let compactBelow : float32 = 640.0f

    let isCompact (window: Vec2) : bool = window.X < compactBelow

    /// The height of the bar of tabs at the foot of a phone.
    let tabBarHeight : float32 = 64.0f

    /// The menu button of the compact header: a target of 44 by 44 pixels, the least that a finger hits.
    let menuSize : float32 = 44.0f

    /// The width of the drawer: the navigation, and a strip of the page left to tap on to close it.
    let drawerWidth (window: Vec2) : float32 = min 288.0f (max 0.0f (window.X - 56.0f))

    /// Where the page is, for a window of this size.
    let content (f: Frame) (window: Vec2) : Rect =
        let top = headerHeight + f.BannerHeight
        if isCompact window then Rect.create 0.0f top window.X (max 0.0f (window.Y - top - (if f.TabBar then tabBarHeight else 0.0f)))
        else
            let nav = if f.Collapsed then navWidthCollapsed else navWidth
            Rect.create nav top (max 0.0f (window.X - nav)) (max 0.0f (window.Y - top - statusHeight))

    let headingHeight : float32 = 30.0f

    let private headingOf (f: Frame) (item: NavItem) : string option =
        f.Headings |> List.tryPick (fun (at, text) -> if at = item.Id then Some text else None)

    /// Where each item starts in the navigation, and where the last one ends.
    let private offsets (f: Frame) : float32 list * float32 =
        let tops, bottom =
            f.Items |> List.fold (fun (tops, y) item ->
                let top = if (headingOf f item).IsSome then y + headingHeight else y
                top :: tops, top + itemHeight) ([], 12.0f)
        List.rev tops, bottom

    /// How far a navigation of `height` can scroll.
    let private maxScroll (f: Frame) (height: float32) : float32 = max 0.0f (snd (offsets f) + 12.0f - height)

    let private navHeight (f: Frame) (window: Vec2) : float32 =
        max 0.0f (window.Y - headerHeight - (if isCompact window then (if f.TabBar then tabBarHeight else 0.0f) else f.BannerHeight + statusHeight))

    /// The items on the bar of a phone, and those behind "More".
    let private barItems (f: Frame) : NavItem list * NavItem list =
        if f.Tabs.IsEmpty then f.Items, []
        else
            f.Tabs |> List.choose (fun t -> f.Items |> List.tryFind (fun i -> i.Id = t)),
            f.Items |> List.filter (fun i -> not (List.contains i.Id f.Tabs))

    /// The scroll that has the item `id` in view (with its heading), by the least that does it.
    let reveal (f: Frame) (window: Vec2) (id: string) : float32 =
        let height = navHeight f window
        let scroll = Scalar.clamp 0.0f (maxScroll f height) f.Scroll
        match f.Items |> List.tryFindIndex (fun i -> i.Id = id) with
        | None -> scroll
        | Some i ->
            let top = List.item i (fst (offsets f))
            let above = if (headingOf f (List.item i f.Items)).IsSome then headingHeight else 0.0f
            let wanted = min scroll (top - above - 12.0f)
            Scalar.clamp 0.0f (maxScroll f height) (max wanted (top + itemHeight + 12.0f - height))

    /// Where the item `i` of the navigation is, in a wide window (before it is scrolled).
    let itemRect (f: Frame) (i: int) : Rect =
        let w = if f.Collapsed then navWidthCollapsed else navWidth
        Rect.create 0.0f (headerHeight + f.BannerHeight + List.item i (fst (offsets f))) w itemHeight

    /// Where the item `i` is in the drawer of a compact window (the drawer starts at the top of the window and below its own header), without headings.
    let drawerItemRect (window: Vec2) (i: int) : Rect =
        Rect.create 0.0f (headerHeight + 12.0f + float32 i * itemHeight) (drawerWidth window) itemHeight

    /// Where the menu button is.
    let menuRect : Rect = Rect.create 4.0f ((headerHeight - menuSize) * 0.5f) menuSize menuSize

    /// What the key does to a frame: Escape closes the drawer.  True when it did; an application calls it with the keys that the toolkit does not take itself.
    let key (f: Frame) (k: string) : bool =
        if k = "Escape" && f.DrawerOpen then
            f.OnDrawer false
            true
        else false

    let private isDark (th: Theme) : bool = int th.Background.R + int th.Background.G + int th.Background.B < 384

    /// The fill of a pill of this tone, and the colour of the text on it (4.5 : 1 on each, in the dark and the light theme).
    let toneColors (th: Theme) (t: Tone) : Color * Color =
        let dark = isDark th
        match t with
        | Neutral -> th.SurfaceRaised, th.Text
        | Good -> if dark then hex 0x14532D, hex 0xBBF7D0 else hex 0xDCFCE7, hex 0x14532D
        | Info -> if dark then hex 0x1E3A8A, hex 0xBFDBFE else hex 0xDBEAFE, hex 0x1E3A8A
        | Warn -> if dark then hex 0x78350F, hex 0xFDE68A else hex 0xFEF3C7, hex 0x78350F
        | Alert -> if dark then hex 0x7F1D1D, hex 0xFECACA else hex 0xFEE2E2, hex 0x7F1D1D

    /// The saturated colour of a tone: a dot, a bar, a badge.
    let toneAccent (th: Theme) (t: Tone) : Color =
        match t with
        | Neutral -> th.TextMuted
        | Good -> th.Success
        | Info -> th.Indicator
        | Warn -> hex 0xF59E0B
        | Alert -> th.Danger

    let private textTop (size: float32) (h: float32) : float32 = (h - size * 1.2f) * 0.5f

    /// A pill with its text; its width is the width of the text and its padding.
    let pill (ui: Ui<'m>) (c: Chip) : Scene * float32 =
        let th = ui.Theme
        let px = th.FontSize - 2.0f
        let (bg, ink) = toneColors th c.Tone
        let w = Ui.textWidth ui px c.Text + 20.0f
        let h = 24.0f
        Group [ rectangle { bounds 0.0f 0.0f w h; radius (h * 0.5f); fill bg }
                shift 10.0f (textTop px h) (Text(c.Text, Ui.textStyle ui px ink)) ], w

    /// Pills from the right edge toward the left; one that would reach past `limit` is left out.
    let private pillsRight (ui: Ui<'m>) (rightEdge: float32) (y: float32) (limit: float32) (chips: Chip list) : Scene =
        let _, placed =
            chips |> List.rev |> List.fold (fun (x, acc) c ->
                let (s, w) = pill ui c
                if x - w < limit then (x, acc) else (x - w - 8.0f, shift (x - w) y s :: acc)) (rightEdge, [])
        Group placed

    /// The count of a badge as text, with a cap.
    let badgeText (count: int) : string = if count > 99 then "99+" else string count

    /// The count of a badge in its pill, and how wide that is.
    let private countPill (ui: Ui<'m>) (b: Badge) : Scene * float32 =
        let px = ui.Theme.FontSize - 3.0f
        let text = badgeText b.Count
        let w = max 20.0f (Ui.textWidth ui px text + 12.0f)
        let h = 18.0f
        // dark text on the amber and the green, white on the red and the blue: whichever is at least 4.5 : 1
        let ink = if b.Tone = Warn || b.Tone = Good then hex 0x0B1220 else hex 0xFFFFFF
        Group [ rectangle { bounds 0.0f 0.0f w h; radius 9.0f; fill (toneAccent ui.Theme b.Tone) }
                shift ((w - Ui.textWidth ui px text) * 0.5f) (textTop px h) (Text(text, Ui.textStyle ui px ink)) ], w

    let private badge (ui: Ui<'m>) (b: Badge) (collapsed: bool) (itemWidth: float32) : Scene =
        if b.Count <= 0 then Empty
        else
            let pillScene, w = countPill ui b
            if collapsed then shift (itemWidth - w - 6.0f) 4.0f pillScene
            else shift (itemWidth - w - 14.0f) ((itemHeight - 18.0f) * 0.5f) pillScene

    /// The menu button of the compact header: three bars, a target of 44 by 44 pixels.  It names the drawer it opens and says whether it is open.
    let private menuButton (ui: Ui<'m>) (id: string) (f: Frame) : Scene =
        let th = ui.Theme
        let tid = id + "/menu"
        let focusMenu () = Ui.focusOn ui tid
        let focusSelected () = Ui.focusOn ui (id + "/nav/" + f.Selected)
        let toggle () =
            if f.DrawerOpen then
                f.OnDrawer false
                focusMenu ()
            else
                f.OnDrawer true
                focusSelected ()
        let bar (k: int) = rectangle { bounds 13.0f (14.0f + float32 k * 8.0f) 18.0f 2.0f; radius 1.0f; fill th.Text }
        let face =
            Group [ rectangle { bounds 0.0f 0.0f menuSize menuSize; radius 8.0f; fill (if Ui.isHover ui tid then th.SurfaceRaised else Color.Transparent) }
                    Group [ bar 0; bar 1; bar 2 ]
                    Ui.focusRing ui tid menuSize menuSize 8.0f ]
        let act (a: SemanticAction) =
            match a with
            | SemanticAction.Activate -> toggle ()
            | SemanticAction.Dismiss -> if f.DrawerOpen then f.OnDrawer false
            | _ -> ()
        shift menuRect.X menuRect.Y (Ui.semantic ui tid Role.Button "Menu" (fun s -> { s with Expanded = ValueSome f.DrawerOpen }) act (Ui.interactive ui tid toggle face))

    let private header (ui: Ui<'m>) (id: string) (f: Frame) (width: float32) (compact: bool) : Scene =
        let th = ui.Theme
        let titlePx = th.FontSize + 4.0f
        let menu = compact && not f.TabBar
        let brandX = if menu then menuRect.X + menuSize + 4.0f else 16.0f
        let titleX = brandX + 28.0f + 12.0f
        let titleW = Ui.textWidth ui titlePx f.Title
        let subtitle =
            if f.Subtitle = "" || compact then Empty
            else shift (titleX + titleW + 14.0f) (textTop th.FontSize headerHeight + 1.0f) (Text(f.Subtitle, Ui.textStyle ui th.FontSize th.TextMuted))
        // a wide header puts every pill where it goes; a compact one keeps those that fit beside the name
        let limit = if compact then titleX + titleW + 12.0f else Single.NegativeInfinity
        Semantic(Semantics.create (id + "/header") Role.Region (f.Title + " header"),
                 Group ([ rectangle { bounds 0.0f 0.0f width headerHeight; fill th.Surface }
                          rectangle { bounds 0.0f (headerHeight - 1.0f) width 1.0f; fill th.Border } ]
                        @ (if menu then [ menuButton ui id f ] else [])
                        @ [ shift brandX ((headerHeight - 28.0f) * 0.5f) f.Brand
                            shift titleX (textTop titlePx headerHeight) (Semantic(Semantics.create (id + "/title") (Role.Heading 1) f.Title, Text(f.Title, Ui.textStyle ui titlePx th.Text)))
                            subtitle
                            pillsRight ui (width - 16.0f) ((headerHeight - 24.0f) * 0.5f) limit f.Header ]))

    let private navItem (ui: Ui<'m>) (id: string) (f: Frame) (w: float32) (ids: string list) (i: int) (item: NavItem) : Scene =
        let th = ui.Theme
        let tid = id + "/nav/" + item.Id
        let selected = (item.Id = f.Selected)
        let hot = Ui.isHover ui tid
        let go (k: int) = match List.tryItem k ids with Some target -> Ui.focusOn ui (id + "/nav/" + target); f.OnSelect target | None -> ()
        let title = Text(item.Title, Ui.textStyle ui th.FontSize (if selected then th.Text else th.TextMuted))
        let hint = if f.Collapsed || item.Hint = "" then Empty else shift (w - 14.0f - Ui.textWidth ui (th.FontSize - 3.0f) item.Hint) (textTop (th.FontSize - 3.0f) itemHeight) (Text(item.Hint, Ui.textStyle ui (th.FontSize - 3.0f) th.TextMuted))
        let face =
            Group [
                // the whole row is the target (44 px); the mark drawn in it is lower
                rectangle { bounds 0.0f 0.0f w itemHeight; fill Color.Transparent }
                rectangle { bounds 8.0f 2.0f (w - 16.0f) (itemHeight - 4.0f); radius 8.0f; fill (if selected then th.SurfaceRaised elif hot then th.Surface else Color.Transparent) }
                (if selected then rectangle { bounds 0.0f 10.0f 3.0f (itemHeight - 20.0f); radius 1.5f; fill th.Indicator } else Empty)
                shift (if f.Collapsed then (w - 24.0f) * 0.5f else 22.0f) ((itemHeight - 24.0f) * 0.5f) item.Icon
                (if f.Collapsed then Empty else shift 58.0f (textTop th.FontSize itemHeight) title)
                // a badge takes the room of the hint when there is one to show
                (match item.Badge with
                 | Some b when b.Count > 0 -> badge ui b f.Collapsed w
                 | _ -> hint)
                Ui.focusRing ui tid w itemHeight 8.0f ]
        let act (a: SemanticAction) =
            match a with
            | SemanticAction.Activate -> f.OnSelect item.Id
            | SemanticAction.Increment -> go (i + 1)
            | SemanticAction.Decrement -> go (i - 1)
            | SemanticAction.First -> go 0
            | SemanticAction.Last -> go (ids.Length - 1)
            | _ -> ()
        let name =
            match item.Badge with
            | Some b when b.Count > 0 -> item.Title + ", " + string b.Count + (if b.Count = 1 then " alarm waiting" else " alarms waiting")
            | _ -> item.Title
        Ui.semantic ui tid Role.Tab name (fun s -> { s with Selected = selected; Focusable = selected }) act (Ui.interactive ui tid (fun () -> f.OnSelect item.Id) face)

    let private navigation (ui: Ui<'m>) (id: string) (f: Frame) (w: float32) (height: float32) : Scene =
        let th = ui.Theme
        let ids = f.Items |> List.map (fun i -> i.Id)
        let tops = fst (offsets f)
        let own = match f.Nav with Some draw when not f.Collapsed -> Some(draw w) | _ -> None
        let most = match own with Some(_, high) -> max 0.0f (high + 24.0f - height) | None -> maxScroll f height
        let scroll = Scalar.clamp 0.0f most f.Scroll
        let px = th.FontSize - 3.0f
        let items = List.mapi2 (fun i (item: NavItem) top -> shift 0.0f top (navItem ui id f w ids i item)) f.Items tops
        let headings =
            List.map2 (fun (item: NavItem) top ->
                match headingOf f item with
                | Some _ when f.Collapsed -> rectangle { bounds 16.0f (top - headingHeight * 0.5f) (w - 32.0f) 1.0f; fill th.Border }
                | Some text ->
                    shift 22.0f (top - headingHeight + textTop px headingHeight + 3.0f)
                        (Semantic(Semantics.create "" (Role.Heading 2) text, Text(text.ToUpperInvariant(), Ui.textStyle ui px th.TextMuted)))
                | None -> Empty) f.Items tops
        let thumb =
            if most <= 0.0f then Empty
            else
                let h = max 24.0f (height * height / (height + most))
                rectangle { bounds (w - 5.0f) ((height - h) * (scroll / most)) 3.0f h; radius 1.5f; fill (Color.withAlpha 0.45f th.TextMuted) }
        let body =
            Group [ rectangle { bounds 0.0f 0.0f w height; fill th.Surface }
                    Clip(Rect.create 0.0f 0.0f w height, shift 0.0f (-scroll) (match own with Some(scene, _) -> shift 0.0f 12.0f scene | None -> Group(headings @ items)))
                    thumb
                    rectangle { bounds (w - 1.0f) 0.0f 1.0f height; fill th.Border } ]
        let wheel =
            Reactive((fun e ->
                match e with
                | Scroll d when most > 0.0f -> f.OnScroll (Scalar.clamp 0.0f most (scroll - d.Y * 36.0f)); true
                | _ -> false), body)
        let act (a: SemanticAction) =
            match a with
            | SemanticAction.SetValue at -> f.OnScroll (Scalar.clamp 0.0f most at)
            | _ -> ()
        // the list says how far it is scrolled, so that the item the keyboard is on is brought into view
        Semantic({ Semantics.create (id + "/nav") (if own.IsSome then Role.Region else Role.TabList) "Areas" with Now = scroll; Min = 0.0f; Max = most; Act = act }, wheel)

    let private status (ui: Ui<'m>) (id: string) (f: Frame) (width: float32) : Scene =
        let th = ui.Theme
        let px = th.FontSize - 2.0f
        let item (c: Chip) : Scene * float32 =
            let w = Ui.textWidth ui px c.Text + (if c.Tone = Neutral then 0.0f else 14.0f)
            let dot = if c.Tone = Neutral then Empty else rectangle { bounds 0.0f ((statusHeight - 8.0f) * 0.5f) 8.0f 8.0f; radius 4.0f; fill (toneAccent th c.Tone) }
            Group [ dot; shift (if c.Tone = Neutral then 0.0f else 14.0f) (textTop px statusHeight) (Text(c.Text, Ui.textStyle ui px th.TextMuted)) ], w
        let left, _ = f.Left |> List.fold (fun (acc, x) c -> let (s, w) = item c in (shift x 0.0f s :: acc, x + w + 20.0f)) ([], 16.0f)
        let right, _ = f.Right |> List.rev |> List.fold (fun (acc, x) c -> let (s, w) = item c in (shift (x - w) 0.0f s :: acc, x - w - 20.0f)) ([], width - 16.0f)
        Semantic(Semantics.create (id + "/status") Role.Region "Status",
                 Group [ rectangle { bounds 0.0f 0.0f width statusHeight; fill th.Surface }
                         rectangle { bounds 0.0f 0.0f width 1.0f; fill th.Border }
                         Group left
                         Group right ])

    /// The drawer of a compact window, under the header: a scrim over the page that closes it on a tap, and the navigation with the status of the plant at its foot.  A choice closes it.
    /// What opened it (the menu button, or the tab "More") takes the focus back; beside a bar of tabs the drawer ends above the bar and its items have ids of their own.
    let private drawer (ui: Ui<'m>) (id: string) (f: Frame) (window: Vec2) : Scene =
        let th = ui.Theme
        let w = drawerWidth window
        let height = navHeight f window
        let close () =
            f.OnDrawer false
            Ui.focusOn ui (id + (if f.TabBar then "/more-tab" else "/menu"))
        let inDrawer = { f with Collapsed = false; OnSelect = (fun target -> f.OnSelect target; close ()) }
        let chips = f.Left @ f.Right
        // the chips have their own place below the navigation, which scrolls in what is left
        let foot = if chips.IsEmpty then 0.0f else float32 chips.Length * 32.0f + 24.0f
        let status = chips |> List.mapi (fun k c -> shift 16.0f (height - foot + 12.0f + float32 k * 32.0f) (fst (pill ui c)))
        let scrim = Ui.interactive ui (id + "/scrim") close (rectangle { bounds 0.0f 0.0f window.X height; fill (Color.rgba 0uy 0uy 0uy 150uy) })
        shift 0.0f headerHeight
            (Semantic(Semantics.create (id + "/drawer") Role.Region "Navigation",
                      Group [ scrim
                              navigation ui (if f.TabBar then id + "/more" else id) inDrawer w (max 0.0f (height - foot))
                              shift 0.0f (height - foot)
                                  (Group [ rectangle { bounds 0.0f 0.0f w foot; fill th.Surface }
                                           rectangle { bounds 0.0f 0.0f w 1.0f; fill th.Border } ])
                              Group status ]))

    /// Three dots, 24 by 24: what there is more of.
    let private dots (color: Color) : Scene =
        Group [ for k in 0 .. 2 -> rectangle { bounds (2.0f + float32 k * 8.0f) 10.0f 4.0f 4.0f; radius 2.0f; fill color } ]

    /// The items side by side, each a picture over its name; the one that is selected has a mark over it.  The items that `Tabs` leaves out are behind a last tab, "More".
    let private tabBar (ui: Ui<'m>) (id: string) (f: Frame) (width: float32) : Scene =
        let th = ui.Theme
        let shown, rest = barItems f
        let ids = shown |> List.map (fun i -> i.Id)
        let count = shown.Length + (if rest.IsEmpty then 0 else 1)
        let w = width / float32 (max 1 count)
        let px = th.FontSize - 4.0f
        let face (tid: string) (selected: bool) (icon: Scene) (title: string) (badge: Badge option) : Scene =
            Group [ rectangle { bounds 0.0f 0.0f w tabBarHeight; fill (if Ui.isPressed ui tid then th.SurfaceRaised else Color.Transparent) }
                    (if selected then rectangle { bounds (w * 0.5f - 20.0f) 0.0f 40.0f 3.0f; radius 1.5f; fill th.Indicator } else Empty)
                    shift ((w - 24.0f) * 0.5f) 11.0f icon
                    shift ((w - Ui.textWidth ui px title) * 0.5f) 41.0f (Text(title, Ui.textStyle ui px (if selected then th.Text else th.TextMuted)))
                    (match badge with
                     | Some b when b.Count > 0 -> shift (w * 0.5f + 6.0f) 5.0f (fst (countPill ui b))
                     | _ -> Empty)
                    Ui.focusRing ui tid w tabBarHeight 8.0f ]
        let named (title: string) (badge: Badge option) : string =
            match badge with
            | Some b when b.Count > 0 -> title + ", " + string b.Count + " waiting"
            | _ -> title
        let choose (target: string) () =
            if f.DrawerOpen then f.OnDrawer false
            f.OnSelect target
        let tab (i: int) (item: NavItem) : Scene =
            let tid = id + "/nav/" + item.Id
            let selected = item.Id = f.Selected && not f.DrawerOpen
            let go (k: int) = match List.tryItem k ids with Some target -> Ui.focusOn ui (id + "/nav/" + target); f.OnSelect target | None -> ()
            let act (a: SemanticAction) =
                match a with
                | SemanticAction.Activate -> choose item.Id ()
                | SemanticAction.Increment -> go (i + 1)
                | SemanticAction.Decrement -> go (i - 1)
                | SemanticAction.First -> go 0
                | SemanticAction.Last -> go (ids.Length - 1)
                | _ -> ()
            Ui.semantic ui tid Role.Tab (named item.Title item.Badge) (fun s -> { s with Selected = selected; Focusable = selected }) act
                (Ui.interactive ui tid (choose item.Id) (face tid selected item.Icon item.Title item.Badge))
        let more () : Scene =
            let tid = id + "/more-tab"
            let selected = f.DrawerOpen || not (List.contains f.Selected ids)
            let toggle () = f.OnDrawer(not f.DrawerOpen)
            // what waits behind the tab is counted on it, in the colour of the first that waits
            let waiting = rest |> List.choose (fun i -> i.Badge) |> List.filter (fun b -> b.Count > 0)
            let badge = waiting |> List.tryHead |> Option.map (fun b -> { b with Count = waiting |> List.sumBy (fun x -> x.Count) })
            let act (a: SemanticAction) =
                match a with
                | SemanticAction.Activate -> toggle ()
                | SemanticAction.Dismiss -> if f.DrawerOpen then f.OnDrawer false
                | _ -> ()
            Ui.semantic ui tid Role.Button (named "More" badge) (fun s -> { s with Expanded = ValueSome f.DrawerOpen }) act
                (Ui.interactive ui tid toggle (face tid selected (dots (if selected then th.Indicator else th.TextMuted)) "More" badge))
        Semantic(Semantics.create (id + "/nav") Role.TabList "Areas",
                 Group ([ rectangle { bounds 0.0f 0.0f width tabBarHeight; fill th.Surface }
                          rectangle { bounds 0.0f 0.0f width 1.0f; fill th.Border } ]
                        @ (shown |> List.mapi (fun i item -> shift (float32 i * w) 0.0f (tab i item)))
                        @ (if rest.IsEmpty then [] else [ shift (float32 shown.Length * w) 0.0f (more ()) ])))

    /// The whole window: the page is clipped to its place and is a tab panel named after the item that is selected.  The page is laid out from its own origin: its width and height are the ones of `content`.
    /// A window narrower than `compactBelow` gets the compact frame: a menu button instead of the navigation, which opens as a drawer over the page, and no status bar (its chips are at the foot of the drawer).
    let view (ui: Ui<'m>) (id: string) (f: Frame) (window: Vec2) (page: Scene) : Scene =
        let th = ui.Theme
        let compact = isCompact window
        let area = content f window
        let name = match f.Items |> List.tryFind (fun i -> i.Id = f.Selected) with Some i -> i.Title | None -> f.Title
        let navTop = headerHeight + f.BannerHeight
        let wide =
            if compact then []
            else
                [ shift 0.0f navTop (navigation ui id f (if f.Collapsed then navWidthCollapsed else navWidth) (max 0.0f (window.Y - navTop - statusHeight)))
                  shift 0.0f headerHeight f.Banner
                  header ui id f window.X false
                  shift 0.0f (window.Y - statusHeight) (status ui id f window.X) ]
        let narrow =
            if compact && f.TabBar then
                [ shift 0.0f headerHeight f.Banner; header ui id f window.X true; (if f.DrawerOpen then drawer ui id f window else Empty); shift 0.0f (window.Y - tabBarHeight) (tabBar ui id f window.X) ]
            elif compact then [ shift 0.0f headerHeight f.Banner; header ui id f window.X true; (if f.DrawerOpen then drawer ui id f window else Empty) ]
            else []
        Group ([ rectangle { bounds 0.0f 0.0f window.X window.Y; fill th.Background }
                 Semantic(Semantics.create (id + "/page") Role.TabPanel name,
                          Clip(area, shift area.X area.Y page))
                 Semantic({ Semantics.create (id + "/announce") Role.StaticText f.Announce with Live = Live.Polite }, Empty) ]
               @ wide @ narrow)
