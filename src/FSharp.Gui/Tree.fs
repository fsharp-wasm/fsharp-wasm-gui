namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl

/// A tree: projects with their sub-projects, folders with their files, a document outline.  The widget owns nothing: the nodes, which of them are open and which one is selected
/// are the application's (a model it already has), and what the user does comes back as `OnSelect` and `OnToggle`.  The keyboard is the one of the ARIA tree pattern: Up and Down
/// walk the visible rows, Right opens a node or steps into it, Left closes it or steps out to its parent, Home and End go to the ends, Enter and Space select.
/// One model, several faces (`Mode`, docs/navigation.md of the core): the same nodes are an **outline** (the tree above) or a **drill-down** (only the children of the node that the path leads to,
/// a header that is the way back), **breadcrumbs** (the same list, the path above it as a row of ways out), or a **search** (the nodes whose label holds a text, each with its path); the host chooses by the room (`modeFor`) and the person may override it.  The keys mean the same in both.
module Tree =

    /// The face of the model.  `Outline`: indented rows with disclosure marks.  `Drill`: the children of the node the `Path` leads to, each one a way in, and a header that leaves.
    /// `Crumbs`: the same children under the path written as buttons, each a way out to that level.  `Find`: the nodes whose label holds `Query`, with where they are as the detail.
    /// `Columns`: one list per level side by side, the path marked in each, the last columns that fit.  `Menu`: the current node as a field and, when `Dropped`, the list under it.
    type Mode =
        | Outline
        | Drill
        | Crumbs
        | Find
        | Columns
        | Menu

    /// What the tree shows of a node.  The application maps its own data into these (a project, an asset, a folder); `Detail` is the muted text at the right (a count, a size, a kind).
    type Node =
        { Id: string
          Label: string
          Detail: string
          Children: Node list }

    let node (id: string) (label: string) (children: Node list) : Node = { Id = id; Label = label; Detail = ""; Children = children }
    let leaf (id: string) (label: string) : Node = node id label []

    /// A visible row: a node, how deep it is, and what it is next to its neighbours.
    type Row =
        { Node: Node
          Depth: int
          /// the id of the parent row, "" for a root
          Parent: string
          HasChildren: bool
          Open: bool }

    /// The rows that are visible, depth first: a node's children follow it when it is open.  This is also what a window of a large tree is cut from.
    let rows (isOpen: string -> bool) (roots: Node list) : Row[] =
        let acc = ResizeArray<Row>()
        let rec walk (depth: int) (parent: string) (nodes: Node list) =
            for n in nodes do
                let hasChildren = not n.Children.IsEmpty
                let opened = hasChildren && isOpen n.Id
                acc.Add { Node = n; Depth = depth; Parent = parent; HasChildren = hasChildren; Open = opened }
                if opened then walk (depth + 1) n.Id n.Children
        walk 0 "" roots
        acc.ToArray()

    /// The position of a node among the visible rows, or -1 when it is hidden in a closed parent.
    let indexOf (rs: Row[]) (id: string) : int =
        match Array.tryFindIndex (fun (r: Row) -> r.Node.Id = id) rs with
        | Some i -> i
        | None -> -1

    /// The first row of a window of `count` rows that shows row `index`: the window stays where it is when the row is in it, and moves by the least when it is not.
    let reveal (first: int) (count: int) (index: int) : int =
        if index < 0 || count <= 0 then first
        elif index < first then index
        elif index >= first + count then index - count + 1
        else first

    type Props =
        { Roots: Node list
          /// the id of the selected node, "" for none
          Selected: string
          Open: string -> bool
          /// the window: the visible row it starts at and how many rows it holds (0: every row)
          First: int
          Count: int
          /// the rows are at least this wide (the highlight of a row runs to here)
          Width: float32
          /// the picture before a label (16 x 16, in the colour it is asked for), `Empty` for none
          Icon: Node -> Color -> Scene
          OnSelect: string -> unit
          OnToggle: string -> unit
          Mode: Mode
          /// Drill: the ids from a root to the node whose children are shown ([] shows the roots); a path that is broken shows the nearest node that exists
          Path: string list
          /// Drill: a node with children was entered (a tap, Right, Enter)
          OnEnter: string -> unit
          /// Drill: the header was pressed (Left, Escape of the host): one step out
          OnLeave: unit -> unit
          /// Crumbs: a level of the path was chosen (its ids from a root, [] for the top)
          OnJump: string list -> unit
          /// Find: the text to look for (the field that the person types in is the host's)
          Query: string
          /// Menu: the list is shown under the field
          Dropped: bool
          /// Menu: the field was pressed (it says whether the list should be shown now)
          OnDrop: bool -> unit }

    let make (roots: Node list) (selected: string) (isOpen: string -> bool) (onSelect: string -> unit) (onToggle: string -> unit) : Props =
        { Roots = roots; Selected = selected; Open = isOpen; First = 0; Count = 0; Width = 0.0f
          Icon = (fun _ _ -> Empty); OnSelect = onSelect; OnToggle = onToggle
          Mode = Outline; Path = []; OnEnter = ignore; OnLeave = ignore; OnJump = ignore; Query = ""; Dropped = false; OnDrop = ignore }

    /// The face to start with for a room `width` pixels wide: a phone (under 560) drills, anything wider has the outline.  The person's own choice overrides it, and is the host's to keep.
    let modeFor (width: float32) : Mode = if width < 560.0f then Drill else Outline

    /// Where a path leads: the nodes that are shown there and the node itself (None at the top).  A step that is gone stops the walk: the result is the nearest node that exists, and `valid` says whether the whole path held.
    let resolve (roots: Node list) (path: string list) : Node list * Node option * bool =
        let rec go (shown: Node list) (here: Node option) (rest: string list) =
            match rest with
            | [] -> shown, here, true
            | id :: more ->
                match shown |> List.tryFind (fun n -> n.Id = id) with
                | Some n -> go n.Children (Some n) more
                | None -> shown, here, false
        go roots None path

    /// The nodes whose label holds `query` (case does not matter), depth first, each as a leaf whose detail is where it is ("Plant › Assets"); nothing for an empty query.
    let search (roots: Node list) (query: string) : Node list =
        if query.Trim() = "" then []
        else
            let q = query.Trim().ToLowerInvariant()
            let rec walk (above: string list) (nodes: Node list) : Node list =
                nodes |> List.collect (fun n ->
                    let here = if n.Label.ToLowerInvariant().Contains q then [ { n with Children = []; Detail = String.concat " › " (List.rev above) } ] else []
                    here @ walk (n.Label :: above) n.Children)
            walk [] roots

    /// After a way in or out the row that had the focus may be gone: the focus goes to the first row of what is shown at `path` (a way in), so that the keyboard does not stand on a row that is not there.
    let private focusFirst (ui: Ui<'m>) (id: string) (roots: Node list) (path: string list) : unit =
        match resolve roots path with
        | first :: _, _, true -> Ui.focusOn ui (id + "/" + first.Id)
        | _ -> ()

    let private indent = 16.0f
    let private slot = 16.0f

    /// The height of a row: a target a finger can hit (WCAG 2.5.8).
    let rowHeight (ui: Ui<'m>) : float32 = Scalar.max' ui.Theme.Target (ui.Theme.FontSize * 1.25f + 8.0f)

    /// The disclosure mark: a chevron that points right when the node is closed and down when it is open.
    let private chevron (c: Color) (opened: bool) : Scene =
        let line (a: float32, b: float32) (d: float32, e: float32) = Shape(Path(LineSdf(Vec2.create a b, Vec2.create d e, 1.6f), Solid c, None, None))
        if opened then Group [ line (4.0f, 6.0f) (8.0f, 10.0f); line (8.0f, 10.0f) (12.0f, 6.0f) ]
        else Group [ line (6.0f, 4.0f) (10.0f, 8.0f); line (10.0f, 8.0f) (6.0f, 12.0f) ]

    /// What a row does when the keyboard or assistive technology asks it to: the focus walks the visible rows (`rs`), a node opens and closes.
    let private act (ui: Ui<'m>) (id: string) (p: Props) (rs: Row[]) (i: int) (a: SemanticAction) : unit =
        let go (j: int) = if j >= 0 && j < rs.Length then Ui.focusOn ui (id + "/" + rs.[j].Node.Id)
        let r = rs.[i]
        match a with
        | SemanticAction.Activate -> p.OnSelect r.Node.Id
        | SemanticAction.Increment -> go (i + 1)
        | SemanticAction.Decrement -> go (i - 1)
        | SemanticAction.First -> go 0
        | SemanticAction.Last -> go (rs.Length - 1)
        | SemanticAction.Expand -> if r.Open then go (i + 1) elif r.HasChildren then p.OnToggle r.Node.Id
        | SemanticAction.Collapse -> if r.Open then p.OnToggle r.Node.Id elif r.Parent <> "" then go (indexOf rs r.Parent)
        | _ -> ()

    /// The tree, named `name`.  Only the rows of the window are in the scene; the arrows walk all the visible rows, so a window that has to follow the focus is moved with `reveal`.
    let private outline (ui: Ui<'m>) (id: string) (name: string) (p: Props) : Scene =
        let th = ui.Theme
        let h = rowHeight ui
        let rs = rows p.Open p.Roots
        let first = if rs.Length = 0 then 0 else max 0 (min p.First (rs.Length - 1))
        let last = if p.Count <= 0 then rs.Length else min rs.Length (first + p.Count)
        // one row of the tree is in the order of Tab: the focused one, else the selected one, else the first of the window
        let focused = rs |> Array.tryFindIndex (fun r -> Ui.isFocused ui (id + "/" + r.Node.Id))
        let tabbable =
            match focused with
            | Some i -> i
            | None -> (match Array.tryFindIndex (fun (r: Row) -> r.Node.Id = p.Selected) rs with Some i when i >= first && i < last -> i | _ -> first)
        let width =
            let widest = [ first .. last - 1 ] |> List.fold (fun w i -> let r = rs.[i] in Scalar.max' w (8.0f + float32 r.Depth * indent + slot + 4.0f + slot + 6.0f + Ui.textWidth ui th.FontSize r.Node.Label + (if r.Node.Detail = "" then 0.0f else 16.0f + Ui.textWidth ui th.FontSize r.Node.Detail) + 8.0f)) 0.0f
            Scalar.max' p.Width widest
        let ty = (h - th.FontSize * 1.2f) * 0.5f
        let rowScene (i: int) : Scene =
            let r = rs.[i]
            let n = r.Node
            let rid = id + "/" + n.Id
            let selected = (n.Id = p.Selected)
            let hot = Ui.isHover ui rid
            let ink = if selected then th.OnAccent else th.Text
            let quiet = if selected then th.OnAccent else th.TextMuted
            let x0 = 8.0f + float32 r.Depth * indent
            let icon = p.Icon n ink
            let labelX = x0 + slot + 4.0f + (match icon with Empty -> 0.0f | _ -> slot + 6.0f)
            let face =
                Group [
                    rectangle { bounds 0.0f 0.0f width h; radius 4.0f; fill (if selected then th.Accent elif hot then th.SurfaceRaised else Color.Transparent) }
                    (match icon with Empty -> Empty | _ -> shift (x0 + slot + 4.0f) ((h - slot) * 0.5f) icon)
                    shift labelX ty (Text(n.Label, Ui.textStyle ui th.FontSize ink))
                    (if n.Detail = "" then Empty
                     else shift (width - 8.0f - Ui.textWidth ui th.FontSize n.Detail) ty (Text(n.Detail, Ui.textStyle ui th.FontSize quiet)))
                    Ui.focusRing ui rid width h 4.0f
                ]
            let row =
                Ui.semantic ui rid Role.TreeItem n.Label
                    (fun s -> { s with Selected = selected; Level = r.Depth + 1; Expanded = (if r.HasChildren then ValueSome r.Open else ValueNone); Focusable = (i = tabbable) })
                    (act ui id p rs i) (Ui.interactive ui rid (fun () -> p.OnSelect n.Id) face)
            // the mark has a target of its own: a click on it opens the node and does not select it
            let mark =
                if not r.HasChildren then Empty
                else
                    let mid = rid + "/toggle"
                    let c = if selected then th.OnAccent elif Ui.isHover ui mid then th.Text else th.TextMuted
                    // the mark is drawn small and hit wide: as wide as a target and as high as the row (on a phone a 16 px button cannot be pressed), not further left than the row
                    let reach = Scalar.max' slot ui.Theme.Target
                    let left = Scalar.max' 0.0f (x0 - (reach - slot) * 0.5f)
                    let hit = Group [ rectangle { bounds 0.0f 0.0f reach h; radius 4.0f; fill Color.Transparent }; shift (x0 - left) ((h - slot) * 0.5f) (chevron c r.Open) ]
                    shift left 0.0f (Ui.semantic ui mid Role.Button ((if r.Open then "Close " else "Open ") + n.Label) (fun s -> { s with Focusable = false })
                                                    (fun a -> match a with SemanticAction.Activate -> p.OnToggle n.Id | _ -> ()) (Ui.interactive ui mid (fun () -> p.OnToggle n.Id) hit))
            shift 0.0f (float32 (i - first) * h) (Group [ row; mark ])
        Semantic(Semantics.create id Role.Tree name, Group [ for i in first .. last - 1 -> rowScene i ])


    /// The face of a drill-down: a header that names where one is and leaves (when one is not at the top), then the nodes that can be entered there.  A node with children is a way in (a tap, Right or Enter enter it),
    /// a leaf is chosen.  The keys are the tree's: Up, Down, Home and End walk the rows, Right enters, Left leaves.
    let private drill (crumbs: bool) (ui: Ui<'m>) (id: string) (name: string) (p: Props) : Scene =
        let th = ui.Theme
        let h = rowHeight ui
        let shown, here, _ = resolve p.Roots p.Path
        let rs = rows (fun _ -> false) shown
        let header = if here.IsSome then h else 0.0f
        let first = if rs.Length = 0 then 0 else max 0 (min p.First (rs.Length - 1))
        let last = if p.Count <= 0 then rs.Length else min rs.Length (first + p.Count)
        let depth = match here with Some _ -> List.length p.Path | None -> 0
        let focused = rs |> Array.tryFindIndex (fun r -> Ui.isFocused ui (id + "/" + r.Node.Id))
        let tabbable =
            match focused with
            | Some i -> i
            | None -> (match Array.tryFindIndex (fun (r: Row) -> r.Node.Id = p.Selected) rs with Some i when i >= first && i < last -> i | _ -> first)
        let width =
            let widest = [ first .. last - 1 ] |> List.fold (fun w i -> let r = rs.[i] in Scalar.max' w (8.0f + slot + 4.0f + slot + 6.0f + Ui.textWidth ui th.FontSize r.Node.Label + (if r.Node.Detail = "" then 0.0f else 16.0f + Ui.textWidth ui th.FontSize r.Node.Detail) + slot + 8.0f)) 0.0f
            Scalar.max' p.Width widest
        let ty = (h - th.FontSize * 1.2f) * 0.5f
        let step (c: Color) (toRight: bool) : Scene =
            let line (a: float32, b: float32) (d: float32, e: float32) = Shape(Path(LineSdf(Vec2.create a b, Vec2.create d e, 1.6f), Solid c, None, None))
            if toRight then Group [ line (6.0f, 4.0f) (10.0f, 8.0f); line (10.0f, 8.0f) (6.0f, 12.0f) ]
            else Group [ line (10.0f, 4.0f) (6.0f, 8.0f); line (6.0f, 8.0f) (10.0f, 12.0f) ]
        // a way in or out replaces the rows: the focus goes to the first row of what is entered, or back to the node that was left (its row is in the list above)
        let enterNode (n: Node) : unit =
            p.OnEnter n.Id
            match n.Children with c :: _ -> Ui.focusOn ui (id + "/" + c.Id) | [] -> ()
        let leaveNow () : unit =
            match here with
            | Some n -> p.OnLeave (); Ui.focusOn ui (id + "/" + n.Id)
            | None -> ()
        let act (i: int) (a: SemanticAction) : unit =
            let go (j: int) = if j >= 0 && j < rs.Length then Ui.focusOn ui (id + "/" + rs.[j].Node.Id)
            let r = rs.[i]
            match a with
            | SemanticAction.Activate -> if r.HasChildren then enterNode r.Node else p.OnSelect r.Node.Id
            | SemanticAction.Increment -> go (i + 1)
            | SemanticAction.Decrement -> go (i - 1)
            | SemanticAction.First -> go 0
            | SemanticAction.Last -> go (rs.Length - 1)
            | SemanticAction.Expand -> if r.HasChildren then enterNode r.Node
            | SemanticAction.Collapse -> leaveNow ()
            | _ -> ()
        let rowScene (i: int) : Scene =
            let r = rs.[i]
            let n = r.Node
            let rid = id + "/" + n.Id
            let selected = (n.Id = p.Selected)
            let hot = Ui.isHover ui rid
            let ink = if selected then th.OnAccent else th.Text
            let quiet = if selected then th.OnAccent else th.TextMuted
            let icon = p.Icon n ink
            let labelX = 8.0f + (match icon with Empty -> 0.0f | _ -> slot + 6.0f)
            let face =
                Group [
                    rectangle { bounds 0.0f 0.0f width h; radius 4.0f; fill (if selected then th.Accent elif hot then th.SurfaceRaised else Color.Transparent) }
                    (match icon with Empty -> Empty | _ -> shift 8.0f ((h - slot) * 0.5f) icon)
                    shift labelX ty (Text(n.Label, Ui.textStyle ui th.FontSize ink))
                    (if n.Detail = "" then Empty
                     else shift (width - 8.0f - slot - 4.0f - Ui.textWidth ui th.FontSize n.Detail) ty (Text(n.Detail, Ui.textStyle ui th.FontSize quiet)))
                    (if r.HasChildren then shift (width - 8.0f - slot) ((h - slot) * 0.5f) (step quiet true) else Empty)
                    Ui.focusRing ui rid width h 4.0f
                ]
            let press () = if r.HasChildren then enterNode n else p.OnSelect n.Id
            shift 0.0f (header + float32 (i - first) * h)
                (Ui.semantic ui rid Role.TreeItem n.Label
                    (fun s -> { s with Selected = selected; Level = depth + 1; Expanded = ValueNone; Focusable = (i = tabbable) })
                    (act i) (Ui.interactive ui rid press face))
        // the path as buttons: the name of the tree, then each node; the last is where one is and is no button.  When they do not fit the oldest are left out for "…".
        let crumbRow : Scene =
            let rec along (shown: Node list) (ids: string list) : Node list =
                match ids with
                | nid :: more -> (match List.tryFind (fun (n: Node) -> n.Id = nid) shown with Some n -> n :: along n.Children more | None -> [])
                | [] -> []
            let labels = name :: (along p.Roots p.Path |> List.map (fun n -> n.Label))
            let levels = labels |> List.mapi (fun i l -> i, l)
            let wide (l: string) = Ui.textWidth ui th.FontSize l + 16.0f
            let fits (from: int) = (levels |> List.filter (fun (i, _) -> i >= from) |> List.sumBy (fun (_, l) -> wide l + slot)) + (if from > 0 then wide "…" else 0.0f)
            let start = levels |> List.map fst |> List.tryFind (fun i -> fits i <= (if p.Width > 0.0f then p.Width else width)) |> Option.defaultValue (List.length levels - 1)
            let mutable x = 0.0f
            Group [
                if start > 0 then
                    let nid = id + "/crumb/more"
                    yield Ui.semantic ui nid Role.Button "Earlier levels" (fun s -> s) (fun a -> match a with SemanticAction.Activate -> p.OnJump (List.truncate (start - 1) p.Path); focusFirst ui id p.Roots (List.truncate (start - 1) p.Path) | _ -> ())
                            (Ui.interactive ui nid (fun () -> p.OnJump (List.truncate (start - 1) p.Path); focusFirst ui id p.Roots (List.truncate (start - 1) p.Path)) (Group [ Text("…", Ui.textStyle ui th.FontSize th.TextMuted) |> shift 8.0f ty; Ui.focusRing ui nid (wide "…") h 4.0f ]))
                    x <- wide "…"
                for (i, l) in levels do
                    if i >= start then
                        let last = (i = List.length levels - 1)
                        let cid = id + "/crumb/" + string i
                        let w = wide l
                        let face = Group [ rectangle { bounds 0.0f 0.0f w h; radius 4.0f; fill (if Ui.isHover ui cid && not last then th.SurfaceRaised else Color.Transparent) }
                                           shift 8.0f ty (Text(l, Ui.textStyle ui th.FontSize (if last then th.Text else th.TextMuted)))
                                           Ui.focusRing ui cid w h 4.0f ]
                        let jump () = p.OnJump (List.truncate i p.Path); focusFirst ui id p.Roots (List.truncate i p.Path)
                        yield shift x 0.0f (if last then Ui.semantic ui cid Role.StaticText l (fun s -> s) ignore face
                                            else Ui.semantic ui cid Role.Button ("Go to " + l) (fun s -> s) (fun a -> match a with SemanticAction.Activate -> jump () | _ -> ()) (Ui.interactive ui cid jump face))
                        x <- x + w
                        if not last then
                            yield shift x ((h - slot) * 0.5f) (step th.TextMuted true)
                            x <- x + slot
            ]
        let back =
            match here with
            | _ when crumbs -> if here.IsSome then crumbRow else Empty
            | None -> Empty
            | Some n ->
                let bid = id + "/back"
                let hot = Ui.isHover ui bid
                let face =
                    Group [
                        rectangle { bounds 0.0f 0.0f (Scalar.max' width 0.0f) h; radius 4.0f; fill (if hot then th.SurfaceRaised else Color.Transparent) }
                        shift 4.0f ((h - slot) * 0.5f) (step th.Text false)
                        shift (4.0f + slot + 4.0f) ty (Text(n.Label, Ui.textStyle ui th.FontSize th.Text))
                        Ui.focusRing ui bid width h 4.0f
                    ]
                Ui.semantic ui bid Role.Button ("Back from " + n.Label) (fun s -> s) (fun a -> match a with SemanticAction.Activate -> leaveNow () | _ -> ())
                    (Ui.interactive ui bid leaveNow face)
        Semantic(Semantics.create id Role.Tree name, Group [ yield back; for i in first .. last - 1 -> rowScene i ])

    /// One list per level, side by side: the roots, then the children of each node on the path; the node of the path is marked in its column.  A node with children is a way in (tap, Right, Enter -> `OnJump` with the path to it), a leaf is chosen;
    /// Left goes out one level, the arrows walk the rows of a column.  Only the columns that fit `Width` (all when it is 0) are in the scene, the last ones.
    let private columns (ui: Ui<'m>) (id: string) (name: string) (p: Props) : Scene =
        let th = ui.Theme
        let h = rowHeight ui
        let colW = 200.0f
        let rec along (shown: Node list) (ids: string list) : Node list list =
            shown :: (match ids with
                      | nid :: more -> (match List.tryFind (fun (n: Node) -> n.Id = nid) shown with Some n -> along n.Children more | None -> [])
                      | [] -> [])
        let cols = along p.Roots p.Path |> List.filter (fun c -> not c.IsEmpty)
        let room = if p.Width > 0.0f then max 1 (int (p.Width / colW)) else cols.Length
        let firstCol = max 0 (cols.Length - room)
        let ty = (h - th.FontSize * 1.2f) * 0.5f
        let step (c: Color) : Scene =
            let line (a: float32, b: float32) (d: float32, e: float32) = Shape(Path(LineSdf(Vec2.create a b, Vec2.create d e, 1.6f), Solid c, None, None))
            Group [ line (6.0f, 4.0f) (10.0f, 8.0f); line (10.0f, 8.0f) (6.0f, 12.0f) ]
        let column (k: int) (nodes: Node list) : Scene =
            let ids = nodes |> List.map (fun n -> n.Id) |> Array.ofList
            let onPath = List.tryItem k p.Path
            let go (j: int) = if j >= 0 && j < ids.Length then Ui.focusOn ui (id + "/" + ids.[j])
            let anyFocus = ids |> Array.exists (fun i -> Ui.isFocused ui (id + "/" + i))
            let tab = match onPath with Some pid when not anyFocus -> Array.tryFindIndex ((=) pid) ids | _ -> None
            let rowsOf =
                nodes |> List.mapi (fun i n ->
                    let rid = id + "/" + n.Id
                    let selected = (n.Id = p.Selected)
                    let marked = (Some n.Id = onPath)
                    let hot = Ui.isHover ui rid
                    let ink = if selected then th.OnAccent else th.Text
                    let quiet = if selected then th.OnAccent else th.TextMuted
                    let hasKids = not n.Children.IsEmpty
                    let into () = p.OnJump (List.truncate k p.Path @ [ n.Id ]); (match n.Children with c :: _ -> Ui.focusOn ui (id + "/" + c.Id) | [] -> ())
                    let press () = if hasKids then into () else p.OnSelect n.Id
                    let face =
                        Group [
                            rectangle { bounds 0.0f 0.0f (colW - 4.0f) h; radius 4.0f; fill (if selected then th.Accent elif marked || hot then th.SurfaceRaised else Color.Transparent) }
                            shift 8.0f ty (Text(Ui.ellipsis ui th.FontSize (colW - 40.0f) n.Label, Ui.textStyle ui th.FontSize ink))
                            (if hasKids then shift (colW - 4.0f - 8.0f - 16.0f) ((h - 16.0f) * 0.5f) (step quiet) else Empty)
                            Ui.focusRing ui rid (colW - 4.0f) h 4.0f
                        ]
                    let act (a: SemanticAction) =
                        match a with
                        | SemanticAction.Activate -> press ()
                        | SemanticAction.Increment -> go (i + 1)
                        | SemanticAction.Decrement -> go (i - 1)
                        | SemanticAction.First -> go 0
                        | SemanticAction.Last -> go (ids.Length - 1)
                        | SemanticAction.Expand -> if hasKids then into ()
                        | SemanticAction.Collapse -> if k > 0 then (p.OnJump (List.truncate k p.Path); Ui.focusOn ui (id + "/" + List.item (k - 1) p.Path))
                        | _ -> ()
                    shift 0.0f (float32 i * h)
                        (Ui.semantic ui rid Role.TreeItem n.Label
                            (fun x -> { x with Selected = selected || marked; Level = k + 1; Expanded = ValueNone; Focusable = (match tab with Some t -> t = i | None -> (if anyFocus then Ui.isFocused ui rid else (i = 0))) })
                            act (Ui.interactive ui rid press face)))
            shift (float32 (k - firstCol) * colW) 0.0f (Semantic(Semantics.create (id + "/col" + string k) Role.Tree (name + ", level " + string (k + 1)), Group rowsOf))
        Semantic(Semantics.create id Role.Region name, Group [ for k, c in List.indexed cols do if k >= firstCol then yield column k c ])

    /// The current node as a field that opens the list under it: the field says where one is (the node the path leads to, else the name of the tree), a press asks the host to show or hide the list (`OnDrop`), and the list is the drill-down face.
    let private menu (ui: Ui<'m>) (id: string) (name: string) (p: Props) : Scene =
        let th = ui.Theme
        let h = rowHeight ui
        let _, here, _ = resolve p.Roots p.Path
        let text = match here with Some n -> n.Label | None -> name
        let w = if p.Width > 0.0f then p.Width else 240.0f
        let fid = id + "/field"
        let hot = Ui.isHover ui fid
        let chev (down: bool) =
            let line (a: float32, b: float32) (d: float32, e: float32) = Shape(Path(LineSdf(Vec2.create a b, Vec2.create d e, 1.6f), Solid th.TextMuted, None, None))
            if down then Group [ line (4.0f, 6.0f) (8.0f, 10.0f); line (8.0f, 10.0f) (12.0f, 6.0f) ] else Group [ line (4.0f, 10.0f) (8.0f, 6.0f); line (8.0f, 6.0f) (12.0f, 10.0f) ]
        let face =
            Group [
                rectangle { bounds 0.0f 0.0f w h; radius 6.0f; fill (if hot then th.SurfaceRaised else th.Surface) }
                shift 10.0f ((h - th.FontSize * 1.2f) * 0.5f) (Text(Ui.ellipsis ui th.FontSize (w - 40.0f) text, Ui.textStyle ui th.FontSize th.Text))
                shift (w - 26.0f) ((h - 16.0f) * 0.5f) (chev (not p.Dropped))
                Ui.focusRing ui fid w h 6.0f
            ]
        let toggle () = p.OnDrop (not p.Dropped)
        let field =
            Ui.semantic ui fid Role.ComboBox name (fun x -> { x with Value = text; Expanded = ValueSome p.Dropped })
                (fun a -> match a with SemanticAction.Activate -> toggle () | _ -> ()) (Ui.interactive ui fid toggle face)
        Group [ field
                (if p.Dropped then shift 0.0f (h + 4.0f) (drill false ui id name { p with Width = max p.Width w }) else Empty) ]

    /// The tree, named `name`, in the face that `p.Mode` says.  In the outline only the rows of the window are in the scene; the arrows walk all the visible rows, so a window that has to follow the focus is moved with `reveal`.
    let view (ui: Ui<'m>) (id: string) (name: string) (p: Props) : Scene =
        match p.Mode with
        | Outline -> outline ui id name p
        | Drill -> drill false ui id name p
        | Crumbs -> drill true ui id name p
        | Columns -> columns ui id name p
        | Menu -> menu ui id name p
        | Find -> outline ui id name { p with Roots = search p.Roots p.Query; Mode = Outline }
