namespace FSharp.Gui

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl

/// A tree: projects with their sub-projects, folders with their files, a document outline.  The widget owns nothing: the nodes, which of them are open and which one is selected
/// are the application's (a model it already has), and what the user does comes back as `OnSelect` and `OnToggle`.  The keyboard is the one of the ARIA tree pattern: Up and Down
/// walk the visible rows, Right opens a node or steps into it, Left closes it or steps out to its parent, Home and End go to the ends, Enter and Space select.
module Tree =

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
          OnToggle: string -> unit }

    let make (roots: Node list) (selected: string) (isOpen: string -> bool) (onSelect: string -> unit) (onToggle: string -> unit) : Props =
        { Roots = roots; Selected = selected; Open = isOpen; First = 0; Count = 0; Width = 0.0f
          Icon = (fun _ _ -> Empty); OnSelect = onSelect; OnToggle = onToggle }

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
    let view (ui: Ui<'m>) (id: string) (name: string) (p: Props) : Scene =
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
                    let hit = Group [ rectangle { bounds 0.0f 0.0f slot slot; radius 4.0f; fill Color.Transparent }; chevron c r.Open ]
                    shift x0 ((h - slot) * 0.5f) (Ui.semantic ui mid Role.Button ((if r.Open then "Close " else "Open ") + n.Label) (fun s -> { s with Focusable = false })
                                                    (fun a -> match a with SemanticAction.Activate -> p.OnToggle n.Id | _ -> ()) (Ui.interactive ui mid (fun () -> p.OnToggle n.Id) hit))
            shift 0.0f (float32 (i - first) * h) (Group [ row; mark ])
        Semantic(Semantics.create id Role.Tree name, Group [ for i in first .. last - 1 -> rowScene i ])
