/// The comments column as a component: what is on the screen of a review (the review itself is the application's), the messages of the column, and what each does.  What the column cannot do
/// itself (put the caret into the text, show a toast) it asks of the application as effects.
namespace FSharp.Gui.Review

open FSharp.Graphics.Core
open FSharp.Gui
open FSharp.Wasm.Edit
open FSharp.Wasm.Info
open FSharp.Wasm.Markdown
open FSharp.Wasm.Review

/// The comments that are listed.
type Filter =
    | Pending
    | Everything
    | Resolved

/// What the person is writing into the box.
type Target =
    | OnPassage of Passage option
    | Change of comment: int
    | Respond of comment: int
    | Title

type Composer = { Target: Target; Kind: Kind; Text: Editing }

type Panel =
    { /// listed as a tree under the headings, or in the order of the text
      ByHeading: bool
      Filter: Filter
      /// the rows of the tree that are not as they start (a heading starts open, the replies of a comment closed)
      Toggled: Set<string>
      TreeFirst: int
      /// the comment that is looked at, 0 for none
      Selected: int
      CardScroll: float32
      Composer: Composer option }

type PanelMsg =
    | Compose of Target
    | ComposePlace of Pos * extend: bool
    | ComposeSelect of Pos * Pos
    | Submit
    | Select of comment: int
    /// the next listed comment (1) or the one before (-1)
    | Step of int
    /// a heading of the tree
    | Jump of line: int
    | SetStatus of comment: int * Status
    | ToggleDone of comment: int
    | Delete of comment: int
    /// what changes only the column
    | Adjust of (Panel -> Panel)

type PanelEffect =
    /// the column has something to show: the application brings the text and its comments to the front
    | Writing
    /// the caret of the text goes to a place
    | Reveal of Pos
    /// the box takes the keys
    | FocusBox
    /// the text takes them again
    | FocusText
    | Say of string

/// The layouts the column keeps from frame to frame.
type PanelCaches(text: ITextEngine) =
    member val Box = TextFlow text
    member val Card = DocumentPage text
    member val CardDocument = Latest<string, Element * string[]>(fun s -> let lines = Lines.ofText s in MarkdownElement.ofNodes (Parser.parseLines lines), lines)
    /// the headings of the text, for the tree and for an application that shows them too
    member val Parsed = Latest<string[], Node list>(Parser.parseLines)
    member val TreeCount = 10 with get, set

module Panel =

    /// The id of the box, for the focus.
    [<Literal>]
    let Box = "composer"

    [<Literal>]
    let BoxHeight = 104.0f

    let start : Panel = { ByHeading = true; Filter = Pending; Toggled = Set.empty; TreeFirst = 0; Selected = 0; CardScroll = 0.0f; Composer = None }

    /// Another document: what was about the last one is gone, how the person likes the column stays.
    let opened (p: Panel) : Panel = { start with ByHeading = p.ByHeading; Filter = p.Filter }

    let visible (f: Filter) (comments: Comment list) : Comment list =
        match f with
        | Everything -> comments
        | Pending -> comments |> List.filter (fun c -> c.Status = Open)
        | Resolved -> comments |> List.filter (fun c -> c.Status <> Open)

    /// A heading starts open, the replies of a comment closed.
    let isOpen (p: Panel) (id: string) : bool = id.StartsWith "h" <> p.Toggled.Contains id

    /// The listed comments as a tree: under the headings of the text, or in the order of the text.  `comment` and `heading` make the rows.
    let tree (caches: PanelCaches) (review: Review) (p: Panel) (comment: int -> Comment -> Tree.Node) (heading: int -> Section -> Tree.Node list -> Tree.Node) : Tree.Node list =
        let listed = visible p.Filter review.Comments
        if not p.ByHeading then listed |> List.map (comment 0)
        else
            let rec section (depth: int) (x: Section) : Tree.Node =
                heading depth x ((x.Comments |> List.map (comment (depth + 1))) @ (x.Sections |> List.map (section (depth + 1))))
            let snapshot = { review.Snapshot with Comments = listed }
            let top = Sections.tree (Outline.headings (caches.Parsed.Get snapshot.Lines)) snapshot
            (top.Comments |> List.map (comment 0)) @ (top.Sections |> List.map (section 0))

    /// The row of the comment in the tree, so that the tree can show it.
    let private rowOf (caches: PanelCaches) (review: Review) (p: Panel) (id: int) : int =
        let comment (_: int) (c: Comment) =
            { Tree.leaf ("c" + string c.Id) "" with Children = c.Replies |> List.mapi (fun i _ -> Tree.leaf ("c" + string c.Id + "." + string i) "") }
        let heading (_: int) (x: Section) (below: Tree.Node list) = { Tree.leaf ("h" + string x.Line) "" with Children = below }
        Tree.indexOf (Tree.rows (isOpen p) (tree caches review p comment heading)) ("c" + string id)

    let private select (caches: PanelCaches) (review: Review) (id: int) (p: Panel) : Panel * PanelEffect list =
        match review.TryComment id with
        | Some c ->
            let next = { p with Selected = id; CardScroll = 0.0f; Composer = None }
            { next with TreeFirst = Tree.reveal next.TreeFirst caches.TreeCount (rowOf caches review next id) },
            Writing :: (match c.Passage with Some r -> [ Reveal r.From ] | None -> [])
        | None -> p, []

    let private compose (review: Review) (target: Target) (p: Panel) : Panel * PanelEffect list =
        let comment =
            match target with
            | Change id -> review.TryComment id
            | _ -> None
        let initial =
            match target, comment with
            | _, Some c -> c.Body
            | Title, _ -> review.Name
            | _ -> ""
        let box = { Target = target; Kind = (match comment with Some c -> c.Kind | None -> Kind.Change); Text = Editing.atEnd (Lines.ofText initial) }
        { p with Composer = Some box }, [ Writing; FocusBox ]

    let private submit (review: Review) (now: unit -> int64) (c: Composer) (p: Panel) : Panel * PanelEffect list =
        let done' (selected: int) (toast: string) = { p with Composer = None; Selected = selected; CardScroll = 0.0f }, [ FocusText; Say toast ]
        // removing and keeping say what they ask for; the other kinds need the words
        let said =
            match c.Target, c.Kind, (Editing.text c.Text).Trim() with
            | OnPassage _, Kind.Remove, "" -> "Remove this."
            | OnPassage _, Kind.Keep, "" -> "Keep this as it is."
            | _, _, body -> body
        if said = "" then p, [ Say "Write what should be done first" ]
        else
            match c.Target with
            | OnPassage passage -> done' (review.Add(passage, c.Kind, said, You, now ())) "Comment added"
            | Change id ->
                review.SetBody(id, said)
                review.SetKind(id, c.Kind)
                done' id "Comment saved"
            | Respond id ->
                review.Reply(id, You, said, now ())
                done' id "Reply added"
            | Title ->
                review.Rename((Lines.ofText said).[0])
                done' p.Selected "Renamed"

    /// An edit of the box: the caret is kept in sight.
    let private placed (caches: PanelCaches) (next: Editing) (p: Panel) : Panel =
        caches.Box.Reflow next.Buffer.Lines
        let scrolled = { next with Scroll = caches.Box.Reveal(next.Buffer.Caret, next.Scroll, BoxHeight) }
        { p with Composer = p.Composer |> Option.map (fun c -> { c with Text = scrolled }) }

    /// Change the text of the box as `Buffer` says.
    let edit (caches: PanelCaches) (change: Buffer -> Keyed) (p: Panel) : Panel =
        match p.Composer with
        | Some c -> placed caches (fst (Editing.apply c.Text (change c.Text.Buffer))) p
        | None -> p

    /// A key in the box; `None` when it is no editing key.
    let key (caches: PanelCaches) (shift: bool) (name: string) (p: Panel) : Panel option =
        match p.Composer with
        | Some c ->
            let page = max 1 (int (BoxHeight / caches.Box.RowHeight) - 1)
            Editing.key caches.Box page shift name c.Text |> Option.map (fun (next, _) -> placed caches next p)
        | None -> None

    /// The text was changed elsewhere: the passage a new comment is being written on moves with it.
    let carried (carry: Pos -> Pos) (p: Panel) : Panel =
        let composer =
            p.Composer
            |> Option.map (fun c ->
                match c.Target with
                | OnPassage(Some r) -> { c with Target = OnPassage(Some { From = carry r.From; To = carry r.To }) }
                | _ -> c)
        { p with Composer = composer }

    let update (caches: PanelCaches) (review: Review) (now: unit -> int64) (msg: PanelMsg) (p: Panel) : Panel * PanelEffect list =
        match msg with
        | Compose target -> compose review target p
        | ComposePlace(at, extend) -> edit caches (Buffer.moveTo at extend >> Moved) p, []
        | ComposeSelect(a, z) -> edit caches (Buffer.moveTo a false >> Buffer.moveTo z true >> Moved) p, []
        | Submit ->
            match p.Composer with
            | Some c -> submit review now c p
            | None -> p, []
        | Select id -> select caches review id p
        | Step delta ->
            let listed = visible p.Filter review.Comments |> List.map (fun c -> c.Id) |> Array.ofList
            if listed.Length = 0 then p, []
            else
                let next =
                    match Array.tryFindIndex (fun i -> i = p.Selected) listed with
                    | Some i -> ((i + delta) % listed.Length + listed.Length) % listed.Length
                    | None -> if delta > 0 then 0 else listed.Length - 1
                select caches review listed.[next] p
        | Jump line -> p, [ Writing; FocusText; Reveal { Line = line; Col = 0 } ]
        | ToggleDone id ->
            review.TryComment id |> Option.iter (fun c -> review.SetStatus(id, (if c.Status = Done then Open else Done)))
            p, []
        | SetStatus(id, status) ->
            review.SetStatus(id, status)
            p, []
        | Delete id ->
            review.Delete id
            { p with Selected = 0 }, []
        | Adjust change -> change p, []
