/// The column as it is drawn: the header, the box a comment is written in, the tree of comments, and the card of the one that is looked at.
module FSharp.Gui.Review.PanelView

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Gui
open FSharp.Wasm.Data
open FSharp.Wasm.Edit
open FSharp.Wasm.Review

[<Literal>]
let private Pad = 12.0f

let kindColor (th: Theme) (k: Kind) : Color =
    match k with
    | Kind.Change -> th.Indicator
    | Kind.Remove -> th.Danger
    | Kind.Add -> th.Success
    | Kind.Question -> hex 0xF59E0B
    | Kind.Keep -> th.TextMuted

/// The passages of the listed comments, the looked-at one and the one that is being written, for the editor and the view of the text.
let marks (th: Theme) (review: Review) (p: Panel) : TextMark list =
    [ for c in review.Comments do
        match c.Passage with
        | Some r when c.Id = p.Selected || not (Panel.visible p.Filter [ c ]).IsEmpty ->
            yield { Id = "c" + string c.Id; From = r.From; To = r.To; Color = kindColor th c.Kind; Strong = (c.Id = p.Selected) }
        | _ -> ()
      match p.Composer with
      | Some { Target = OnPassage(Some r); Kind = k } -> yield { Id = "new"; From = r.From; To = r.To; Color = kindColor th k; Strong = true }
      | _ -> () ]

/// What the views of the column are given.
type private Column<'m> =
    { Ui: Ui<'m>
      Send: PanelMsg -> unit
      Review: Review
      Caches: PanelCaches
      Panel: Panel }

let private label (ui: Ui<'m>) (px: float32) (color: Color) (s: string) : Scene = Text(s, Ui.textStyle ui px color)

let private button (id: string) (variant: Button.Variant) (text: string) (click: unit -> unit) : string * Button.Props =
    id, { Button.make text click with Variant = variant }

let private lineSpan (r: Passage) : string =
    if r.From.Line = r.To.Line then "line " + string (r.From.Line + 1)
    else "lines " + string (r.From.Line + 1) + "–" + string (r.To.Line + 1)

let private heading (review: Review) (target: Target) : string =
    let number (id: int) = match review.TryComment id with Some c -> Export.label c | None -> ""
    match target with
    | OnPassage(Some r) -> "Comment on " + lineSpan r
    | OnPassage None -> "Comment on the whole document"
    | Change id -> "Edit " + number id
    | Respond id -> "Reply to " + number id
    | Title -> "Rename the document"

let private action (target: Target) : string =
    match target with
    | OnPassage _ -> "Add comment"
    | Change _ -> "Save"
    | Respond _ -> "Reply"
    | Title -> "Rename"

let private composer (s: Column<'m>) (width: float32) (c: Composer) : Scene * float32 =
    let ui = s.Ui
    let th = ui.Theme
    let inner = width - Pad * 2.0f
    let box' (change: Composer -> Composer) (p: Panel) = { p with Composer = p.Composer |> Option.map change }
    let kinds, kindsHeight =
        match c.Target with
        | OnPassage _ | Change _ ->
            Button.wrap ui inner
                [ for k in Kind.all ->
                    button ("kind/" + Kind.name k) (if k = c.Kind then Button.Primary else Button.Secondary) (Kind.name k) (fun () ->
                        s.Send(Adjust(box' (fun c -> { c with Kind = k })))
                        ui.Send(ui.Lift(UiMsg.Focus Panel.Box))) ]
        | Respond _ | Title -> Empty, 0.0f
    let box =
        CodeEditor.view ui Panel.Box (heading s.Review c.Target)
            { CodeEditor.make s.Caches.Box c.Text.Buffer with
                Width = inner; Height = Panel.BoxHeight; Font = th.Font; Numbers = false; Scroll = c.Text.Scroll
                Active = Ui.isFocused ui Panel.Box
                OnScroll = fun v -> s.Send(Adjust(box' (fun c -> { c with Text = { c.Text with Scroll = v } })))
                OnPlace = fun p extend -> s.Send(ComposePlace(p, extend))
                OnSelect = fun a z -> s.Send(ComposeSelect(a, z)) }
    let placeholder =
        if Editing.text c.Text <> "" then Empty
        else
            let hint =
                match c.Target, c.Kind with
                | Respond _, _ -> "Your answer"
                | Title, _ -> "Name of the document"
                | _, Kind.Remove -> "Why it should go (optional)"
                | _, Kind.Keep -> "Why it must stay (optional)"
                | _, Kind.Question -> "What do you want to know?"
                | _ -> "What should be changed here?"
            shift 16.0f 11.0f (label ui 13.0f th.TextMuted hint)
    let actions, actionsHeight =
        Button.wrap ui inner
            [ button "composer/submit" Button.Primary (action c.Target) (fun () -> s.Send Submit)
              button "composer/cancel" Button.Ghost "Cancel" (fun () ->
                  s.Send(Adjust(fun p -> { p with Composer = None }))) ]
    let top = 24.0f
    let boxTop = top + (if kindsHeight > 0.0f then kindsHeight + 8.0f else 0.0f)
    let height = boxTop + Panel.BoxHeight + 8.0f + actionsHeight
    shift Pad 0.0f
        (Group [ label ui th.FontSize th.Text (heading s.Review c.Target)
                 shift 0.0f top kinds
                 shift 0.0f boxTop (Group [ box; placeholder; rectangle { bounds 0.0f 0.0f inner Panel.BoxHeight; radius 4.0f; stroke th.Border 1.0f; fill Color.Transparent } ])
                 shift 0.0f (boxTop + Panel.BoxHeight + 8.0f) actions ]),
    height

let private oneLine (t: string) : string = t.Replace("\n", " ")

let private commentNode (ui: Ui<'m>) (width: float32) (depth: int) (c: Comment) : Tree.Node =
    let px = ui.Theme.FontSize
    let detail = match c.Status with Open -> Kind.name c.Kind | other -> Status.name other
    let room = width - 72.0f - float32 depth * 18.0f - Ui.textWidth ui px detail
    { Id = "c" + string c.Id
      Label = Ui.ellipsis ui px room (Export.label c + "  " + oneLine (if c.Body = "" then c.Quote else c.Body))
      Detail = detail
      Children =
        c.Replies
        |> List.mapi (fun i r ->
            Tree.leaf ("c" + string c.Id + "." + string i) (Ui.ellipsis ui px (room - 40.0f) (Author.name r.Author + ": " + oneLine r.Body))) }

let private dot (s: Column<'m>) : Tree.Node -> Color -> Scene =
    fun node _ ->
        match s.Review.Comments |> List.tryFind (fun c -> "c" + string c.Id = node.Id) with
        | Some c -> rectangle { bounds 4.0f 4.0f 8.0f 8.0f; radius 4.0f; fill (kindColor s.Ui.Theme c.Kind) }
        | None -> Empty

let private tree (s: Column<'m>) (width: float32) (height: float32) : Scene =
    let ui = s.Ui
    let th = ui.Theme
    let nodes =
        Panel.tree s.Caches s.Review s.Panel (commentNode ui width) (fun depth x below ->
            { Id = "h" + string x.Line
              Label = Ui.ellipsis ui ui.Theme.FontSize (width - 90.0f - float32 depth * 18.0f) x.Title
              Detail = ""
              Children = below })
    if nodes.IsEmpty then
        let what =
            if s.Review.Comments.IsEmpty then [ "No comments yet."; "Select a passage and press Ctrl+M."; "Ctrl+Shift+M comments the whole document." ]
            else [ "Nothing to show." ]
        Group(what |> List.mapi (fun i t -> shift Pad (8.0f + float32 i * 22.0f) (label ui th.FontSize th.TextMuted t)))
    else
        let count = max 1 (int (height / Tree.rowHeight ui))
        s.Caches.TreeCount <- count
        let rows = Tree.rows (Panel.isOpen s.Panel) nodes
        let first = max 0 (min (rows.Length - count) s.Panel.TreeFirst)
        let props =
            { Tree.make nodes ("c" + string s.Panel.Selected) (Panel.isOpen s.Panel)
                (fun id ->
                    let number = id.Substring 1
                    if id.StartsWith "h" then s.Send(Jump(int number))
                    else s.Send(Select(int (number.Split('.').[0]))))
                (fun id -> s.Send(Adjust(fun p -> { p with Toggled = (if p.Toggled.Contains id then p.Toggled.Remove id else p.Toggled.Add id) })))
              with First = first; Count = count; Width = width; Icon = dot s }
        Reactive(
            (fun e ->
                match e with
                | Scroll d when d.Y <> 0.0f ->
                    let step = max 1 (int (abs d.Y * 3.0f))
                    let next = max 0 (min (rows.Length - count) (if d.Y > 0.0f then first - step else first + step))
                    s.Send(Adjust(fun p -> { p with TreeFirst = next }))
                    true
                | _ -> false),
            Group [ rectangle { bounds 0.0f 0.0f width height; fill th.Surface }
                    Tree.view ui "tree" "Comments" props ])

let private fence (quote: string) : string =
    let rec grow (n: int) =
        let f = String.replicate n "`"
        if quote.Contains f then grow (n + 1) else f
    grow 3

/// The comment as a small document: what it says, the passage it was made on, and the answers.
let private cardText (lines: string[]) (c: Comment) : string =
    [ yield "**" + Export.label c + "** · " + Kind.name c.Kind + " · " + Status.name c.Status + " · " + Author.name c.Author + " · " + Dates.stamp c.Created
      if c.Body <> "" then
          yield ""
          yield c.Body
      match Anchor.state lines c with
      | Edited ->
          yield ""
          yield "*The passage was changed since it was commented.*"
      | Lost ->
          yield ""
          yield "*The passage is gone.*"
      | _ -> ()
      if c.Quote <> "" then
          let f = fence c.Quote
          yield ""
          yield f
          yield c.Quote
          yield f
      for r in c.Replies do
          yield ""
          yield "---"
          yield ""
          yield "**" + Author.name r.Author + "** · " + Dates.stamp r.Created
          yield ""
          yield r.Body ]
    |> String.concat "\n"

let private card (s: Column<'m>) (width: float32) (height: float32) (c: Comment) : Scene =
    let ui = s.Ui
    let th = ui.Theme
    let actions, actionsHeight =
        Button.wrap ui (width - Pad * 2.0f)
            [ button "card/done" Button.Primary (if c.Status = Open then "Done" else "Reopen") (fun () -> s.Send(SetStatus(c.Id, (if c.Status = Open then Done else Open))))
              button "card/reply" Button.Secondary "Reply" (fun () -> s.Send(Compose(Respond c.Id)))
              button "card/edit" Button.Secondary "Edit" (fun () -> s.Send(Compose(Change c.Id)))
              if c.Status = Open then button "card/dismiss" Button.Ghost "Dismiss" (fun () -> s.Send(SetStatus(c.Id, Dismissed)))
              button "card/delete" Button.Ghost "Delete" (fun () -> s.Send(Delete c.Id)) ]
    let body = max 0.0f (height - actionsHeight - 16.0f)
    let document, lines = s.Caches.CardDocument.Get(cardText s.Review.Lines c)
    let view =
        DocumentView.view ui "card" ("Comment " + Export.label c)
            { DocumentView.make s.Caches.Card document lines with
                Width = width; Height = body; Scroll = s.Panel.CardScroll; Size = 13.0f
                OnScroll = fun v -> s.Send(Adjust(fun p -> { p with CardScroll = v })) }
    Group [ rectangle { bounds 0.0f 0.0f width 1.0f; fill th.Border }
            shift 0.0f 1.0f view
            shift Pad (body + 8.0f) actions ]

let private header (s: Column<'m>) (width: float32) (add: unit -> unit) : Scene * float32 =
    let ui = s.Ui
    let th = ui.Theme
    let open' = s.Review.Comments |> List.filter (fun c -> c.Status = Open) |> List.length
    let filter, next =
        match s.Panel.Filter with
        | Pending -> "Open", Everything
        | Everything -> "All", Resolved
        | Resolved -> "Resolved", Pending
    let actions, actionsHeight =
        Button.wrap ui (width - Pad * 2.0f)
            [ button "panel/add" Button.Primary "+ Comment" add
              button "panel/filter" Button.Secondary filter (fun () -> s.Send(Adjust(fun p -> { p with Filter = next; TreeFirst = 0 })))
              button "panel/order" Button.Secondary (if s.Panel.ByHeading then "By heading" else "In order") (fun () ->
                  s.Send(Adjust(fun p -> { p with ByHeading = not p.ByHeading; TreeFirst = 0 }))) ]
    Group [ shift Pad 10.0f (label ui 15.0f th.Text ("Comments · " + string open' + " open"))
            shift Pad 36.0f actions ],
    36.0f + actionsHeight + 10.0f

/// The column, `width` by `height`.  `lift` makes the application's message of one of the column; `add` is its way to a new comment on what is selected in the text.
let view (ui: Ui<'m>) (lift: PanelMsg -> 'm) (caches: PanelCaches) (review: Review) (panel: Panel) (add: unit -> unit) (width: float32) (height: float32) : Scene =
    let th = ui.Theme
    let s = { Ui = ui; Send = lift >> ui.Send; Review = review; Caches = caches; Panel = panel }
    let head, headHeight = header s width add
    let box, boxHeight =
        match panel.Composer with
        | Some c ->
            let scene, h = composer s width c
            scene, h + 12.0f
        | None -> Empty, 0.0f
    let top = headHeight + boxHeight
    let room = max 0.0f (height - top)
    let looked = review.TryComment panel.Selected |> Option.filter (fun _ -> panel.Composer.IsNone)
    let treeHeight = if looked.IsSome then Scalar.floor (room * 0.45f) else room
    Semantic(Semantics.create "comments" Role.Region "Comments",
             Group [ rectangle { bounds 0.0f 0.0f width height; fill th.Surface }
                     head
                     shift 0.0f headHeight box
                     shift 0.0f top (Clip(Rect.create 0.0f 0.0f width treeHeight, tree s width treeHeight))
                     match looked with
                     | Some c -> shift 0.0f (top + treeHeight) (card s width (room - treeHeight) c)
                     | None -> Empty ])
