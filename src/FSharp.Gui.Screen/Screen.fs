namespace FSharp.Gui

open FSharp.Math
open FSharp.Wasm.Graph
open FSharp.Wasm.Info
open FSharp.Wasm.Icons
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Graphics.Icons

/// How a screen that is data reaches the program: an event of an element (`"on"`: a press; `"change"`: a toggle, a check, a slider or a text changed, with the new value) is a message of the program.
/// The element names the event, never holds a function: that is what lets it be saved, patched and read by a test (docs/widget-graph.md).
type Bind<'Msg> = string -> string -> Atom -> 'Msg voption

/// The kinds of a screen: a name and how it is drawn.  The application adds its own (`ui.week`, `ui.area`) to `Screen.standard`.
type Kinds<'Msg> = Map<string, Ui<'Msg> -> Bind<'Msg> -> string -> Element -> Scene>
// (the string is the id that the toolkit uses for the element: `Screen.id scope nodeId`)

/// A screen that a person authors, drawn.  The id that the toolkit uses for the focus, the reveal and the screen reader is derived, not stored: the scope of the area that holds the screen, and `n` and the
/// id of the element in its document (`Screen.id`).
module Screen =

    /// The id of an element for the toolkit: its place in the document (`nodeId`) under the scope of the area that holds the screen (`""` for the window).
    let id (scope: string) (nodeId: int) : string = (if scope = "" then "" else scope + "/") + "n" + string nodeId

    /// The colour of a tone (a box's fill, an icon's ink) in a theme.
    let tone (th: Theme) (i: int) : Color =
        match i with
        | 0 -> th.Surface
        | 1 -> th.SurfaceRaised
        | 2 -> th.Accent
        | 3 -> th.Success
        | 4 -> th.Danger
        | 5 -> th.TextMuted
        | _ -> th.Text

    let private variant (e: Element) : Button.Variant =
        match Element.str "variant" e with
        | "Secondary" -> Button.Secondary
        | "Danger" -> Button.Danger
        | "Ghost" -> Button.Ghost
        | _ -> Button.Primary

    let private f32 (name: string) (e: Element) : float32 = float32 (Element.size name 0.0 e)

    /// The letters of an element that has a size of its own.
    let private sized (e: Element) : float32 voption =
        let s = f32 "fontSize" e
        if s > 0.0f then ValueSome s else ValueNone

    let private width (e: Element) : float32 voption =
        let w = f32 "w" e
        if w > 0.0f then ValueSome w else ValueNone

    let private fire (bind: Bind<'m>) (ui: Ui<'m>) (id: string) (event: string) (value: Atom) : unit =
        match bind id event value with
        | ValueSome m -> ui.Send m
        | ValueNone -> ()

    /// The standard kinds: the twelve of the widget editor.
    let standard<'Msg> : Kinds<'Msg> =
        Map.ofList
            [ "ui.button",
              (fun ui bind id e ->
                  Button.view ui id
                      { Button.make (Element.str "text" e) (fun () -> fire bind ui id "on" Nil) with Variant = variant e; Width = width e })
              "ui.label", (fun ui _ _ e -> Label.viewSized ui Label.Body (sized e) (Element.str "text" e))
              "ui.heading", (fun ui _ _ e -> Label.viewSized ui Label.Heading (sized e) (Element.str "text" e))
              "ui.toggle", (fun ui bind id e -> Toggle.view ui id (Element.str "text" e) (Element.flag "on" e) (fun v -> fire bind ui id "change" (Bool v)))
              "ui.check", (fun ui bind id e -> CheckBox.view ui id (Element.str "text" e) (Element.flag "on" e) (fun v -> fire bind ui id "change" (Bool v)))
              "ui.slider",
              (fun ui bind id e ->
                  Slider.view ui id
                      { Min = 0.0f; Max = 1.0f; Value = f32 "value" e; Width = f32 "w" e
                        OnChange = fun v -> fire bind ui id "change" (Num(float v)) })
              "ui.text", (fun ui _ id e -> TextField.view ui id { Value = Element.str "text" e; Placeholder = "Type here"; Width = f32 "w" e })
              "ui.progress", (fun ui _ _ e -> ProgressBar.view ui (f32 "w" e) (f32 "value" e))
              "ui.card", (fun ui _ _ e -> Panel.view ui Panel.card (Label.viewSized ui Label.Heading (sized e) (Element.str "text" e)))
              "ui.divider", (fun ui _ _ e -> Divider.horizontal ui (f32 "w" e))
              "ui.box",
              (fun ui _ _ e ->
                  rectangle { bounds 0.0f 0.0f (f32 "w" e) (f32 "h" e); radius (f32 "radius" e); fill (tone ui.Theme (Element.int "tone" 0 e)); stroke ui.Theme.Border 1.0f })
              "ui.icon",
              (fun ui _ _ e ->
                  let icon = match Lucide.tryFind (Element.str "text" e) with Some i -> i | None -> Lucide.circleHelp
                  IconScene.view (f32 "w" e) (tone ui.Theme (Element.int "tone" 0 e)) icon) ]

    /// A kind that nobody drew: it says so in the screen, where it is seen, and is not silently left out.
    let private unknown (ui: Ui<'m>) (kind: string) : Scene = Label.view ui Label.Body ("? " + kind)

    /// The element as it is built, before it is turned and faded.
    let built (kinds: Kinds<'m>) (ui: Ui<'m>) (bind: Bind<'m>) (id: string) (e: Element) : Scene =
        match Map.tryFind e.Kind kinds with
        | Some draw -> draw ui bind id e
        | None -> unknown ui e.Kind

    /// How big the element is: what it shows, or the width and height it was given.  Never smaller than a pointer can pick.
    let size (kinds: Kinds<'m>) (ui: Ui<'m>) (e: Element) : Vec2 =
        match e.Kind with
        | "ui.box" -> Vec2.create (max 8.0f (f32 "w" e)) (max 8.0f (f32 "h" e))
        | "ui.icon" -> Vec2.create (max 8.0f (f32 "w" e)) (max 8.0f (f32 "w" e))
        | _ ->
            let b = Ui.measure ui (built kinds ui (fun _ _ _ -> ValueNone) "" e)
            Vec2.create (max b.W 24.0f) (max b.H 18.0f)

    /// The element as it is drawn: turned about its middle (`rotation`, degrees) and faded (`opacity`, 1 is opaque).
    let view (kinds: Kinds<'m>) (ui: Ui<'m>) (bind: Bind<'m>) (scope: string) (nodeId: int) (e: Element) : Scene =
        let w = built kinds ui bind (id scope nodeId) e
        let rotation = match Element.prop "rotation" e with Num r -> float32 r | _ -> 0.0f
        let opacity = match Element.prop "opacity" e with Num o -> float32 o | _ -> 1.0f
        let s = size kinds ui e
        let turned = if rotation = 0.0f then w else Scene.rotate rotation (Vec2.create (s.X * 0.5f) (s.Y * 0.5f)) w
        if opacity >= 1.0f then turned else Scene.opacity opacity turned
