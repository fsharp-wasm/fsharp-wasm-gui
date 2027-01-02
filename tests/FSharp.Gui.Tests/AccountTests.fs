/// The form of an account as a value: keys, typed text and the field of the application's own.
module FSharp.Gui.Tests.AccountTests

open Wasmecto
open FSharp.Gui
open FSharp.Wasm.Accounts
open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene

let private field key options value : FormField = { Key = key; Label = key; Secret = key = "password"; Options = options; Value = value }
let private form () =
    AccountForm.start Purpose.NewAccount [ field "name" [] ""; field "role" [ "Head"; "Teacher"; "Bursar" ] "Teacher"; field "password" [] "" ]
let private key name f = AccountForm.key false name f |> Option.defaultValue f

let suites : Test list =
    [ testList "account form" [
        testCase "keys move around the fields, and typing fills the one with the focus" <| fun () ->
            let typed = form () |> AccountForm.typed "Ada" |> key "Tab" |> key "Tab" |> AccountForm.typed "secret"
            Expect.equal (AccountForm.value "name" typed, AccountForm.value "password" typed, AccountForm.value "other" typed) ("Ada", "secret", "") "filled"
            Expect.equal ((key "Tab" typed).Focus, (AccountForm.key true "Tab" (form ()) |> Option.map (fun f -> f.Focus))) (0, Some 2) "around the ends"
            Expect.equal (AccountForm.value "password" (key "Backspace" typed)) "secre" "a key of the line"

        testCase "a choice is turned by the arrows and the space bar, not typed over" <| fun () ->
            let choice = form () |> key "Down"
            Expect.equal (AccountForm.value "role" (key "Right" choice), AccountForm.value "role" (key "Left" choice)) ("Bursar", "Head") "both ways"
            Expect.equal (AccountForm.value "role" (choice |> AccountForm.typed " " |> AccountForm.typed " ")) "Head" "around"
            Expect.equal (AccountForm.value "role" (AccountForm.typed "x" choice)) "Teacher" "not typed"
            Expect.isTrue (AccountForm.key false "Home" choice |> Option.isNone) "means nothing on a choice"

        testCase "an answer that is waited for takes no text, and a refusal says why" <| fun () ->
            let busy = form () |> AccountForm.waiting
            Expect.equal (AccountForm.value "name" (AccountForm.typed "x" busy)) "" "nothing"
            let refused = AccountForm.refused "That login is taken." busy
            Expect.equal (refused.Busy, refused.Error, (AccountForm.typed "x" refused).Error) (false, "That login is taken.", "") "said until the next letter"

        testCase "a field of the application stands before the one it names" <| fun () ->
            let staff = { Key = "staff"; Label = "Member of staff"; Text = (form ()).Inputs.Head.Text; Secret = false; Options = [ "(none)" ] }
            let keys f = [ for i in f.Inputs -> i.Key ]
            Expect.equal (keys (AccountForm.insert "password" staff (form ()))) [ "name"; "role"; "staff"; "password" ] "before"
            Expect.equal (keys (AccountForm.insert "none" staff (form ()))) [ "name"; "role"; "password"; "staff" ] "at the end"

        testCase "a password is shown when the person asks, and hidden again" <| fun () ->
            let state = ref (form ())
            let ui = { Theme = Theme.dark; Text = TextEngine.approximate; State = UiState.empty; Time = 0.0f; Lift = id; Send = ignore<UiMsg> }
            let button () =
                AccountViews.form ui (Vec2.create 390.0f 844.0f) { Title = "Sign in"; About = []; Action = "Sign in" } state.Value (fun f -> state.Value <- f) ignore None
                |> SemanticTree.walk
                |> Array.find (fun s -> s.Id = "dialog-password/reveal")
            Expect.equal ((button ()).Name, state.Value.Revealed) ("Show", false) "hidden at first"
            (button ()).Act SemanticAction.Activate
            Expect.equal ((button ()).Name, state.Value.Revealed, state.Value.Focus) ("Hide", true, 2) "shown, with the caret in that field"
            (button ()).Act SemanticAction.Activate
            Expect.isFalse state.Value.Revealed "hidden again"
    
        testCase "what a dialog says is said whole, and the fields stand below it" <| fun () ->
            let ui = { Theme = Theme.dark; Text = TextEngine.approximate; State = UiState.empty; Time = 0.0f; Lift = id; Send = ignore<UiMsg> }
            let about = "Invented people; accounts: director, teacher, bursar, and all of them get the password you choose here."
            let scene about =
                AccountViews.form ui (Vec2.create 390.0f 844.0f) { Title = "Try it"; About = [ about ]; Action = "Open" } (form ()) ignore ignore None
            let said = FSharp.Gui.Tests.WidgetTests.drawnTexts (scene about) |> List.filter (fun s -> about.Contains s && s.Contains " ")
            Expect.equal (String.concat " " said) about "in as many lines as it needs"
            let top (s: Scene) =
                (SemanticTree.collect (Resolve.resolve TextEngine.approximate 10000.0f s) |> Array.find (fun n -> n.Info.Id = "dialog-name")).Bounds.Y
            Expect.isTrue (top (scene about) > top (scene "Short.")) "and the fields stand below all of it"
        testCase "the buttons of a dialog stand inside it, with room below them, on a phone too" <| fun () ->
            let ui = { Theme = Theme.touch (Theme.roomy Theme.dark); Text = TextEngine.approximate; State = UiState.empty; Time = 0.0f; Lift = id; Send = ignore<UiMsg> }
            let window = Vec2.create 390.0f 844.0f
            let scene = AccountViews.form ui window { Title = "Try it"; About = []; Action = "Open" } (form ()) ignore ignore None
            let nodes = SemanticTree.collect (Resolve.resolve TextEngine.approximate 10000.0f scene)
            let dialog = (nodes |> Array.find (fun n -> n.Info.Id = "dialog")).Bounds
            let below = nodes |> Array.filter (fun n -> n.Info.Role = Role.Button) |> Array.map (fun n -> dialog.Y + dialog.H - (n.Bounds.Y + n.Bounds.H)) |> Array.min
            Expect.isTrue (below >= 12.0f) (sprintf "%g px below the lowest" below)
        testCase "on a phone the buttons of a person stand below the name, and the heights say so" <| fun () ->
            let ui = { Theme = Theme.touch Theme.dark; Text = TextEngine.approximate; State = UiState.empty; Time = 0.0f; Lift = id; Send = ignore<UiMsg> }
            let account login : Account<string> = { Login = login; Name = "Chileshe " + login; Role = "Teacher"; Link = ""; Disabled = false; Temporary = false; Version = 0; Verifier = ""; Keyring = "" }
            let list : AccountPeople<string> =
                { Accounts = [ account "ada"; account "ben" ]; Me = "ada"; RoleTitle = id; Pending = []; ChangeOwn = ignore; Reset = ignore; SetDisabled = fun _ _ -> () }
            let buttonsAt (width: float32) =
                Resolve.resolve TextEngine.approximate 10000.0f (AccountViews.people ui Panel.card width list)
                |> SemanticTree.collect
                |> Array.filter (fun n -> n.Info.Role = Role.Button)
                |> Array.map (fun n -> n.Bounds)
            let wide, phone = buttonsAt 900.0f, buttonsAt 350.0f
            Expect.equal (wide.[0].Y < 56.0f, phone.[0].Y >= 50.0f) (true, true) "beside, then below"
            Expect.equal (phone |> Array.forall (fun r -> r.X >= 0.0f && r.X + r.W <= 350.0f)) true "inside the card"
            let last = phone.[phone.Length - 1]
            let height = AccountViews.peopleHeightAt ui 350.0f list
            Expect.equal (last.Y + last.H <= height, AccountViews.peopleHeightAt ui 900.0f list = AccountViews.peopleHeight 2) (true, true) "as high as said"
    ] ]
