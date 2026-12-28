namespace FSharp.Gui

open FSharp.Wasm.Accounts
open FSharp.Wasm.Edit

/// A field of an account form as it is being filled; with `Options` it is a choice among them.
type AccountInput =
    { Key: string
      Label: string
      Text: TextBuf
      Secret: bool
      Options: string list }

/// The form of a purpose (`Session.fields` says what it asks for), and how far the person is with it.
type AccountForm =
    { Purpose: Purpose
      Inputs: AccountInput list
      Focus: int
      Error: string
      /// the passwords stand in the clear: the person asked to see what they type
      Revealed: bool
      /// the answer is being waited for
      Busy: bool }

/// The form as a value: what keys and typed text do to it.  Enter, Escape and what submitting means are the application's.
module AccountForm =
    let start (purpose: Purpose) (fields: FormField list) : AccountForm =
        { Purpose = purpose
          Inputs = [ for f in fields -> { Key = f.Key; Label = f.Label; Text = TextBuf.create f.Value; Secret = f.Secret; Options = f.Options } ]
          Focus = 0
          Error = ""
          Revealed = false
          Busy = false }

    /// A field of the application's own, before the one called `before` (at the end when there is none).
    let insert (before: string) (extra: AccountInput) (form: AccountForm) : AccountForm =
        let at = form.Inputs |> List.tryFindIndex (fun i -> i.Key = before) |> Option.defaultValue form.Inputs.Length
        { form with Inputs = List.insertAt at extra form.Inputs }

    /// What stands in a field; "" when the form has none of this name.
    let value (key: string) (form: AccountForm) : string =
        match form.Inputs |> List.tryFind (fun i -> i.Key = key) with
        | Some i -> i.Text.Text
        | None -> ""

    let waiting (form: AccountForm) : AccountForm = { form with Busy = true; Error = "" }
    let refused (why: string) (form: AccountForm) : AccountForm = { form with Busy = false; Error = why }

    let private focused (change: AccountInput -> AccountInput) (form: AccountForm) : AccountForm =
        { form with Inputs = form.Inputs |> List.mapi (fun i x -> if i = form.Focus then change x else x); Error = "" }

    /// The choice `by` places on from the one that stands, around the ends.
    let turned (by: int) (x: AccountInput) : AccountInput =
        let n = x.Options.Length
        let at = x.Options |> List.tryFindIndex ((=) x.Text.Text) |> Option.defaultValue 0
        if n = 0 then x else { x with Text = TextBuf.create (List.item ((at + by + n) % n) x.Options) }

    /// A key that moves within the form or edits the field that has the focus; `None` when it means nothing here.
    let key (shift: bool) (name: string) (form: AccountForm) : AccountForm option =
        let n = form.Inputs.Length
        let move (by: int) = Some { form with Focus = (form.Focus + by + n) % n }
        if n = 0 then None
        else
            match name with
            | "Tab" -> move (if shift then -1 else 1)
            | "Down" -> move 1
            | "Up" -> move -1
            | _ ->
                let x = List.item form.Focus form.Inputs
                if x.Options.IsEmpty then TextBuf.key shift name x.Text |> Option.map (fun b -> focused (fun x -> { x with Text = b }) form)
                else
                    match name with
                    | "Left" -> Some(focused (turned -1) form)
                    | "Right" -> Some(focused (turned 1) form)
                    | _ -> None

    /// Typed text; in a choice the space bar takes the next one.  Nothing while the answer is being waited for.
    let typed (text: string) (form: AccountForm) : AccountForm =
        if form.Busy || form.Inputs.IsEmpty then form
        else
            form |> focused (fun x ->
                if x.Options.IsEmpty then { x with Text = TextBuf.typed text x.Text }
                elif text = " " then turned 1 x
                else x)
