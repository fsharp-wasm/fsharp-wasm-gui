namespace FSharp.Gui

open FSharp.Graphics.Scene

/// The last answer of a function, for as long as it is asked the same: what a view derives from the model is made once per change, not once per frame.
[<Sealed>]
type Latest<'K, 'V when 'K: equality>(f: 'K -> 'V) =
    let mutable last : ('K * 'V) voption = ValueNone

    member _.Get(key: 'K) : 'V =
        match last with
        | ValueSome(k, v) when k = key -> v
        | _ ->
            let v = f key
            last <- ValueSome(key, v)
            v

/// Single-slot memo for building a sub-scene: while `key` is unchanged the *same* `Scene`
/// object is returned, which saves rebuilding (layout measuring, SDF construction) the subtree.
/// Keys must be plain data - closures in widget props make poor keys, so key on the model slice.
[<Sealed; AllowNullLiteral>]
type Memo<'K when 'K : equality>() =
    let mutable has = false
    let mutable lastKey = Unchecked.defaultof<'K>
    let mutable lastScene = Scene.Empty
    member _.Get(key: 'K, build: unit -> Scene) : Scene =
        if has && lastKey = key then lastScene
        else
            lastScene <- build ()
            lastKey <- key
            has <- true
            lastScene
