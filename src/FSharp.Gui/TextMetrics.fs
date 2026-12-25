namespace FSharp.Gui

open System.Collections.Generic
open FSharp.Graphics.Core

/// Where the UTF-16 units of a string are in a face and size: the x of every unit and of the end, kept, because an editor and a page ask for the same strings in every frame.
type TextMetrics(text: ITextEngine) =
    let faces = Dictionary<FontId * float32, Dictionary<string, float32[]>>()
    let mutable count = 0

    /// How many strings are kept.
    member _.Count = count
    member _.Clear() =
        faces.Clear()
        count <- 0

    member _.Offsets(s: string, face: FontId, px: float32) : float32[] =
        let cache =
            match faces.TryGetValue((face, px)) with
            | true, c -> c
            | _ ->
                let c = Dictionary<string, float32[]>()
                faces.[(face, px)] <- c
                c
        match cache.TryGetValue s with
        | true, x -> x
        | _ ->
            let style = { TextStyle.defaultStyle face with SizePx = px; Wrap = false }
            let l = text.Layout(s, style, 0.0f)
            let x : float32[] = Array.zeroCreate (s.Length + 1)
            // a shaper may join units into one glyph: the width is then shared among them
            if l.Glyphs.Length = s.Length && s.Length > 0 then
                for i in 0 .. s.Length - 1 do x.[i] <- l.Glyphs.[i].X
                let g = l.Glyphs.[s.Length - 1]
                x.[s.Length] <- g.X + g.AdvanceX
            else
                for i in 1 .. s.Length do x.[i] <- l.Width * float32 i / float32 s.Length
            cache.[s] <- x
            count <- count + 1
            x
