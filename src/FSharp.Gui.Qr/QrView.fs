/// A QR code as a picture: dark on white whatever the theme is, with the quiet zone a camera needs, its modules on whole pixels so that no seam shows between them.
module FSharp.Gui.QrView

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Wasm.Qr

/// Light modules around the code.
[<Literal>]
let private quiet = 4

/// The code in a square of at most `side` (a module is never less than a pixel); `name` is what a screen reader says it is.
let view (id: string) (name: string) (side: float32) (code: Code) : Scene =
    let across = code.Size + 2 * quiet
    let cell = max 1.0f (floor (side / float32 across))
    let outer = cell * float32 across
    // the dark modules of a row as runs: one rectangle each
    let runs =
        [ for y in 0 .. code.Size - 1 do
              let mutable start = -1
              for x in 0 .. code.Size do
                  let dark = x < code.Size && code.Dark(x, y)
                  if dark && start < 0 then start <- x
                  elif not dark && start >= 0 then
                      yield rectangle { bounds (float32 (start + quiet) * cell) (float32 (y + quiet) * cell) (float32 (x - start) * cell) cell; fill Color.Black }
                      start <- -1 ]
    Semantic(Semantics.create id Role.Image name, Group(rectangle { bounds 0.0f 0.0f outer outer; fill Color.White } :: runs))
