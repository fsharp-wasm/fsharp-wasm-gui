/// The .NET run of the suites: TAP on standard output, exit code = number of failures.  (The WasmGC run is tests/FSharp.Gui.WasmTests.)
module FSharp.Gui.Tests.Program

[<EntryPoint>]
let main _ = if Wasmecto.Runner.runAll (fun line -> printfn "%s" line) (WidgetTests.suites @ PlanningTests.suites @ AccountTests.suites @ KeyboardTests.suites @ ScreenTests.suites) = 0 then 0 else 1
