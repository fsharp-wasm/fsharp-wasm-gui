/// The WasmGC run of the suites.  A compiled module exports the functions of its last file, so this file exports `wasmecto_run`;
/// the module's initialiser has registered the suites by the time the host calls it.
module FSharp.Gui.Tests.WasmTestsMain

open Wasmecto.Runner

do register (FSharp.Gui.Tests.WidgetTests.suites @ FSharp.Gui.Tests.PlanningTests.suites @ FSharp.Gui.Tests.AccountTests.suites @ FSharp.Gui.Tests.KeyboardTests.suites @ FSharp.Gui.Tests.ScreenTests.suites)

let wasmecto_run () : int = runRegistered ()
