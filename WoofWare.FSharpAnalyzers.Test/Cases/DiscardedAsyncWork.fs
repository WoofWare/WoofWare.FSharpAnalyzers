namespace WoofWare.FSharpAnalyzers.Test

open NUnit.Framework
open WoofWare.FSharpAnalyzers

module DiscardedAsyncWorkCases =

    [<Test>]
    let ``check DiscardedAsyncWork diagnostic counts and locations`` () =
        Cases.check
            DiscardedAsyncWorkAnalyzer.cliAnalyzer
            """let start () = Task.Delay 1"""
            [
                yield "() = let _ = §ValueTask (start ()) in ()"
                yield "() = let _ = §new Task (fun () -> ()) in ()"
                yield "() = §start () |> fun t -> ignore t"
                yield "() = start () |> fun t -> t.Status"
                yield "() = start ()"
                yield! Cases.parallelBindings "Task.FromResult (start ())"
            ]
