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
                yield "() = task { let t = start () in let _ = t in do! t }"
                yield "() = task { let t = start () in let alias = t in do! t }"
                yield "() = task { let t = start () in let alias = t in do! alias }"
                yield "() = task { let t = §start () in let alias = t in ignore alias }"
                yield "() = task { let! a, §b = Task.FromResult(1, start ()) in return a }"
            ]
