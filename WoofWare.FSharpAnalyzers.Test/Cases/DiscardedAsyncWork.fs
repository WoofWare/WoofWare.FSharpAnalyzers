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
                yield! Cases.aliases "()" "start ()"
                yield! Cases.aliases "(p:Task)" "p"
                yield! Cases.parameters "Task"
                yield! Cases.parameters "ValueTask<int>"
                yield "(t:Task) = task { let _ = t in do! t }"
                yield "(t:Task<int>) = let alias = t :> Task in ignore alias; t.Result"
                yield "(t:Task) = let a, b = t, t in ignore a; b"
                yield "(t:Task) = let a, b = §start (), t in ignore a; b"
                yield "() = (fun (x:Task) -> ignore x) (§start ())"
                yield "() = let mutable t = start () in t"
                yield "(t:Task) = let mutable x = t in x"
                yield "(a:Task) (b:Task) = task { let! winner = Task.WhenAny(a,b) in ignore winner }"
                yield
                    "(a:Task) (b:Task) = task { let! winner = Task.WhenAny(a,b) in let alias = winner in ignore alias }"
                yield "(p:Task*int) = let a, _ = p in let b, _ = p in ignore a; b"
                yield "(p:Task*int) = let a, _ = p in ignore a; p"
            ]
