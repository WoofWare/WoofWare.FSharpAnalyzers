namespace WoofWare.FSharpAnalyzers.Test

open NUnit.Framework
open WoofWare.FSharpAnalyzers

module UncheckedSemaphoreWaitCases =

    [<Test>]
    let ``check UncheckedSemaphoreWait diagnostic counts and locations`` () =
        Cases.check
            UncheckedSemaphoreWaitAnalyzer.cliAnalyzer
            """type Foo = Foo of int
let gate = new SemaphoreSlim(1)"""
            [
                for timeout in [ "0" ; "Timeout.Infinite" ] do
                    for call in [ $"gate.Wait {timeout}" ; $"{timeout} |> gate.Wait" ] do
                        let mark = if timeout = "0" then "§" else ""
                        yield $"() = ({mark}{call}) |> ignore"
                        yield $"() = ignore ({mark}{call})"
                        yield $"() = let x = {mark}{call} in ignore x"
                        yield $"() = let x = {call} in ignore x; x"
                        yield $"() = ({call}) |> fun x -> not x"
                        yield $"() = ({mark}{call}) |> fun _ -> ()"
                yield "() = task { let! acquired = §gate.WaitAsync 0 in acquired |> ignore }"
                yield "() = task { let! _ = §0 |> gate.WaitAsync in return () }"
                yield
                    "() = task { let! ok = gate.WaitAsync 10 in do! ((if not ok then failwith \"timeout\") |> fun () -> Task.FromResult ()) }"
                yield "() = task { do! (§gate.Wait 0 |> fun _ -> Task.FromResult ()) }"
                yield "() = task { let! x = gate.WaitAsync 0 in ignore x; return x }"
                yield "() = task { let! x = gate.WaitAsync 0 in return x }"
                yield "() = task { let! _ = Timeout.Infinite |> gate.WaitAsync in return () }"
                yield! Cases.parallelBindings "gate.WaitAsync 0"
                for discard in
                    [
                        "ignore x"
                        "let _ = x in ()"
                        "x |> fun _ -> ()"
                        "x |> fun y -> ignore y"
                        "(fun _ -> ()) x"
                    ] do
                    yield $"() = let x = §gate.Wait 0 in {discard}"
                    yield $"() = let x = gate.Wait 0 in ({discard}); not x"
                    yield $"() = task {{ let! x = §gate.WaitAsync 0 in {discard} }}"
                    yield $"() = task {{\n    let! x = gate.WaitAsync 0\n    do ({discard})\n    return x\n  }}"
                yield "() = §gate.Wait 0 |> fun _ -> ignore (gate.Release())"
                yield
                    "() = task {\n    let! _ = §gate.WaitAsync 0\n    and! (x,y) = Task.FromResult(3,4)\n    return x,y\n  }"
                yield! Cases.aliases "()" "gate.Wait 0"
                yield "() = let _, ok = §gate.Wait 0, gate.Wait 1 in ok"
                yield "() = let ok, _ = gate.Wait 0, §gate.Wait 1 in ok"
                yield "() = let _ = (printfn \"waiting\"; §gate.Wait 10) in ()"
                yield
                    "() = task {\n    let! _ = §gate.WaitAsync 0\n    and! Foo i = Task.FromResult (Foo 1)\n    return i\n  }"
                yield "() = let mutable _x = §gate.Wait 0 in ()"
                yield "() = let mutable x = gate.Wait 0 in ignore x; x <- false; x"
                yield "() = let mutable x = gate.Wait 0 in let alias = x in ignore alias; not x"
                yield "() = let mutable x = gate.Wait 0 in not x"
                yield "() = let mutable x = gate.Wait 0 in let y = x in not y"
                yield "() = <@ %(§gate.Wait 0 |> ignore; <@ () @>) @>"
                yield "() = <@ <@ %(gate.Wait 0 |> ignore; <@ () @>) @> @>"
                for timeout in [ "0" ; "Timeout.Infinite" ; "Timeout.InfiniteTimeSpan" ] do
                    let mark = if timeout = "0" then "§" else ""
                    let args = $"({timeout}, CancellationToken.None)"
                    yield $"() = {mark}{args} |> gate.Wait |> ignore"
                    yield $"() = ignore ({mark}{args} |> gate.Wait)"
                    yield $"() = task {{ let! _ = {mark}{args} |> gate.WaitAsync in return () }}"

                    for before in [ "ignore 1; " ; "let x = 2 in ignore x; " ] do
                        yield $"() = task {{ let! _ = ({before}{mark}gate.WaitAsync {args}) in return () }}"
                        yield $"() = task {{ let! acquired = ({before}gate.WaitAsync {args}) in return acquired }}"
                yield! Cases.applications "gate.Wait 0"
            ]

    [<Test>]
    let ``a completed task preserves the identity of the acquisition result`` () =
        Cases.check
            UncheckedSemaphoreWaitAnalyzer.cliAnalyzer
            "let gate = new SemaphoreSlim(1)\nlet a,b = gate.Wait 0, gate.Wait 0"
            [
                for builder, wrap in [ "task", "Task.FromResult" ; "async", "async.Return" ] do
                    yield $"() = {builder} {{ let ok = §gate.Wait 0 in let! _ = {wrap} ok in return () }}"
                    yield $"() = {builder} {{ let ok = gate.Wait 0 in let! _ = {wrap} ok in return ok }}"
                    yield $"() = {builder} {{ let ok = gate.Wait 0 in let! result = {wrap} ok in return result }}"
            ]

    [<Test>]
    let ``separate initialisation from the stored result`` () =
        Cases.check
            UncheckedSemaphoreWaitAnalyzer.cliAnalyzer
            """let gate = new SemaphoreSlim(1)
let stored = let x = gate.Wait 0 in x
let ignored = §gate.Wait 0 |> ignore
let counted = §gate.Wait 1 |> fun _ -> 42
let nested = let x = §gate.Wait 2 in 42"""
            [
                "() = task { let! _ = Task.FromResult(§gate.Wait 0) in return () }"
                "() = task { let! x = Task.FromResult(gate.Wait 0) in return x }"
            ]
