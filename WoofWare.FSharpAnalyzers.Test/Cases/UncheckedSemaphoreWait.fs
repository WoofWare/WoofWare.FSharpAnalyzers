namespace WoofWare.FSharpAnalyzers.Test

open NUnit.Framework
open WoofWare.FSharpAnalyzers

module UncheckedSemaphoreWaitCases =

    [<Test>]
    let ``check UncheckedSemaphoreWait diagnostic counts and locations`` () =
        Cases.check
            UncheckedSemaphoreWaitAnalyzer.cliAnalyzer
            """let gate = new SemaphoreSlim(1)"""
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
            ]
