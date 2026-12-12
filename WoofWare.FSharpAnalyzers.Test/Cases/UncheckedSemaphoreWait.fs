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
            ]
