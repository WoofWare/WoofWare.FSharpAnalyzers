namespace WoofWare.FSharpAnalyzers.Test

open NUnit.Framework
open WoofWare.FSharpAnalyzers

module UncheckedWhenAnyCases =

    [<Test>]
    let ``check UncheckedWhenAny diagnostic counts and locations`` () =
        Cases.check
            UncheckedWhenAnyAnalyzer.cliAnalyzer
            """let a, b = Task.FromResult 1, Task.FromResult 2"""
            [
                for input in [ "[a;b]" ; "[|a;b|]" ; "(a,b)" ] do
                    for call in [ $"{input} |> Task.WhenAny" ] do
                        yield $"() = task {{ let! _ = §{call} in return () }}"
                        yield $"() = task {{ let! x = {call} in return! x }}"
                yield! Cases.parallelBindings "Task.WhenAny(a,b)"
            ]
