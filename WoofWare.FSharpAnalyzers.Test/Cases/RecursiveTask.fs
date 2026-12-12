namespace WoofWare.FSharpAnalyzers.Test

open NUnit.Framework
open WoofWare.FSharpAnalyzers

module RecursiveTaskCases =

    [<Test>]
    let ``check RecursiveTask diagnostic counts and locations`` () =
        Cases.check
            RecursiveTaskAnalyzer.cliAnalyzer
            """"""
            [
                for i, (ty, call) in
                    List.indexed
                        [
                            for ty in [ "Task" ; "Task<unit>" ] do
                                for call in [ "loop (n-1)" ; "(n-1) |> loop" ; "loop <| (n-1)" ] do
                                    yield ty, call
                        ] do
                    let name = $"spin{i}"
                    let invocation = call.Replace ("loop", name)
                    yield $"() = ()\nlet rec {name} n : {ty} = task {{ if n > 0 then return! §{invocation} }}"
                yield "() = task { return! Task.CompletedTask }"
                yield
                    "() = ()\nlet rec make () : Task<unit -> Task> = task { return fun () -> task { return! make () } :> Task }"
                yield "() = ()\nlet rec run n : Task<unit> = task { if n>0 then return! (§run (n-1) :> Task) }"
            ]
