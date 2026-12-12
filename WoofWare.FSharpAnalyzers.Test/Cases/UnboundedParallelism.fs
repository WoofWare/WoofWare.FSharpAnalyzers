namespace WoofWare.FSharpAnalyzers.Test

open NUnit.Framework
open WoofWare.FSharpAnalyzers

module UnboundedParallelismCases =

    [<Test>]
    let ``check UnboundedParallelism diagnostic counts and locations`` () =
        Cases.check
            UnboundedParallelismAnalyzer.cliAnalyzer
            """let load () : Async<int> list = []
let jobs = load ()"""
            [
                for ty in [ "list" ; "array" ; "seq" ] do
                    yield $"(xs:Async<int> {ty}) = §xs |> Async.Parallel"
                    yield $"(xs:Async<int> {ty}) = xs |> fun x -> §Async.Parallel x"
                    yield $"(xs:int {ty}) = §xs |> Seq.map (fun i -> Task.Delay i) |> Task.WhenAll"
                    yield $"(xs:Async<int> {ty}) = Async.Parallel(xs, maxDegreeOfParallelism=2)"
                yield "() = §Async.Parallel jobs"
                yield "() = Async.Parallel (load ())"
            ]
