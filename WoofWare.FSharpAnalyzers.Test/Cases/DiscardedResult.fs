namespace WoofWare.FSharpAnalyzers.Test

open NUnit.Framework
open WoofWare.FSharpAnalyzers

module DiscardedResultCases =

    [<Test>]
    let ``check DiscardedResult diagnostic counts and locations`` () =
        Cases.check
            DiscardedResultAnalyzer.cliAnalyzer
            """let _ = §Error "failed"
let _ = §Ok 42
let save () : Result<int,string> = Ok 1"""
            [
                yield "() = §save () |> fun r -> ignore r"
                yield "() = save () |> fun r -> Result.isOk r"
                yield "() = save ()"
                yield "() = let x = §save () in ignore x"
                yield "() = §save () |> ignore"
                yield! Cases.parallelBindings "Task.FromResult (save ())"
                yield "() = let r = Error \"oops\" in ignore r; Result.defaultValue 0 r"
                yield "() = let r = §Error \"oops\" in ignore r; ignore r"
                yield "() = (fun _ -> ()) (§save ())"
                yield "() = (fun r -> Result.isOk r) (save ())"
            ]
