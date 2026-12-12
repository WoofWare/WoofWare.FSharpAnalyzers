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
let check () : Result<int,int> = Ok 1
let (Ok value | Error value) = check ()
let save () : Result<int,string> = Ok 1
let shared = save ()
let other = save ()
let unused = save ()"""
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
                yield! Cases.aliases "()" "save ()"
                yield! Cases.aliases "(p:Result<int,string>)" "p"
                yield! Cases.parameters "Result<int,string>"
                yield "(r:Result<int,string>) = ignore r; Result.isOk r"
                for value in [ "Error 1" ; "Ok 1" ] do
                    yield $"() = let r = {value} in let s = r in ignore s; Result.isOk r"
                    yield $"() = let r = {value} in let s = r in ignore r; Result.isOk s"
                    yield $"() = let r = §{value} in let s = r in ignore r; ignore s"
                yield "(p:Result<int,string>) = let mutable r = p in Result.isOk r"
                yield "() = let mutable r = save () in Result.isOk r"
                yield "() = ignore shared; Result.isOk shared"
                yield "() = let alias = other in ignore alias; Result.isOk other"
                yield "() = ignore §unused; ignore unused"
                yield "() = ignore (§save ()); save ()"
                yield! Cases.applications "save ()"
            ]
