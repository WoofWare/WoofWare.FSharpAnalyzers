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
                yield "() = save () |> fun r -> ignore r"
                yield "() = save () |> fun r -> Result.isOk r"
                yield "() = save ()"
                yield "() = let x = save () in ignore x"
                yield "() = save () |> ignore"
                yield! Cases.parallelBindingsWith (fun mark -> $"Task.FromResult ({mark}Error 1 : Result<int,int>)")
                yield "() = let r = Error \"oops\" in ignore r; Result.defaultValue 0 r"
                yield "() = let r = §Error \"oops\" in ignore r; ignore r"
                yield "() = (fun _ -> ()) (save ())"
                yield "() = (fun r -> Result.isOk r) (save ())"
                yield! Cases.aliases "()" "Error 1"
                yield! Cases.opaqueAliases "()" "save ()"
                yield "(p:Result<int,int>) = ignore (List.pick id [Some p]); Result.isOk p"
                yield "(p:Result<int,int>) = ignore (Result.map id p); p"
                // The compiler can reduce this match to a construction with the
                // range of the scrutinee. Do not flag an unrelated identifier.
                for case in [ "Ok 1" ; "Error 1" ] do
                    yield $"(x:int) = let _ = match x with | _ -> {case} in ()"
                    yield $"(x:int) =\n    match x with\n    | _ -> {case}\n    |> ignore"
                yield "() = ignore (§Result.Ok 42)"
                yield "() = task { let! _ = Task.FromResult (save ()) in return () }"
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
                yield "() = ignore unused; ignore unused"
                yield "() = ignore (save ()); save ()"
                yield! Cases.applications "Error 1"
            ]

    [<Test>]
    let ``track result identity through module declarations and payloads`` () =
        let declarations =
            """let keep x _ = x
let passthrough x = x
let preserved = (Ok 1 : Result<int,string>)
let indirect = passthrough preserved
let checkIndirect () = ignore indirect; preserved
let first, second = (Ok 1 : Result<int,string>), (Ok 1 : Result<int,string>)
let a,b = first, second
let stored () = ignore a; ignore first
let (third, fourth) = (Ok 1 : Result<int,string>), (Ok 1 : Result<int,string>)
let pair = third, fourth
let usePair () = ignore third; pair
let storedValue = let x = (Error 1 : Result<int,int>) in x
let dropped = (§Error 1 : Result<int,int>) |> fun _ -> 1
let nested = let x = (§Error 1 : Result<int,int>) in 42
let ignored = (§Error 1 : Result<int,int>) |> ignore
let tupled = let x = (Error 1 : Result<int,int>) in (x, x)"""

        Cases.check
            DiscardedResultAnalyzer.cliAnalyzer
            (declarations
             + "\n"
             + Cases.moduleAliases "(Ok 1 : Result<int,string>)"
             + "\nlet generic = Error 42\nlet another = generic\nlet check () = ignore another; Result.isOk generic")
            [
                yield! Cases.payloads "Result<int,string>"
                yield "(r:Result<int,string>) = task { let! _ = Task.FromResult r in return Result.isOk r }"
                yield
                    "(r:Result<int,string>) = task { let! _ = Task.FromResult(r).ConfigureAwait(false) in return Result.isOk r }"
                yield "(r:Result<int,string>) flag = let x = if flag then r else r in ignore x; Result.isOk r"
                yield "(p:Result<int,string>) = let alias = id p in ignore alias; p"
                yield "(p:Result<int,string>) = task { let! _ = Task.FromResult (id p) in return p }"
                yield "(p:Result<int,string>) = let a = passthrough p in ignore a; p"
                yield "(p:Result<int,string>) = task { let! _ = Task.Factory.StartNew(fun () -> p) in return p }"
                yield
                    "(p:Result<int,string>) = task { let! _ = Task.FromResult (if DateTime.Now.Hour > 12 then p else p) in return p }"
                yield "(p:Result<int,int>) = let pair = p,0 in ignore (fst pair); p"
                yield "(p:Result<int,int>) = let pair = 0,p in ignore (snd pair); p"
                yield "(p:Result<int,int>) = let pair = 0,p in ignore (pair |> snd); p"
                yield "(p:Result<int,int>) = let t = p,0 in ignore (passthrough (fst t)); p"
                yield "(p:Result<int,int>) = let t = p,0 in ignore ((fun (x,_) -> x) t); p"
                yield "(p:Result<int,int>) = task { let! _ = p |> Task.FromResult in return p }"
                yield "() = task { let! _ = (Error 1 : Result<int,int>) |> Task.FromResult in return () }"
                yield "() = async { let! _ = async.Return <| (Error 1 : Result<int,int>) in return () }"
                for builder, wrap in [ "task", "Task.FromResult" ; "async", "async.Return" ] do
                    yield
                        $"() = {builder} {{ let r = Error 1 in let! n = (Result.isError r |> ignore) |> fun () -> {wrap} 1 in return n }}"
                yield! Cases.possibleForwards "Result<int,string>"
            ]
