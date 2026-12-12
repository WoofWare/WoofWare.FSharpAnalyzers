namespace WoofWare.FSharpAnalyzers.Test

open NUnit.Framework
open WoofWare.FSharpAnalyzers

module DiscardedAsyncWorkCases =

    [<Test>]
    let ``check DiscardedAsyncWork diagnostic counts and locations`` () =
        Cases.check
            DiscardedAsyncWorkAnalyzer.cliAnalyzer
            """let start () = Task.Delay 1
let shared = start ()
let other = start ()
let unused = start ()"""
            [
                yield "() = let _ = ValueTask (start ()) in ()"
                yield "() = let _ = new Task (fun () -> ()) in ()"
                yield "() = start () |> fun t -> ignore t"
                yield "() = start () |> fun t -> t.Status"
                yield "() = start ()"
                yield! Cases.parallelBindingsWith (fun mark -> $"Task.FromResult ({mark}Task.Delay 1)")
                yield "() = task { let t = start () in let _ = t in do! t }"
                yield "() = task { let t = start () in let alias = t in do! t }"
                yield "() = task { let t = start () in let alias = t in do! alias }"
                yield "() = task { let t = start () in let alias = t in ignore alias }"
                yield "() = task { let! a, b = Task.FromResult(1, §Task.Delay 1) in return a }"
                yield! Cases.aliases "()" "Task.Delay 1"
                yield! Cases.opaqueAliases "()" "start ()"
                yield "(p:Task<int>) = let up (t:Task<int>) = t :> Task in ignore (up p); p"
                yield "(p:Task) = ignore (ValueTask p); p"
                yield "(p:Task) = ignore (Task.FromResult p); p"
                yield "() = ignore Task.CompletedTask"
                yield "() = ignore (Task.FromResult 42)"
                yield "() = ignore (ValueTask<int> 1)"
                yield "() = ignore (§Task.Run(fun () -> 1))"
                yield "() = ignore (new Task<int>(fun () -> 1))"
                for builder in [ "async" ; "task" ; "backgroundTask" ] do
                    let work = $"{builder} {{ return 1 }}"
                    yield $"() = §{work} |> ignore"
                    yield $"() = let x = {work} in ignore x; x"
                    yield $"() = task {{ let! _ = Task.FromResult (§{work}) in return () }}"
                yield! Cases.parameters "Task"
                yield! Cases.parameters "ValueTask<int>"
                yield "(t:Task) = task { let _ = t in do! t }"
                yield "(t:Task<int>) = let alias = t :> Task in ignore alias; t.Result"
                yield "(t:Task) = let a, b = t, t in ignore a; b"
                yield "(t:Task) = let a, b = start (), t in ignore a; b"
                yield "() = (fun (x:Task) -> ignore x) (start ())"
                yield "() = let mutable t = start () in t"
                yield "(t:Task) = let mutable x = t in x"
                yield "(a:Task) (b:Task) = task { let! winner = Task.WhenAny(a,b) in ignore winner }"
                yield
                    "(a:Task) (b:Task) = task { let! winner = Task.WhenAny(a,b) in let alias = winner in ignore alias }"
                yield "(p:Task*int) = let a, _ = p in let b, _ = p in ignore a; b"
                yield "(p:Task*int) = let a, _ = p in ignore a; p"
                yield "() = task { let _ = shared in do! shared }"
                yield "() = let alias = other in ignore alias; other"
                yield "() = ignore unused; ignore unused"
                yield "() = ignore (start ()); start ()"
                yield! Cases.applications "Task.Delay 1"
            ]

    [<Test>]
    let ``track task identity through module declarations and payloads`` () =
        let declarations =
            """let keep x _ = x
let passthrough x = x
let preserved = Task.Delay 1
let indirect = passthrough preserved
let checkIndirect () = ignore indirect; preserved
let first, second = Task.Delay 1, Task.Delay 1
let a,b = first, second
let stored () = ignore a; ignore first
let (third, fourth) = Task.Delay 1, Task.Delay 1
let pair = third, fourth
let usePair () = ignore third; pair
let storedValue = let x = Task.Delay 1 in x
let dropped = §Task.Delay 1 |> fun _ -> 1
let nested = let x = §Task.Delay 1 in 42
let ignored = §Task.Delay 1 |> ignore
let tupled = let x = Task.Delay 1 in (x, x)"""

        Cases.check
            DiscardedAsyncWorkAnalyzer.cliAnalyzer
            (declarations + "\n" + Cases.moduleAliases "Task.Delay 1")
            [
                yield! Cases.payloads "Task"
                yield "(t:Task) = task { let! _ = Task.FromResult t in do! t }"
                yield "(t:Task) = task { let work = Task.FromResult t in let! _ = work in do! t }"
                for race in [ "race" ; "race.ConfigureAwait(false)" ; "Async.AwaitTask race" ] do
                    yield
                        $"(a:Task) (b:Task) = task {{ let race = Task.WhenAny(a,b) in let! _ = {race} in do! Task.WhenAll(a,b) }}"
                yield
                    "(a:Task) (b:Task) = task { let! _ = Task.WhenAny(a,b).ConfigureAwait(false) in do! Task.WhenAll(a,b) }"
                yield "(t:Task) = task { let! _ = Task.FromResult(t).ConfigureAwait(false) in do! t }"
                yield "(t:Task) flag = let x = if flag then t else t in ignore x; t"
                yield "(p:Task) = let alias = id p in ignore alias; p"
                yield "(p:Task) = task { let! _ = Task.FromResult (id p) in return p }"
                yield "(p:Task) = let a = passthrough p in ignore a; p"
                yield "(p:Task) = task { let! _ = Task.Factory.StartNew(fun () -> p) in return p }"
                yield
                    "(p:Task) = task { let! _ = Task.FromResult (if DateTime.Now.Hour > 12 then p else p) in return p }"
                yield "(p:Task) = let pair = p,0 in ignore (fst pair); p"
                yield "(p:Task) = let pair = 0,p in ignore (snd pair); p"
                yield "(p:Task) = let pair = 0,p in ignore (pair |> snd); p"
                yield "(p:Task) = let t = p,0 in ignore (passthrough (fst t)); p"
                yield "(p:Task) = let t = p,0 in ignore ((fun (x,_) -> x) t); p"
                yield "(p:Task) = task { let! _ = p |> Task.FromResult in return p }"
                yield "() = task { let! _ = Task.Delay 1 |> Task.FromResult in return () }"
                yield "() = async { let! _ = async.Return <| Task.Delay 1 in return () }"
                yield
                    "() = async { let a = async { return () } in let! n = Async.Start a |> fun () -> async.Return 1 in return n }"
                yield
                    "() = task { let a = Task.Delay 1 in let! n = a.Wait() |> fun () -> Task.FromResult 1 in return n }"
                yield! Cases.possibleForwards "Task"
                for winner in [ "Result" ; "GetAwaiter().GetResult()" ] do
                    yield $"(a:Task) (b:Task) = ignore (Task.WhenAny(a,b).{winner}); Task.WhenAll(a,b)"
            ]
