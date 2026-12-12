namespace WoofWare.FSharpAnalyzers.Test

open NUnit.Framework
open WoofWare.FSharpAnalyzers

module AsyncUnderLockCases =

    [<Test>]
    let ``check AsyncUnderLock diagnostic counts and locations`` () =
        Cases.check
            AsyncUnderLockAnalyzer.cliAnalyzer
            """type Holder = { Gate:obj }
let gate = obj ()"""
            [
                for builder in [ "task" ; "async" ; "backgroundTask" ] do
                    let work = $"§{builder} {{ return 1 }}"
                    yield $"(h:Holder) = lock h.Gate <| fun () -> {work}"
                    yield $"flag = lock gate (fun () -> if flag then {work} else {work})"
                    yield $"() = lock gate (fun () -> let x = {work} in let y = x in y)"
                    yield $"flag = lock gate (fun () -> match flag with Some _ -> {work} | None -> {work})"
                    yield $"() = let x = {builder} {{ return 1 }} in lock gate (fun () -> x)"
                    yield $"() = lock gate (fun () -> fun () -> {builder} {{ return 1 }})"
                for builder in [ "task" ; "async" ; "backgroundTask" ] do
                    yield $"() = lock gate (fun () -> (fun _ -> 42) {builder})"
                    yield $"(t:Task<int>) = lock gate (fun () -> (fun _ -> t) {builder})"
                    yield $"() = lock gate (fun () -> try §{builder} {{ return 1 }} finally ())"

                    yield
                        $"() = lock gate (fun () -> try §{builder} {{ return 1 }} with _ -> §{builder} {{ return 2 }})"

                    yield
                        $"() = lock gate (fun () -> let rec go n = if n=0 then 1 else go (n-1) in §{builder} {{ return go 1 }})"
                for builder in [ "task" ; "backgroundTask" ] do
                    for resultType in [ "Task" ; "Task<unit>" ] do
                        yield $"() : {resultType} = lock gate (fun () -> §{builder} {{ do! Task.Delay 1 }})"
                        yield $"() : {resultType} = let t = {builder} {{ return () }} in lock gate (fun () -> t)"
            ]
