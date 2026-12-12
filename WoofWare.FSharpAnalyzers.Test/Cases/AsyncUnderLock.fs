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
            ]
