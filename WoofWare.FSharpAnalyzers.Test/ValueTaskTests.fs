namespace WoofWare.FSharpAnalyzers.Test

open FSharp.Analyzers.SDK.Testing
open NUnit.Framework
open WoofWare.FSharpAnalyzers

module ValueTaskTests =
    [<Test>]
    let ``two uses conflict only on one path through the same symbol`` () =
        task {
            let! options = ProjectOptions.get.Force ()
            let forms = [ "" ; ".ConfigureAwait(false)" ; ".AsTask()" ]

            let cases =
                [
                    for first in forms do
                        for second in forms do
                            for name in [ "v" ; "w" ] do
                                let a, b = "v" + first, name + second
                                yield $"let! _ = {a} in return! {b}", name = "v"
                                yield $"if cond then return! {a} else return! {b}", false
                                yield $"let! _ = {a} in if cond then return! {b} else return 0", name = "v"
                                yield $"let! _ = {a} in return! task {{ return! {b} }}", name = "v"
                                yield $"let _ = async {{ return task {{ return! {a} }} }} in return! {b}", false
                                yield $"let _ = seq {{ yield task {{ return! {a} }} }} in return! {b}", false
                                yield $"let _ = lazy (task {{ return! {a} }}) in return! {b}", false
                                yield $"let! _ = {a} in return! (fun () -> task {{ return! {b} }}) ()", name = "v"

                                yield
                                    $"let! _ = task {{ return fun () -> task {{ return! {a} }} }} in return! {b}", false

                                yield
                                    $"let _ = {{ new System.IDisposable with member _.Dispose() = task {{ return! {a} }} |> ignore }} in return! {b}",
                                    false
                ]

            let lines =
                cases
                |> List.mapi (fun i (body, _) ->
                    $"let f{i} (v: ValueTask<int>) (w: ValueTask<int>) cond = task {{ {body} }}"
                )

            let code =
                String.concat "\n" ("module Paths" :: "open System.Threading.Tasks" :: lines)

            let ctx = getContext options code
            let! messages = ValueTaskAwaitAnalyzer.cliAnalyzer ctx
            let actual = messages |> List.countBy _.Range.StartLine |> Map.ofList
            let expected = cases |> List.filter snd |> List.length
            Assert.That (expected, Is.EqualTo 36)

            for i, (body, warn) in List.indexed cases do
                let count = Map.tryFind (i + 3) actual |> Option.defaultValue 0

                if count <> (if warn then 1 else 0) then
                    failwith $"Expected warning = {warn}, got {count} for {body}"

            // Suppression must apply to the repeated operation, even when Bind
            // is labelled with the continuation's range by the compiler.
            for message in messages do
                let r = message.Range
                let line = lines.[r.StartLine - 3]

                let expectedStart =
                    line.LastIndexOf ("return! v", System.StringComparison.Ordinal)
                    + "return! ".Length

                if r.StartColumn <> expectedStart then
                    failwith $"Expected operation at {expectedStart}, got {r} for {line}"
        }

    [<Test>]
    let ``execution boundaries preserve eager uses and isolate cold ones`` () =
        task {
            let! options = ProjectOptions.get.Force ()

            let cases =
                [
                    for arg in [ "v" ; "w" ] do
                        let same = arg = "v"

                        for app in [ "(fun x y -> BODY) 1 2" ; "() |> fun () -> BODY" ; "(fun () -> BODY) <| ()" ] do
                            let call = app.Replace ("BODY", arg + ".AsTask()")
                            yield $"let _ = v.AsTask() in {call}", same

                        for collection in [ "[for _ in 1..4 -> BODY]" ; "[|for _ in 1..4 -> BODY|]" ] do
                            yield collection.Replace ("BODY", arg + ".AsTask()"), true
                            let call = collection.Replace ("BODY", "task { return! " + arg + " }")
                            yield $"let _ = v.AsTask() in {call}", true

                        yield $"let _ = v.AsTask() in seq {{ for _ in 1..4 -> {arg}.AsTask() }}", false

                        yield
                            $"task {{\n    let! a = v.ConfigureAwait(false)\n    and! b = {arg}.AsTask()\n    return a+b\n  }}",
                            same

                        yield
                            $"task {{\n    let! a = v.AsTask()\n    and! b = {arg}.ConfigureAwait(false)\n    return a+b\n  }}",
                            same
                    yield "async { while true do let! _ = v.AsTask() |> Async.AwaitTask in () }", true
                    yield "let _ = async { return v.AsTask() } in v.AsTask()", false
                    yield "let _ = async.Bind(async.Return 1, fun _ -> async.Return(v.AsTask())) in v.AsTask()", false
                    yield "task { return! v.ConfigureAwait(v.AsTask().IsCompleted) }", true
                    yield "task { let! _ = v in return! (false |> v.ConfigureAwait) }", true
                    yield "[let t = task { return! v } in yield t; yield task { return! v }]", true
                    for target in [ "Seq.toList" ; "Seq.toArray" ] do
                        yield $"seq {{ yield task {{ return! v }}; yield task {{ return! v }} }} |> {target}", true
                        yield $"{target} (seq {{ yield task {{ return! v }}; yield task {{ return! v }} }})", true
                    yield "let _ = v.AsTask() in (fun x y -> v.AsTask()) 1", false
                    yield "let _ = v.AsTask() in [for i in 1..3 -> ValueTask<int>(i).AsTask()]", false
                ]

            let lines =
                cases
                |> List.mapi (fun i (body, _) -> $"let f{i} (v:ValueTask<int>) (w:ValueTask<int>) = {body}")

            let code =
                String.concat "\n" ("module Scopes" :: "open System.Threading.Tasks" :: lines)

            let! messages = ValueTaskAwaitAnalyzer.cliAnalyzer (getContext options code)
            let mutable line = 3
            let failures = ResizeArray<string>()

            for body, warn in cases do
                let finish = line + body.Split('\n').Length

                let actual =
                    messages
                    |> List.filter (fun m -> m.Range.StartLine >= line && m.Range.StartLine < finish)

                if actual.Length <> (if warn then 1 else 0) then
                    failures.Add $"Expected {warn}, got {actual.Length} for {body}"

                line <- finish

            Assert.That (cases |> List.filter snd |> List.length, Is.EqualTo 21)

            if failures.Count > 0 then
                failwith (String.concat "\n" failures)
        }
