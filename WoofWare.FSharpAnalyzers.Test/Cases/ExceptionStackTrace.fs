namespace WoofWare.FSharpAnalyzers.Test

open NUnit.Framework
open WoofWare.FSharpAnalyzers

module ExceptionStackTraceCases =

    [<Test>]
    let ``check ExceptionStackTrace diagnostic counts and locations`` () =
        Cases.check
            ExceptionStackTraceAnalyzer.cliAnalyzer
            """"""
            [
                yield "(f:unit->unit) = try f () with ex -> use w = new IO.StringWriter() in w.WriteLine ex; §raise ex"
                yield "(f:unit->unit) = { new IDisposable with member _.Dispose() = try f () with ex -> §raise ex }"
                for a, b in
                    [
                        "(try f () with ex -> §raise ex)", "10"
                        "1", "(try f () with ex -> §raise ex)"
                    ] do
                    yield $"(f:unit->int) = for i = {a} to {b} do ()"
                yield "(f:unit->unit) = task { try f () with ex -> raise ex }"
                yield "(f:unit->unit) = async { try f () with ex -> raise ex }"
                for invocation in
                    [
                        "ex |> raise"
                        "raise <| ex"
                        "let rec loop n = if n=0 then 1 else loop (n-1) in §raise ex"
                    ] do
                    let mark = if invocation.Contains "§" then "" else "§"
                    yield $"(f:unit->unit) = try f () with ex -> {mark}{invocation}"
                    let safe = invocation.Replace ("§", "")
                    yield $"(f:unit->unit) = task {{ try f () with ex -> {safe} }}"
            ]
