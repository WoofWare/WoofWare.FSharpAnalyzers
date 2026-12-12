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
            ]
