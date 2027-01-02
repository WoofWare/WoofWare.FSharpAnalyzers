namespace WoofWare.FSharpAnalyzers.Test

open NUnit.Framework
open WoofWare.FSharpAnalyzers

module ThrowingInFinallyCases =

    [<Test>]
    let ``check ThrowingInFinally diagnostic counts and locations`` () =
        Cases.check
            ThrowingInFinallyAnalyzer.cliAnalyzer
            """"""
            [
                for call in
                    [
                        "§InvalidOperationException() |> raise"
                        "§raise <| ArgumentException()"
                        "§\"bad\" |> invalidArg \"x\""
                        "§invalidArg \"x\" <| \"bad\""
                        "(fun () -> §failwith \"bad\") ()"
                        "true |> fun b -> if b then §invalidOp \"bad\""
                    ] do
                    yield $"() = try () finally {call}"
                    let safe = call.Replace ("§", "")
                    yield $"() = try () finally (fun () -> {safe}) |> ignore"
                yield
                    "a b = try () finally match a,b with Some x,_ | _,Some x when x || §failwith \"bad\" -> () | _ -> ()"
            ]
