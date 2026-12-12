namespace WoofWare.FSharpAnalyzers.Test

open NUnit.Framework
open WoofWare.FSharpAnalyzers

module DefaultCancellationTokenCases =

    [<Test>]
    let ``check DefaultCancellationToken diagnostic counts and locations`` () =
        Cases.check
            DefaultCancellationTokenAnalyzer.cliAnalyzer
            """type Helper =
    static member Go (n:int) (ct:CancellationToken) = Task.Delay(n,ct)"""
            [
                for arg in [ "§CancellationToken.None" ; "§Unchecked.defaultof<CancellationToken>" ; "ct" ] do
                    yield $"(ct:CancellationToken) (g:SemaphoreSlim) = {arg} |> g.WaitAsync"
                    yield $"(ct:CancellationToken) = Helper.Go 1 {arg}"

                    yield
                        $"() = let rec go (ct:CancellationToken) n = if n = 0 then Task.Delay(1,{arg}) else go ct (n-1) in go"

                    yield $"() = let go (ct:CancellationToken) x = Task.Delay(1,{arg}), x in go"
                yield
                    "() = let wait : CancellationToken -> Task = Task.Delay(1,CancellationToken.None).WaitAsync in wait"
                yield
                    "() = let wait : CancellationToken -> Task = (ignore (Task.Delay(1,CancellationToken.None)); fun ct -> Task.Delay(1,ct)) in wait"
            ]
