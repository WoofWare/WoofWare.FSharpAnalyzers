namespace WoofWare.FSharpAnalyzers.Test

open NUnit.Framework
open WoofWare.FSharpAnalyzers

module UncheckedTryResultCases =

    [<Test>]
    let ``check UncheckedTryResult diagnostic counts and locations`` () =
        Cases.check
            UncheckedTryResultAnalyzer.cliAnalyzer
            """open System.Collections.Generic
type Holder = { Dict : IDictionary<int,string> }"""
            [
                for iface in [ "IDictionary" ; "IReadOnlyDictionary" ] do
                    let arg = $"(d:#{iface}<int,string>)"

                    for call in [ "§d.TryGetValue 1" ; "1 |> §d.TryGetValue" ; "§d.TryGetValue <| 1" ] do
                        yield $"{arg} = ({call}) |> snd"
                        yield $"{arg} = let _, v = {call} in v"
                        let safe = call.Replace ("§", "")
                        yield $"{arg} = let ok, v = {safe} in if ok then v else null"
                yield "(holder:Holder) = 1 |> §holder.Dict.TryGetValue |> snd"
                yield "(s:string) = (s, Globalization.CultureInfo.InvariantCulture) |> §Int32.TryParse |> snd"
                yield "() = (true,1) |> snd"
            ]
