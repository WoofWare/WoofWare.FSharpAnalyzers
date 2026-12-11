namespace WoofWare.FSharpAnalyzers.Test

open System.Threading.Tasks
open FSharp.Analyzers.SDK.Testing
open NUnit.Framework
open WoofWare.FSharpAnalyzers

module ConfigureAwaitTests =
    [<Test>]
    let ``all pairs of flags agree with concrete enum arithmetic`` () =
        task {
            let! options = ProjectOptions.get.Force ()
            let flags = System.Enum.GetValues<ConfigureAwaitOptions>()

            let cases =
                [
                    for x in flags do
                        for y in flags do
                            for op, result in [ "|||", x ||| y ; "&&&", x &&& y ; "^^^", x ^^^ y ] do
                                let code =
                                    $"t.ConfigureAwait (ConfigureAwaitOptions.{x} {op} ConfigureAwaitOptions.{y})"

                                yield code, result.HasFlag ConfigureAwaitOptions.SuppressThrowing
                ]

            let lines =
                cases |> List.mapi (fun i (call, _) -> $"let check{i} (t : Task<int>) = {call}")

            let code =
                String.concat "\n" ("module Flags" :: "open System.Threading.Tasks" :: lines)

            let ctx = getContext options code
            let! messages = SuppressThrowingGenericAnalyzer.cliAnalyzer ctx

            let expected =
                cases
                |> List.mapi (fun i (_, warn) -> if warn then Some (i + 3) else None)
                |> List.choose id

            Assert.That (expected.Length, Is.InRange (1, cases.Length - 1))
            Assert.That (messages |> List.map _.Range.StartLine |> List.sort, Is.EqualTo<int list> expected)
        }
