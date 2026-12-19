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

    [<Test>]
    let ``constant bits survive binding and condition complexity`` () =
        task {
            let! options = ProjectOptions.get.Force ()

            let cases =
                [
                    for flag, warn in [ "O.None", false ; "O.SuppressThrowing", true ] do
                        yield $"let rec flags = {flag} in t.ConfigureAwait flags", warn
                        yield $"let flags = (ignore 1; {flag}) in t.ConfigureAwait flags", warn
                        yield $"t.ConfigureAwait (ignore {flag}; O.None)", false

                        for size in [ 1 ; 10 ; 11 ; 20 ] do
                            let condition = [ for i in 1..size -> $"b{i}" ] |> String.concat " && "
                            let uncertain = $"(if {condition} then O.SuppressThrowing else O.None)"
                            yield $"t.ConfigureAwait ({flag} ||| {uncertain})", warn
                            yield $"t.ConfigureAwait ({uncertain} ||| {flag})", warn
                            yield $"t.ConfigureAwait ({flag} &&& {uncertain})", false
                ]

            let args = [ for i in 1..20 -> $"b{i}" ] |> String.concat " "

            let lines =
                cases
                |> List.mapi (fun i (body, _) -> $"let check{i} (t:Task<int>) {args} = {body}")

            let code =
                String.concat
                    "\n"
                    ("module Flags"
                     :: "open System.Threading.Tasks"
                     :: "type O = ConfigureAwaitOptions"
                     :: lines)

            let! messages = SuppressThrowingGenericAnalyzer.cliAnalyzer (getContext options code)

            let expected =
                cases
                |> List.indexed
                |> List.choose (fun (i, (_, warn)) -> if warn then Some (i + 4) else None)

            Assert.That (expected.Length, Is.EqualTo 10)
            Assert.That (messages |> List.map _.Range.StartLine |> List.sort, Is.EqualTo<int list> expected)
        }
