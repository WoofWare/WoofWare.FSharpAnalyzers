namespace WoofWare.FSharpAnalyzers.Test

open FSharp.Analyzers.SDK
open FSharp.Analyzers.SDK.Testing
open FSharp.Compiler.Diagnostics

module Cases =
    /// Compile all the cases together. Mark each expected diagnostic with §
    /// immediately before its first character, including inside multiline cases.
    let check (analyzer : Analyzer<CliContext>) preamble (cases : string list) =
        task {
            let! options = ProjectOptions.get.Force ()

            let source =
                [
                    yield "module Examples"
                    yield "open System"
                    yield "open System.Threading"
                    yield "open System.Threading.Tasks"
                    yield preamble
                    for i, example in List.indexed cases do
                        yield $"let example{i} {example}"
                ]
                |> String.concat "\n"

            let expected =
                [
                    for i, line in source.Split '\n' |> Array.indexed do
                        let mutable column = 0

                        for c in line do
                            if c = '§' then
                                yield i + 1, column
                            else
                                column <- column + 1
                ]

            if
                List.isEmpty expected
                || not (cases |> List.exists (fun c -> not (c.Contains '§')))
            then
                failwith "Include both positive and negative cases."

            let ctx = getContext options (source.Replace ("§", ""))

            for error in ctx.CheckFileResults.Diagnostics do
                if error.Severity = FSharpDiagnosticSeverity.Error then
                    failwithf "%O" error

            let! messages = analyzer ctx

            let actual =
                messages
                |> List.map (fun m -> m.Range.StartLine, m.Range.StartColumn)
                |> List.sort

            if actual <> expected then
                let locations items line =
                    items |> List.choose (fun (i, c) -> if i = line then Some c else None)

                let lines = source.Split '\n'

                let diff =
                    [
                        for i in 1 .. lines.Length do
                            let want = locations expected i
                            let got = locations actual i

                            if want <> got then
                                yield $"Line {i} expected {want}, got {got} in {lines.[i - 1]}"
                    ]
                    |> String.concat "\n"

                failwith diff
        }

    /// Each input is either read, dropped by name, or dropped by wildcard.
    /// Vary the position independently of the compiler's tuple nesting.
    let parallelBindings work =
        [
            for count in [ 2 ; 3 ; 4 ] do
                for used in 0 .. (1 <<< count) - 1 do
                    let bindings =
                        [
                            for i in 0 .. count - 1 do
                                let keyword = if i = 0 then "let!" else "and!"
                                let read = used &&& (1 <<< i) <> 0
                                let name = if read || i % 2 = 0 then $"x{i}" else "_"
                                let mark = if read then "" else "§"
                                yield $"    {keyword} {name} = {mark}{work}"
                        ]

                    let results =
                        [
                            for i in 0 .. count - 1 do
                                if used &&& (1 <<< i) <> 0 then
                                    yield $"x{i}"
                        ]
                        |> String.concat ", "

                    yield String.concat "\n" ([ "() = task {" ] @ bindings @ [ $"    return ({results})" ; "  }" ])
        ]
