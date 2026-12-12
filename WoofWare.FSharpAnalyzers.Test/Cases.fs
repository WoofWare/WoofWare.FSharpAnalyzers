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
    let parallelBindingsWith work =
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
                                yield $"    {keyword} {name} = {work mark}"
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

    let parallelBindings work =
        parallelBindingsWith (fun mark -> mark + work)

    /// A read of any name observes the value. With no reads, report its
    /// first binding exactly once, however many times aliases are discarded.
    let private aliasCases diagnostic parameters source =
        [
            for forward in
                [
                    "x"
                    "x |> fun a -> a"
                    "(fun a -> a) x"
                    "let z = x in z"
                    "let _, z = (), x in z"
                ] do
                for drop in [ "ignore y" ; "let _ = y in ()" ; "y |> fun _ -> ()" ] do
                    for read in [ "()" ; "x" ; "y" ] do
                        let mark = if read = "()" then diagnostic else ""

                        yield
                            $"{parameters} = let x = {mark}{source} in let y = {forward} in ({drop}); ignore x; {read}"
        ]

    let aliases parameters source = aliasCases "§" parameters source

    let opaqueAliases parameters source = aliasCases "" parameters source

    /// A caller may retain a parameter even if the callee never reads it.
    let parameters ty =
        [
            yield! opaqueAliases $"(p:{ty})" "p"
            yield $"(p:{ty}) = ()"
            for drop in [ "ignore p" ; "let _ = p in ()" ; "p |> fun _ -> ()" ] do
                yield $"(p:{ty}) = ({drop}); ignore p"
                yield $"(p:{ty}) = ({drop}); p"
                yield $"(p:{ty}) = let x = p in ({drop}); x"
                yield $"(p:{ty}) = let _ = p.GetHashCode() in ({drop})"
                yield $"(p:{ty}) (q:{ty}) = ({drop}); q"
        ]

    /// All parameters referring to the same argument share its reads.
    let applications source =
        [
            for count in [ 2 ; 3 ; 4 ] do
                let names = [ for i in 1..count -> $"a{i}" ]
                let parameters = String.concat " " names
                let args = List.replicate count "x" |> String.concat " "
                let drops = names |> List.map (fun name -> $"ignore {name}") |> String.concat "; "

                for result in "()" :: names do
                    let mark = if result = "()" then "§" else ""
                    yield $"() = let x = {mark}{source} in (fun {parameters} -> {drops}; {result}) {args}"

                yield
                    $"() = (fun {parameters} -> {drops}) "
                    + (List.replicate count $"(§{source})" |> String.concat " ")
        ]

    /// All these modules expose one value under three names and a second,
    /// independent value. All are published and may have external readers.
    let moduleAliases source =
        [
            for alias in [ "x" ; "let a = x in a" ; "x |> fun a -> a" ; "let _, a = 1, x in a" ] do
                for drop in [ "x" ; "y" ; "z" ] do
                    for read in [ "x" ; "y" ; "z" ; "independent" ] do
                        for before in [ true ; false ] do
                            let handle = $"    let handle () = {read}"

                            yield
                                [
                                    $"    let x = {source}"
                                    $"    let y = {alias}"
                                    "    let z = y"
                                    $"    let independent = {source}"
                                    if before then
                                        handle
                                    $"    let drop () = ignore {drop}; ignore z"
                                    if not before then
                                        handle
                                ]
        ]
        |> List.mapi (fun i declarations -> $"module Sample{i} =" :: declarations |> String.concat "\n")
        |> String.concat "\n"

    /// A completed computation returning a value does not make a new copy
    /// of the payload. Read through either name, before or after the await.
    let payloads ty =
        [
            for builder, wrap in [ "task", "Task.FromResult" ; "async", "async.Return" ] do
                for value in [ "p" ; "(let v = p in v)" ; "(p |> fun x -> x)" ] do
                    let work = $"{wrap} {value}"
                    yield $"(p:{ty}) = {builder} {{ let! _ = {work} in return p }}"
                    yield $"(p:{ty}) = {builder} {{ let! a = {work} in ignore p; return a }}"
                    yield $"(p:{ty}) = {builder} {{ let! _ = {work} in return () }}"
                    yield $"(p:{ty}) = {builder} {{ let! _ = {work} in let! _ = {work} in return () }}"
                    yield $"(p:{ty}) = {builder} {{ let! _ = {work} in let! a = {work} in return a }}"
        ]

    /// Even if the expression returns the input indirectly, a later
    /// observation must still suppress the warning. Include a pipe that
    /// captures the forwarded argument and supplies an unrelated final one.
    let possibleForwards ty =
        [
            for call in
                [
                    "let get = keep p in get 1"
                    "let get () = p in get ()"
                    "List.pick id [Some p]"
                    "List.exactlyOne [[p]] |> List.head"
                    "keep p 1"
                    "1 |> keep p"
                    "keep p <| 1"
                    "None |> Option.defaultValue p"
                    "ValueOption.defaultValue p ValueNone"
                    "Option.get (Some p)"
                    "[p] |> List.head"
                    "Task.FromResult(p).Result"
                    "Task.FromResult(p).GetAwaiter().GetResult()"
                ] do
                yield $"(p:{ty}) = ignore ({call})"
                yield $"(p:{ty}) = ignore ({call}); p"
                yield $"(p:{ty}) = let alias = {call} in ignore alias; p"
                yield $"(p:{ty}) = task {{ let! _ = Task.FromResult ({call}) in return p }}"
        ]
