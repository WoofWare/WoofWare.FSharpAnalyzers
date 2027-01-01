namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.Symbols
open FSharp.Compiler.Symbols.FSharpExprPatterns

[<RequireQualifiedAccess>]
module StreamReadAnalyzer =
    [<Literal>]
    let Name = "StreamRead"

    [<Literal>]
    let Code = "WOOF-STREAM-READ"

    [<Literal>]
    let ShortDescription = "Check discarded Stream and TextReader buffer counts"

    let private analyze tree =
        // A custom builder can forward a Task<int> to its continuation.
        // Check that the continuation actually receives the read count.
        Discard.collectWith
            (fun bind -> bind.DisplayName = "Bind" || bind.DisplayName = "BindReturn")
            (fun site ->
                let call, receivesCount =
                    match site with
                    | Discard.Direct e -> e, true
                    | Discard.Awaited (e, ty) -> e, Typed.typeName ty = Some "System.Int32"

                match call with
                | Typed.Invocation (f, _ :: _) when receivesCount ->
                    let units =
                        match f.FullName with
                        | "System.IO.Stream.Read"
                        | "System.IO.Stream.ReadAsync" -> Some "bytes"
                        | "System.IO.TextReader.Read"
                        | "System.IO.TextReader.ReadAsync" -> Some "characters"
                        | _ -> None

                    units
                    |> Option.map (fun units ->
                        let name = f.DisplayName

                        let message =
                            $"Call to '{name}' without checking the return value. "
                            + $"'{name}' may return fewer {units} than requested. "
                            + "Always check the return value to ensure all data was read."

                        Typed.warning Name Code call.Range message
                    )
                | _ -> None
            )
            tree
        |> List.sortBy (fun m -> m.Range.StartLine, m.Range.StartColumn)

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
