namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.Symbols
open FSharp.Compiler.Symbols.FSharpExprPatterns

[<RequireQualifiedAccess>]
module UnboundedParallelismAnalyzer =
    [<Literal>]
    let Name = "UnboundedParallelism"

    [<Literal>]
    let Code = "WOOF-PARALLELISM"

    [<Literal>]
    let ShortDescription =
        "Highlight implicit parallelism in Async.Parallel and mapped WhenAll"

    let private analyze =
        Typed.collect (fun expr ->
            let warn () =
                Some (
                    Typed.warning
                        Name
                        Code
                        expr.Range
                        "No concurrency bound is visible here. Check the input size or use bounded workers."
                )

            match expr with
            | Call (None, f, _, _, [ Call (None, map, _, _, [ _ ; _ ]) ]) when
                f.FullName = "System.Threading.Tasks.Task.WhenAll"
                && map.FullName = "Microsoft.FSharp.Collections.Seq.map"
                ->
                warn ()
            | Call (None, f, _, _, args) when
                f.FullName = "Microsoft.FSharp.Control.Parallel"
                && (f.ApparentEnclosingEntity |> Option.bind _.TryFullName) =
                    Some "Microsoft.FSharp.Control.FSharpAsync"
                ->
                match args with
                | [ _ ] -> warn ()
                | [ _ ; NewUnionCase (_, c, []) ] when c.Name = "None" -> warn ()
                | _ -> None
            | _ -> None
        )

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
