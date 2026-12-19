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

    // Only consider an input whose size is opaque here. In particular, leave
    // literals, truncation, and custom producers alone.
    let rec private variable =
        function
        | Coerce (_, x) -> variable x
        | Value v -> not v.IsCompilerGenerated
        | FSharpFieldGet (Some _, _, field) -> field.IsCompilerGenerated
        // Generic module values are instantiated per use. They need not
        // denote stored inputs (for example the standard empty collections).
        | Call (None, v, _, _, []) when v.GenericParameters.Count = 0 ->
            v.IsModuleValueOrMember
            && not v.IsMember
            && not v.IsFunction
            && not v.IsCompilerGenerated
        | _ -> false

    let private analyze =
        Typed.collect (fun expr ->
            let warn () =
                Some (
                    Typed.warning
                        Name
                        Code
                        expr.Range
                        "Check the concurrency limit for this input. Consider bounded workers."
                )

            match expr with
            | Typed.Invocation (f, [ Typed.Invocation (map, [ _ ; xs ]) ]) when
                f.FullName = "System.Threading.Tasks.Task.WhenAll"
                && map.FullName = "Microsoft.FSharp.Collections.Seq.map"
                && variable xs
                ->
                warn ()
            | Typed.Invocation (f, args) when
                f.FullName = "Microsoft.FSharp.Control.Parallel"
                && (f.ApparentEnclosingEntity |> Option.bind _.TryFullName) =
                    Some "Microsoft.FSharp.Control.FSharpAsync"
                ->
                match args with
                | [ xs ] when variable xs -> warn ()
                | [ xs ; NewUnionCase (_, c, []) ] when c.Name = "None" && variable xs -> warn ()
                | _ -> None
            | _ -> None
        )

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
