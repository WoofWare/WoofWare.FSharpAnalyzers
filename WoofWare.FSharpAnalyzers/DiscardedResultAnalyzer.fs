namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.Symbols.FSharpExprPatterns

[<RequireQualifiedAccess>]
module DiscardedResultAnalyzer =
    [<Literal>]
    let Name = "DiscardedResult"

    [<Literal>]
    let Code = "WOOF-DISCARDED-RESULT"

    [<Literal>]
    let ShortDescription = "Check discarded Result constructions"

    // A function returning Result may have selected an existing value.
    // Only a union case construction establishes a new Result here.
    let private analyze =
        Discard.collect (
            function
            | Discard.Direct (NewUnionCase (_, case, _) as result) when
                case.Assembly.SimpleName = "FSharp.Core"
                && case.DeclaringEntity.TryFullName = Some "Microsoft.FSharp.Core.FSharpResult`2"
                ->
                Some (
                    Typed.warning
                        Name
                        Code
                        result.Range
                        "This Result is discarded. Handle the Error case or propagate the result."
                )
            | _ -> None
        )

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
