namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.Symbols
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
    let private analyze (check : FSharpCheckFileResults) =
        // FCS may reduce a wildcard match to its body but retain the
        // scrutinee's range. Require a use of this case at the reported site.
        let constructors =
            lazy
                (check.GetAllUsesOfAllSymbolsInFile ()
                 |> Seq.choose (fun useSite ->
                     match useSite.Symbol with
                     | :? FSharpUnionCase as case -> Some (case, useSite.Range.Start)
                     | _ -> None
                 )
                 |> System.Collections.Generic.HashSet<_>)

        Discard.collect (
            function
            | Discard.Direct (NewUnionCase (_, case, _) as result) when
                case.Assembly.SimpleName = "FSharp.Core"
                && case.DeclaringEntity.TryFullName = Some "Microsoft.FSharp.Core.FSharpResult`2"
                && constructors.Value.Contains ((case, result.Range.Start))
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
        fun ctx ->
            ctx.TypedTree
            |> Option.map (analyze ctx.CheckFileResults)
            |> Option.defaultValue []
            |> async.Return

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx ->
            Option.map2 analyze ctx.CheckFileResults ctx.TypedTree
            |> Option.defaultValue []
            |> async.Return
