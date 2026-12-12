namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.Symbols

[<RequireQualifiedAccess>]
module DiscardedResultAnalyzer =
    [<Literal>]
    let Name = "DiscardedResult"

    [<Literal>]
    let Code = "WOOF-DISCARDED-RESULT"

    [<Literal>]
    let ShortDescription = "Check unobserved Result values"

    let private analyze =
        let check (e : FSharpExpr) ty =
            if Typed.typeName ty = Some "Microsoft.FSharp.Core.FSharpResult`2" then
                Some (
                    Typed.warning
                        Name
                        Code
                        e.Range
                        "This Result is discarded. Handle the Error case or propagate the result."
                )
            else
                None

        Discard.collectValues check

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
