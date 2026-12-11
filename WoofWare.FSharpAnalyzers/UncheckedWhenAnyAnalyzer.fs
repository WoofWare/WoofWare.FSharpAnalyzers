namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.Symbols
open FSharp.Compiler.Symbols.FSharpExprPatterns

[<RequireQualifiedAccess>]
module UncheckedWhenAnyAnalyzer =
    [<Literal>]
    let Name = "UncheckedWhenAny"

    [<Literal>]
    let Code = "WOOF-WHEN-ANY"

    [<Literal>]
    let ShortDescription = "Observe the winner of Task.WhenAny"

    let private analyze =
        Discard.collect (fun site ->
            match site with
            | Discard.Awaited ((Call (_, f, _, _, _) as work), _) when
                f.FullName = "System.Threading.Tasks.Task.WhenAny"
                ->
                Some (
                    Typed.warning
                        Name
                        Code
                        work.Range
                        "WhenAny completes successfully even if the winner failed or was cancelled. Observe the winning task."
                )
            | _ -> None
        )

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
