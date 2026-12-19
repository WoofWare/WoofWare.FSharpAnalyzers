namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.Symbols
open FSharp.Compiler.Symbols.FSharpExprPatterns

[<RequireQualifiedAccess>]
module UnboundedChannelAnalyzer =
    [<Literal>]
    let Name = "UnboundedChannel"

    [<Literal>]
    let Code = "WOOF-UNBOUNDED-CHANNEL"

    [<Literal>]
    let ShortDescription = "Require explicit acknowledgement of unbounded channels"

    let private analyze =
        Typed.collect (fun expr ->
            match expr with
            | Call (None, f, _, _, _) when f.FullName = "System.Threading.Channels.Channel.CreateUnbounded" ->
                Some (
                    Typed.warning
                        Name
                        Code
                        expr.Range
                        "An unbounded channel has no capacity limit. Consider Channel.CreateBounded or document the external bound."
                )
            | _ -> None
        )

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
