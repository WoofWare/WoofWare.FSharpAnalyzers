namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.Symbols
open FSharp.Compiler.Symbols.FSharpExprPatterns

[<RequireQualifiedAccess>]
module ExceptionStackTraceAnalyzer =
    [<Literal>]
    let Name = "ExceptionStackTrace"

    [<Literal>]
    let Code = "WOOF-RETHROW"

    [<Literal>]
    let ShortDescription =
        "Preserve the original stack when rethrowing a caught exception"

    // Restrict the recommendation to a direct handler tail in ordinary code.
    // Crossing a lambda (including a delayed computation) can make reraise illegal.
    let rec private tail caught =
        function
        | Let (_, rest)
        | Sequential (_, rest) -> tail caught rest
        | Call (None, f, _, _, [ Value v ]) as call when
            v = caught && f.FullName = "Microsoft.FSharp.Core.Operators.raise"
            ->
            Some (
                Typed.warning Name Code call.Range "Use reraise () here to preserve the original exception stack trace."
            )
        | _ -> None

    let private analyze tree =
        let warnings = ResizeArray<Message>()

        let rec visit expr =
            match expr with
            | Quote _
            | Lambda _
            | ObjectExpr _ -> ()
            | FastIntegerForLoop (_, _, Lambda (_, body), _, _, _) -> visit body
            | TryWith (body, _, _, caught, handler, _, _) ->
                tail caught handler |> Option.iter warnings.Add
                visit body
                visit handler
            | _ -> expr.ImmediateSubExpressions |> Seq.iter visit

        Typed.walkBodies (fun _ _ -> visit) tree
        List.ofSeq warnings

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
