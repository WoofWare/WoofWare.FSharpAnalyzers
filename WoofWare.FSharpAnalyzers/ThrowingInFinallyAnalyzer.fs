namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.Symbols
open FSharp.Compiler.Symbols.FSharpExprPatterns

[<RequireQualifiedAccess>]
module ThrowingInFinallyAnalyzer =
    [<Literal>]
    let Name = "ThrowingInFinally"

    [<Literal>]
    let Code = "WOOF-THROWING-FINALLY"

    [<Literal>]
    let ShortDescription = "Detect explicit throws from finally blocks"

    let private analyze tree =
        let warnings = ResizeArray<Message>()
        // Only immediate expressions can throw into this finally. A nested
        // handler protects its try body. Its own handler is still exposed.
        let rec visit inCleanup expr =
            match expr with
            | Quote _ -> ()
            | Lambda (_, body) -> visit false body
            | ObjectExpr _ -> ()
            | TryFinally (body, cleanup, _, _) ->
                visit inCleanup body
                visit true cleanup
            | TryWith (body, _, _, _, handler, _, _) ->
                visit false body
                visit inCleanup handler
            | _ ->
                match expr with
                | Call (_, f, _, _, _) when
                    inCleanup
                    && Map.containsKey f.FullName ThrowingInDisposeAnalyzer.throwingFunctions
                    ->
                    warnings.Add (
                        Typed.warning
                            Name
                            Code
                            expr.Range
                            "An exception from finally can mask the original failure. Handle cleanup errors explicitly."
                    )
                | _ -> ()

                expr.ImmediateSubExpressions |> Seq.iter (visit inCleanup)

        Typed.walkBodies (fun _ _ -> visit false) tree
        List.ofSeq warnings

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
