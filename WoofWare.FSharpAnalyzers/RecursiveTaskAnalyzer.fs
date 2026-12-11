namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.Symbols
open FSharp.Compiler.Symbols.FSharpExprPatterns

[<RequireQualifiedAccess>]
module RecursiveTaskAnalyzer =
    [<Literal>]
    let Name = "RecursiveTask"

    [<Literal>]
    let Code = "WOOF-RECURSIVE-TASK"

    [<Literal>]
    let ShortDescription = "Detect direct recursion through task return!"

    let private analyze tree =
        let warnings = ResizeArray<Message>()

        let rec visit enclosing =
            function
            | Quote _ -> ()
            | Call (_, builder, _, _, [ Call (_, callee, _, _, _) as call ]) when
                builder.DisplayName = "ReturnFrom"
                && Some callee = enclosing
                && (builder.ApparentEnclosingEntity |> Option.bind _.TryFullName) =
                    Some "Microsoft.FSharp.Control.TaskBuilderBase"
                ->
                warnings.Add (
                    Typed.warning
                        Name
                        Code
                        call.Range
                        "Recursive return! in a task can grow the stack or retain a chain of tasks. Consider a loop."
                )
            | expr -> expr.ImmediateSubExpressions |> Seq.iter (visit enclosing)

        Typed.walkBodies (fun enclosing _ -> visit enclosing) tree
        List.ofSeq warnings

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
