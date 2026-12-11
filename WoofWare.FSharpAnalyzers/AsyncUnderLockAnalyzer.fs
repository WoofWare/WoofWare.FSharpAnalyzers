namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.Symbols
open FSharp.Compiler.Symbols.FSharpExprPatterns

[<RequireQualifiedAccess>]
module AsyncUnderLockAnalyzer =
    [<Literal>]
    let Name = "AsyncUnderLock"

    [<Literal>]
    let Code = "WOOF-ASYNC-LOCK"

    [<Literal>]
    let ShortDescription = "Check asynchronous computations constructed under lock"

    let private analyze =
        Typed.collect (
            function
            | Call (None, f, _, _, [ _ ; Lambda (_, (Application (Lambda (builder, _), _, [ _ ]) as body)) ]) when
                builder.IsCompilerGenerated
                && f.FullName = "Microsoft.FSharp.Core.Operators.lock"
                ->
                match Typed.typeName builder.FullType with
                | Some "Microsoft.FSharp.Control.FSharpAsyncBuilder"
                | Some "Microsoft.FSharp.Control.TaskBuilder"
                | Some "Microsoft.FSharp.Control.BackgroundTaskBuilder" ->
                    Some (
                        Typed.warning
                            Name
                            Code
                            body.Range
                            "lock releases the monitor when the callback returns. It cannot protect deferred work or continuations after suspension."
                    )
                | _ -> None
            | _ -> None
        )

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
