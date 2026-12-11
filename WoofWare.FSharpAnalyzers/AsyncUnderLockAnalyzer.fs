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

    let rec private result =
        function
        | Coerce (_, inner)
        | Let (_, inner)
        | Sequential (_, inner) -> result inner
        | body -> body

    let private analyze =
        Typed.collect (
            function
            | Typed.Invocation (f, [ _ ; Lambda (_, body) ]) when f.FullName = "Microsoft.FSharp.Core.Operators.lock" ->
                match result body with
                | Application (Lambda (builder, _), _, [ _ ]) as work when builder.IsCompilerGenerated ->
                    match Typed.typeName builder.FullType with
                    | Some "Microsoft.FSharp.Control.FSharpAsyncBuilder"
                    | Some "Microsoft.FSharp.Control.TaskBuilder"
                    | Some "Microsoft.FSharp.Control.BackgroundTaskBuilder" ->
                        Some (
                            Typed.warning
                                Name
                                Code
                                work.Range
                                "lock releases the monitor when the callback returns. It cannot protect deferred work or continuations after suspension."
                        )
                    | _ -> None
                | _ -> None
            | _ -> None
        )

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
