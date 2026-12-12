namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.Symbols.FSharpExprPatterns

[<RequireQualifiedAccess>]
module DiscardedAsyncWorkAnalyzer =
    [<Literal>]
    let Name = "DiscardedAsyncWork"

    [<Literal>]
    let Code = "WOOF-DROPPED-ASYNC"

    [<Literal>]
    let ShortDescription = "Detect discarded task and async constructions"

    // A Task-typed call may just retrieve work that another consumer owns.
    // Require a known starter or a standard computation expression.
    let private analyze =
        Discard.collect (
            function
            | Discard.Awaited _ -> None
            | Discard.Direct work ->
                let warn = Typed.warning Name Code work.Range >> Some

                let started () =
                    warn
                        "This task is discarded. Await it or explicitly arrange to observe its completion and failures."

                match work with
                | Call (None, f, _, _, _) when f.Assembly.SimpleName = "System.Runtime" ->
                    match f.FullName with
                    | "System.Threading.Tasks.Task.Delay"
                    | "System.Threading.Tasks.Task.Run" -> started ()
                    | _ -> None
                | Application (Lambda (builder, Call (Some (Value receiver), f, _, _, _)), _, [ _ ]) when
                    builder.IsCompilerGenerated
                    && builder = receiver
                    && f.Assembly.SimpleName = "FSharp.Core"
                    ->
                    match f.DisplayName, Typed.typeName builder.FullType with
                    | "Delay", Some "Microsoft.FSharp.Control.FSharpAsyncBuilder" ->
                        warn "Discarding an Async does not start it. Run or return the computation."
                    | "Run", Some "Microsoft.FSharp.Control.TaskBuilder"
                    | "Run", Some "Microsoft.FSharp.Control.BackgroundTaskBuilder" -> started ()
                    | _ -> None
                | _ -> None
        )

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
