namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.Symbols
open FSharp.Compiler.Symbols.FSharpExprPatterns

[<RequireQualifiedAccess>]
module DiscardedAsyncWorkAnalyzer =
    [<Literal>]
    let Name = "DiscardedAsyncWork"

    [<Literal>]
    let Code = "WOOF-DROPPED-ASYNC"

    [<Literal>]
    let ShortDescription = "Detect discarded asynchronous work"

    let private analyze =
        Discard.collect (fun site ->
            let check (work : FSharpExpr) ty =
                let warn = Typed.warning Name Code work.Range >> Some

                match Typed.typeName ty with
                | Some "Microsoft.FSharp.Control.FSharpAsync`1" ->
                    warn "Discarding an Async does not start it. Run or return the computation."
                | Some "System.Threading.Tasks.Task"
                | Some "System.Threading.Tasks.Task`1"
                | Some "System.Threading.Tasks.ValueTask"
                | Some "System.Threading.Tasks.ValueTask`1" ->
                    warn
                        "This task is discarded. Await it or explicitly arrange to observe its completion and failures."
                | _ -> None

            match site with
            | Discard.Direct e -> check e e.Type
            | Discard.Winner _ -> None
            | Discard.Awaited (work, ty) -> check work ty
        )

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
