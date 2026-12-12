namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.Symbols
open FSharp.Compiler.Symbols.FSharpExprPatterns

[<RequireQualifiedAccess>]
module UncheckedSemaphoreWaitAnalyzer =
    [<Literal>]
    let Name = "UncheckedSemaphoreWait"

    [<Literal>]
    let Code = "WOOF-SEMAPHORE-WAIT"

    [<Literal>]
    let ShortDescription = "Check whether a timed SemaphoreSlim wait succeeded"

    let private infinite =
        function
        | Const (:? int as ms, _) :: _ -> ms = System.Threading.Timeout.Infinite
        | ILFieldGet (None, ty, "InfiniteTimeSpan") :: _ -> Typed.typeName ty = Some "System.Threading.Timeout"
        | _ -> false

    let private analyze =
        Discard.collect (fun site ->
            let call, result, name =
                match site with
                | Discard.Direct e -> e, e.Type, "Wait"
                | Discard.Awaited (e, ty) -> e, ty, "WaitAsync"

            match call with
            | Typed.Invocation (f, args) when
                f.Assembly.SimpleName = "System.Threading"
                && not f.IsExtensionMember
                && f.FullName = "System.Threading.SemaphoreSlim." + name
                && Typed.typeName result = Some "System.Boolean"
                && not (infinite args)
                ->
                Some (
                    Typed.warning
                        Name
                        Code
                        call.Range
                        $"Check whether {name} acquired the semaphore before proceeding. A timeout returns false."
                )
            | _ -> None
        )

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
