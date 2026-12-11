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

    let private analyze =
        Typed.collect (fun expr ->
            match Discard.tryFind expr with
            | Some (Discard.Direct (Call (_, f, _, _, _) as call)) when
                f.FullName = "System.Threading.SemaphoreSlim.Wait"
                && Typed.typeName call.Type = Some "System.Boolean"
                ->
                Some (
                    Typed.warning
                        Name
                        Code
                        call.Range
                        "Check whether Wait acquired the semaphore before proceeding. A timeout returns false."
                )
            | Some (Discard.Awaited ((Call (_, f, _, _, _) as call), result)) when
                f.FullName = "System.Threading.SemaphoreSlim.WaitAsync"
                && Typed.typeName result = Some "System.Boolean"
                ->
                Some (
                    Typed.warning
                        Name
                        Code
                        call.Range
                        "Check whether WaitAsync acquired the semaphore before proceeding. A timeout returns false."
                )
            | _ -> None
        )

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
