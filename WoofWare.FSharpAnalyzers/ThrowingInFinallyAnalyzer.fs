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
            // Actual applications execute one lambda per supplied argument.
            // Partial applications leave any remaining lambdas deferred.
            | Application (fn, _, (_ :: _ as args)) ->
                List.iter (visit inCleanup) args
                apply inCleanup fn args
            | Typed.Pipe (input, (Lambda (v, _) as fn)) when
                not v.IsCompilerGenerated || v.DeclarationLocation <> fn.Range
                ->
                visit inCleanup input
                apply inCleanup fn [ input ]
            | Lambda (_, body) -> visit false body
            | FastIntegerForLoop (first, last, Lambda (_, body), _, _, _) ->
                List.iter (visit inCleanup) [ first ; last ; body ]
            | ObjectExpr (_, baseCall, members, interfaces) ->
                visit inCleanup baseCall

                for m in members @ List.collect snd interfaces do
                    visit false m.Body
            | TryFinally (body, cleanup, _, _) ->
                visit inCleanup body
                visit true cleanup
            | TryWith (body, _, _, _, handler, _, _) ->
                visit false body
                visit inCleanup handler
            | _ ->
                match expr with
                | Typed.Invocation (f, args) when
                    inCleanup
                    &&
                    // Only primitive throws. Formatting functions may be partial,
                    // and selective handlers contain implicit reraises.
                    match Map.tryFind f.FullName ThrowingInDisposeAnalyzer.throwingFunctions with
                    // An explicit raise has a call site distinct from its argument.
                    // FCS gives implicit match failures the scrutinee's range for both.
                    | Some "raise" ->
                        match args with
                        | [ exn ] -> expr.Range <> exn.Range
                        | _ -> false
                    | Some ("failwith" | "invalidArg" | "invalidOp" | "nullArg") -> true
                    | _ -> false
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

        and apply inCleanup fn args =
            match fn, args with
            | Lambda (_, body), _ :: rest -> apply inCleanup body rest
            | _ -> visit inCleanup fn

        Typed.walkBodies (fun _ _ -> visit false) tree
        warnings |> Seq.distinctBy _.Range |> Seq.toList

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
