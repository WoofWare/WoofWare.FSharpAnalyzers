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

    // Only follow values introduced inside this callback. A returned alias of
    // an existing task does not imply that the lock started any work.
    let private analyze tree =
        let messages = ResizeArray<Message>()

        let rec (|Uncoerced|) expr =
            match expr with
            | Coerce (_, inner) -> (|Uncoerced|) inner
            | _ -> expr

        let inspect body =
            let locals =
                System.Collections.Generic.Dictionary<FSharpMemberOrFunctionOrValue, FSharpExpr>()

            let rec result expr =
                match expr with
                | Coerce (_, inner)
                | TryFinally (inner, _, _, _)
                | Sequential (_, inner) -> result inner
                | Let ((v, rhs, _), body) ->
                    if not v.IsMutable then
                        locals.[v] <- rhs

                    result body
                | Value v ->
                    match locals.TryGetValue v with
                    | true, rhs ->
                        locals.Remove v |> ignore
                        result rhs
                    | _ -> ()
                | LetRec (bindings, body) ->
                    for v, rhs, _ in bindings do
                        if not v.IsMutable then
                            locals.[v] <- rhs

                    result body
                | TryWith (yes, _, _, _, no, _, _)
                | IfThenElse (_, yes, no) ->
                    result yes
                    result no
                | DecisionTree (_, targets) -> targets |> List.iter (snd >> result)
                | Application (Lambda (builder, Uncoerced (Call (Some (Value receiver), operation, _, _, _))), _, [ _ ]) when
                    builder.IsCompilerGenerated
                    && receiver = builder
                    && (operation.DisplayName = "Run" || operation.DisplayName = "Delay")
                    ->
                    match Typed.typeName builder.FullType with
                    | Some "Microsoft.FSharp.Control.FSharpAsyncBuilder"
                    | Some "Microsoft.FSharp.Control.TaskBuilder"
                    | Some "Microsoft.FSharp.Control.BackgroundTaskBuilder" ->
                        messages.Add (
                            Typed.warning
                                Name
                                Code
                                expr.Range
                                "lock releases the monitor when the callback returns. It cannot protect deferred work or continuations after suspension."
                        )
                    | _ -> ()
                | _ -> ()

            result body

        let rec visit expr =
            match expr with
            | Quote _ -> ()
            | _ ->
                match expr with
                | Typed.Invocation (f, [ _ ; Lambda (_, body) ]) when
                    f.FullName = "Microsoft.FSharp.Core.Operators.lock"
                    ->
                    inspect body
                | _ -> ()

                expr.ImmediateSubExpressions |> List.iter visit

        Typed.walkBodies (fun _ _ -> visit) tree
        messages |> Seq.distinctBy _.Range |> Seq.toList

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
