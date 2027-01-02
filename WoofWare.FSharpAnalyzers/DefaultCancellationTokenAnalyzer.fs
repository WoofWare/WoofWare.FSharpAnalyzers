namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.Symbols
open FSharp.Compiler.Symbols.FSharpExprPatterns

[<RequireQualifiedAccess>]
module DefaultCancellationTokenAnalyzer =
    [<Literal>]
    let Name = "DefaultCancellationToken"

    [<Literal>]
    let Code = "WOOF-DEFAULT-CT"

    [<Literal>]
    let ShortDescription =
        "Check explicit non-cancellable tokens in functions receiving a token"

    let private token ty =
        Typed.typeName ty = Some "System.Threading.CancellationToken"

    // Lambda parameters also represent loop variables and bind continuations.
    // Use declared parameter groups instead, including wildcard parameters.
    let private acceptsToken (groups : FSharpMemberOrFunctionOrValue list list) =
        groups |> List.exists (List.exists (fun v -> token v.FullType))

    let private isDefault (expr : FSharpExpr) =
        token expr.Type
        && match expr with
           | Call (None, f, _, _, []) ->
               f.FullName = "System.Threading.CancellationToken.get_None"
               || f.FullName = "Microsoft.FSharp.Core.Operators.Unchecked.defaultof"
           | _ -> false

    let private analyze tree =
        let warnings = ResizeArray<Message>()

        let rec visit hasToken expr =
            // A function-valued initializer can run before the caller supplies
            // any arguments. Introduce the local scope only at its definition.
            let rec definition =
                function
                | TypeLambda (_, body) -> definition body
                | Lambda _ -> true
                | _ -> false

            let binding (v : FSharpMemberOrFunctionOrValue, rhs, _) =
                let localToken =
                    definition rhs
                    && v.IsFunction
                    && not v.IsCompilerGenerated
                    && (v.CurriedParameterGroups |> Seq.exists (Seq.exists (fun p -> token p.Type)))

                visit (hasToken || localToken) rhs

            match expr with
            | Quote _ -> ()
            | Let (b, body) ->
                binding b
                visit hasToken body
            | LetRec (bindings, body) ->
                List.iter binding bindings
                visit hasToken body
            | ObjectExpr (_, baseCall, members, interfaces) ->
                visit hasToken baseCall

                for m in members @ List.collect snd interfaces do
                    visit (hasToken || acceptsToken m.CurriedParameterGroups) m.Body
            | _ ->
                match expr with
                | Typed.Invocation (f, args) when hasToken && f.IsMember ->
                    match Typed.typeName expr.Type with
                    | Some "System.Threading.Tasks.Task"
                    | Some "System.Threading.Tasks.Task`1"
                    | Some "System.Threading.Tasks.ValueTask"
                    | Some "System.Threading.Tasks.ValueTask`1" ->
                        match List.tryLast args with
                        | Some arg when
                            isDefault arg
                            && (f.CurriedParameterGroups
                                |> Seq.tryLast
                                |> Option.bind Seq.tryLast
                                |> Option.exists (fun p -> token p.Type))
                            ->
                            warnings.Add (
                                Typed.warning
                                    Name
                                    Code
                                    arg.Range
                                    "This call passes a non-cancellable token even though the enclosing function accepts one. Check whether cancellation should propagate."
                            )
                        | _ -> ()
                    | _ -> ()
                | _ -> ()

                expr.ImmediateSubExpressions |> Seq.iter (visit hasToken)

        Typed.walkBodies (fun _ groups body -> visit (acceptsToken groups) body) tree

        warnings |> Seq.distinctBy _.Range |> Seq.toList

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
