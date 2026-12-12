namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.Symbols
open FSharp.Compiler.Symbols.FSharpExprPatterns

[<RequireQualifiedAccess>]
module internal Typed =
    let typeName (ty : FSharpType) =
        let ty = ty.StripAbbreviations ()

        if ty.HasTypeDefinition then
            ty.TypeDefinition.TryFullName
        else
            None

    let (|Pipe|_|) =
        function
        | Call (None, pipe, _, _, [ input ; fn ]) when pipe.FullName = "Microsoft.FSharp.Core.Operators.(|>)" ->
            Some (input, fn)
        | Call (None, pipe, _, _, [ fn ; input ]) when pipe.FullName = "Microsoft.FSharp.Core.Operators.(<|)" ->
            Some (input, fn)
        | _ -> None

    // FCS eta-expands method groups and partially applied functions. Reconstruct
    // only compiler wrappers. A source lambda is a separate call site in its own right.
    let rec private resolve env expr =
        match expr with
        | Value v ->
            List.tryPick (fun (key, value) -> if v = key then Some value else None) env
            |> Option.defaultValue expr
        | Coerce (_, inner) -> resolve env inner
        | TupleGet (_, i, tuple) ->
            match resolve env tuple with
            | NewTuple (_, items) -> List.tryItem i items |> Option.defaultValue expr
            | _ -> expr
        | _ -> expr

    let rec private apply env inputs expr =
        match expr, inputs with
        | Let ((v, rhs, _), body), _ when v.IsCompilerGenerated && not v.IsMutable ->
            apply ((v, resolve env rhs) :: env) inputs body
        | Lambda (v, body), arg :: rest when v.IsCompilerGenerated -> apply ((v, arg) :: env) rest body
        | _, [] -> Some (env, expr)
        | _ -> None

    let (|Applied|_|) =
        function
        | Pipe (input, fn) -> apply [] [ input ] fn
        | Application (fn, _, (_ :: _ as args)) -> apply [] args fn
        | _ -> None

    let (|Invocation|_|) =
        function
        | Applied (env, Call (_, f, _, _, args)) -> Some (f, List.map (resolve env) args)
        | Call (_, f, _, _, args) -> Some (f, args)
        | _ -> None

    let warning name code range message : Message =
        {
            Type = name + "Analyzer"
            Message = message
            Code = code
            Severity = Severity.Warning
            Range = range
            Fixes = []
        }

    let walkBodies visit (tree : FSharpImplementationFileContents) =
        let rec walk =
            function
            | FSharpImplementationFileDeclaration.Entity (_, decls) -> List.iter walk decls
            | FSharpImplementationFileDeclaration.MemberOrFunctionOrValue (v, args, body) -> visit (Some v) args body
            | FSharpImplementationFileDeclaration.InitAction body -> visit None [] body

        List.iter walk tree.Declarations

    let collect choose tree =
        let messages = ResizeArray<Message>()

        let rec visit expr =
            match expr with
            | Quote _ -> ()
            | _ ->
                choose expr |> Option.iter messages.Add
                expr.ImmediateSubExpressions |> Seq.iter visit

        walkBodies (fun _ _ -> visit) tree
        messages |> Seq.distinctBy _.Range |> Seq.toList

[<RequireQualifiedAccess>]
module internal Discard =
    /// In let! _ = work, work itself is observed. Only the bound value is discarded.
    type Site =
        | Direct of FSharpExpr
        | Awaited of work : FSharpExpr * result : FSharpType

    // Give the specialised diagnostic ownership of the discarded winner.
    let (|Winner|_|) =
        function
        | Awaited ((Typed.Invocation (f, _) as work), _) when f.FullName = "System.Threading.Tasks.Task.WhenAny" ->
            Some work
        | _ -> None

    let private isIgnore (v : FSharpMemberOrFunctionOrValue) =
        v.FullName = "Microsoft.FSharp.Core.Operators.ignore"

    let private isBind (v : FSharpMemberOrFunctionOrValue) =
        v.DisplayName = "Bind"
        && match v.ApparentEnclosingEntity |> Option.bind _.TryFullName with
           | Some "Microsoft.FSharp.Control.TaskBuilderBase"
           | Some "Microsoft.FSharp.Control.AsyncBuilder"
           | Some "Microsoft.FSharp.Control.FSharpAsyncBuilder" -> true
           | _ -> false


    // Each leaf denotes one operation. The compiler packages parallel binds
    // into nested pairs. Projecting a pair selects the original leaf, so a read
    // of one sibling cannot suppress a warning for another.
    type private Origin =
        | Leaf of observed : bool ref
        | Pair of Origin * Origin

    let rec private observe =
        function
        | Leaf used -> used.Value <- true
        | Pair (a, b) ->
            observe a
            observe b

    let private merged (f : FSharpMemberOrFunctionOrValue) =
        f.DisplayName = "MergeSources"
        && match f.ApparentEnclosingEntity |> Option.bind _.TryFullName with
           | Some "Microsoft.FSharp.Control.TaskBuilder"
           | Some "Microsoft.FSharp.Control.BackgroundTaskBuilder"
           | Some "Microsoft.FSharp.Control.TaskBuilderBase" -> true
           | _ -> false

    let collectWith acceptsBind choose tree =
        let origins =
            System.Collections.Generic.Dictionary<FSharpMemberOrFunctionOrValue, Origin>()

        let pending = ResizeArray<bool ref * Message>()

        let candidateAt location site =
            let used = ref false

            choose site
            |> Option.iter (fun m ->
                let message =
                    match location with
                    | None -> m
                    | Some range ->
                        { m with
                            Range = range
                        }

                pending.Add (used, message)
            )

            Leaf used

        let candidate = candidateAt None

        let rec bound (ty : FSharpType) work =
            match work with
            | Call (_, f, _, _, [ a ; b ]) when merged f && ty.IsTupleType && ty.GenericArguments.Count = 2 ->
                Pair (bound ty.GenericArguments.[0] a, bound ty.GenericArguments.[1] b)
            | _ -> candidate (Awaited (work, ty))

        let find v =
            match origins.TryGetValue v with
            | true, value -> Some value
            | _ -> None

        // Follow structural projections only. For an unrecognised use the
        // normal traversal observes the whole tuple, which is conservative.
        let rec project location env expr =
            match expr with
            | Application (Value v, _, [])
            | Value v ->
                match List.tryPick (fun (key, x) -> if v = key then Some x else None) env with
                | Some x -> Some x
                | None when not v.IsMutable -> find v
                | None -> None
            | AddressOf e -> project location env e
            | TupleGet (_, i, tuple) ->
                match i, project location env tuple with
                | 0, Some (Pair (a, _)) -> Some a
                | 1, Some (Pair (_, b)) -> Some b
                // Inside a payload tuple the component is new work. Name its
                // binding, not the synthetic projection in the continuation.
                | _, Some (Leaf _) -> Some (candidateAt location (Direct expr))
                | _ -> None
            | Let ((v, rhs, _), body) when v.IsCompilerGenerated ->
                project location env rhs
                |> Option.bind (fun x -> project location ((v, x) :: env) body)
            | _ -> None

        let direct expr =
            match expr with
            | TypeLambda (_, value) -> Direct value
            | _ -> Direct expr

        let rec visit quoted (expr : FSharpExpr) =
            let children () =
                expr.ImmediateSubExpressions |> List.iter (visit quoted)

            let walk = visit false

            // Let, application, pipes, and wildcard discards transfer the
            // same immutable value. Only a non-forwarding read observes it.
            let transfer (target : FSharpMemberOrFunctionOrValue option) arg =
                let origin =
                    match project (target |> Option.map _.DeclarationLocation) [] arg with
                    | Some existing when not (target |> Option.exists _.IsMutable) -> existing
                    | _ ->
                        walk arg
                        candidate (direct arg)

                target |> Option.iter (fun v -> origins.[v] <- origin)

            match expr with
            | Value v -> find v |> Option.iter observe
            | Call (None, v, _, _, []) when origins.ContainsKey v -> observe origins.[v]
            | _ when quoted -> children ()
            | Quote _ -> expr.ImmediateSubExpressions |> List.iter (visit true)
            | Typed.Pipe (arg, Lambda (v, body))
            | Application (Lambda (v, body), _, [ arg ])
            | Let ((v, arg, _), body) ->
                transfer (Some v) arg
                walk body
            | Call (_, f, _, _, [ arg ]) when isIgnore f ->
                match arg with
                | Value v when expr.Range = arg.Range && not (origins.ContainsKey v) -> ()
                | _ -> transfer None arg
            | Sequential (arg, rest) ->
                transfer None arg
                walk rest
            | Call (_, bind, _, _, [ work ; Lambda (v, body) ]) when acceptsBind bind ->
                walk work
                origins.[v] <- bound v.FullType work
                walk body
            | _ -> children ()

        Typed.walkBodies
            (fun enclosing _ body ->
                match enclosing, body with
                | Some v, Sequential ((NewObject _ as baseCall), rest) when v.IsConstructor ->
                    visit false baseCall
                    visit false rest
                | Some v, Sequential ((Call (_, ctor, _, _, _) as baseCall), rest) when
                    v.IsConstructor && ctor.IsConstructor
                    ->
                    visit false baseCall
                    visit false rest
                | _ ->
                    match enclosing with
                    | None -> candidate (direct body) |> ignore
                    | Some v when v.IsCompilerGenerated && not v.IsMember -> origins.[v] <- candidate (direct body)
                    | _ -> ()

                    visit false body
            )
            tree

        pending
        |> Seq.choose (fun (used, message) -> if used.Value then None else Some message)
        |> Seq.distinctBy _.Range
        |> Seq.toList

    let collect choose tree = collectWith isBind choose tree
