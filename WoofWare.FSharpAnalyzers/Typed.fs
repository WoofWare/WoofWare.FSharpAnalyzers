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

    let (|AppliedCall|_|) =
        function
        | Applied (env, Call (receiver, f, _, _, args)) ->
            Some (Option.map (resolve env) receiver, f, List.map (resolve env) args)
        | _ -> None

    let (|ResolvedCall|_|) =
        function
        | AppliedCall call -> Some call
        | Call (receiver, f, _, _, args) -> Some (receiver, f, args)
        | _ -> None

    let (|Invocation|_|) =
        function
        | ResolvedCall (_, f, args) -> Some (f, args)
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

    // A cell represents one value, not one occurrence of a symbol. A
    // parameter starts unseen. Its first transfer may propose a diagnostic,
    // but a read (even an earlier one) permanently rules that out.
    type private Origin =
        | Unseen
        | Pending of index : int
        | Observed
        | Components of Origin ref array

    type private Demand =
        | Read
        | Forward of FSharp.Compiler.Text.range option

    let private merged (f : FSharpMemberOrFunctionOrValue) =
        f.DisplayName = "MergeSources"
        && match f.ApparentEnclosingEntity |> Option.bind _.TryFullName with
           | Some "Microsoft.FSharp.Control.TaskBuilder"
           | Some "Microsoft.FSharp.Control.BackgroundTaskBuilder"
           | Some "Microsoft.FSharp.Control.TaskBuilderBase" -> true
           | _ -> false

    // Only follow an awaited payload when the expression that supplies
    // it is visible. In particular an arbitrary awaitable may be an adapter
    // over work whose result is observed elsewhere.
    let private (|Payload|_|) expr =
        match expr with
        | Typed.ResolvedCall (None, f, [ value ]) when f.FullName = "System.Threading.Tasks.Task.FromResult" ->
            Some (None, value)
        | Typed.ResolvedCall (Some receiver, f, [ value ]) when
            f.DisplayName = "Return"
            && Typed.typeName receiver.Type = Some "Microsoft.FSharp.Control.FSharpAsyncBuilder"
            ->
            Some (Some receiver, value)
        | Typed.ResolvedCall (Some factory, f, [ NewDelegate (_, Lambda (_, value)) ]) when
            f.FullName = "System.Threading.Tasks.TaskFactory.StartNew"
            ->
            Some (Some factory, value)
        | _ -> None

    // An operation rule recognises a particular call. A value rule only
    // knows its type, and needs evidence that it can assign an identity.
    type private Rule =
        | Operation of (Site -> Message option)
        | ValueRule of (FSharpExpr -> FSharpType -> Message option)

    // A partially applied function can carry an earlier argument into a
    // pipe. Check both the original inputs and the reconstructed call.
    // Decline to classify projections from tuples and generic containers.
    let private mayForward (expr : FSharpExpr) inputs =
        let output = expr.Type.StripAbbreviations ()

        let carries (input : FSharpExpr) =
            let ty = input.Type.StripAbbreviations ()

            ty = output
            || ty.IsTupleType
            || (ty.HasTypeDefinition
                && not ty.IsFunctionType
                && ty.GenericArguments
                   |> Seq.exists (fun arg -> arg.StripAbbreviations () = output))

        List.exists carries inputs
        || match expr with
           | Typed.AppliedCall (receiver, _, args) -> Option.exists carries receiver || List.exists carries args
           | Typed.Pipe _ -> true
           | _ -> false

    let private collectUsing acceptsBind rule tree =
        let choose site =
            match rule, site with
            | Operation check, _ -> check site
            | ValueRule check, Direct e -> check e e.Type
            | ValueRule _, Awaited _ -> None

        let origins =
            System.Collections.Generic.Dictionary<FSharpMemberOrFunctionOrValue, Origin ref>()

        // Every proposal has a stable slot. Cancelling it must not
        // accidentally resurrect it if the same value is dropped later.
        let pending = ResizeArray<Message option>()
        let observed = ref Observed

        let rec observe (cell : Origin ref) =
            let state = cell.Value
            cell.Value <- Observed

            match state with
            | Pending index -> pending.[index] <- None
            | Components children -> Array.iter observe children
            | Observed
            | Unseen -> ()

        let origin (v : FSharpMemberOrFunctionOrValue) =
            match origins.TryGetValue v with
            | true, cell -> cell
            | _ ->
                let cell = ref Unseen
                origins.[v] <- cell
                cell

        // FCS encodes reads of module values as calls. Share their
        // identity, but never conflate two invocations or property gets.
        let (|Reference|_|) expr =
            match expr with
            | Value v
            | Application (Value v, _, []) -> Some v
            | Call (None, v, _, _, []) when
                origins.ContainsKey v
                || (v.IsModuleValueOrMember && not v.IsMember && not v.IsFunction && not v.IsMutable)
                ->
                Some v
            | _ -> None

        let propose location (cell : Origin ref) site =
            match cell.Value with
            | Unseen ->
                match choose site with
                | Some (message : Message) ->
                    cell.Value <- Pending pending.Count

                    pending.Add (
                        Some
                            { message with
                                Range = defaultArg location message.Range
                            }
                    )
                | None ->
                    // The rule has already classified this value. An alias
                    // cannot turn an excluded await into a direct discard.
                    cell.Value <-
                        match site with
                        | Direct e when e.Type.IsTupleType ->
                            Components (Array.init e.Type.GenericArguments.Count (fun _ -> ref Unseen))
                        | _ -> Observed
            | _ -> ()

            cell

        let project index (cell : Origin ref) =
            match cell.Value with
            | Components items when index >= 0 && index < items.Length -> items.[index]
            | _ ->
                observe cell
                observed

        // Splicing removes one level of quotation. Only at depth zero
        // is the operand evaluated as part of the current computation.
        let rec quoted read depth (expr : FSharpExpr) =
            match expr with
            | Reference v -> observe (origin v)
            | Quote body -> quoted read (depth + 1) body
            | Call (None, f, _, _, [ arg ]) when
                f.FullName = "Microsoft.FSharp.Core.ExtraTopLevelOperators.(~%)"
                || f.FullName = "Microsoft.FSharp.Core.ExtraTopLevelOperators.(~%%)"
                ->
                if depth = 1 then read arg else quoted read (depth - 1) arg
            | _ -> expr.ImmediateSubExpressions |> List.iter (quoted read depth)

        // Only transfer arguments when the entire application can be
        // paired with its formal parameters. Otherwise read all operands.
        let (|Immediate|_|) expr =
            let rec pair acc fn args =
                match args, fn with
                | [], _ -> Some (acc, fn)
                | arg :: rest, Lambda (v, body) -> pair ((v, arg) :: acc) body rest
                | _ -> None

            match expr with
            | Typed.Pipe (arg, (Lambda _ as fn)) ->
                pair [] fn [ arg ] |> Option.map (fun (bindings, body) -> fn, bindings, body)
            | Application ((Lambda _ as fn), _, (_ :: _ as args)) ->
                pair [] fn args |> Option.map (fun (bindings, body) -> fn, bindings, body)
            | _ -> None

        // A forwarding expression passes the caller's demand to its result.
        // All other operands are reads, except explicit discards and bindings.
        let rec visit demand (expr : FSharpExpr) =
            let read e = visit Read e |> ignore
            let drop e = visit (Forward None) e |> ignore

            let bind (v : FSharpMemberOrFunctionOrValue) arg =
                origins.[v] <- visit (Forward (Some v.DeclarationLocation)) arg

            let finish cell =
                match demand with
                | Read ->
                    observe cell
                    observed
                | Forward location ->
                    let at =
                        match expr with
                        | TupleGet _ -> location
                        | _ -> None

                    propose at cell (Direct expr)

            let ordinary () =
                let inputs = expr.ImmediateSubExpressions
                inputs |> List.iter read

                // A call may simply return an input of the same type. Treat
                // such results and control-flow joins as opaque. Classifying
                // them as independent can warn for an already handled value.
                match demand, expr with
                | Read, _ -> observed
                | _, (NewObject _ | NewUnionCase _ | DefaultValue _) -> finish (ref Unseen)
                | _, (Call _ | Application _) ->
                    match rule with
                    | ValueRule _ when mayForward expr inputs -> observed
                    | _ -> finish (ref Unseen)
                | _ -> observed

            match expr with
            | Reference v ->
                if v.IsMutable then
                    // A read of mutable storage may see the initial value.
                    // Do not propagate its identity past a possible write.
                    observe (origin v)
                    observed
                else
                    finish (origin v)
            | TypeLambda (_, inner)
            | Coerce (_, inner)
            | AddressOf inner -> visit demand inner
            | Quote body ->
                quoted read 1 body
                observed
            | NewTuple (_, items) ->
                match demand with
                | Read -> ordinary ()
                | Forward _ -> ref (Components (items |> List.map (visit (Forward None)) |> List.toArray))
            | TupleGet (_, i, tuple) -> visit (Forward None) tuple |> project i |> finish
            | Let ((v, arg, _), body) ->
                bind v arg
                visit demand body
            | Immediate (fn, bindings, body) ->
                // Preserve the full invocation (including the argument) for
                // eta-expanded method groups. A source lambda has its own body.
                match expr with
                | Typed.Applied (_, (Call (_, f, _, _, _) as call)) when fn.Range = call.Range && not (isIgnore f) ->
                    ordinary ()
                | _ ->
                    bindings |> List.rev |> List.iter (fun (v, arg) -> bind v arg)
                    visit demand body
            | Call (_, f, _, _, [ arg ]) when isIgnore f ->
                match arg with
                | Value v when expr.Range = arg.Range && not (origins.ContainsKey v) -> ()
                | _ -> drop arg

                observed
            | Sequential (first, last) ->
                drop first
                visit demand last
            | Call (_, bind, _, _, [ work ; Lambda (v, body) ]) when acceptsBind bind ->
                origins.[v] <- bound v.FullType work
                read body
                observed
            | _ -> ordinary ()

        and bound (ty : FSharpType) work =
            let read e = visit Read e |> ignore

            match work with
            | Sequential (first, result) ->
                visit (Forward None) first |> ignore
                bound ty result
            | Let ((v, rhs, _), result) ->
                origins.[v] <- visit (Forward (Some v.DeclarationLocation)) rhs
                bound ty result
            | Call (_, f, _, _, [ a ; b ]) when merged f && ty.IsTupleType && ty.GenericArguments.Count = 2 ->
                ref (Components [| bound ty.GenericArguments.[0] a ; bound ty.GenericArguments.[1] b |])
            | Payload (receiver, value) ->
                Option.iter read receiver

                match rule with
                | Operation _ -> visit (Forward None) value
                | ValueRule _ -> propose (Some work.Range) (store value) (Direct value)
            | _ ->
                read work
                propose None (ref Unseen) (Awaited (work, ty))

        // Evaluate the initializer normally. Withdraw only newly proposed
        // diagnostics for values that escape through its result. Earlier
        // discards and unrelated unused locals retain their own sites.
        and store expr =
            let first = pending.Count
            let result = visit (Forward None) expr

            if first < pending.Count then
                let seen = System.Collections.Generic.HashSet<Origin ref>(HashIdentity.Reference)

                let rec publish (cell : Origin ref) =
                    match cell.Value with
                    | Pending index when index >= first ->
                        pending.[index] <- None
                        cell.Value <- Unseen
                    | Components children when seen.Add cell -> Array.iter publish children
                    | _ -> ()

                publish result

            result

        // A module pattern may produce several declarations for the same
        // source pattern. FCS can hide the read of a struct behind a copy,
        // so a second declaration is itself evidence that the input was used.
        let patterns =
            System.Collections.Generic.Dictionary<FSharp.Compiler.Text.range, Origin ref>()

        Typed.walkBodies
            (fun enclosing _ body ->
                let read expr = visit Read expr |> ignore

                match enclosing, body with
                | Some v, Sequential ((NewObject _ as baseCall), rest) when v.IsConstructor ->
                    read baseCall
                    read rest
                | Some v, Sequential ((Call (_, ctor, _, _, _) as baseCall), rest) when
                    v.IsConstructor && ctor.IsConstructor
                    ->
                    read baseCall
                    read rest
                | None, _ -> visit (Forward None) body |> ignore
                | Some v, _ when v.IsCompilerGenerated && not v.IsMember ->
                    match patterns.TryGetValue v.DeclarationLocation with
                    | true, input ->
                        observe input
                        read body
                    | _ ->
                        let input = propose None (store body) (Direct body)
                        origins.[v] <- input
                        patterns.[v.DeclarationLocation] <- input
                | Some v, _ when v.IsModuleValueOrMember && not v.IsMember && not v.IsFunction && not v.IsMutable ->
                    origins.[v] <- store body
                | _ -> read body
            )
            tree

        pending |> Seq.choose id |> Seq.distinctBy _.Range |> Seq.toList

    let collectWith acceptsBind choose tree =
        collectUsing acceptsBind (Operation choose) tree

    let collect choose tree = collectWith isBind choose tree

    let collectValues choose tree =
        collectUsing isBind (ValueRule choose) tree
