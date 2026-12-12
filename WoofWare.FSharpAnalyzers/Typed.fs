namespace WoofWare.FSharpAnalyzers

open System.Runtime.CompilerServices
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
        | Call (None, pipe, _, _, [ input ; fn ]) when
            pipe.Assembly.SimpleName = "FSharp.Core"
            && pipe.FullName = "Microsoft.FSharp.Core.Operators.(|>)"
            ->
            Some (input, fn)
        | Call (None, pipe, _, _, [ fn ; input ]) when
            pipe.Assembly.SimpleName = "FSharp.Core"
            && pipe.FullName = "Microsoft.FSharp.Core.Operators.(<|)"
            ->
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
        v.Assembly.SimpleName = "FSharp.Core"
        && v.FullName = "Microsoft.FSharp.Core.Operators.ignore"

    let private isBind (v : FSharpMemberOrFunctionOrValue) =
        v.Assembly.SimpleName = "FSharp.Core"
        && v.DisplayName = "Bind"
        && match v.ApparentEnclosingEntity |> Option.bind _.TryFullName with
           | Some "Microsoft.FSharp.Control.TaskBuilderBase"
           | Some "Microsoft.FSharp.Control.AsyncBuilder"
           | Some "Microsoft.FSharp.Control.FSharpAsyncBuilder" -> true
           | _ -> false

    // Only a recognised operation can introduce a diagnostic. References
    // and projections can carry it or cancel it, never introduce one.
    type private Origin =
        | Opaque
        | Pending of index : int
        | Components of Origin array

    type private Demand =
        | Read
        | Forward

    let private merged (f : FSharpMemberOrFunctionOrValue) =
        f.Assembly.SimpleName = "FSharp.Core"
        && f.DisplayName = "MergeSources"
        && match f.ApparentEnclosingEntity |> Option.bind _.TryFullName with
           | Some "Microsoft.FSharp.Control.TaskBuilder"
           | Some "Microsoft.FSharp.Control.BackgroundTaskBuilder"
           | Some "Microsoft.FSharp.Control.TaskBuilderBase" -> true
           | _ -> false

    // Only follow an awaited payload when the expression that supplies
    // it is visible. In particular an arbitrary awaitable may be an adapter
    // over work whose result is observed elsewhere.
    // Do not reconstruct applied calls here. Resolving the result of
    // a lambda can erase the evaluation (and reads) of its argument.
    let private (|Payload|_|) expr =
        match expr with
        | Call (None, f, _, _, [ value ]) when
            f.Assembly.SimpleName = "System.Runtime"
            && f.FullName = "System.Threading.Tasks.Task.FromResult"
            ->
            Some (None, value)
        | Call (Some receiver, f, _, _, [ value ]) when
            f.Assembly.SimpleName = "FSharp.Core"
            && f.DisplayName = "Return"
            && Typed.typeName receiver.Type = Some "Microsoft.FSharp.Control.FSharpAsyncBuilder"
            ->
            Some (Some receiver, value)
        | Call (Some factory, f, _, _, [ NewDelegate (_, Lambda (_, value)) ]) when
            f.Assembly.SimpleName = "System.Runtime"
            && f.FullName = "System.Threading.Tasks.TaskFactory.StartNew"
            ->
            Some (Some factory, value)
        | _ -> None

    let private collectCore acceptsBind choose tree =
        let origins =
            System.Collections.Generic.Dictionary<FSharpMemberOrFunctionOrValue, Origin>()

        let pending = ResizeArray<Message option>()

        let propose site =
            match choose site with
            | None -> Opaque
            | Some message ->
                pending.Add (Some message)
                Pending (pending.Count - 1)

        // A tuple can occur in many other tuples. Visit its children once.
        let observed =
            System.Collections.Generic.HashSet<Origin array>(HashIdentity.Reference)

        let rec observe value =
            RuntimeHelpers.EnsureSufficientExecutionStack ()

            match value with
            | Pending index -> pending.[index] <- None
            | Components items when observed.Add items -> Array.iter observe items
            | _ -> ()

        let origin v =
            match origins.TryGetValue v with
            | true, value -> value
            | _ -> Opaque

        let (|Reference|_|) =
            function
            | Value v
            | Application (Value v, _, []) -> Some v
            | Call (None, v, _, _, []) when origins.ContainsKey v -> Some v
            | _ -> None

        // Splicing removes one level of quotation. Only at depth zero
        // is the operand evaluated as part of the current computation.
        let rec quoted read depth (expr : FSharpExpr) =
            RuntimeHelpers.EnsureSufficientExecutionStack ()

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
            RuntimeHelpers.EnsureSufficientExecutionStack ()
            let read e = visit Read e |> ignore
            let drop e = visit Forward e |> ignore

            let bind v arg = origins.[v] <- visit Forward arg

            let finish value =
                match demand with
                | Read ->
                    observe value
                    Opaque
                | Forward -> value

            let ordinary () =
                expr.ImmediateSubExpressions |> List.iter read

                match demand, expr with
                | Forward, (NewUnionCase _ | Call _ | Application _) -> propose (Direct expr)
                | _ -> Opaque

            match expr with
            | Reference v when v.IsMutable ->
                // The initial value may have been read before a write.
                // Any reference ends tracking, even a transfer to an alias.
                observe (origin v)
                Opaque
            | Reference v -> finish (origin v)
            | TypeLambda (_, inner)
            | Coerce (_, inner)
            | AddressOf inner -> visit demand inner
            | Quote body ->
                quoted read 1 body
                Opaque
            | NewTuple (_, items) ->
                match demand with
                | Read -> ordinary ()
                | Forward -> Components (items |> List.map (visit Forward) |> List.toArray)
            | TupleGet (_, i, tuple) ->
                match visit Forward tuple with
                | Components items when i >= 0 && i < items.Length -> finish items.[i]
                | other ->
                    observe other
                    Opaque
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
            | Call (None, f, _, _, [ arg ]) when isIgnore f ->
                drop arg
                Opaque
            | Sequential (first, last) ->
                drop first
                visit demand last
            | Call (receiver, bind, _, _, [ work ; Lambda (v, body) ]) when acceptsBind bind ->
                Option.iter read receiver
                origins.[v] <- bound v.FullType work
                read body
                Opaque
            | _ -> ordinary ()

        and bound (ty : FSharpType) work =
            RuntimeHelpers.EnsureSufficientExecutionStack ()
            let read e = visit Read e |> ignore

            match work with
            | Sequential (first, result) ->
                visit Forward first |> ignore
                bound ty result
            | Let ((v, rhs, _), result) ->
                origins.[v] <- visit Forward rhs
                bound ty result
            | Call (receiver, f, _, _, [ a ; b ]) when merged f && ty.IsTupleType && ty.GenericArguments.Count = 2 ->
                Option.iter read receiver
                Components [| bound ty.GenericArguments.[0] a ; bound ty.GenericArguments.[1] b |]
            | Payload (receiver, value) ->
                Option.iter read receiver
                visit Forward value
            | _ ->
                read work
                propose (Awaited (work, ty))

        // A module pattern may produce several declarations for the same
        // source pattern. FCS can hide the read of a struct behind a copy,
        // so a second declaration is itself evidence that the input was used.
        let patterns =
            System.Collections.Generic.Dictionary<FSharp.Compiler.Text.range, Origin>()

        Typed.walkBodies
            (fun enclosing _ body ->
                let read expr = visit Read expr |> ignore

                match enclosing with
                | None -> visit Forward body |> ignore
                | Some v when v.IsCompilerGenerated && not v.IsMember ->
                    match patterns.TryGetValue v.DeclarationLocation with
                    | true, input ->
                        observe input
                        read body
                    | _ ->
                        let input = visit Forward body
                        origins.[v] <- input
                        patterns.[v.DeclarationLocation] <- input
                // A named module binding is published. Its callers may
                // observe the value outside this file.
                | _ -> read body
            )
            tree

        pending |> Seq.choose id |> Seq.distinctBy _.Range |> Seq.toList

    // Even a flat list literal can contain thousands of nested union
    // constructions. A partial traversal could miss a read that cancels
    // a warning, so abandon the entire analysis if we run out of stack.
    let collectWith acceptsBind choose tree =
        try
            collectCore acceptsBind choose tree
        with :? System.InsufficientExecutionStackException ->
            []

    let collect choose tree = collectWith isBind choose tree
