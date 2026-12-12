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

    // A cell represents one value, not one occurrence of a symbol. A
    // parameter starts unseen. Its first transfer may propose a diagnostic,
    // but a read (even an earlier one) permanently rules that out.
    type private Origin =
        | Unseen
        | Pending of Message
        | Observed
        | Components of Origin ref array

    let rec private observe (cell : Origin ref) =
        match cell.Value with
        | Observed -> ()
        | Components children ->
            cell.Value <- Observed
            Array.iter observe children
        | _ -> cell.Value <- Observed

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

    let collectWith acceptsBind choose tree =
        let origins =
            System.Collections.Generic.Dictionary<FSharpMemberOrFunctionOrValue, Origin ref>()

        let pending = ResizeArray<Origin ref>()
        let observed = ref Observed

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
                    cell.Value <-
                        Pending
                            { message with
                                Range = defaultArg location message.Range
                            }

                    pending.Add cell
                | None ->
                    // The rule has already classified this value. An alias
                    // cannot turn an excluded await into a direct discard.
                    let ty =
                        match site with
                        | Direct e -> e.Type
                        | Awaited (_, ty) -> ty

                    let ty = ty.StripAbbreviations ()

                    cell.Value <-
                        if ty.IsTupleType then
                            Components (Array.init ty.GenericArguments.Count (fun _ -> ref Unseen))
                        else
                            Observed
            | _ -> ()

            cell

        let rec bound (ty : FSharpType) work =
            // The normal traversal has already visited the inputs.
            // Only the final expression supplies the awaited operation.
            match work with
            | Sequential (_, result)
            | Let (_, result) -> bound ty result
            | Call (_, f, _, _, [ a ; b ]) when merged f && ty.IsTupleType && ty.GenericArguments.Count = 2 ->
                ref (Components [| bound ty.GenericArguments.[0] a ; bound ty.GenericArguments.[1] b |])
            | _ -> propose None (ref Unseen) (Awaited (work, ty))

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
                expr.ImmediateSubExpressions |> List.iter read

                match demand with
                | Read -> observed
                | Forward _ -> finish (ref Unseen)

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
                read work
                origins.[v] <- bound v.FullType work
                read body
                observed
            | _ -> ordinary ()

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
                        let input = visit (Forward None) body
                        origins.[v] <- input
                        patterns.[v.DeclarationLocation] <- input
                | _ -> read body
            )
            tree

        pending
        |> Seq.choose (fun cell ->
            match cell.Value with
            | Pending message -> Some message
            | _ -> None
        )
        |> Seq.distinctBy _.Range
        |> Seq.toList

    let collect choose tree = collectWith isBind choose tree
