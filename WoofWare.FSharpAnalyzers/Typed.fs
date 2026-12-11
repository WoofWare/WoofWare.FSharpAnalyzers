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

    /// A direct invocation or a pipeline applying the last parameter.
    /// Match the actual parameter symbol, never just the lambda's method name.
    let private applied input =
        function
        | Lambda (v, Call (_, f, _, _, args)) ->
            match List.rev args with
            | Value x :: rest when x = v -> Some (f, List.rev (input :: rest))
            | _ -> None
        | _ -> None

    let (|Invocation|_|) =
        function
        | Call (None, pipe, _, _, [ input ; fn ]) when pipe.FullName = "Microsoft.FSharp.Core.Operators.(|>)" ->
            applied input fn
        | Call (None, pipe, _, _, [ fn ; input ]) when pipe.FullName = "Microsoft.FSharp.Core.Operators.(<|)" ->
            applied input fn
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


    // Record references once, including captures in quotations. Decide whether
    // candidate bindings were used only after seeing the complete file.
    let collect choose tree =
        let refs = System.Collections.Generic.HashSet<FSharpMemberOrFunctionOrValue>()
        let aliases = System.Collections.Generic.HashSet<FSharpMemberOrFunctionOrValue>()
        let pending = ResizeArray<FSharpMemberOrFunctionOrValue option * Message>()

        let consider symbol site =
            choose site |> Option.iter (fun m -> pending.Add (symbol, m))

        let rec visit quoted (expr : FSharpExpr) =
            match expr with
            | Value v -> refs.Add v |> ignore
            | _ when quoted -> ()
            | Typed.Invocation (f, [ arg ]) when isIgnore f && expr.Range <> arg.Range -> consider None (Direct arg)
            | Let ((v, arg, _), _) when not v.IsMutable && not (aliases.Contains v) ->
                match arg with
                | TypeLambda (_, value) -> consider (Some v) (Direct value)
                | _ -> consider (Some v) (Direct arg)
            // Base constructor calls initialise the current object.
            | Sequential (NewObject _, _) -> ()
            | Sequential (Call (_, ctor, _, _, _), _) when ctor.IsConstructor -> ()
            | Sequential (arg, _) -> consider None (Direct arg)
            | Call (_, bind, _, _, [ work ; Lambda (v, body) ]) when isBind bind ->
                // A named let! may bind the compiler's parameter to the source name.
                let result =
                    match body with
                    | Let ((alias, Value source, _), _) when v.IsCompilerGenerated && v = source && not alias.IsMutable ->
                        aliases.Add alias |> ignore
                        alias
                    | _ -> v

                consider (Some result) (Awaited (work, v.FullType))
            | _ -> ()

            let quoted =
                match expr with
                | Quote _ -> true
                | _ -> quoted

            for child in expr.ImmediateSubExpressions do
                visit quoted child

        Typed.walkBodies
            (fun enclosing _ body ->
                if enclosing.IsNone then
                    consider None (Direct body)

                visit false body
            )
            tree

        pending
        |> Seq.choose (fun (symbol, message) ->
            if Option.exists refs.Contains symbol then
                None
            else
                Some message
        )
        |> Seq.distinctBy _.Range
        |> Seq.toList
