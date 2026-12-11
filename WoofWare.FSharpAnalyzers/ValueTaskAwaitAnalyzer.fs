namespace WoofWare.FSharpAnalyzers

open System.Collections.Generic
open FSharp.Analyzers.SDK
open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.Symbols
open FSharp.Compiler.Symbols.FSharpExprPatterns
open FSharp.Compiler.Text

[<RequireQualifiedAccess>]
module ValueTaskAwaitAnalyzer =

    [<Literal>]
    let Code = "WOOF-VALUETASK-AWAIT"

    /// Check if a type is ValueTask or ValueTask<'T>
    let isValueTaskType (typ : FSharpType) =
        if not typ.HasTypeDefinition then
            false
        else
            let typeDef = typ.TypeDefinition

            match typeDef.TryGetFullName () with
            | Some fullName ->
                fullName = "System.Threading.Tasks.ValueTask"
                || fullName = "System.Threading.Tasks.ValueTask`1"
            | None -> false

    /// Known computation expression builder types that support Bind
    let knownBuilderNames =
        [
            "Microsoft.FSharp.Control.AsyncBuilder"
            "Microsoft.FSharp.Control.FSharpAsyncBuilder"
            "Microsoft.FSharp.Control.TaskBuilder"
            "Microsoft.FSharp.Control.BackgroundTaskBuilder"
            "Microsoft.FSharp.Control.TaskBuilderBase"
            "FSharp.Control.Tasks.TaskBuilder"
            "FSharp.Control.Tasks.BackgroundTaskBuilder"
            "FSharp.Control.Tasks.ValueTaskBuilder"
            "FSharp.Control.Tasks.BackgroundValueTaskBuilder"
            "FSharp.Control.Tasks.V2.ContextInsensitive.TaskBuilder"
            "FSharp.Control.Tasks.V2.ContextInsensitive.BackgroundTaskBuilder"
            "FSharp.Control.Tasks.V2.ContextInsensitive.ValueTaskBuilder"
            "FSharp.Control.Tasks.V2.ContextInsensitive.BackgroundValueTaskBuilder"
            "Ply.TaskBuilder"
            "Ply.ValueTaskBuilder"
        ]
        |> Set.ofList

    let builderSuffixes =
        [
            "TaskBuilder"
            "BackgroundTaskBuilder"
            "ValueTaskBuilder"
            "AsyncBuilder"
        ]

    let builderMatches (name : string) =
        knownBuilderNames.Contains name || builderSuffixes |> List.exists name.EndsWith

    /// Check if this is a Bind or ReturnFrom call on a computation builder
    let isBindOrReturnFrom (mfv : FSharpMemberOrFunctionOrValue) =
        (mfv.DisplayName = "Bind" || mfv.DisplayName = "ReturnFrom")
        && (mfv.ApparentEnclosingEntity
            |> Option.bind (fun ent -> ent.TryFullName)
            |> Option.exists builderMatches)

    type private Use =
        {
            Range : range
            InLoop : bool
            Conversion : bool
        }

    let private (|Local|_|) =
        function
        | Value v when not v.IsMutable && isValueTaskType v.FullType -> Some v
        | _ -> None

    let private awaited =
        function
        | Local v -> Some v
        | Call (Some (Local v), f, _, _, _) when f.CompiledName = "ConfigureAwait" -> Some v
        | _ -> None

    // AsTask consumes the original even when the resulting Task is never
    // awaited. ConfigureAwait merely wraps it until a bind consumes it.
    let private consumption expr =
        match expr with
        | Call (Some (Local v), f, _, _, []) when f.CompiledName = "AsTask" -> Some (v, true, expr.Range)
        | Call (_, f, _, _, work :: _) when isBindOrReturnFrom f ->
            awaited work |> Option.map (fun v -> v, false, work.Range)
        | _ -> None

    // Only the built-in task expressions start at construction. Other
    // builders may return a cold workflow, so check their Delay bodies
    // independently, just like any other deferred function.
    let private startsImmediately =
        function
        | Some (Value v) when v.IsCompilerGenerated && v.FullType.HasTypeDefinition ->
            match v.FullType.TypeDefinition.TryFullName with
            | Some "Microsoft.FSharp.Control.TaskBuilder"
            | Some "Microsoft.FSharp.Control.BackgroundTaskBuilder" -> true
            | _ -> false
        | _ -> false

    type private Uses = System.Collections.Immutable.ImmutableDictionary<FSharpMemberOrFunctionOrValue, Use>

    let analyze (typedTree : FSharpImplementationFileContents) =
        let violations = Dictionary<FSharpMemberOrFunctionOrValue, Use>()

        // Each branch inherits the uses on the way in, never its sibling's.
        // After a join keep only the prefix. This deliberately misses some
        // paths instead of assuming which branch was taken.
        let rec walk locals (uses : Uses) (expr : FSharpExpr) : Uses =
            let uses =
                match consumption expr with
                | None -> uses
                | Some (v, conversion, location) ->
                    let loop = locals |> Option.exists (fun bound -> not (List.contains v bound))
                    let seen, previous = uses.TryGetValue v

                    let current =
                        {
                            Range = location
                            InLoop = loop
                            Conversion = conversion || (seen && previous.Conversion)
                        }

                    if seen || loop then
                        violations.[v] <- current

                    uses.SetItem (v, current)

            let bind v =
                locals |> Option.map (fun bound -> v :: bound)

            let next = walk locals

            match expr with
            | Quote _ -> uses
            | IfThenElse (cond, yes, no) ->
                let prefix = next uses cond
                next prefix yes |> ignore
                next prefix no |> ignore
                prefix
            | DecisionTree (decision, targets) ->
                let prefix = next uses decision

                for bound, body in targets do
                    walk (Option.map (fun vs -> bound @ vs) locals) prefix body |> ignore

                prefix
            | Let ((v, rhs, _), body) -> walk (bind v) (next uses rhs) body
            // Immediate application (including the generated task builder wrapper)
            // evaluates its argument and body in this execution.
            | Application (Lambda (v, body), _, [ arg ]) -> walk (bind v) (next uses arg) body
            | ObjectExpr (_, baseCall, members, interfaces) ->
                for m in members @ List.collect snd interfaces do
                    walk None Uses.Empty m.Body |> ignore

                next uses baseCall
            | Lambda (_, body) ->
                walk None Uses.Empty body |> ignore
                uses
            | FastIntegerForLoop (lo, hi, Lambda (v, body), _, _, _) -> walk (Some [ v ]) (next (next uses lo) hi) body
            | WhileLoop (guard, body, _) -> walk (Some []) (walk (Some []) uses guard) body
            | Call (receiver, f, _, _, args) when
                f.ApparentEnclosingEntity
                |> Option.bind _.TryFullName
                |> Option.exists builderMatches
                ->
                // Only control-flow arguments share the caller's history.
                // A function returned as data has its own execution scope.
                match f.DisplayName, args with
                | "While", [ guard ; body ] ->
                    let iteration state =
                        function
                        | Lambda (v, e) -> walk (Some [ v ]) state e
                        | e -> walk (Some []) state e

                    iteration (iteration uses guard) body
                | "For", [ items ; Lambda (v, body) ] -> walk (Some [ v ]) (next uses items) body
                | "Delay", [ Lambda (v, body) ] when startsImmediately receiver -> walk (bind v) uses body
                | ("Bind" | "BindReturn" | "Using" | "TryFinally" | "TryWith"), [ input ; Lambda (v, body) ] ->
                    walk (bind v) (next uses input) body
                | _ -> (uses, expr.ImmediateSubExpressions) ||> List.fold next
            | _ -> (uses, expr.ImmediateSubExpressions) ||> List.fold next

        let rec declaration =
            function
            | FSharpImplementationFileDeclaration.Entity (_, decls) -> List.iter declaration decls
            | FSharpImplementationFileDeclaration.MemberOrFunctionOrValue (_, _, body)
            | FSharpImplementationFileDeclaration.InitAction body -> walk None Uses.Empty body |> ignore

        List.iter declaration typedTree.Declarations

        [
            for KeyValue (v, site) in violations do
                let name = v.DisplayName
                let line = site.Range.StartLine

                let message =
                    if site.Conversion then
                        $"ValueTask '{name}' may be consumed multiple times. Convert it with AsTask once and reuse the resulting Task."
                    elif site.InLoop then
                        $"ValueTask '{name}' is awaited inside a loop at line {line}. "
                        + "ValueTask should only be awaited once as subsequent awaits produce undefined behavior. "
                        + "Consider using Task instead or restructure to await only once."
                    else
                        $"ValueTask '{name}' is awaited multiple times at line {line}. "
                        + "ValueTask should only be awaited once as subsequent awaits produce undefined behavior. "
                        + "Consider using Task instead or restructure to await only once."

                yield
                    {
                        Type = "ValueTaskAwaitAnalyzer"
                        Message = message
                        Code = Code
                        Severity = Severity.Warning
                        Range = site.Range
                        Fixes = []
                    }
        ]

    [<Literal>]
    let Name = "ValueTaskAwait"

    [<Literal>]
    let ShortDescription =
        "Detects repeated consumption of ValueTask, including AsTask and configured awaits"

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map analyze |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map analyze |> Option.defaultValue [] }
