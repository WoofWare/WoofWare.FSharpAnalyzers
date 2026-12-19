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

    // The outer async expression constructs a cold workflow. Delay calls
    // *inside* that workflow implement its control flow, including while.
    let private coldBuilder (v : FSharpMemberOrFunctionOrValue) =
        v.IsCompilerGenerated
        && v.FullType.HasTypeDefinition
        && match v.FullType.TypeDefinition.TryFullName with
           | Some "Microsoft.FSharp.Control.AsyncBuilder"
           | Some "Microsoft.FSharp.Control.FSharpAsyncBuilder" -> true
           | _ -> false

    let private controlBuilder =
        function
        | Some (Value v) when v.IsCompilerGenerated && v.FullType.HasTypeDefinition ->
            v.FullType.TypeDefinition.TryFullName |> Option.exists builderMatches
        | _ -> false

    // Only peel a lambda that is actually applied. For other expressions
    // the ordinary traversal retains F#'s function/argument evaluation order.
    let private (|Immediate|_|) =
        function
        | Application ((Lambda _ as fn), _, (_ :: _ as args)) -> Some (fn, args)
        | Call (None, f, _, _, [ x ; (Lambda _ as fn) ]) when f.FullName = "Microsoft.FSharp.Core.Operators.(|>)" ->
            Some (fn, [ x ])
        | Call (None, f, _, _, [ (Lambda _ as fn) ; x ]) when f.FullName = "Microsoft.FSharp.Core.Operators.(<|)" ->
            Some (fn, [ x ])
        | _ -> None

    let private materialises (f : FSharpMemberOrFunctionOrValue) =
        f.FullName = "Microsoft.FSharp.Collections.Seq.toList"
        || f.FullName = "Microsoft.FSharp.Collections.Seq.toArray"

    type private Uses = System.Collections.Immutable.ImmutableDictionary<FSharpMemberOrFunctionOrValue, Use>

    let analyze (typedTree : FSharpImplementationFileContents) =
        let violations = Dictionary<FSharpMemberOrFunctionOrValue, Use>()

        let consume locals (uses : Uses) (v : FSharpMemberOrFunctionOrValue) conversion location =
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

        let bind locals v =
            locals |> Option.map (fun bound -> v :: bound)

        // Each branch inherits the uses on the way in, never its sibling's.
        // After a join keep only the prefix. This deliberately misses some
        // paths instead of assuming which branch was taken.
        let rec walk locals (uses : Uses) (expr : FSharpExpr) : Uses =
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
            | Let ((v, rhs, _), body) -> walk (bind locals v) (next uses rhs) body
            | Immediate (Lambda (v, Call (None, f, _, _, [ Value p ])), [ xs ]) when v = p && materialises f ->
                enumerate locals uses xs
            | Immediate (fn, args) -> invoke walk locals uses fn args
            | Call (Some (Local v), f, _, _, []) when f.CompiledName = "AsTask" -> consume locals uses v true expr.Range
            | Call (None, f, _, _, [ xs ]) when materialises f -> enumerate locals uses xs
            | ObjectExpr (_, baseCall, members, interfaces) ->
                for m in members @ List.collect snd interfaces do
                    walk None Uses.Empty m.Body |> ignore

                next uses baseCall
            | Lambda (_, body) ->
                walk None Uses.Empty body |> ignore
                uses
            | FastIntegerForLoop (lo, hi, Lambda (v, body), _, _, _) -> walk (Some [ v ]) (next (next uses lo) hi) body
            | WhileLoop (guard, body, _) -> walk (Some []) (walk (Some []) uses guard) body
            | Call (receiver, f, _, _, args) when controlBuilder receiver ->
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
                | "Delay", [ Lambda (v, body) ] -> walk (bind locals v) uses body
                | "Bind", [ input ; Lambda (v, body) ] -> walk (bind locals v) (awaitWork locals uses input) body
                | "ReturnFrom", [ input ] -> awaitWork locals uses input
                | ("BindReturn" | "Using" | "TryFinally" | "TryWith"), [ input ; Lambda (v, body) ] ->
                    walk (bind locals v) (next uses input) body
                | _ -> (uses, expr.ImmediateSubExpressions) ||> List.fold next
            | _ -> (uses, expr.ImmediateSubExpressions) ||> List.fold next

        // Apply exactly as many lambdas as there are arguments. The ordinary
        // lambda case isolates any remaining (partially applied) function.
        and invoke finish locals uses fn args =
            let state = (uses, args) ||> List.fold (walk locals)

            let rec run bound fn inputs =
                match fn, inputs with
                | Lambda (v, body), _ :: _ when coldBuilder v ->
                    walk None Uses.Empty body |> ignore
                    state
                | Lambda (v, body), _ :: rest -> run (bind bound v) body rest
                | _, [] -> finish bound state fn
                | _ -> walk bound state fn

            run locals fn args

        // Await each operand once, in source order. AsTask is a consumption
        // during evaluation, whereas ConfigureAwait consumes only on await.
        and awaitWork locals uses work =
            match work with
            | Immediate (fn, args) -> invoke awaitWork locals uses fn args
            | Call (receiver, f, _, _, [ left ; right ]) when f.DisplayName = "MergeSources" && controlBuilder receiver ->
                awaitWork locals (awaitWork locals uses left) right
            | _ ->
                match awaited work with
                | Some v -> consume locals (walk locals uses work) v false work.Range
                | None -> walk locals uses work

        // Follow sequence combinators only when their result is materialised.
        // A mapping function returns an element. A collector returns a sequence
        // which the materialiser also enumerates.
        and enumerate locals uses xs =
            match xs with
            | Coerce (_, inner) -> enumerate locals uses inner
            | Let ((v, rhs, _), body) -> enumerate (bind locals v) (walk locals uses rhs) body
            | Sequential (first, rest) -> enumerate locals (walk locals uses first) rest
            | Call (None, f, _, _, args) ->
                match f.FullName, args with
                | "Microsoft.FSharp.Core.Operators.seq", [ source ] -> enumerate locals uses source
                | "Microsoft.FSharp.Collections.Seq.delay", [ Lambda (v, body) ] -> enumerate (bind locals v) uses body
                | "Microsoft.FSharp.Collections.Seq.append", [ a ; b ] -> enumerate locals (enumerate locals uses a) b
                | "Microsoft.FSharp.Collections.Seq.map", [ Lambda (v, body) ; source ] ->
                    walk (Some [ v ]) (enumerate locals uses source) body
                | "Microsoft.FSharp.Collections.Seq.collect", [ Lambda (v, body) ; source ] ->
                    enumerate (Some [ v ]) (enumerate locals uses source) body
                | _ -> walk locals uses xs
            | _ -> walk locals uses xs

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
