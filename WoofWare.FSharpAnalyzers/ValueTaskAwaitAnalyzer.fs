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
    let private consumption =
        function
        | Call (Some (Local v), f, _, _, []) when f.CompiledName = "AsTask" -> Some (v, true)
        | Call (_, f, _, _, work :: _) when isBindOrReturnFrom f -> awaited work |> Option.map (fun v -> v, false)
        | _ -> None

    type private Uses = Dictionary<FSharpMemberOrFunctionOrValue, ResizeArray<Use>>

    let analyze (typedTree : FSharpImplementationFileContents) =
        let scopes = ResizeArray<Uses>()

        let scope () =
            let uses = Uses ()
            scopes.Add uses
            uses

        // Keep alternatives and deferred user functions separate. This trades
        // detection across a join for never adding the counts of sibling arms.
        let rec walk (uses : Uses) loopLocals (expr : FSharpExpr) =
            let nested = walk uses loopLocals
            let separate body = walk (scope ()) loopLocals body

            match consumption expr with
            | Some (v, conversion) ->
                let inLoop =
                    loopLocals
                    |> Option.exists (fun (locals : FSharpMemberOrFunctionOrValue list) -> not (List.contains v locals))

                if not (uses.ContainsKey v) then
                    uses.[v] <- ResizeArray ()

                uses.[v].Add
                    {
                        Range = expr.Range
                        InLoop = inLoop
                        Conversion = conversion
                    }
            | None -> ()

            match expr with
            | Quote _ -> ()
            | IfThenElse (cond, yes, no) ->
                nested cond
                separate yes
                separate no
            | DecisionTree (decision, targets) ->
                nested decision

                for _, body in targets do
                    separate body
            | Let ((v, rhs, _), body) ->
                nested rhs

                let locals =
                    if isValueTaskType v.FullType then
                        loopLocals |> Option.map (fun vs -> v :: vs)
                    else
                        loopLocals

                walk uses locals body
            | Lambda (_, body) -> walk (scope ()) None body
            | Call (_, f, _, _, args) when
                f.ApparentEnclosingEntity
                |> Option.bind _.TryFullName
                |> Option.exists builderMatches
                ->
                let loop = f.DisplayName = "For" || f.DisplayName = "While"

                for arg in args do
                    match arg with
                    | Lambda (v, body) when loop -> walk uses (Some [ v ]) body
                    | Lambda (_, body) -> nested body
                    | _ -> nested arg
            | _ -> expr.ImmediateSubExpressions |> Seq.iter nested

        let rec declaration =
            function
            | FSharpImplementationFileDeclaration.Entity (_, decls) -> List.iter declaration decls
            | FSharpImplementationFileDeclaration.MemberOrFunctionOrValue (_, _, body)
            | FSharpImplementationFileDeclaration.InitAction body -> walk (scope ()) None body

        List.iter declaration typedTree.Declarations

        scopes
        |> Seq.collect (fun uses -> uses :> seq<_>)
        |> Seq.choose (fun kvp ->
            let varName = kvp.Key.DisplayName
            let awaits = kvp.Value

            // Check if any await is in a loop
            let hasLoopAwait = awaits |> Seq.exists (fun a -> a.InLoop)

            // For loop awaits, we only have one entry but it represents multiple executions
            // For non-loop awaits, we need at least 2 entries
            let isViolation = hasLoopAwait || awaits.Count > 1

            if isViolation then
                // Report at the location of the await (first one for loop case, last one for multiple awaits)
                let reportRange =
                    if hasLoopAwait then
                        awaits.[0].Range
                    else
                        awaits.[awaits.Count - 1].Range

                let message =
                    if awaits |> Seq.exists _.Conversion then
                        $"ValueTask '{varName}' may be consumed multiple times. Convert it with AsTask once and reuse the resulting Task."
                    elif hasLoopAwait then
                        // Get unique line numbers and sort them for loop case
                        let uniqueLines =
                            awaits
                            |> Seq.filter (fun a -> a.InLoop)
                            |> Seq.map (fun a -> a.Range.StartLine)
                            |> Seq.distinct
                            |> Seq.sort
                            |> Seq.map string
                            |> String.concat ", "

                        let lineCount =
                            awaits
                            |> Seq.filter (fun a -> a.InLoop)
                            |> Seq.map (fun a -> a.Range.StartLine)
                            |> Seq.distinct
                            |> Seq.length

                        let lineWord = if lineCount = 1 then "line" else "lines"

                        $"ValueTask '{varName}' is awaited inside a loop at {lineWord} {uniqueLines}. "
                        + "ValueTask should only be awaited once as subsequent awaits produce undefined behavior. "
                        + "Consider using Task instead or restructure to await only once."
                    else
                        // For non-loop case, only report the last await's line
                        let lastLine = awaits.[awaits.Count - 1].Range.StartLine

                        $"ValueTask '{varName}' is awaited multiple times at line {lastLine}. "
                        + "ValueTask should only be awaited once as subsequent awaits produce undefined behavior. "
                        + "Consider using Task instead or restructure to await only once."

                Some
                    {
                        Type = "ValueTaskAwaitAnalyzer"
                        Message = message
                        Code = Code
                        Severity = Severity.Warning
                        Range = reportRange
                        Fixes = []
                    }
            else
                None
        )
        |> Seq.toList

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
