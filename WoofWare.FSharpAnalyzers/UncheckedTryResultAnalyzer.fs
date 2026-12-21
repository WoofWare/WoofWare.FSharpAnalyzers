namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.Symbols
open FSharp.Compiler.Symbols.FSharpExprPatterns

[<RequireQualifiedAccess>]
module UncheckedTryResultAnalyzer =
    [<Literal>]
    let Name = "UncheckedTryResult"

    [<Literal>]
    let Code = "WOOF-TRY-RESULT"

    [<Literal>]
    let ShortDescription = "Check success before using Try method output"

    let private known (f : FSharpMemberOrFunctionOrValue) =
        match f.FullName with
        | "System.Int32.TryParse"
        | "System.Int64.TryParse"
        | "System.Boolean.TryParse"
        | "System.Decimal.TryParse"
        | "System.Double.TryParse"
        | "System.Guid.TryParse"
        | "System.DateTime.TryParse"
        | "System.Collections.Generic.Dictionary.TryGetValue"
        | "System.Collections.Generic.IDictionary.TryGetValue"
        | "System.Collections.Generic.IReadOnlyDictionary.TryGetValue"
        | "System.Collections.Concurrent.ConcurrentDictionary.TryGetValue"
        | "System.Collections.Concurrent.ConcurrentQueue.TryDequeue"
        | "System.Collections.Concurrent.ConcurrentQueue.TryPeek"
        | "System.Threading.Channels.ChannelReader.TryRead" -> true
        | _ -> false

    // F# packages the call and its out argument into a tuple. Require the same
    // local to be passed by address and returned as the second component.
    let private check expr =
        let rec receiver =
            function
            | Let ((v, _, _), body) when v.IsCompilerGenerated -> receiver body
            | call -> call

        let value =
            match expr with
            | Typed.Applied (_, body) -> body
            | _ -> expr

        match value with
        | Let ((output, DefaultValue _, _), NewTuple (_, [ first ; Value value ])) when value = output ->
            match receiver first with
            | Call (_, f, _, _, args) as call when
                known f
                && (
                    match List.tryLast args with
                    | Some (AddressOf (Value v)) -> v = output
                    | _ -> false
                )
                ->
                Some (
                    Typed.warning
                        Name
                        Code
                        call.Range
                        $"Check the success flag from {f.DisplayName} before using its output."
                )
            | _ -> None
        | _ -> None

    let private analyze tree =
        // For tuple destructuring prove that the second projection is the
        // only read of the generated pair, irrespective of binding order.
        let seen = System.Collections.Generic.HashSet<FSharpMemberOrFunctionOrValue>()
        let repeated = System.Collections.Generic.HashSet<FSharpMemberOrFunctionOrValue>()
        let projections = ResizeArray<FSharpMemberOrFunctionOrValue * Message>()

        let direct =
            Typed.collect
                (function
                | Value v ->
                    if not (seen.Add v) then
                        repeated.Add v |> ignore

                    None
                | Typed.Invocation (f, [ arg ]) when f.FullName = "Microsoft.FSharp.Core.Operators.snd" -> check arg
                | Let ((pair, arg, _), Let ((_, TupleGet (_, 1, Value v), _), _)) when
                    pair.IsCompilerGenerated && pair = v
                    ->
                    check arg |> Option.iter (fun m -> projections.Add (pair, m))
                    None
                | _ -> None)
                tree

        [
            yield! direct
            for pair, message in projections do
                if not (repeated.Contains pair) then
                    yield message
        ]
        |> List.sortBy (fun m -> m.Range.StartLine, m.Range.StartColumn)

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
