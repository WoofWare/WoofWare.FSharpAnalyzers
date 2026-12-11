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
    let private check =
        function
        | Let ((output, DefaultValue _, _), NewTuple (_, [ Call (_, f, _, _, args) as call ; Value value ])) when
            value = output && known f
            ->
            match List.tryLast args with
            | Some (AddressOf (Value v)) when v = output ->
                Some (
                    Typed.warning
                        Name
                        Code
                        call.Range
                        $"Check the success flag from {f.DisplayName} before using its output."
                )
            | _ -> None
        | _ -> None

    let rec private mentions pair =
        function
        | Value v -> v = pair
        | e -> e.ImmediateSubExpressions |> Seq.exists (mentions pair)

    let private analyze =
        Typed.collect (
            function
            | Call (None, f, _, _, [ arg ]) when f.FullName = "Microsoft.FSharp.Core.Operators.snd" -> check arg
            | Call (None, pipe, _, _, [ arg ; Lambda (x, Call (None, f, _, _, [ Value y ])) ]) when
                pipe.FullName = "Microsoft.FSharp.Core.Operators.(|>)"
                && x = y
                && f.FullName = "Microsoft.FSharp.Core.Operators.snd"
                ->
                check arg
            | Let ((pair, arg, _), Let ((_, TupleGet (_, 1, Value v), _), body)) when
                pair.IsCompilerGenerated && pair = v && not (mentions pair body)
                ->
                check arg
            | _ -> None
        )

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
