namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.Symbols
open FSharp.Compiler.Symbols.FSharpExprPatterns

[<RequireQualifiedAccess>]
module TimeBasedDurationAnalyzer =
    [<Literal>]
    let Name = "TimeBasedDuration"

    [<Literal>]
    let Code = "WOOF-WALL-CLOCK"

    [<Literal>]
    let ShortDescription = "Detect elapsed time computed from two wall-clock samples"

    let private clock =
        function
        | Call (None, f, _, _, []) ->
            match f.FullName with
            | "System.DateTime.get_UtcNow"
            | "System.DateTime.get_Now"
            | "System.DateTimeOffset.get_UtcNow"
            | "System.DateTimeOffset.get_Now" -> Some f
            | _ -> None
        | _ -> None

    let private analyze tree =
        let warnings = ResizeArray<Message>()

        let remember clocks (v : FSharpMemberOrFunctionOrValue, rhs, _) =
            match clock rhs with
            | Some getter when not v.IsMutable -> (v, getter) :: clocks
            | _ -> clocks

        let rec walk clocks expr =
            match expr with
            | Quote _ -> ()
            | Let (((_, rhs, _) as binding), body) ->
                walk clocks rhs
                walk (remember clocks binding) body
            | LetRec (bindings, body) ->
                let inner = List.fold remember clocks bindings

                for _, rhs, _ in bindings do
                    walk inner rhs

                walk inner body
            | Call (None, op, _, _, [ now ; Value start ]) when
                op.FullName = "Microsoft.FSharp.Core.Operators.(-)"
                || op.FullName = "Microsoft.FSharp.Core.Operators.Checked.(-)"
                ->
                match clock now with
                | Some getter when List.contains (start, getter) clocks ->
                    warnings.Add (
                        Typed.warning
                            Name
                            Code
                            expr.Range
                            "Wall-clock time can jump. For elapsed time use Stopwatch.GetTimestamp and Stopwatch.GetElapsedTime."
                    )
                | _ -> walk clocks now
            | _ -> expr.ImmediateSubExpressions |> Seq.iter (walk clocks)

        Typed.walkBodies (fun _ _ -> walk []) tree
        warnings |> Seq.distinctBy _.Range |> Seq.toList

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
