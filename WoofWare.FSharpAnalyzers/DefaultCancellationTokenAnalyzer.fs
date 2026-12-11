namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.Symbols
open FSharp.Compiler.Symbols.FSharpExprPatterns

[<RequireQualifiedAccess>]
module DefaultCancellationTokenAnalyzer =
    [<Literal>]
    let Name = "DefaultCancellationToken"

    [<Literal>]
    let Code = "WOOF-DEFAULT-CT"

    [<Literal>]
    let ShortDescription =
        "Check explicit non-cancellable tokens in functions receiving a token"

    let private token ty =
        Typed.typeName ty = Some "System.Threading.CancellationToken"

    // A generated continuation can bind a token even when no caller
    // supplied a token to the enclosing function.
    let private tokenParameter (v : FSharpMemberOrFunctionOrValue) =
        not v.IsCompilerGenerated && token v.FullType

    let private isDefault (expr : FSharpExpr) =
        token expr.Type
        && match expr with
           | Call (None, f, _, _, []) ->
               f.FullName = "System.Threading.CancellationToken.get_None"
               || f.FullName = "Microsoft.FSharp.Core.Operators.Unchecked.defaultof"
           | _ -> false

    let private analyze tree =
        let warnings = ResizeArray<Message>()

        let rec visit hasToken expr =
            match expr with
            | Quote _ -> ()
            | Lambda (v, body) -> visit (hasToken || tokenParameter v) body
            | _ ->
                match expr with
                | Call (_, f, _, _, args) when hasToken && f.IsMember ->
                    match Typed.typeName expr.Type with
                    | Some "System.Threading.Tasks.Task"
                    | Some "System.Threading.Tasks.Task`1"
                    | Some "System.Threading.Tasks.ValueTask"
                    | Some "System.Threading.Tasks.ValueTask`1" ->
                        match List.tryLast args with
                        | Some arg when
                            isDefault arg
                            && (f.CurriedParameterGroups
                                |> Seq.tryLast
                                |> Option.bind Seq.tryLast
                                |> Option.exists (fun p -> token p.Type))
                            ->
                            warnings.Add (
                                Typed.warning
                                    Name
                                    Code
                                    arg.Range
                                    "This call passes a non-cancellable token even though the enclosing function accepts one. Check whether cancellation should propagate."
                            )
                        | _ -> ()
                    | _ -> ()
                | _ -> ()

                expr.ImmediateSubExpressions |> Seq.iter (visit hasToken)

        Typed.walkBodies (fun _ groups body -> visit (groups |> List.concat |> List.exists tokenParameter) body) tree

        List.ofSeq warnings

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
