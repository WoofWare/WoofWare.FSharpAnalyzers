namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.Symbols
open FSharp.Compiler.Symbols.FSharpExprPatterns

[<RequireQualifiedAccess>]
module ExceptionStackTraceAnalyzer =
    [<Literal>]
    let Name = "ExceptionStackTrace"

    [<Literal>]
    let Code = "WOOF-RETHROW"

    [<Literal>]
    let ShortDescription =
        "Preserve the original stack when rethrowing a caught exception"

    // Restrict the recommendation to a direct handler tail in ordinary code.
    // Crossing a lambda (including a delayed computation) can make reraise illegal.
    let rec private tail caught =
        function
        | LetRec (_, rest)
        | Let (_, rest)
        | Sequential (_, rest)
        | TryFinally (rest, _, _, _) -> tail caught rest
        | (Typed.Invocation (f, [ Value v ]) as call) when
            v = caught
            && f.FullName = "Microsoft.FSharp.Core.Operators.raise"
            && (
                match call with
                | Typed.Pipe (Value input, Lambda (arg, Call (_, _, _, _, [ Value forwarded ]))) ->
                    input = caught && arg = forwarded
                | Call (None, op, _, _, [ _ ]) -> op = f
                | _ -> false
            )
            ->
            Some (
                Typed.warning Name Code call.Range "Use reraise () here to preserve the original exception stack trace."
            )
        | _ -> None

    let private analyze tree =
        let warnings = ResizeArray<Message>()

        let rec visit expr =
            match expr with
            | Quote _
            | Lambda _ -> ()
            | ObjectExpr (_, baseCall, members, interfaces) ->
                visit baseCall

                for m in members @ List.collect snd interfaces do
                    visit m.Body
            | FastIntegerForLoop (first, last, Lambda (_, body), _, _, _) -> List.iter visit [ first ; last ; body ]
            | TryWith (body, _, _, caught, handler, _, _) ->
                tail caught handler |> Option.iter warnings.Add
                visit body
                visit handler
            | _ -> expr.ImmediateSubExpressions |> Seq.iter visit

        Typed.walkBodies (fun _ _ -> visit) tree
        warnings |> Seq.distinctBy _.Range |> Seq.toList

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
