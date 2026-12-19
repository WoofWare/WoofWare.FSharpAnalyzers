namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.Symbols
open FSharp.Compiler.Symbols.FSharpExprPatterns

[<RequireQualifiedAccess>]
module RecursiveTaskAnalyzer =
    [<Literal>]
    let Name = "RecursiveTask"

    [<Literal>]
    let Code = "WOOF-RECURSIVE-TASK"

    [<Literal>]
    let ShortDescription = "Detect direct recursion through task return!"

    let private taskBuilder (v : FSharpMemberOrFunctionOrValue) =
        match Typed.typeName v.FullType with
        | Some "Microsoft.FSharp.Control.TaskBuilder"
        | Some "Microsoft.FSharp.Control.BackgroundTaskBuilder" -> v.IsCompilerGenerated
        | _ -> false

    let rec private returned =
        function
        | Coerce (_, body) -> returned body
        | Let ((v, _, _), body) when v.IsCompilerGenerated -> returned body
        | e -> e

    let private analyze tree =
        let warnings = ResizeArray<Message>()

        let rec visit enclosing expr =
            let walk = visit enclosing

            match expr with
            | Quote _
            | Lambda _
            | ObjectExpr _ -> ()
            // Enter only the built-in task's generated continuation lambdas.
            | Application (Lambda (builder, body), _, _) when taskBuilder builder -> walk body
            | Call (Some (Value builder), f, _, _, args) when taskBuilder builder ->
                match f.DisplayName, args with
                | "ReturnFrom", [ work ] ->
                    match returned work with
                    | Typed.Invocation (callee, _) as call when callee = enclosing ->
                        warnings.Add (
                            Typed.warning
                                Name
                                Code
                                call.Range
                                "Recursive return! in a task can grow the stack or retain a chain of tasks. Consider a loop."
                        )
                    | _ -> ()
                | _ -> ()

                // Only the builder's control-flow lambdas execute here.
                // Functions supplied to Return are values, not continuations.
                match f.DisplayName, args with
                | ("Delay" | "While" | "For" | "Bind" | "Using" | "TryWith" | "TryFinally"), _ ->
                    for arg in args do
                        match arg with
                        | Lambda (_, body) -> walk body
                        | _ -> walk arg
                | _ -> List.iter walk args
            | _ -> expr.ImmediateSubExpressions |> Seq.iter walk

        Typed.walkBodies
            (fun enclosing _ body ->
                match enclosing with
                | Some v when
                    not v.IsMember
                    && (
                        match Typed.typeName v.ReturnParameter.Type with
                        | Some "System.Threading.Tasks.Task"
                        | Some "System.Threading.Tasks.Task`1" -> true
                        | _ -> false
                    )
                    ->
                    visit v body
                | _ -> ()
            )
            tree

        warnings |> Seq.distinctBy _.Range |> Seq.toList

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze) |> Option.defaultValue [] }
