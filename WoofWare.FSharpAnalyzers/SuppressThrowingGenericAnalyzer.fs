namespace WoofWare.FSharpAnalyzers

open FSharp.Analyzers.SDK
open FSharp.Compiler.Symbols
open FSharp.Compiler.Symbols.FSharpExprPatterns
open FSharp.Compiler.Text

[<RequireQualifiedAccess>]
module SuppressThrowingGenericAnalyzer =

    [<Literal>]
    let Code = "WOOF-SUPPRESS-THROWING-GENERIC"

    let analyze (_ : ISourceText) (typedTree : FSharpImplementationFileContents) =
        let violations = ResizeArray<range>()
        let mask = int64 System.Threading.Tasks.ConfigureAwaitOptions.SuppressThrowing

        EnumFlags.walkWithBindings
            mask
            (fun facts expr ->
                match expr with
                | Call (Some _, f, _, _, [ options ]) when
                    f.CompiledName = "ConfigureAwait"
                    && (f.DeclaringEntity |> Option.bind _.TryFullName) = Some "System.Threading.Tasks.Task`1"
                    && options.Type.ErasedType.HasTypeDefinition
                    && options.Type.ErasedType.TypeDefinition.TryFullName =
                        Some "System.Threading.Tasks.ConfigureAwaitOptions"
                    && (facts 64 options).SomePathHas = Ternary.Yes
                    ->
                    violations.Add expr.Range
                | _ -> ()
            )
            typedTree

        violations
        |> Seq.map (fun range ->
            {
                Type = "SuppressThrowingGenericAnalyzer"
                Message =
                    "ConfigureAwaitOptions.SuppressThrowing is not supported with Task<TResult> as it may lead to "
                    + "returning an invalid TResult. Cast to non-generic Task before calling ConfigureAwait: "
                    + "(t :> Task).ConfigureAwait(ConfigureAwaitOptions.SuppressThrowing)"
                Code = Code
                Severity = Severity.Warning
                Range = range
                Fixes = []
            }
        )
        |> Seq.toList

    [<Literal>]
    let Name = "SuppressThrowingGeneric"

    [<Literal>]
    let ShortDescription =
        "Detects use of ConfigureAwaitOptions.SuppressThrowing with generic Task<T>"

    [<CliAnalyzer(Name, ShortDescription)>]
    let cliAnalyzer : Analyzer<CliContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze ctx.SourceText) |> Option.defaultValue [] }

    [<EditorAnalyzer(Name, ShortDescription)>]
    let editorAnalyzer : Analyzer<EditorContext> =
        fun ctx -> async { return ctx.TypedTree |> Option.map (analyze ctx.SourceText) |> Option.defaultValue [] }
