# Working on WoofWare.FSharpAnalyzers

For each diagnostic change, cover both a triggering F# example and a nearby non-triggering example in `WoofWare.FSharpAnalyzers.Test`.

Read [CLAUDE.md](CLAUDE.md) for the project conventions and detailed commands.

Run these checks from the repository root.

```sh
nix develop -c dotnet build
nix develop -c dotnet test
```
