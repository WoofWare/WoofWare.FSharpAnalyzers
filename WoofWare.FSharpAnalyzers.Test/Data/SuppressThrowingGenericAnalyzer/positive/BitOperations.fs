module BitOperationsWarnings

open System.Threading.Tasks

let bad (t : Task<int>) =
    let suppress = ConfigureAwaitOptions.SuppressThrowing
    let flags = suppress ||| ConfigureAwaitOptions.ForceYielding
    t.ConfigureAwait flags
