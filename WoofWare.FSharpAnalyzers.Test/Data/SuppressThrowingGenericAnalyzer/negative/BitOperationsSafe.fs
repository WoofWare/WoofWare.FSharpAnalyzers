module BitOperationsSafe

open System.Threading.Tasks

let removed (t : Task<int>) =
    let flags =
        ConfigureAwaitOptions.SuppressThrowing &&& ConfigureAwaitOptions.ForceYielding

    t.ConfigureAwait flags

let conditional flag (t : Task<int>) =
    let flags =
        if flag then
            ConfigureAwaitOptions.None
        else
            ConfigureAwaitOptions.SuppressThrowing

    if flag then
        t.ConfigureAwait flags
    else
        t.ConfigureAwait false
