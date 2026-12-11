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

type O = ConfigureAwaitOptions

let opaque b (t : Task<int>) =
    let flags = if b then O.SuppressThrowing else O.None

    if not (flags.HasFlag O.SuppressThrowing) then
        t.ConfigureAwait (flags ||| O.ForceYielding)
    else
        t.ConfigureAwait false

let guarded b (t : Task<int>) choice =
    let opts = if b then O.SuppressThrowing else O.None
    let flags = opts ||| O.ForceYielding

    match choice with
    | Some 1 when not b -> t.ConfigureAwait flags
    | _ -> t.ConfigureAwait false
