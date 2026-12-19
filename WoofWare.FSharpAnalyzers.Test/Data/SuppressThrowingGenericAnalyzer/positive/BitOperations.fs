module BitOperationsWarnings

open System.Threading.Tasks

let bad (t : Task<int>) =
    let suppress = ConfigureAwaitOptions.SuppressThrowing
    let flags = suppress ||| ConfigureAwaitOptions.ForceYielding
    t.ConfigureAwait flags

type O = ConfigureAwaitOptions

let inlineLet (t : Task<int>) =
    t.ConfigureAwait (let s = O.SuppressThrowing in s ||| O.ForceYielding)

let complement (t : Task<int>) =
    t.ConfigureAwait ((O.SuppressThrowing ||| O.ForceYielding) &&& (~~~O.ForceYielding))

let guarded b c (t : Task<int>) =
    if b && (b = c) then
        t.ConfigureAwait O.SuppressThrowing
    else
        t.ConfigureAwait false

let unconditional b c (t : Task<int>) =
    let extra = if b && (b = c) then O.ForceYielding else O.None
    t.ConfigureAwait (O.SuppressThrowing ||| extra)
