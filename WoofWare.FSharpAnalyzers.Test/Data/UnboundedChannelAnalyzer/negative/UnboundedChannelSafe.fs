module UnboundedChannelSafe

open System.Threading.Channels
let first () = Channel.CreateBounded<int> 10

type Other =
    static member CreateUnbounded () = 1

let second () = Other.CreateUnbounded ()
let quoted = <@ Channel.CreateUnbounded<int>() @>
