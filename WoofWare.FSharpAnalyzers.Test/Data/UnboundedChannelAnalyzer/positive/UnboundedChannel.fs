module UnboundedChannelWarnings

open System.Threading.Channels

let first () = Channel.CreateUnbounded<int>()

let second () =
    Channel.CreateUnbounded<string>(UnboundedChannelOptions ())
