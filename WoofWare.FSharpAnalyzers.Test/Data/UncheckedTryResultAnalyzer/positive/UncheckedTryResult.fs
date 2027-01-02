module UncheckedTryResultWarnings

open System
open System.Collections.Generic
open System.Collections.Concurrent
open System.Threading.Channels

let parse (s : string) = Int32.TryParse s |> snd

let lookup (d : Dictionary<int, string>) =
    let _, value = d.TryGetValue 1
    value

let pop (q : ConcurrentQueue<int>) = snd (q.TryDequeue ())
let peek (q : ConcurrentQueue<int>) = q.TryPeek () |> snd
let read (c : ChannelReader<int>) = snd (c.TryRead ())

let piped (s : string) = s |> Int32.TryParse |> snd
