module DiscardedAsyncWorkWarnings

open System.Threading.Tasks

let dropped (send : unit -> Task) (pending : ValueTask<int>) =
    send () |> ignore
    ignore (Task.FromResult 1)
    let _ = pending
    async { return 42 } |> ignore
    ValueTask () |> ignore
