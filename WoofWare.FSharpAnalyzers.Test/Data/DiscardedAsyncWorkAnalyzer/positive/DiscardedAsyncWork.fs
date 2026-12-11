module DiscardedAsyncWorkWarnings

open System.Threading.Tasks

let dropped (send : unit -> Task) (pending : ValueTask<int>) =
    send () |> ignore
    ignore (Task.FromResult 1)
    let _ = pending
    async { return 42 } |> ignore
    ValueTask () |> ignore

let nested () =
    task {
        let! _ = Task.Factory.StartNew (fun () -> Task.Delay 10)
        let! _inner = Task.FromResult (Task.FromResult 1)
        return ()
    }

let constructed () = new Task (fun () -> ()) |> ignore
