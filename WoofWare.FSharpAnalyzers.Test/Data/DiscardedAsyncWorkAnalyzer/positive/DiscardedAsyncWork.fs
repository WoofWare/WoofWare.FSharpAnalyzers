module DiscardedAsyncWorkWarnings

open System.Threading.Tasks

let dropped (send : unit -> Task) (pending : ValueTask<int>) =
    send () |> ignore
    ignore (task { return 1 })
    let _ = pending
    async { return 42 } |> ignore
    backgroundTask { return 1 } |> ignore

let nested () =
    task {
        let! _ = Task.Factory.StartNew (fun () -> Task.Delay 10)
        let! _inner = Task.FromResult (Task.Delay 1)
        return ()
    }

let constructed () = new Task (fun () -> ()) |> ignore
