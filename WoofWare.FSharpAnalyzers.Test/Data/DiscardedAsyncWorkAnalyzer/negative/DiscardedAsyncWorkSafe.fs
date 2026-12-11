module DiscardedAsyncWorkSafe

open System.Threading.Tasks

let observed (send : unit -> Task) =
    task {
        do! send ()
        let! _ = Task.FromResult 1
        return ()
    }

let returned () = async { return 42 }
let data = <@ Task.FromResult 1 |> ignore @>

let shadow () =
    let ignore (t : Task<int>) = t.IsCompleted
    Task.FromResult 1 |> ignore
