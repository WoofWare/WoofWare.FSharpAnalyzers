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

type DerivedTask (action : System.Action) =
    inherit Task (action)

let winner (a : Task) (b : Task) =
    task {
        let! _ = Task.WhenAny (a, b)
        return ()
    }

type StartedTask (action : System.Action) as self =
    inherit Task (action)
    do self.Start ()
