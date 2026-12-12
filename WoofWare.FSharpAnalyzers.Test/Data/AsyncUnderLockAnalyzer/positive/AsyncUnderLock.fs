module AsyncUnderLockWarnings

open System.Threading.Tasks

let make gate (send : unit -> Task) =
    lock gate (fun () -> task { do! send () })

let cold gate =
    lock gate (fun () -> async { return 1 })

let wrapped gate (send : unit -> Task) =
    lock
        gate
        (fun () ->
            printfn "start"
            task { do! send () } :> Task
        )

let piped gate =
    lock gate <| fun () -> async { return 1 }
