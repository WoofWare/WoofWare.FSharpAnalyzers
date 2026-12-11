module AsyncUnderLockWarnings

open System.Threading.Tasks

let make gate (send : unit -> Task) =
    lock gate (fun () -> task { do! send () })

let cold gate =
    lock gate (fun () -> async { return 1 })
