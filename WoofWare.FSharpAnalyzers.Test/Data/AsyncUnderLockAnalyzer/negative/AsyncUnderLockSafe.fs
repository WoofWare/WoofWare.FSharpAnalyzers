module AsyncUnderLockSafe

open System.Threading.Tasks
let existing gate (work : Task) = lock gate (fun () -> work)
let sync gate = lock gate (fun () -> 42)

let shadow gate =
    let lock _ f = f ()
    lock gate (fun () -> async { return 1 })
