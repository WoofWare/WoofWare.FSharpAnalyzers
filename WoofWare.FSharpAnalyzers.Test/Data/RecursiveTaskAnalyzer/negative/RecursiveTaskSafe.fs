module RecursiveTaskSafe

open System.Threading.Tasks

let rec safe n =
    async { if n = 0 then return 1 else return! safe (n - 1) }

let forward n = task { return! Task.FromResult n }

let shadow n =
    let shadow x = Task.FromResult x
    task { return! shadow n }

let mutable next : unit -> Task<unit> = fun () -> Task.FromResult ()

let rec install () : Task<unit> =
    task { next <- fun () -> task { return! install () } }
