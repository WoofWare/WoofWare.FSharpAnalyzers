module RecursiveTaskWarnings

open System.Threading.Tasks

let rec spin n : Task<int> =
    task { if n = 0 then return 0 else return! spin (n - 1) }

let rec repeat n : Task<unit> =
    backgroundTask {
        do! Task.Yield ()
        return! repeat (n + 1)
    }

let rec loop (a, b) : Task<int> =
    task {
        if a = 0 then
            return b
        else
            let next = a - 1, b + 1
            return! loop next
    }
