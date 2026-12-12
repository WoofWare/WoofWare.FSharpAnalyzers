module DiscardedResultWarnings

open System.Threading.Tasks

let save () : Result<unit, string> = Error "failed"

let drop () =
    save () |> ignore
    ignore (Ok 42 : Result<int, string>)
    let _ = save ()

    task {
        let! _ = Task.FromResult (Error "failed" : Result<unit, string>)
        return ()
    }

let dropAsync () =
    async {
        let! _ = async.Return (Error "failed" : Result<unit, string>)
        return ()
    }

let named () =
    async {
        let! _outcome = async.Return (Error "failed" : Result<unit, string>)
        return ()
    }

let namedTask () =
    task {
        let! _outcome = Task.FromResult (Error "failed" : Result<unit, string>)
        return ()
    }

let generalized () =
    let _ = Error "failed"
    let _ = Ok 42
    ()
