module DiscardedResultWarnings

open System.Threading.Tasks

let save () : Result<unit, string> = Error "failed"

let drop () =
    save () |> ignore
    ignore (Ok 42 : Result<int, string>)
    let _ = save ()

    task {
        let! _ = Task.FromResult (save ())
        return ()
    }

let dropAsync () =
    async {
        let! _ = async.Return (save ())
        return ()
    }

let named () =
    async {
        let! _outcome = async.Return (save ())
        return ()
    }

let namedTask () =
    task {
        let! _outcome = Task.FromResult (save ())
        return ()
    }

let generalized () =
    let _ = Error "failed"
    let _ = Ok 42
    ()
