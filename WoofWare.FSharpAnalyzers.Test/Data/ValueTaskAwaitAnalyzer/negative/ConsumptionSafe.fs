module ConsumptionSafe

open System.Threading.Tasks

let once (v : ValueTask<int>) =
    let t = v.AsTask ()

    task {
        let! a = t
        let! b = t
        return a + b
    }

let either flag (v : ValueTask) =
    if flag then v.AsTask () else v.AsTask ()

let fresh (items : ValueTask<int> option list) =
    task {
        for item in items do
            match item with
            | Some v ->
                let! _ = v
                ()
            | None -> ()
    }

let closure (v : ValueTask<int>) =
    task {
        let! _ = task { return fun () -> v.AsTask () }
        return! v
    }

let methods (v : ValueTask<int>) =
    let _ =
        { new System.IDisposable with
            member _.Dispose () = v.AsTask () |> ignore
        }

    v.AsTask ()

let cold (v : ValueTask) =
    let _ = async { return v.AsTask () }
    v.AsTask ()
