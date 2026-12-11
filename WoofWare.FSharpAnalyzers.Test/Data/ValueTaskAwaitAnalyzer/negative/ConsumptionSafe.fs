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
