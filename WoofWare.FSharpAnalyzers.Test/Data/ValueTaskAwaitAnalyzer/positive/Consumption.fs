module ConsumptionWarnings

open System.Threading.Tasks

let mixed (v : ValueTask<int>) =
    task {
        let! x = v.ConfigureAwait false
        let! y = v.AsTask ()
        return x + y
    }

let twice (v : ValueTask) = v.AsTask (), v.AsTask ()

let loop (v : ValueTask<int>) =
    task {
        let mutable n = 1

        while n > 0 do
            let! x = v.ConfigureAwait false
            n <- n - x
    }

let before (v : ValueTask<int>) =
    let _ = v.AsTask ()
    task { return! v }

let synchronous (v : ValueTask) =
    for _ in 1..4 do
        v.AsTask () |> ignore
