module ConsumptionWarnings

open System.Threading.Tasks

let mixed (v : ValueTask<int>) =
    task {
        let! x = v.ConfigureAwait false
        let! y = v.AsTask ()
        return x + y
    }

let twice (v : ValueTask) = v.AsTask (), v.AsTask ()
