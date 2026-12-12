module UncheckedSemaphoreWaitSafe

open System.Threading

let checkedWait (gate : SemaphoreSlim) (ct : CancellationToken) =
    gate.Wait ()
    gate.Wait ct
    let ok = gate.Wait 10

    task {
        do! gate.WaitAsync ct
        let! acquired = gate.WaitAsync (0, ct)
        return ok && acquired
    }

let quoted (gate : SemaphoreSlim) = <@ gate.Wait 10 |> ignore @>

let shadow (gate : SemaphoreSlim) =
    let ignore result =
        if not result then
            failwith "timeout"

    gate.Wait 0 |> ignore

let infinite (gate : SemaphoreSlim) =
    gate.Wait Timeout.Infinite |> ignore

    task {
        let! _ = gate.WaitAsync Timeout.InfiniteTimeSpan
        return ()
    }
