module UncheckedSemaphoreWaitWarnings

open System.Threading

let timed (gate : SemaphoreSlim) (ct : CancellationToken) =
    gate.Wait 0 |> ignore
    ignore (gate.Wait (System.TimeSpan.Zero, ct))
    let _ = gate.Wait (10, ct)

    task {
        let! _ = gate.WaitAsync (0, ct)
        let! _ = gate.WaitAsync System.TimeSpan.Zero
        return ()
    }
