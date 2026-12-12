namespace System.Threading

module SemaphoreSlim =
    type System.Threading.SemaphoreSlim with

        member _.Wait (_label : string) = true

    let unrelated (gate : System.Threading.SemaphoreSlim) = gate.Wait "label" |> ignore
