module DefaultCancellationTokenSafe

open System.Threading
open System.Threading.Tasks

let noToken () = Task.Delay (1, CancellationToken.None)
let forward (ct : CancellationToken) = Task.Delay (1, ct)
let value (ct : CancellationToken) = CancellationToken.None
let other (ct : CancellationToken) = ct = CancellationToken.None

let payload (ct : CancellationToken) = Task.FromResult CancellationToken.None

let valueTask (ct : CancellationToken) =
    ValueTask.FromResult CancellationToken.None

let discard () =
    task {
        let! _ = Task.FromResult CancellationToken.None
        do! Task.Delay (1, CancellationToken.None)
    }

let local () =
    task {
        let! ct = Task.FromResult CancellationToken.None
        do! Task.Delay (1, CancellationToken.None)
        return ct
    }

let iterate (tokens : CancellationToken list) =
    task {
        for ct in tokens do
            do! Task.Delay (1, CancellationToken.None)
            ct.ThrowIfCancellationRequested ()
    }

let comprehensions (tokens : CancellationToken list) =
    let a = [ for ct in tokens -> Task.Delay (1, CancellationToken.None) ]
    let b = [| for ct in tokens -> Task.Delay (1, CancellationToken.None) |]
    let c = seq { for ct in tokens -> Task.Delay (1, CancellationToken.None) }
    a, b, c
