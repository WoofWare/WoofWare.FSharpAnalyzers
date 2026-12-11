module DefaultCancellationTokenSafe

open System.Threading
open System.Threading.Tasks

let noToken () = Task.Delay (1, CancellationToken.None)
let forward (ct : CancellationToken) = Task.Delay (1, ct)
let value (ct : CancellationToken) = CancellationToken.None
let other (ct : CancellationToken) = ct = CancellationToken.None
