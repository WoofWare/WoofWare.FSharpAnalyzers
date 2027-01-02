module DefaultCancellationTokenWarnings

open System.Threading
open System.Threading.Tasks

let wait (ct : CancellationToken) = Task.Delay (1, CancellationToken.None)

let fetch (client : System.Net.Http.HttpClient) (ct : CancellationToken) =
    client.GetAsync ("https://example.org", Unchecked.defaultof<CancellationToken>)

let nested () =
    let go (ct : CancellationToken) = Task.Delay (1, CancellationToken.None)
    go CancellationToken.None

let wildcard (_ : CancellationToken) = Task.Delay (1, CancellationToken.None)

let tupled () =
    let go (n : int, ct : CancellationToken) = Task.Delay (n, CancellationToken.None)
    go (1, CancellationToken.None)

type Runner =
    abstract Run : CancellationToken -> Task

let runner () =
    { new Runner with
        member _.Run ct = Task.Delay (1, CancellationToken.None)
    }
