module DefaultCancellationTokenWarnings

open System.Threading
open System.Threading.Tasks

let wait (ct : CancellationToken) = Task.Delay (1, CancellationToken.None)

let fetch (client : System.Net.Http.HttpClient) (ct : CancellationToken) =
    client.GetAsync ("https://example.org", Unchecked.defaultof<CancellationToken>)

let nested () =
    let go (ct : CancellationToken) = Task.Delay (1, CancellationToken.None)
    go CancellationToken.None
