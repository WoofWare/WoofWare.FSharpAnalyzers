module UncheckedWhenAnySafe

open System.Threading.Tasks

let race (a : Task) (b : Task) =
    task {
        let! winner = Task.WhenAny (a, b)
        do! winner
        let! _ = Task.WhenAll [| Task.FromResult 1 |]
        return ()
    }
