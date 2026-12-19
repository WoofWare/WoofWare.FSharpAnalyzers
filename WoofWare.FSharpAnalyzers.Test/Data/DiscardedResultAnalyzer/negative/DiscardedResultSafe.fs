module DiscardedResultSafe

let handle (r : Result<int, string>) =
    match r with
    | Ok _ -> ()
    | Error e -> failwith e

let other () =
    Some 42 |> ignore
    async { return (Ok 1 : Result<int, string>) } |> ignore

let quoted = <@ (Ok 1 : Result<int, string>) |> ignore @>
