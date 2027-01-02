module UncheckedTryResultSafe

open System

let parse (s : string) =
    let ok, value = Int32.TryParse s
    if ok then Some value else None

let valid (s : string) = Int32.TryParse s |> fst

type Other () =
    member _.TryParse () = false, 3

let custom () = Other().TryParse() |> snd

let shadow (s : string) =
    let snd (ok, v) = if ok then Some v else None
    Int32.TryParse s |> snd

let checkedPair (s : string) =
    let ok, value = Int32.TryParse s
    value, ok
