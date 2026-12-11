module ThrowingInFinallySafe

let handled f =
    try
        f ()
    finally
        try
            failwith "cleanup"
        with _ ->
            ()

let outside f =
    try
        failwith "bad"
    finally
        f ()

let deferred f =
    try
        f ()
    finally
        (fun () -> (failwith "later" : unit)) |> ignore
