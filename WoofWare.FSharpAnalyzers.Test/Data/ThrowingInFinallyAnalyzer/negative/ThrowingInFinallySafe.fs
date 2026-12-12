module ThrowingInFinallySafe

#nowarn "25"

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

let selective f =
    try
        f ()
    finally
        try
            ()
        with :? System.IO.IOException ->
            ()

let partial f =
    try
        f ()
    finally
        let deferred : int -> unit = failwithf "bad %d"
        ignore deferred

let generated () =
    try
        ()
    finally
        let (Some value) = Some 1

        match Some value with
        | Some _ -> ()
