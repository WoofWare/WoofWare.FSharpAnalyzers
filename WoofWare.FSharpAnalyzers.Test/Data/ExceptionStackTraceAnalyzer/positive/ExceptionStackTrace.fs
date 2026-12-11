module ExceptionStackTraceWarnings

let run f =
    try
        f ()
    with ex ->
        raise ex

let logged f =
    try
        f ()
    with e ->
        printfn "%O" e
        raise e
