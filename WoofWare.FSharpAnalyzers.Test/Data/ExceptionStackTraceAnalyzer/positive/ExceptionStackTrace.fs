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

let log f =
    try
        f ()
    with ex ->
        let message = ex.Message
        printfn "%s" message
        raise ex
