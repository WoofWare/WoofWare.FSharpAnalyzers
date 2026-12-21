module ExceptionStackTraceSafe

let run f =
    try
        f ()
    with _ ->
        reraise ()

let wrap f =
    try
        f ()
    with ex ->
        raise (System.Exception ("outer", ex))

let deferred f =
    try
        f ()
    with ex ->
        fun () -> raise ex

let inside f =
    task {
        try
            return f ()
        with ex ->
            return raise ex
    }
