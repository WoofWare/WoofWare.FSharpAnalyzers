module ThrowingInFinallyWarnings

let run f =
    try
        f ()
    finally
        failwith "cleanup failed"

let conditional f bad =
    try
        f ()
    finally
        if bad then
            invalidOp "cleanup"

let piped f =
    try
        f ()
    finally
        System.Exception () |> raise

let explicitFailure () =
    try
        ()
    finally
        raise (MatchFailureException ("file", 1, 0))
