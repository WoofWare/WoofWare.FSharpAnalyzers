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
