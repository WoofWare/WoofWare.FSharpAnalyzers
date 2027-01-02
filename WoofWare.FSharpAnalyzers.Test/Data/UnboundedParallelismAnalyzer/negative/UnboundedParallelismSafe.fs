module UnboundedParallelismSafe

open System.Threading.Tasks

let existing (jobs : Task<int>[]) = Task.WhenAll jobs

let bounded (jobs : Async<int> seq) =
    Async.Parallel (jobs, maxDegreeOfParallelism = 3)

let fixedSize (a : Task) (b : Task) = Task.WhenAll (a, b)

let small a b = Async.Parallel [ a ; b ]

let capped (start : int -> Task<int>) xs =
    Task.WhenAll (Seq.map start (Seq.truncate 2 xs))
