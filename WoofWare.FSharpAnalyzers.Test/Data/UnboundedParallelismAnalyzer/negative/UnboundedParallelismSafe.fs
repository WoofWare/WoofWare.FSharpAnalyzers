module UnboundedParallelismSafe

open System.Threading.Tasks

let existing (jobs : Task<int>[]) = Task.WhenAll jobs

let bounded (jobs : Async<int> seq) =
    Async.Parallel (jobs, maxDegreeOfParallelism = 3)

let fixedSize (a : Task) (b : Task) = Task.WhenAll (a, b)
