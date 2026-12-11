module UnboundedParallelismWarnings

open System.Threading.Tasks

let all (start : int -> Task<int>) xs = Task.WhenAll (Seq.map start xs)
let parallelJobs (jobs : Async<int> seq) = Async.Parallel jobs
