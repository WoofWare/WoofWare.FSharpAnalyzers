module UncheckedWhenAnyWarnings

open System.Threading.Tasks

let race (a : Task) (b : Task) (ts : Task<int>[]) =
    task {
        let! _ = Task.WhenAny (a, b)
        let! _ = Task.WhenAny ts
        return ()
    }

let piped (ts : Task[]) =
    task {
        let! _ = ts |> Task.WhenAny
        return ()
    }
