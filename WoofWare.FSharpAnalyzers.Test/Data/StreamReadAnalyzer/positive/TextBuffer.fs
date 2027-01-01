module TextBufferWarnings

open System.IO

let drop (reader : TextReader) buffer =
    reader.Read (buffer, 0, 1) |> ignore

    task {
        let! _ = reader.ReadAsync (buffer, 0, 1)
        return ()
    }

open System.Threading.Tasks

type ForwardingBuilder () =
    member _.Bind (work : Task<'a>, next : 'a -> Task<'b>) =
        task {
            let! value = work
            return! next value
        }

    member _.Return (value : 'a) = Task.FromResult value

let forward (s : Stream) (r : TextReader) bytes chars =
    let mutable _count = s.Read (bytes, 0, 1)
    let builder = ForwardingBuilder ()

    builder {
        let! _ = s.ReadAsync (bytes, 0, 1)
        let! _ = r.ReadAsync (chars, 0, 1)
        return ()
    }
