module TextBufferSafe

open System.IO

let check (reader : TextReader) buffer =
    let count = reader.Read (buffer, 0, 1)

    task {
        let! more = reader.ReadAsync (buffer, 0, 1)
        return count + more
    }

let single (reader : TextReader) = reader.Read () |> ignore
