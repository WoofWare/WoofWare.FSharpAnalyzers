module TextBufferWarnings

open System.IO

let drop (reader : TextReader) buffer =
    reader.Read (buffer, 0, 1) |> ignore

    task {
        let! _ = reader.ReadAsync (buffer, 0, 1)
        return ()
    }
