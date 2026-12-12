namespace WoofWare.FSharpAnalyzers.Test

open NUnit.Framework
open WoofWare.FSharpAnalyzers

module StreamReadCases =

    [<Test>]
    let ``check StreamRead diagnostic counts and locations`` () =
        Cases.check
            StreamReadAnalyzer.cliAnalyzer
            """open System.IO
type Builder () =
    member _.BindReturn (work:Task<int>, f:int -> 'a) = task { let! n = work in return f n }
let builder = Builder ()"""
            [
                for reader in [ "Stream" ; "TextReader" ] do
                    let arg = $"(s:{reader}) buf"
                    yield $"{arg} = §s.Read(buf,0,1) |> fun _ -> ()"
                    yield $"{arg} = s.Read(buf,0,1) |> fun n -> n+1"
                    yield $"{arg} = builder {{ let! _ = §s.ReadAsync(buf,0,1) in return () }}"
                    yield $"{arg} = builder {{ let! n = s.ReadAsync(buf,0,1) in return n }}"
                yield "(s:Stream) buf = §s.Read(buf,0,1) |> fun _ -> ignore (s.ReadByte())"
                yield "(s:TextReader) buf = §s.Read(buf,0,1) |> fun _ -> ignore (s.Read())"
                for reader in [ "Stream" ; "TextReader" ] do
                    let arg = $"(s:{reader}) buf"
                    yield! Cases.aliases arg "s.Read(buf,0,1)"
                    yield $"{arg} = (§s.Read(buf,0,1) |> fun _ -> §s.Read(buf,0,1)) |> ignore"
                    yield $"{arg} = (s.Read(buf,0,1) |> fun n -> §s.Read(buf,0,n)) |> ignore"
                    yield $"{arg} = <@ %%(§s.Read(buf,0,1) |> ignore; <@ () @>) @>"
                    yield $"{arg} = <@ s.Read(buf,0,1) |> ignore @>"
            ]
