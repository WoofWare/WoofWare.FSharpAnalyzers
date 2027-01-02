namespace WoofWare.FSharpAnalyzers.Test

open NUnit.Framework
open WoofWare.FSharpAnalyzers

module TimeBasedDurationCases =

    [<Test>]
    let ``check TimeBasedDuration diagnostic counts and locations`` () =
        Cases.check
            TimeBasedDurationAnalyzer.cliAnalyzer
            """"""
            [
                for clock in [ "DateTime.Now" ; "DateTimeOffset.UtcNow" ] do
                    yield
                        $"x = let start = {clock} in match x with 1 | 2 | 3 when §{clock} - start > TimeSpan.Zero -> true | _ -> false"

                    yield $"() =\n    let rec wait () = §{clock} - start\n    and start = {clock}\n    wait ()"
                yield "() = let start = DateTime.Now in DateTime.UtcNow - start"
            ]
