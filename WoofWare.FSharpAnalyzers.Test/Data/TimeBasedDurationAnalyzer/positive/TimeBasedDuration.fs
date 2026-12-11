module TimeBasedDurationWarnings

open System

let elapsed () =
    let start = DateTime.UtcNow
    DateTime.UtcNow - start

let other () =
    let start = DateTimeOffset.Now
    DateTimeOffset.Now - start
