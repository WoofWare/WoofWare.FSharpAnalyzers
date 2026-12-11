module TimeBasedDurationWarnings

open System

let elapsed () =
    let start = DateTime.UtcNow
    DateTime.UtcNow - start

let other () =
    let start = DateTimeOffset.Now
    DateTimeOffset.Now - start

open Checked

let nested (offset : TimeSpan) =
    let started = DateTime.UtcNow
    DateTime.UtcNow - started - offset
