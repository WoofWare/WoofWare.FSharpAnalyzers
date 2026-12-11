module TimeBasedDurationSafe

open System
let age (birthday : DateTime) = DateTime.Now - birthday
let arbitrary (a : DateTimeOffset) b = a - (b : DateTimeOffset)
let shifted () = DateTime.UtcNow - TimeSpan.FromDays 1.0
