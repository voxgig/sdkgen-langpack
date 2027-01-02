// ProjectName SDK feature: ratelimit - a token bucket that holds the client under a
// server's quota. Each request takes a token, and waits where none is left: the
// bucket refills at `rate` a second, up to `burst`.

namespace ProjectNameSdk.Feature

open System
open ProjectNameSdk
open ProjectNameSdk.Util

type RatelimitFeature() =
    inherit BaseFeature(Name = "ratelimit")

    let gate = obj ()
    let mutable rate = 5.0
    let mutable burst = 5.0
    let mutable tokens = 0.0
    let mutable last = 0L
    let mutable throttled = 0
    let mutable waited = 0L
    let mutable now: unit -> int64 = fun () -> 0L

    /// Takes this call's token before any wait, which it gives in milliseconds: a
    /// count below zero is the calls that wait, so calls at once go in turn.
    let reserve () : int =
        lock gate (fun () ->
            let at = now ()
            tokens <- min burst (tokens + float (at - last) / 1000.0 * rate) - 1.0
            last <- at

            if 0.0 <= tokens then
                0
            else
                let wait = ceil (-tokens / rate * 1000.0) |> min (float Int32.MaxValue) |> int
                throttled <- throttled + 1
                waited <- waited + int64 wait
                wait)

    /// How many requests had to wait, and for how long in all.
    member _.Throttled = throttled
    member _.WaitMs = waited

    override this.Init(ctx, given) =
        rate <-
            match foptNum given "rate" 5.0 with
            | 0.0 -> 5.0
            | rate -> rate

        burst <- foptNum given "burst" rate
        tokens <- burst
        now <- foptNow this.Name given
        last <- now ()

        let sleep = foptSleep this.Name "sleep" given
        let inner = ctx.Utility.Fetcher

        ctx.Utility.Fetcher <-
            fun ctx url fetchdef ->
                // A request to another origin is not the API's to pace.
                if (bareOf ctx url fetchdef).IsNone && fwait sleep (signalOf fetchdef) (reserve ()) then
                    raise (faborted ctx)

                inner ctx url fetchdef
