// ProjectName SDK feature: netsim - the conditions of a network before the transport,
// whichever it is: latency, failures, rate limits and outages. They go by the count
// of the client's calls, so that a test gets the same each time.

namespace ProjectNameSdk.Feature

open System.Text
open ProjectNameSdk
open ProjectNameSdk.Util
open Voxgig.Struct

type NetsimFeature() =
    inherit BaseFeature(Name = "netsim")

    let gate = obj ()
    let mutable options = Props()
    let mutable sleep: (int -> unit) option = None
    let mutable faults: Context -> obj -> Props -> obj = fun _ answer _ -> answer
    let mutable applied = Newest 0
    let mutable calls = 0
    let mutable seed = 1L

    /// From 0 to 1, the same for the same seed.
    let random () : float =
        lock gate (fun () ->
            seed <- (seed * 1103515245L + 12345L) &&& 0x7fffffffL
            float seed / float 0x7fffffff)

    let latency () : int =
        match held "latency" options with
        | :? Props as range ->
            let least = foptInt range "min" 0

            match foptInt range "max" least with
            | most when most <= least -> least
            | most -> least + int (random () * float (most - least))
        | _ -> max 0 (foptInt options "latency" 0)

    let track (ctx: Context) (name: string) (value: obj) : unit =
        applied.Add(mapOf [ name, value ])

        if not (isNull ctx.Ctrl || isNull ctx.Ctrl.Explain) then
            ctx.Ctrl.Explain["netsim"] <-
                mapOf [ "calls", calls; "applied", Items(Seq.map box applied.List) ]

    let respond (status: int) (text: string) (headers: Props) : obj =
        mapOf
            [ "status", status
              "statusText", text
              "json", box (fun () -> null: obj)
              "body", Encoding.UTF8.GetBytes "not-used"
              "headers", headers ]

    let simulate (inner: Context -> string -> Props -> obj) (ctx: Context) (url: string) (fetchdef: Props) : obj =
        let call = System.Threading.Interlocked.Increment &calls

        let wait (ms: int) : unit =
            if fwait sleep (signalOf fetchdef) ms then
                raise (faborted ctx)

        let isFailed () =
            let every = foptInt options "failEvery" 0
            let rate = foptNum options "failRate" 0.0

            call <= foptInt options "failTimes" 0
            || (0 < every && 0 = call % every)
            || (0.0 < rate && random () < rate)

        if foptBool options "offline" false then
            wait (latency ())
            track ctx "offline" true
            raise (ctx.MakeError("netsim_offline", $"Simulated network offline (URL was: \"{url}\")"))
        elif call <= foptInt options "errorTimes" 0 then
            wait (latency ())
            track ctx "error" true
            raise (ctx.MakeError("netsim_conn", $"Simulated connection error (call {call})"))
        elif call <= foptInt options "rateLimitTimes" 0 then
            wait (latency ())
            track ctx "rateLimited" true
            respond 429 "Too Many Requests" (mapOf [ "retry-after", textOf (foptInt options "retryAfter" 0) ])
        elif isFailed () then
            let status = foptInt options "failStatus" 503
            wait (latency ())
            track ctx "failStatus" status
            respond status "Simulated Failure" (Props())
        else
            let ms = latency ()
            track ctx "latency" ms
            wait ms
            faults ctx (inner ctx url fetchdef) fetchdef

    /// How many calls met it, and what the newest of them met.
    member _.Calls = calls
    member _.Applied = applied.List

    override this.Init(ctx, given) =
        options <- given
        sleep <- foptSleep this.Name "sleep" given
        applied <- Newest(foptInt given "max" 1000)

        seed <-
            match foptInt given "seed" 1 with
            | 0 -> 1L
            | seed -> int64 seed

        faults <- bodyFaults (held "body" given) (fwait sleep System.Threading.CancellationToken.None >> ignore)

        let inner = ctx.Utility.Fetcher
        ctx.Utility.Fetcher <- simulate inner
