// ProjectName SDK feature: telemetry - a span for each operation, whose trace the
// request's headers carry on to the server.

namespace ProjectNameSdk.Feature

open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Util

type TelemetryFeature() =
    inherit BaseFeature(Name = "telemetry")

    let mutable options = Props()
    let mutable now: unit -> int64 = fun () -> 0L
    let mutable idgen: string -> string = id
    let mutable exporter: (Props -> unit) option = None
    let mutable spans = Newest 0
    let mutable active = 0

    /// Once for each operation: one that fails after PreDone finds no span here.
    let close (ctx: Context) (isOk: bool) : unit =
        match held "telemetry_span" ctx.Out with
        | :? Props as span ->
            ctx.Out.Remove "telemetry_span" |> ignore
            let ended = now ()
            span["end"] <- ended
            span["durationMs"] <- max 0L (ended - toLong span["start"])
            span["ok"] <- isOk

            let record = fclean ctx span
            Interlocked.Decrement &active |> ignore
            spans.Add record
            exporter |> Option.iter (fun exporter -> exporter record)
        | _ -> ()

    /// The newest spans that have ended.
    member _.Spans = spans.List

    /// How many have not.
    member _.ActiveSpans = active

    override this.Init(_, given) =
        options <- given
        now <- foptNow this.Name given

        idgen <-
            foptIdgen this.Name given
            |> Option.defaultValue (fun kind -> frandomHex (if "trace" = kind then 16 else 8))

        exporter <- foptSink this.Name "exporter" given
        spans <- Newest(foptInt given "max" 1000)

    override _.PrePoint(ctx) =
        let entity, op = fcalled ctx

        ctx.Out["telemetry_span"] <-
            mapOf
                [ "traceId", idgen "trace"
                  "spanId", idgen "span"
                  "correlationId", ctx.Id
                  "name", $"{entity}.{op}"
                  "start", now () ]

        Interlocked.Increment &active |> ignore

    override _.PreRequest(ctx) =
        match held "telemetry_span" ctx.Out with
        | :? Props as span when not (isNull ctx.Spec) ->
            let trace, own = textOf span["traceId"], textOf span["spanId"]

            let headers =
                [ fheaderName options "trace" "X-Trace-Id", trace
                  fheaderName options "span" "X-Span-Id", own
                  fheaderName options "parent" "traceparent", $"00-{trace}-{own}-01" ]

            for name, value in headers do
                ctx.Spec.Headers[name] <- value

            fpercall ctx (List.map fst headers)
        | _ -> ()

    override _.PreDone(ctx) = close ctx (fsucceeded ctx)
    override _.PreUnexpected(ctx) = close ctx false
