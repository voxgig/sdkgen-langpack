// ProjectName SDK feature: metrics - counts and times of the operations, in all and
// by each, and the bytes that their files moved.

namespace ProjectNameSdk.Feature

open ProjectNameSdk
open ProjectNameSdk.Util

type MetricsBytes = { Read: int64; Written: int64 }

/// The counters of one operation, or of all.
type MetricsBucket =
    { Count: int
      Ok: int
      Err: int
      TotalMs: int64
      MaxMs: int64
      /// None where no file moved.
      Bytes: MetricsBytes option }

    static member internal Empty =
        { Count = 0
          Ok = 0
          Err = 0
          TotalMs = 0L
          MaxMs = 0L
          Bytes = None }

    member internal this.Record() : Props =
        mapOf
            [ "count", this.Count
              "ok", this.Ok
              "err", this.Err
              "totalMs", this.TotalMs
              "maxMs", this.MaxMs
              match this.Bytes with
              | Some bytes -> "bytes", mapOf [ "read", bytes.Read; "written", bytes.Written ]
              | None -> () ]

type MetricsFeature() =
    inherit BaseFeature(Name = "metrics")

    let gate = obj ()
    let mutable now: unit -> int64 = fun () -> 0L
    let mutable sink: (Props -> unit) option = None
    let mutable total = MetricsBucket.Empty
    let mutable ops: Map<string, MetricsBucket> = Map.empty

    let counted (isOk: bool) (ms: int64) (moved: Moved option) (bucket: MetricsBucket) : MetricsBucket =
        let bytes =
            match moved with
            | Some { Direction = direction
                     Bytes = Some count } ->
                let held = bucket.Bytes |> Option.defaultValue { Read = 0L; Written = 0L }

                Some(
                    if "read" = direction then
                        { held with Read = held.Read + count }
                    else
                        { held with Written = held.Written + count }
                )
            | _ -> bucket.Bytes

        { Count = bucket.Count + 1
          Ok = bucket.Ok + (if isOk then 1 else 0)
          Err = bucket.Err + (if isOk then 0 else 1)
          TotalMs = bucket.TotalMs + ms
          MaxMs = max bucket.MaxMs ms
          Bytes = bytes }

    /// Once for each operation: one that fails after PreDone finds no start here.
    let record (ctx: Context) (isOk: bool) : unit =
        match held "metrics_start" ctx.Out with
        | :? int64 as start ->
            ctx.Out.Remove "metrics_start" |> ignore
            let count = counted isOk (max 0L (now () - start)) (transferMoved ctx)
            let key = opFileKey ctx

            let all, each =
                lock gate (fun () ->
                    let before = ops |> Map.tryFind key |> Option.defaultValue MetricsBucket.Empty
                    total <- count total
                    ops <- ops |> Map.add key (count before)
                    total, ops)

            match sink with
            | Some sink ->
                // Each on its own, so that no operation's name masks its counters.
                let cleaned (bucket: MetricsBucket) = fclean ctx (bucket.Record())
                sink (mapOf [ "total", cleaned all; "ops", mapOf [ for kv in each -> kv.Key, box (cleaned kv.Value) ] ])
            | None -> ()
        | _ -> ()

    member _.Total = total

    /// By the key of each operation: `planet.load`, with an action
    /// `planet.load:terraform`.
    member _.Ops = ops

    override this.Init(_, given) =
        now <- foptNow this.Name given
        sink <- foptSink this.Name "sink" given

    override _.PrePoint(ctx) = ctx.Out["metrics_start"] <- now ()
    override _.PreDone(ctx) = record ctx (fsucceeded ctx)
    override _.PreUnexpected(ctx) = record ctx false
