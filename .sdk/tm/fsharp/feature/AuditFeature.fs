// ProjectName SDK feature: audit - a record of each operation: who asked for what,
// when, and how it ended.

namespace ProjectNameSdk.Feature

open ProjectNameSdk
open ProjectNameSdk.Util

type AuditFeature() =
    inherit BaseFeature(Name = "audit")

    let gate = obj ()
    let mutable now: unit -> int64 = fun () -> 0L
    let mutable actor = ""
    let mutable sink: (Props -> unit) option = None
    let mutable records = Newest 0
    let mutable seq = 0

    /// Once for each operation: PreUnexpected can follow PreDone.
    let emit (ctx: Context) (isOk: bool) : unit =
        if not (ctx.Out.ContainsKey "audit_seen") then
            ctx.Out["audit_seen"] <- true
            let entity, op = fcalled ctx

            let entry (at: int) =
                mapOf
                    [ "seq", at
                      "ts", now ()
                      "actor", (if isNull ctx.Ctrl || "" = ctx.Ctrl.Actor then actor else ctx.Ctrl.Actor)
                      "entity", entity
                      "op", op
                      "outcome", (if isOk then "ok" else "error")
                      if not (isNull ctx.Result) then
                          "status", ctx.Result.Status
                      "correlationId", ctx.Id
                      match opAction ctx with
                      | Some action -> "action", action
                      | None -> ()
                      match transferMoved ctx with
                      | Some moved ->
                          "slot", moved.Slot

                          match moved.Bytes with
                          | Some count -> "bytes", count
                          | None -> "streamed", true
                      | None -> () ]

            // Its number is taken as it is added, so the records stand in their order.
            let record =
                lock gate (fun () ->
                    seq <- seq + 1
                    let record = fclean ctx (entry seq)
                    records.Add record
                    record)

            sink |> Option.iter (fun sink -> sink record)

    /// The newest records.
    member _.Records = records.List

    override this.Init(_, given) =
        now <- foptNow this.Name given
        actor <- foptStr given "actor" "anonymous"
        sink <- foptSink this.Name "sink" given
        records <- Newest(foptInt given "max" 1000)

    override _.PreDone(ctx) = emit ctx (fsucceeded ctx)
    override _.PreUnexpected(ctx) = emit ctx false
