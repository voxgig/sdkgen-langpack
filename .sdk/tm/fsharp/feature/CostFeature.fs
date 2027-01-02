// ProjectName SDK feature: cost - what the calls cost, in all, by operation and by
// actor, and a budget for it. Each attempt is charged, as the API charges a repeated
// one again, and the operation that sent it files the sum once it ends.

namespace ProjectNameSdk.Feature

open System
open ProjectNameSdk
open ProjectNameSdk.Util
open Voxgig.Struct

/// What one operation, or one actor, has spent.
type CostBucket = { Calls: int; Amount: float }

type CostTotal =
    { Calls: int
      Attempts: int
      Amount: float
      /// The part that the API stated, and the part that it did not.
      Reported: float
      Estimated: float }

type CostBudget =
    { Limit: float
      Spent: float
      Remaining: float
      Exceeded: bool }

/// What an operation has spent so far. It changes under the feature's lock alone: an
/// attempt that timeout sent has a thread of its own.
[<Sealed; AllowNullLiteral>]
type private CostPending() =
    member val Attempts = 0 with get, set
    member val Amount = 0.0 with get, set
    member val Reported = 0.0 with get, set
    member val Estimated = 0.0 with get, set
    member val Source = "none" with get, set

    /// The attempt that named the source, by its number.
    member val Named = -1 with get, set

    /// The attempts sent, and those of them not charged yet.
    member val Sent = 0 with get, set
    member val Open = 0 with get, set

    /// Whether the operation has ended, and whether its call is counted.
    member val Closed = false with get, set
    member val Called = false with get, set

/// What a spend is filed under.
type private CostCall =
    { Key: string
      Entity: string
      Op: string
      Action: string option }

type CostFeature() =
    inherit BaseFeature(Name = "cost")

    static let direct =
        { Key = "_.direct"
          Entity = "_"
          Op = "direct"
          Action = None }

    let gate = obj ()
    let mutable options = Props()
    let mutable sink: (Props -> unit) option = None
    let mutable currency = ""
    let mutable seq = 0
    let mutable last: Props = null

    let mutable total =
        { Calls = 0
          Attempts = 0
          Amount = 0.0
          Reported = 0.0
          Estimated = 0.0 }

    let mutable budget =
        { Limit = 0.0
          Spent = 0.0
          Remaining = 0.0
          Exceeded = false }

    let mutable ops: Map<string, CostBucket> = Map.empty
    let mutable actors: Map<string, CostBucket> = Map.empty

    let pendingOf (ctx: Context) : CostPending =
        match held "cost_pending" ctx.Out with
        | :? CostPending as pending -> pending
        | _ -> null

    let perUnit () = foptNum options "perUnit" 0.0

    /// A redirect can leave the answer with another origin, whose price is not the
    /// API's. An answer that names none is its own, as from a transport that is given
    /// relative URLs.
    let isForeign (ctx: Context) (answer: obj) (url: string) : bool =
        let from =
            match prop "url" answer with
            | Filled from -> from
            | _ -> url

        "" <> originOf from && not (isApiOrigin ctx from null)

    /// What the API stated in a header, else the rate of the operation, else the price
    /// of any request.
    let price (ctx: Context) (answer: obj) (url: string) : float * string =
        let stated =
            match foptStr options "header" "" with
            | "" -> None
            | _ when isForeign ctx answer url -> None
            | header -> fresHeader answer header |> Option.bind fnumber

        let rate () =
            let rates = asProps (held "rates" options)
            opKeys ctx |> List.map (foptNum rates >> (|>) nan) |> List.tryFind (Double.IsNaN >> not)

        match stated with
        | Some units -> units * perUnit (), "header"
        | None ->
            match rate (), foptNum options "unit" 0.0 with
            | Some rate, _ -> rate, "table"
            | None, 0.0 -> 0.0, "none"
            | None, unit -> unit, "unit"

    /// A figure in the result's body is for the whole call.
    let bodyPrice (ctx: Context) : float option =
        match foptStr options "path" "", ctx.Result with
        | "", _
        | _, null -> None
        | path, result when StructUtils.isnode result.Body ->
            StructUtils.getpath (result.Body, path) |> fnumber |> Option.map ((*) (perUnit ()))
        | _ -> None

    /// Adds one attempt, which names the source where no later one has: one that the
    /// deadline gave up on can end after the one that was answered. Under the lock.
    let tally (pending: CostPending) (number: int) (amount: float, source: string) : unit =
        pending.Attempts <- pending.Attempts + 1
        pending.Amount <- pending.Amount + amount

        if "header" = source then
            pending.Reported <- pending.Reported + amount
        else
            pending.Estimated <- pending.Estimated + amount

        if pending.Named < number then
            pending.Named <- number
            pending.Source <- source

        total <- { total with Attempts = total.Attempts + 1 }

    let spend (amount: float) (reported: float) (estimated: float) (calls: int) : unit =
        total <-
            { total with
                Calls = total.Calls + calls
                Amount = total.Amount + amount
                Reported = total.Reported + reported
                Estimated = total.Estimated + estimated }

        let limit = budget.Limit

        budget <-
            { Limit = limit
              Spent = total.Amount
              Remaining = (if 0.0 < limit then max 0.0 (limit - total.Amount) else 0.0)
              Exceeded = budget.Exceeded || (0.0 < limit && limit <= total.Amount) }

    /// Files a spend. `ended` is the operation's own record, for an attempt that was
    /// sent after its end: a call only where the operation counted none.
    let commit (ctx: Context) (pending: CostPending) (call: CostCall) (ended: CostPending) : unit =
        let amount, reported, estimated, source =
            match (if isNull ended then bodyPrice ctx else None) with
            | Some amount -> amount, amount, 0.0, "body"
            | None -> pending.Amount, pending.Reported, pending.Estimated, pending.Source

        let actor =
            match (if isNull ctx.Ctrl then "" else ctx.Ctrl.Actor) with
            | "" -> foptStr options "actor" "anonymous"
            | actor -> actor

        // A counter's name leaves the SDK as the record does.
        let filedActor = fcleanStr ctx actor

        let record =
            lock gate (fun () ->
                let filed = if isNull ended then pending else ended
                let calls = if filed.Called then 0 else 1
                filed.Called <- true
                spend amount reported estimated calls

                let bump key (buckets: Map<string, CostBucket>) =
                    let before: CostBucket = Map.tryFind key buckets |> Option.defaultValue { Calls = 0; Amount = 0.0 }

                    Map.add
                        key
                        { before with
                            Calls = before.Calls + calls
                            Amount = before.Amount + amount }
                        buckets

                ops <- bump call.Key ops
                actors <- bump filedActor actors
                seq <- seq + 1

                last <-
                    fclean
                        ctx
                        (mapOf
                            [ "seq", seq
                              "entity", call.Entity
                              "op", call.Op
                              "actor", actor
                              "amount", amount
                              "currency", currency
                              "source", source
                              "attempts", pending.Attempts
                              match call.Action with
                              | Some action -> "action", action
                              | None -> () ])

                last)

        sink |> Option.iter (fun sink -> sink record)

    let callOf (ctx: Context) : CostCall =
        let entity, op = fcalled ctx

        { Key = opFileKey ctx
          Entity = entity
          Op = op
          Action = opAction ctx }

    let charge (inner: Context -> string -> Props -> obj) (ctx: Context) (url: string) (fetchdef: Props) : obj =
        // A direct call has no hooks that would file its spend, and an operation that
        // has ended has filed its own: such an attempt is filed here.
        let op = pendingOf ctx

        let pending, number =
            lock gate (fun () ->
                let pending = if isNull op || op.Closed then CostPending() else op
                pending.Open <- pending.Open + 1
                pending.Sent <- pending.Sent + 1
                pending, pending.Sent)

        // One without an answer was sent all the same.
        let outcome = fattempt (fun () -> inner ctx url fetchdef)
        let priced = price ctx (Result.defaultValue null outcome) url

        // One still open when its operation ended was charged then.
        lock gate (fun () ->
            if not pending.Closed then
                pending.Open <- pending.Open - 1
                tally pending number priced)

        if not (same pending op) then
            commit ctx pending (if isNull op then direct else callOf ctx) op

        fsettle outcome

    /// Once for each operation, whichever hook comes first.
    let finish (ctx: Context) (isDone: bool) : unit =
        match pendingOf ctx with
        | null -> ()
        | pending ->
            // An attempt that the deadline gave up on was sent, and had no answer. It
            // names the source, as number 0, only where no other did.
            let unanswered = price ctx null null

            let isOwed =
                lock gate (fun () ->
                    if pending.Closed then
                        false
                    else
                        pending.Closed <- true

                        for _ in 1 .. pending.Open do
                            tally pending 0 unanswered

                        pending.Open <- 0

                        // One that failed before its request cost nothing. One that the
                        // cache answered is a call, at no cost.
                        isDone || 0 < pending.Attempts)

            if isOwed then
                commit ctx pending (callOf ctx) null

    member _.Currency = currency
    member _.Total = total

    /// By the key of each operation, `planet.load` or `planet.load:terraform`, and by
    /// actor.
    member _.Ops = ops
    member _.Actors = actors
    member _.Budget = budget

    /// The record of the last spend.
    member _.Last = last

    override this.Init(ctx, given) =
        options <- given
        sink <- foptSink this.Name "sink" given
        currency <- foptStr given "currency" "USD"
        let limit = foptNum given "budget" 0.0

        budget <-
            { Limit = limit
              Spent = 0.0
              Remaining = limit
              Exceeded = false }

        let inner = ctx.Utility.Fetcher

        ctx.Utility.Fetcher <-
            fun ctx url fetchdef ->
                // A request to another origin is not the API's to charge for.
                if (bareOf ctx url fetchdef).IsSome then
                    inner ctx url fetchdef
                else
                    charge inner ctx url fetchdef

    // Before the operation's endpoint is chosen: a refused call costs nothing.
    override _.PrePoint(ctx) =
        if isNull (pendingOf ctx) then
            ctx.Out["cost_pending"] <- CostPending()

        let isSpent =
            lock gate (fun () ->
                let isSpent = 0.0 < budget.Limit && budget.Limit <= total.Amount

                if isSpent then
                    budget <- { budget with Exceeded = true }

                isSpent)

        if isSpent && "deny" = foptStr options "onBudget" "warn" then
            let text (amount: float) = StructUtils.stringify amount

            ctx.Out["point"] <-
                ctx.MakeError(
                    "cost_budget",
                    $"Cost budget of {text budget.Limit} {currency} is spent ({text total.Amount} {currency} used)"
                )

    override _.PreDone(ctx) = finish ctx true
    override _.PreUnexpected(ctx) = finish ctx false
