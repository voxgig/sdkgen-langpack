// ProjectName SDK feature: timeout - a deadline for each attempt, its answer's body
// included. Past it the call fails with a `timeout` error and the request is
// cancelled, and what the attempt still writes or gives reaches no one.

namespace ProjectNameSdk.Feature

open System
open System.Collections.Generic
open System.Threading
open System.Threading.Tasks
open ProjectNameSdk
open ProjectNameSdk.Util

/// An attempt's own copy of what a transport writes on a call: past the deadline it
/// goes on writing while the caller reads the call. Keep hands that over, once the
/// caller takes the attempt's answer.
[<Sealed>]
type private Apart(live: Context, given: Props) =
    let ctx = live.Copy()
    let fetchdef = shallow given
    let kept = List<unit -> unit>()

    let mine (live: Props) : Props =
        let own = shallow live

        kept.Add(fun () ->
            live.Clear()

            for name, value in pairs own do
                live[name] <- value)

        own

    do
        ctx.Out <- mine live.Out
        ctx.Links <- callLinks live

        if not (isNull live.Ctrl) then
            ctx.Ctrl <- live.Ctrl.Copy()

            if not (isNull live.Ctrl.Explain) then
                ctx.Ctrl.Explain <- mine live.Ctrl.Explain

        let headers = asProps (held "headers" given)
        let own = if isNull headers then null else mine headers

        if not (isNull own) then
            fetchdef["headers"] <- own

        if not (isNull live.Spec) then
            ctx.Spec <- live.Spec.Copy()

            if not (isNull own) && same live.Spec.Headers headers then
                ctx.Spec.Headers <- own

    member _.Ctx = ctx
    member _.Fetchdef = fetchdef

    member _.Keep() : unit =
        for hand in kept do
            hand ()

type TimeoutFeature() =
    inherit BaseFeature(Name = "timeout")

    let mutable now: unit -> int64 = fun () -> 0L
    let mutable count = 0
    let mutable last = 0

    let within (ms: int) (inner: Context -> string -> Props -> obj) (ctx: Context) (url: string) (fetchdef: Props) =
        let signal = signalOf fetchdef
        // It runs from here: a caller that is paused before the wait would else find
        // a late answer there and take it. The attempt notes when it ended, so a late
        // one is a timeout however late the caller looks.
        let start = now ()
        let arrived = ref Int64.MaxValue
        let apart = Apart(ctx, fetchdef)
        let bound = CancellationTokenSource.CreateLinkedTokenSource signal
        apart.Fetchdef["signal"] <- bound.Token

        let attempt () : obj =
            try
                readAhead apart.Ctx (inner apart.Ctx url apart.Fetchdef) bound.Token
            finally
                Volatile.Write(arrived, now ())

        // On a thread of its own: a busy pool would use up the time of the attempt.
        let sent =
            Task.Factory.StartNew(
                attempt,
                CancellationToken.None,
                TaskCreationOptions.LongRunning,
                TaskScheduler.Default
            )

        // Only now does nothing use the signal any more. A failure that no one waits
        // for is seen here, and an answer let go.
        let settle (letGo: bool) =
            sent.ContinueWith(
                (fun (late: Task<obj>) ->
                    if letGo && isNull late.Exception then
                        release late.Result

                    bound.Dispose()),
                TaskScheduler.Default
            )
            |> ignore

        let left = max 0L (int64 ms - (now () - start)) |> int

        let landed =
            try
                0 = Task.WaitAny([| sent :> Task |], left, signal)
            with :? OperationCanceledException ->
                false

        if landed && Volatile.Read(&arrived.contents) - start <= int64 ms then
            settle false
            apart.Keep()
            sent.GetAwaiter().GetResult()
        else
            bound.CancelAsync() |> ignore
            settle true

            if not landed && signal.IsCancellationRequested then
                raise (faborted ctx)

            Interlocked.Increment &count |> ignore
            last <- ms
            raise (ctx.MakeError("timeout", $"Request exceeded timeout of {ms}ms"))

    /// How many attempts met the deadline, and the deadline of the last one.
    member _.Count = count
    member _.Ms = last

    override this.Init(ctx, given) =
        now <- foptNow this.Name given
        let ms = foptInt given "ms" 30000
        let inner = ctx.Utility.Fetcher

        ctx.Utility.Fetcher <-
            fun ctx url fetchdef ->
                // A file transfer has its connect and its idle limit instead.
                if not (isNull (transferOf ctx fetchdef)) then
                    timedTransfer ctx fetchdef (fun own def -> inner own url def)
                elif ms <= 0 then
                    inner ctx url fetchdef
                else
                    within ms inner ctx url fetchdef
