// ProjectName SDK feature: streaming - the items of an entity's Stream one by one, or
// in chunks of `chunkSize`, with a wait of `chunkDelay` before each.

namespace ProjectNameSdk.Feature

open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Util

type StreamingFeature() =
    inherit BaseFeature(Name = "streaming")

    let mutable ops: string list = []
    let mutable size = 0
    let mutable delay = 0
    let mutable sleep: (int -> unit) option = None
    let mutable opened = 0

    /// The records are read when the items are, so what becomes of them until then
    /// shows.
    let itemsOf (result: Result) (signal: CancellationToken) : obj seq =
        seq {
            let records = itemsIn result.Resdata

            let parts: obj seq =
                if 0 < size then
                    records |> Seq.chunkBySize size |> Seq.map (Items >> box)
                else
                    records

            for part in parts do
                fwait sleep signal delay |> ignore
                part
        }

    /// How many streams were opened.
    member _.Opened = opened

    override this.Init(_, given) =
        ops <- foptStrList given "ops" |> Option.defaultValue [ "list" ]
        size <- foptInt given "chunkSize" 0
        delay <- foptInt given "chunkDelay" 0
        sleep <- foptSleep this.Name "sleep" given

    override _.PreResult(ctx) =
        let result = ctx.Result

        // A failed result keeps no stream, so that Stream raises its error.
        if List.contains (snd (fcalled ctx)) ops && not (isNull result) && isNull result.Err then
            let signal = ctx.Ctrl.Signal |> Option.defaultValue CancellationToken.None
            result.Streaming <- true
            result.Stream <- Some(fun () -> itemsOf result signal)
            Interlocked.Increment &opened |> ignore
