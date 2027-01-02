// ProjectName SDK feature: idempotency - a key for each request that changes
// something, so that a server can tell a repeated one. It is set before the request
// is sent, and so stays the same when that is sent again.

namespace ProjectNameSdk.Feature

open ProjectNameSdk
open ProjectNameSdk.Util

type IdempotencyFeature() =
    inherit BaseFeature(Name = "idempotency")

    let gate = obj ()
    let mutable header = ""
    let mutable methods: string list = []
    let mutable ops: string list = []
    let mutable keygen: unit -> string = fun () -> ""
    let mutable issued = 0
    let mutable last = ""

    let isMutating (ctx: Context) : bool =
        List.contains (upper (textOr "" ctx.Spec.Method)) methods
        || List.contains (snd (fcalled ctx)) ops

    /// How many keys were made, and the last of them.
    member _.Issued = issued
    member _.Last = last

    override this.Init(_, given) =
        header <- foptStr given "header" "Idempotency-Key"

        methods <-
            foptStrList given "methods"
            |> Option.defaultValue [ "POST"; "PUT"; "PATCH"; "DELETE" ]
            |> List.map upper

        ops <- foptStrList given "ops" |> Option.defaultValue [ "create"; "update"; "remove" ]
        keygen <- foptKeygen this.Name given |> Option.defaultValue (fun () -> frandomHex 12)

    override _.PreRequest(ctx) =
        // A key that the caller wrote stands.
        if not (isNull ctx.Spec) && isMutating ctx && (fheaderGet ctx.Spec.Headers header).IsNone then
            let key = keygen ()
            ctx.Spec.Headers[header] <- key

            lock gate (fun () ->
                issued <- issued + 1
                last <- key)
