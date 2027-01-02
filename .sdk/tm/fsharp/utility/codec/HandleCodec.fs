// ProjectName SDK codec: handle - an entity's named bytes.

namespace ProjectNameSdk

open System.Collections.Generic
open ProjectNameSdk.Util

/// A slot that the model gives an entity: the action whose points move its bytes,
/// empty for the entity's own, and the operations that read and write them.
type ProjectNameBinarySlot =
    { Action: string
      Reads: string option
      Writes: string option }

/// Each call is one run of the entity's own operation on the slot's point. In core
/// only whole bodies move, in memory; where the binary feature is active, every
/// call is the feature's.
[<AllowNullLiteral>]
type ProjectNameBinaryHandle<'Entity when 'Entity :> ProjectNameEntityBase>
    (entity: 'Entity, slots: IReadOnlyDictionary<string, ProjectNameBinarySlot>, slot: string) =

    let ctx = entity.Ctx
    let named = $"The binary slot \"{slot}\" of entity \"{entity.GetName()}\""

    let inactive (what: string) : exn =
        ctx.MakeError(
            "binary_feature_inactive",
            $"{named} cannot {what} without the binary feature; in core it answers Bytes() and Put()."
        )

    let known () : ProjectNameBinarySlot =
        match slots.TryGetValue slot with
        | true, def -> def
        | _ ->
            raise (
                ctx.MakeError("binary_slot_unknown", $"Entity \"{entity.GetName()}\" has no binary slot \"{slot}\".")
            )

    let call (direction: string) : BinaryCall =
        let def = known ()

        let op, done' =
            if "read" = direction then def.Reads, "read" else def.Writes, "written"

        match op with
        | None -> raise (ctx.MakeError("binary_slot_direction", $"{named} cannot be {done'}."))
        | Some op ->
            { Entity = entity
              Ctx = ctx
              Slot = slot
              Direction = direction
              Select = (if "" = def.Action then Props() else mapOf [ "$action", def.Action ])
              Run = fun args ctrl -> entity.Operate(op, args, ctrl) }

    /// The feature's answer to a call, where the feature is active.
    let feature () : IBinaryTransfers option = Option.ofObj entity.Client.Binary

    let featured (what: string) : IBinaryTransfers =
        match feature () with
        | Some feature -> feature
        | None -> raise (inactive what)

    let read (opts: Props) (ctrl: Props) : byte[] =
        let call = call "read"

        match feature () with
        | Some feature -> feature.Bytes(call, opts, ctrl)
        | None when not (isNull (held "range" opts)) -> raise (inactive "read a range")
        | None ->
            let transfer = mapOf [ "slot", slot; "direction", "read" ]
            let ctrl = shallow ctrl
            ctrl["transfer"] <- transfer
            call.Run call.Select ctrl |> ignore

            match held "bytes" transfer with
            | :? (byte[]) as bytes -> bytes
            | _ -> Array.empty

    let put (source: obj) (opts: Props) (ctrl: Props) : unit =
        let call = call "write"

        if not (isNull (held "resume" opts)) then
            raise (
                ctx.MakeError(
                    "binary_resume_invalid",
                    $"{named} is not written in an upload session, so no token resumes a write of it."
                )
            )

        match feature () with
        | Some feature -> feature.Put(call, source, opts, ctrl)
        | None ->
            let args = shallow call.Select
            args[RawBody] <- source
            let ctrl = shallow ctrl
            ctrl["transfer"] <- mapOf [ "slot", slot; "direction", "write" ]
            call.Run args ctrl |> ignore

    let given (pairs: (string * obj) list option) : Props = mapOf (defaultArg pairs [])

    member _.Name = slot

    /// The whole body, or one `range` of it, within the limit.buffer option.
    member _.Bytes(?opts: (string * obj) list, ?ctrl: (string * obj) list) : byte[] =
        read (given opts) (given ctrl)

    /// Sends a source as the slot's body. Gives the entity.
    member _.Put(source: obj, ?opts: (string * obj) list, ?ctrl: (string * obj) list) : 'Entity =
        put source (given opts) (given ctrl)
        entity

    /// The body as it arrives. One that breaks fails once: only Save resumes.
    member _.Stream(?opts: (string * obj) list, ?ctrl: (string * obj) list) : BinaryDownload =
        (featured "stream").Stream(call "read", given opts, given ctrl)

    member _.Open(?opts: (string * obj) list, ?ctrl: (string * obj) list) : BinaryDownload =
        (featured "open").Stream(call "read", given opts, given ctrl)

    /// Copies the body into a stream, or hands each piece to a function. Gives the
    /// entity.
    member _.Pipe(sink: obj, ?opts: (string * obj) list, ?ctrl: (string * obj) list) : 'Entity =
        (featured "pipe").Pipe(call "read", sink, given opts, given ctrl)
        entity

    /// Writes the body to this path, asked again from where it broke off where the
    /// resume plugin is active. Gives the entity.
    member _.Save(path: string, ?opts: (string * obj) list, ?ctrl: (string * obj) list) : 'Entity =
        (featured "save").Save(call "read", path, given opts, given ctrl)
        entity

    /// The same, under the server's own name for the file, once that is made safe.
    member _.SaveInto(dir: string, ?opts: (string * obj) list, ?ctrl: (string * obj) list) : 'Entity =
        (featured "saveInto").SaveInto(call "read", dir, given opts, given ctrl)
        entity

    /// What the server said of this slot's last whole transfer.
    member _.Info() : Props =
        known () |> ignore
        feature () |> Option.map _.Info(entity, slot) |> Option.toObj

    /// The resume token of this slot's last download, where part of it was kept.
    member _.Token() : Props =
        known () |> ignore
        feature () |> Option.map _.Token(entity, slot) |> Option.toObj

    interface IBinaryHandle with
        member _.Name = slot
        member this.Bytes(?opts, ?ctrl) = this.Bytes(?opts = opts, ?ctrl = ctrl)
        member this.Put(source, ?opts, ?ctrl) = this.Put(source, ?opts = opts, ?ctrl = ctrl)
        member this.Stream(?opts, ?ctrl) = this.Stream(?opts = opts, ?ctrl = ctrl)
        member this.Open(?opts, ?ctrl) = this.Open(?opts = opts, ?ctrl = ctrl)
        member this.Pipe(sink, ?opts, ?ctrl) = this.Pipe(sink, ?opts = opts, ?ctrl = ctrl)
        member this.Save(path, ?opts, ?ctrl) = this.Save(path, ?opts = opts, ?ctrl = ctrl)
        member this.SaveInto(dir, ?opts, ?ctrl) = this.SaveInto(dir, ?opts = opts, ?ctrl = ctrl)
        member this.Info() = this.Info()
        member this.Token() = this.Token()
