// ProjectName SDK - core contracts.

namespace ProjectNameSdk

open System
open System.IO
open System.Text.Json
open System.Text.Json.Serialization

/// What the pipeline needs of an entity. The entity base has all of it.
[<AllowNullLiteral; JsonConverter(typeof<EntityJson>)>]
type IEntity =
    abstract GetName: unit -> string
    abstract Make: unit -> IEntity
    /// Replaces the record where one is given, and gives a copy of it.
    abstract Data: ?data: obj -> obj
    /// Replaces the match where one is given, and gives a copy of it.
    abstract Match: ?matching: obj -> obj
    /// A removed entity keeps its data, but is no longer a live record.
    abstract MarkDeleted: unit -> unit
    abstract Deleted: unit -> bool

/// The record as it is held, for the SDK's own use.
and [<AllowNullLiteral>] internal IHeld =
    /// The entity's name as its type has it, such as `Planet`.
    abstract TypeName: string
    /// No hook runs, and nothing is copied.
    abstract HeldData: unit -> obj
    /// Data, without the copy that it gives back.
    abstract Absorb: given: obj -> unit

/// An entity as JSON: its record, marked with the entity's name.
and internal EntityJson() =
    inherit JsonConverter<IEntity>()

    override _.CanConvert kind =
        typeof<IEntity>.IsAssignableFrom kind

    override _.Read(_, _, _) =
        raise (JsonException "An entity is not read from JSON.")

    override _.Write(writer, entity, options) =
        let record =
            match entity with
            | :? IHeld as held ->
                match held.HeldData() with
                | :? Props as data ->
                    let marked = Props data
                    marked["voxgig$entity"] <- held.TypeName
                    box marked
                | data -> data
            | _ -> entity.Data()

        JsonSerializer.Serialize(writer, record, options)

/// A stream that is only read.
[<AbstractClass; AllowNullLiteral>]
type ReadStream internal () =
    inherit Stream()
    override _.CanRead = true
    override _.CanSeek = false
    override _.CanWrite = false
    override _.Length = raise (NotSupportedException())

    override _.Position
        with get () = raise (NotSupportedException())
        and set _ = raise (NotSupportedException())

    override _.Flush() = ()
    override _.Seek(_, _) = raise (NotSupportedException())
    override _.SetLength _ = raise (NotSupportedException())
    override _.Write(_: byte[], _: int, _: int) : unit = raise (NotSupportedException())

/// The body of a download as it arrives, and what the server said of the file.
[<AbstractClass; AllowNullLiteral>]
type BinaryDownload internal () =
    inherit ReadStream()
    abstract Info: Props

/// The content of a file, which is described wherever it is written, and never
/// copied.
[<AllowNullLiteral>]
type internal IContent =
    abstract Describe: unit -> Props

type internal ContentJson<'T>() =
    inherit JsonConverter<'T>()

    override _.Read(_, _, _) =
        raise (JsonException "The content of a file is not read from JSON.")

    override _.Write(writer, value, options) =
        JsonSerializer.Serialize(writer, (box value :?> IContent).Describe(), options)

/// Stands for a record of the pipeline wherever one is written as JSON: what it
/// holds is raw, and only the clean utility writes that.
type internal RawJson<'T>() =
    inherit JsonConverter<'T>()

    override _.Read(_, _, _) =
        raise (JsonException "A record of the pipeline is not read from JSON.")

    override _.Write(writer, _, _) =
        writer.WriteStartObject()
        writer.WriteEndObject()

/// A slot of the table that the client's options are read through. One that is
/// derived says how to derive it from an options map made by hand.
[<AllowNullLiteral>]
type OptionSlot() =
    member val Slot = 0 with get, set
    member val Derive: (obj -> obj) option = None with get, set

/// A former form of an option, refused before validation: where, what kind,
/// and the words.
[<AllowNullLiteral; Sealed>]
type OptionEarlier() =
    member val At = "" with get, set
    member val From = "" with get, set
    member val Code = "" with get, set
    member val Text = "" with get, set

/// One option: the path a caller sets it at, the earlier paths and form a
/// caller is refused at, its flags, and why no scheme of the SDK reads it,
/// where none does.
[<AllowNullLiteral; Sealed>]
type OptionEntry() =
    inherit OptionSlot()
    member val Path = "" with get, set
    member val Home: string = null with get, set
    member val Was: string list = [] with get, set
    member val Active = false with get, set
    member val Required = false with get, set
    member val Secret = false with get, set
    member val Retired: string = null with get, set
    member val Earlier: OptionEarlier = null with get, set
    member val Default: obj = null with get, set
    member val Example: obj = null with get, set
    member val Feature: string = null with get, set
    member val Key: string = null with get, set
    member val Unused: string = null with get, set
