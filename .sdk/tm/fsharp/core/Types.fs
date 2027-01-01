// ProjectName SDK - core contracts.

namespace ProjectNameSdk

open System.Text.Json
open System.Text.Json.Serialization

/// What the pipeline needs of an entity. The entity base has all of it.
[<AllowNullLiteral>]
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
[<AllowNullLiteral>]
type internal IHeld =
    /// No hook runs, and nothing is copied.
    abstract HeldData: unit -> obj
    /// Data, without the copy that it gives back.
    abstract Absorb: given: obj -> unit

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
