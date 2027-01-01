// ProjectName SDK utility: binary - the sources that a request's binary fields
// carry, lifted out of its data, and the items that a form or a multipart body
// sends.

[<AutoOpen>]
module ProjectNameSdk.Util.Binary

open System
open System.Collections
open System.Collections.Generic
open System.Text
open System.Text.Encodings.Web
open System.Text.Json
open ProjectNameSdk

let private maxDepth = 32

let private itemJson =
    JsonSerializerOptions(Encoder = JavaScriptEncoder.UnsafeRelaxedJsonEscaping)

[<NoEquality; NoComparison>]
type internal BodyItem =
    { Name: string
      Field: Props
      Value: obj
      Binary: bool }

/// A plain value as the text of a form's pair or a multipart part.
let internal itemText (value: obj) : string =
    match fractionText value with
    | null ->
        match value with
        | null -> "null"
        | :? bool as flag -> if flag then "true" else "false"
        | :? string
        | :? decimal -> textOf value
        | _ when value.GetType().IsPrimitive -> textOf value
        | _ -> JsonSerializer.Serialize(value, itemJson)
    | text -> text

let internal toBytes (value: obj) : byte[] =
    match value with
    | :? (byte[]) as data -> data
    | :? ReadOnlyMemory<byte> as data -> data.ToArray()
    | :? Memory<byte> as data -> data.ToArray()
    | :? ArraySegment<byte> as data -> data.ToArray()
    | _ -> Encoding.UTF8.GetBytes(itemText value)

/// The path of the first file source anywhere in a value, and "" for the value
/// itself.
let internal sourceIn (value: obj) : string option =
    let met = HashSet<obj> ReferenceEqualityComparer.Instance

    let rec within (depth: int) (value: obj) : string option =
        match value with
        | _ when maxDepth <= depth || isSettled value || isBytes value -> None
        | :? BinarySourceBase -> Some ""
        | :? IDictionary as map when met.Add map ->
            Seq.cast<DictionaryEntry> map
            |> Seq.tryPick (fun entry -> under depth (textOf entry.Key) entry.Value)
        | :? IList as list when met.Add list ->
            Seq.cast<obj> list
            |> Seq.indexed
            |> Seq.tryPick (fun (at, item) -> under depth (string at) item)
        | _ -> None

    and under (depth: int) (name: string) (value: obj) : string option =
        within (depth + 1) value
        |> Option.map (fun path -> if "" = path then name else name + "." + path)

    within 0 value

/// The data keys whose values are file content: a multipart or form body's
/// binary fields, and the whole of a raw body.
let internal binaryNames (point: Props) : string list =
    match bodyKind point with
    | "raw" -> [ RawBody ]
    | "multipart"
    | "form" ->
        itemsIn (prop "fields" (prop "body" point))
        |> List.filter (prop "binary" >> isTrue)
        |> List.choose (prop "name" >> textOr null >> Option.ofObj)
    | _ -> []

/// Moves the values of binary fields out of the request's data, before a hook, a
/// transform, validation or clean reads it. A source anywhere else is refused.
let internal liftSources (ctx: Context) : unit =
    if isNull ctx.Sources then
        let names = binaryNames ctx.Point |> List.filter ctx.Reqdata.ContainsKey
        let data = if names.IsEmpty then ctx.Reqdata else shallow ctx.Reqdata
        let lifted = mapOf [ for name in names -> name, data[name] ]

        for name in names do
            data.Remove name |> ignore

        match sourceIn data |> Option.orElseWith (fun () -> sourceIn ctx.Reqmatch) with
        | Some stray ->
            raise (
                ctx.MakeError(
                    "binary_source_refused",
                    $"A binary source was passed in \"{stray}\", which is not a field the operation declares binary."
                )
            )
        | None ->
            ctx.Reqdata <- data
            ctx.Sources <- lifted

/// A response that the model declares to be bytes is read only through the
/// entity's binary handle, never into its data.
let internal bytesRefused (ctx: Context) : unit =
    if isBinaryPoint ctx && isNull ctx.Ctrl.Transfer then
        let call =
            match prop "$action" (prop "select" ctx.Point) with
            | null -> "Binary()"
            | action -> "Binary(\"" + textOf action + "\")"

        raise (
            ctx.MakeError(
                "binary_sink_required",
                $"Operation \"{ctx.Op.Name}\" on entity \"{ctx.Op.Entity}\" answers bytes, which never enter the "
                + $"entity's data: read them with entity.{call}.Bytes()."
            )
        )

/// A value as the pairs that brackets send: a map's under each name, a list's
/// under [] where every item is plain, else under its position. A null sends
/// nothing.
let rec internal deepPairs (name: string) (value: obj) : (string * obj) list =
    match value with
    | null -> []
    | :? Props
    | :? Items ->
        let flat = isFlat value

        itemsOf value
        |> List.collect (fun (at, item) -> deepPairs (name + "[" + (if flat then "" else at) + "]") item)
    | _ -> [ name, value ]

/// The values that a form or a multipart body carries, in wire order: the fields
/// that the model declares, in its order, then any other key of the data, in
/// code unit order. A list repeats its field for each item, or is one value
/// joined by the field's `join`. An absent or null value sends nothing.
let internal bodyItems (body: obj) (data: obj) (lifted: Props) : BodyItem list =
    let fields =
        mapsIn (prop "fields" body)
        |> List.choose (fun field -> textOr null (held "name" field) |> Option.ofObj |> Option.map (fun name -> name, field))

    let declared = fields |> List.map fst
    let data = asProps data |> orElse Props

    let others =
        data.Keys
        |> Seq.filter (fun name -> not (List.contains name declared))
        |> Seq.sortWith (fun one other -> String.CompareOrdinal(one, other))
        |> List.ofSeq

    let names =
        (declared
         |> List.filter (fun name -> data.ContainsKey name || lifted.ContainsKey name))
        @ others

    [ for name in names do
          let field =
              fields
              |> List.tryFind (fst >> (=) name)
              |> Option.map snd
              |> Option.defaultWith (fun () -> mapOf [ "name", name ])

          let value = if lifted.ContainsKey name then lifted[name] else held name data
          let binary = isTrue (held "binary" field)

          let item (name: string) (value: obj) =
              { Name = name
                Field = field
                Value = value
                Binary = binary }

          match value with
          | null -> ()
          | _ when isText "deepObject" (held "style" field) ->
              let value: obj =
                  match value with
                  | :? IList as many when not (isBytes value) -> listOf (Seq.cast<obj> many)
                  | _ -> value

              for name, value in deepPairs name value do
                  item name value
          | :? IList as many when not (isBytes value) ->
              let present = many |> Seq.cast<obj> |> Seq.filter (isNull >> not) |> List.ofSeq

              match held "join" field with
              | :? string as join when not binary -> item name (present |> List.map itemText |> String.concat join)
              | _ -> yield! present |> List.map (item name)
          | _ -> item name value ]
