// ProjectName SDK utility: plain - the forms JSON has for the values a program
// passes, and names with their values from any dictionary.

[<AutoOpen>]
module ProjectNameSdk.Util.Plain

open System
open System.Buffers
open System.Collections
open System.Collections.Concurrent
open System.Collections.Generic
open System.Collections.Specialized
open System.Globalization
open System.IO
open System.Net
open System.Net.Http
open System.Net.Http.Headers
open System.Numerics
open System.Reflection
open System.Runtime.CompilerServices
open System.Text
open System.Text.Encodings.Web
open System.Text.Json
open System.Text.Json.Serialization
open System.Text.Json.Serialization.Metadata
open Microsoft.FSharp.Reflection
open Voxgig.Struct
open ProjectNameSdk

/// The key that holds a raw request body. As `$action`, it can never be the
/// name of a declared argument.
[<Literal>]
let internal RawBody = "$body"

let internal isBytes (value: obj) : bool =
    match value with
    | :? (byte[])
    | :? ReadOnlyMemory<byte>
    | :? Memory<byte>
    | :? ArraySegment<byte> -> true
    | _ -> false

/// The bytes of such a value.
let internal bytesOf (value: obj) : byte[] =
    match value with
    | :? ReadOnlyMemory<byte> as data -> data.ToArray()
    | :? Memory<byte> as data -> data.ToArray()
    | :? ArraySegment<byte> as data -> data.ToArray()
    | _ -> value :?> byte[]

/// Content read piece by piece. A list of byte arrays is several values.
let internal isRead (value: obj) : bool =
    match value with
    | :? Stream -> true
    | :? IList
    | :? IReadOnlyCollection<byte[]> -> false
    | _ -> value :? seq<byte[]>

/// Whether JSON has the value as it is: null, a text, a finite number or a boolean.
let private isJsonScalar (value: obj) : bool =
    match value with
    | null
    | :? string
    | :? bool
    | :? int
    | :? int64
    | :? decimal -> true
    | :? double as number -> Double.IsFinite number
    | :? single as number -> Single.IsFinite number
    | :? uint32
    | :? uint64
    | :? int16
    | :? uint16
    | :? byte
    | :? sbyte -> true
    | _ -> false

/// A JSON number, which keeps the digits that a double would round.
let private numberOf (el: JsonElement) : obj =
    match el.TryGetInt64() with
    | true, whole -> whole
    | _ ->
        let raw = el.GetRawText()

        if raw = el.GetDouble().ToString("R", CultureInfo.InvariantCulture) then
            el.GetDouble()
        else
            match el.TryGetDecimal() with
            | true, exact when raw = exact.ToString CultureInfo.InvariantCulture -> exact
            | _ -> el

let rec private nativeOf (el: JsonElement) : obj =
    match el.ValueKind with
    | JsonValueKind.Object ->
        let map = Props()

        for field in el.EnumerateObject() do
            map[field.Name] <- nativeOf field.Value

        map
    | JsonValueKind.Array -> Items(el.EnumerateArray() |> Seq.map nativeOf)
    | JsonValueKind.String -> el.GetString()
    | JsonValueKind.Number -> numberOf el
    | JsonValueKind.True -> true
    | JsonValueKind.False -> false
    | _ -> null

let private all = BindingFlags.Public ||| BindingFlags.NonPublic

/// An F# type that is private to its program has no public members, and .NET's
/// JSON writer would pass over them all.
let private addMembers (info: JsonTypeInfo) : unit =
    if
        JsonTypeInfoKind.Object = info.Kind
        && 0 = info.Properties.Count
        && not info.Type.IsVisible
        && info.Type.IsDefined(typeof<CompilationMappingAttribute>, false)
    then
        for held in info.Type.GetProperties(BindingFlags.Instance ||| all) do
            if held.CanRead && 0 = held.GetIndexParameters().Length then
                let name =
                    match held.GetCustomAttribute<JsonPropertyNameAttribute>() with
                    | null -> held.Name
                    | named -> named.Name

                let one = info.CreateJsonPropertyInfo(held.PropertyType, name)
                one.Get <- fun owner -> held.GetValue owner
                info.Properties.Add one

let private memberForm =
    let resolver = DefaultJsonTypeInfoResolver()
    resolver.Modifiers.Add addMembers
    JsonSerializerOptions(TypeInfoResolver = resolver)

let private unionReaders = ConcurrentDictionary<Type, (obj -> obj) option>()

/// How a union's values are read, where its type states no converter of its own.
let private unionReader (kind: Type) : (obj -> obj) option =
    unionReaders.GetOrAdd(
        kind,
        fun (kind: Type) ->
            if
                not (FSharpType.IsUnion(kind, all))
                || isOption kind
                || typeof<IEnumerable>.IsAssignableFrom kind
                || kind.IsDefined(typeof<JsonConverterAttribute>, true)
            then
                None
            else
                let cases = FSharpType.GetUnionCases(kind, all)
                let tagOf = FSharpValue.PreComputeUnionTagReader(kind, all)

                Some(fun value ->
                    match cases[tagOf value].GetFields() with
                    | [||] -> box (textOf value)
                    | [| field |] when 1 = cases.Length -> field.GetValue value
                    | _ -> value)
    )

/// What an option holds, and a union with one case of one field, as an id of a
/// type of its own is; a case without fields is its text. Any other value stays.
let private opened (value: obj) : obj =
    match unwrapped value with
    | held when isNull held || not (same held value) -> held
    | _ ->
        match unionReader (value.GetType()) with
        | Some read -> read value
        | None -> value

/// .NET's JSON writer refuses a union, and writes a function as an empty object.
type private UnionJson() =
    inherit JsonConverter<obj>()

    override _.CanConvert(kind) =
        (unionReader kind).IsSome || FSharpType.IsFunction kind

    override _.Read(_, _, _) = raise (NotSupportedException())

    override _.Write(writer, value, options) =
        match opened value with
        | held when same held value -> raise (NotSupportedException())
        | held -> JsonSerializer.Serialize(writer, held, options)

/// .NET's JSON writer gives these by their members, or fails at them.
let private simpleForm (value: obj) : obj option =
    match value with
    | :? HttpMethod
    | :? StringBuilder
    | :? IPAddress
    | :? IPEndPoint
    | :? IPNetwork -> Some(box (value.ToString()))
    | :? TimeZoneInfo as zone -> Some(box zone.Id)
    | :? BigInteger as number ->
        let text = number.ToString CultureInfo.InvariantCulture
        Some(numberOf (JsonSerializer.Deserialize<JsonElement> text))
    | _ -> None

type private SimpleJson<'T>() =
    inherit JsonConverter<'T>()

    override _.CanConvert(kind) = typeof<'T>.IsAssignableFrom kind
    override _.Read(_, _, _) = raise (NotSupportedException())

    override _.Write(writer, value, options) =
        JsonSerializer.Serialize(writer, simpleForm (box value) |> Option.toObj, options)

/// It leaves out what a tuple holds.
type private TupleJson() =
    inherit JsonConverter<ITuple>()

    override _.CanConvert(kind) = typeof<ITuple>.IsAssignableFrom kind
    override _.Read(_, _, _) = raise (NotSupportedException())

    override _.Write(writer, value, options) =
        writer.WriteStartArray()

        for at in 0 .. value.Length - 1 do
            JsonSerializer.Serialize(writer, value[at], options)

        writer.WriteEndArray()

let private plainForm =
    let options = JsonSerializerOptions memberForm

    for converter in
        [ TupleJson() :> JsonConverter
          UnionJson()
          SimpleJson<BigInteger>()
          SimpleJson<IPAddress>()
          SimpleJson<IPEndPoint>()
          SimpleJson<IPNetwork>()
          SimpleJson<TimeZoneInfo>() ] do
        options.Converters.Add converter

    options

/// Stands where a value holds itself, so that no later walk runs on and on.
type private Circle() =
    static member val Mark = Circle()
    override _.ToString() = "a circular reference"

/// The forms hold what a walk has reached: the circle until a form is known,
/// and from then on where that form holds a circle, so what the walk gives
/// never outgrows what it was given. `own` says what an object with a text of
/// its own becomes, None for its members, and `root` is read for its names
/// whatever its text. `Files` says that an array's segment may be a form's file;
/// it is the list of its numbers elsewhere, as .NET's writer has it.
type private Walk(own: (obj -> obj) option, root: obj) =
    let forms = Dictionary<obj, obj>(ReferenceEqualityComparer.Instance)
    do forms[Circle.Mark] <- Circle.Mark
    member _.Forms = forms
    member _.Own = own
    member _.Root = root
    member val Files = false with get, set
    member val Circles = 0 with get, set
    member val Formless = false with get, set
    member val Owned = false with get, set

    /// JSON has no form for this one, which stays.
    member this.Leave(value: obj) : obj =
        this.Formless <- true
        value

/// What holds the content of a body. .NET's writer gives its members instead,
/// or its bytes as base64.
let private isContent (value: obj) : bool =
    match value with
    | :? (byte[])
    | :? ReadOnlyMemory<byte>
    | :? Memory<byte>
    | :? HttpContent
    | :? IContent -> true
    | _ -> isRead value

/// Whether JSON has a value as it is: a scalar, or a few levels of maps and
/// lists of them. Most of a body is that, so a walk does not remember one.
let rec private isSettledTo (levels: int) (value: obj) : bool =
    isJsonScalar value
    || (0 < levels
        && match value with
           | :? Props as map -> map.Values |> Seq.forall (isSettledTo (levels - 1))
           | :? Items as list -> list |> Seq.forall (isSettledTo (levels - 1))
           | _ -> false)

let internal isSettled (value: obj) : bool = isSettledTo 4 value

/// The text the compiler writes for a record, a union or an anonymous object
/// names its members, and has no end where one holds itself.
let internal hasCompilerText (kind: Type) : bool =
    kind.IsDefined(typeof<CompilerGeneratedAttribute>, false)
    || match kind.GetMethod("ToString", Type.EmptyTypes) with
       | null -> false
       | declared -> declared.IsDefined(typeof<CompilerGeneratedAttribute>, false)

/// Null where .NET's JSON writer can't write the type.
let private infoOf (kind: Type) : JsonTypeInfo =
    try
        memberForm.GetTypeInfo kind
    with _ ->
        null

let private ownTexts = ConcurrentDictionary<Type, bool>()

/// Whether a type or one below object declares its text, and .NET's JSON writer
/// has no form for it but its members.
let private declaresText (kind: Type) : bool =
    ownTexts.GetOrAdd(
        kind,
        fun (held: Type) ->
            match held.GetMethod("ToString", Type.EmptyTypes) with
            | null -> false
            | declared ->
                [ typeof<obj>; typeof<ValueType>; typeof<Enum> ]
                |> List.forall ((<>) declared.DeclaringType)
                && not (isPair held)
                && not (hasCompilerText held)
                && match infoOf held with
                   | null -> true
                   | info -> JsonTypeInfoKind.Object = info.Kind
    )

let rec private mayHoldText (met: HashSet<Type>) (kind: Type) : bool =
    if typeof<obj> = kind || kind.IsInterface || kind.IsAbstract || declaresText kind then
        true
    else
        match infoOf kind with
        | null -> false
        | info when JsonTypeInfoKind.None = info.Kind || not (met.Add kind) -> false
        | info ->
            let held = if kind.IsArray then [| kind.GetElementType() |] else kind.GetGenericArguments()

            (JsonTypeInfoKind.Object <> info.Kind && 0 = held.Length)
            || Seq.append held (info.Properties |> Seq.map _.PropertyType)
               |> Seq.exists (mayHoldText met)

let private textMembers = ConcurrentDictionary<Type, JsonPropertyInfo list>()

/// The members of a type that may have or hold a text of their own. The others
/// are not read a second time.
let private textMembersOf (kind: Type) : JsonPropertyInfo list =
    textMembers.GetOrAdd(
        kind,
        fun held ->
            match infoOf held with
            | null -> []
            | info ->
                info.Properties
                |> Seq.filter (fun one ->
                    not (isNull one.Get)
                    && isNull one.CustomConverter
                    && mayHoldText (HashSet<Type>()) one.PropertyType)
                |> List.ofSeq
    )

/// Whether a path, a header and a cookie send what a value's ToString gives.
let internal hasText (value: obj) : bool =
    match value with
    | null
    | :? IEnumerable
    | :? ITuple
    | :? exn
    | :? IEntity
    | :? Circle -> false
    | _ -> not (StructUtils.isfunc value || isContent value) && declaresText (value.GetType())

let private ownText (value: obj) : obj = textOf value

/// The items of the simple style of a path or a header: a list's, or a map's
/// names and values in turn.
let internal simpleItems (value: obj) : obj list =
    let held =
        match value with
        | :? Items as list -> List.ofSeq list
        | :? Props ->
            [ for name, item in StructUtils.items value do
                  if not (isNull item) then
                      name
                      item ]
        | _ -> [ value ]

    held |> List.filter (isNull >> not)

/// The items of a map or a list, by the names or the positions they have in it.
let internal itemsOf (value: obj) : (string * obj) list =
    match value with
    | :? Props as map -> [ for kv in map -> kv.Key, kv.Value ]
    | :? Items as list -> [ for at in 0 .. list.Count - 1 -> string at, list[at] ]
    | _ -> []

let private oneOrAll (values: obj list) : obj =
    match values with
    | [ one ] -> one
    | _ -> Items values

/// A finite double or single as JavaScript writes it: an exponent only below
/// 0.000001 and from 1e21 on. Null for any other value.
let internal fractionText (value: obj) : string =
    let text =
        match value with
        | :? double as number when Double.IsFinite number -> number.ToString("R", CultureInfo.InvariantCulture)
        | :? single as number when Single.IsFinite number -> number.ToString("R", CultureInfo.InvariantCulture)
        // A single within an object is JSON's number by now, which may hold an exponent.
        | :? JsonElement as el when
            JsonValueKind.Number = el.ValueKind
            && el.GetRawText().Contains('e', StringComparison.OrdinalIgnoreCase)
            ->
            el.GetDouble().ToString("R", CultureInfo.InvariantCulture)
        | _ -> null

    if isNull text then
        null
    else
        let size = abs (Double.Parse(text, CultureInfo.InvariantCulture))

        if 0.0 = size then
            "0"
        elif 1e-6 <= size && size < 1e21 then
            Decimal
                .Parse(text, NumberStyles.Float, CultureInfo.InvariantCulture)
                .ToString(CultureInfo.InvariantCulture)
        else
            text.Replace("E-0", "e-").Replace('E', 'e')

let private jsonOptions =
    JsonWriterOptions(
        Encoder = JavaScriptEncoder.UnsafeRelaxedJsonEscaping,
        MaxDepth = Int32.MaxValue,
        SkipValidation = true
    )

/// The JSON text of a value that holds nothing without a JSON form. A decimal and
/// a JSON number keep the digits that a double would round, and bytes go as base64.
let internal jsonText (value: obj) : string =
    let sent = ArrayBufferWriter<byte>()
    use writer = new Utf8JsonWriter(sent, jsonOptions)

    let rec write (value: obj) : unit =
        RuntimeHelpers.EnsureSufficientExecutionStack()

        match value with
        | :? Props as map ->
            writer.WriteStartObject()

            for kv in map do
                writer.WritePropertyName kv.Key
                write kv.Value

            writer.WriteEndObject()
        | :? Items as list ->
            writer.WriteStartArray()
            Seq.iter write list
            writer.WriteEndArray()
        // .NET's writer replaces half of a pair, which JavaScript's escapes.
        | :? string as text when 0 <= text.AsSpan().IndexOfAnyInRange('\ud800', '\udfff') ->
            writer.WriteRawValue(StructUtils.jsonify (text, 0), true)
        | :? double
        | :? single -> writer.WriteRawValue(fractionText value, true)
        | _ -> JsonSerializer.Serialize(writer, value)

    write value
    writer.Flush()
    Encoding.UTF8.GetString sent.WrittenSpan

let rec private plainIn (walk: Walk) (value: obj) : obj =
    if isSettled value then
        value
    else
        match walk.Forms.TryGetValue value with
        | true, met ->
            if same Circle.Mark met then
                walk.Circles <- walk.Circles + 1
                walk.Formless <- true

            met
        | _ ->
            RuntimeHelpers.EnsureSufficientExecutionStack()
            walk.Forms[value] <- Circle.Mark
            let before = walk.Circles
            let form = formOf walk value

            if before = walk.Circles then
                walk.Forms[value] <- form

            form

and private formOf (walk: Walk) (value: obj) : obj =
    match opened value, simpleForm value with
    | held, _ when not (same held value || walk.Own.IsSome && hasText value) -> plainIn walk held
    // The writer gives bytes within a body as base64 text.
    | :? (byte[]), _ -> value
    | :? ArraySegment<byte>, _ when walk.Files -> value
    | _ when isContent value || StructUtils.isfunc value -> walk.Leave value
    | :? Props as map, _ -> plainMap walk map
    | :? Items as list, _ -> plainList walk list
    | _, Some form -> form
    | :? HttpHeaders as headers, _ ->
        mapOf [ for kv in headers -> kv.Key, String.Join(", ", kv.Value) ]
    | :? NameValueCollection as named, _ ->
        mapOf
            [ for name in named.AllKeys ->
                  (if isNull name then "" else name),
                  (match named.GetValues name with
                   | null -> Items() :> obj
                   | values -> values |> Seq.map box |> List.ofSeq |> oneOrAll) ]
    | :? IEntity as entity, _ -> plainIn walk (entity.Data())
    | :? ITuple as tuple, _ -> Items(seq { for at in 0 .. tuple.Length - 1 -> plainIn walk tuple[at] })
    | :? IEnumerable as held, _ when not (Attribute.IsDefined(value.GetType(), typeof<JsonConverterAttribute>)) ->
        if holdsNames value then
            plainNamed walk held
        else
            Items(held |> Seq.cast<obj> |> Seq.map (plainIn walk))
    | _ ->
        match walk.Own with
        | Some own when not (same walk.Root value) && hasText value ->
            walk.Owned <- true
            own value
        | _ -> written walk value

and private plainMap (walk: Walk) (map: Props) : obj =
    let mutable changed: Props = null

    for kv in map do
        let item =
            match kv.Value with
            // A list of a raw body's bytes would be one of numbers.
            | :? seq<byte>
            | :? seq<byte[]> when RawBody = kv.Key -> kv.Value
            | value -> plainIn walk value

        if not (same item kv.Value) then
            if isNull changed then
                changed <- Props(map, map.Comparer)

            changed[kv.Key] <- item

    if isNull changed then map else changed

and private plainList (walk: Walk) (list: Items) : obj =
    let mutable changed: Items = null

    for at in 0 .. list.Count - 1 do
        let item = plainIn walk list[at]

        if not (same item list[at]) then
            if isNull changed then
                changed <- Items list

            changed[at] <- item

    if isNull changed then list else changed

and private plainNamed (walk: Walk) (entries: IEnumerable) : obj =
    let map = Props()

    for entry in entries do
        match pairOf entry with
        | Some(name, held) -> map[nameOf name] <- plainIn walk held
        | None -> ()

    map

and private written (walk: Walk) (value: obj) : obj =
    try
        let form = nativeOf (JsonSerializer.SerializeToElement(value, value.GetType(), plainForm))

        match form with
        | :? Props as names when walk.Own.IsSome ->
            for one in textMembersOf (value.GetType()) do
                if names.ContainsKey one.Name then
                    let inner = Walk(walk.Own, null)
                    let held = plainIn inner (one.Get.Invoke value)

                    if inner.Owned then
                        names[one.Name] <- held
                        walk.Owned <- true
        | _ -> ()

        form
    with _ ->
        walk.Leave value

/// A name with its value: a dictionary's entry, or a tuple or a list of two.
and private pairOf (item: obj) : (obj * obj) option =
    match item with
    | null -> None
    | :? DictionaryEntry as entry -> Some(entry.Key, entry.Value)
    | _ when isPair (item.GetType()) ->
        let kind = item.GetType()
        Some(kind.GetProperty("Key").GetValue item, kind.GetProperty("Value").GetValue item)
    | _ ->
        match plain item with
        | :? Items as pair when 2 = pair.Count -> Some(pair[0], pair[1])
        | _ -> None

and private nameOf (name: obj) : string =
    match name with
    | :? Enum -> name.ToString()
    | _ -> StructUtils.stringify (sentForm name)

/// A value as the one JSON has for it: a date as ISO 8601 text, a collection or
/// a tuple as a list, a dictionary as a map, any other object as .NET's JSON
/// writer gives it. The same value where nothing in it changes, and one JSON
/// has no form for stays. So does an object with a text of its own, which a
/// path and a header send. In a body it is its members.
and internal plain (value: obj) : obj = plainIn (Walk(Some id, null)) value

/// A value as the server that gets it in a path or a header reads it.
and internal sentForm (value: obj) : obj = plainIn (Walk(Some ownText, null)) value

/// The names and values of a call's record, whatever its own text.
let internal plainRecord (value: obj) : obj = plainIn (Walk(Some id, value, Files = true)) value

let internal bodyForm (value: obj) : obj = plainIn (Walk(None, null)) value

/// That of what a call sends by this point: a field may be a file where a form or a
/// multipart body carries it.
let internal callForm (point: obj) (value: obj) : obj =
    let isForm =
        match prop "kind" (prop "body" point) with
        | Filled("form" | "multipart") -> true
        | _ -> false

    plainIn (Walk(None, null, Files = isForm)) value

/// Names with their values, from any dictionary, an object or a list of pairs,
/// where a name may repeat. Null for anything else.
let internal nameMap (value: obj) : Props =
    let byName () = asProps (plainIn (Walk(Some id, value)) value)

    match value with
    | null
    | :? string
    | :? (byte[])
    | :? HttpHeaders
    | :? NameValueCollection -> byName ()
    | :? IEnumerable as entries when not (isDictionary value) ->
        let found = entries |> Seq.cast<obj> |> Seq.map pairOf |> List.ofSeq

        if found |> List.exists _.IsNone then
            null
        else
            found
            |> List.choose id
            |> List.groupBy (fst >> nameOf)
            |> List.map (fun (name, all) -> name, all |> List.map (snd >> plain) |> oneOrAll)
            |> mapOf
    | _ -> byName ()

/// The value of a whole query, where an object with a text of its own is the
/// names and values it holds, else its text. An item goes out by its own, and
/// under a deepObject so does what is deeper.
let private queryValue (deep: bool) (value: obj) : obj =
    let item (one: obj) =
        if hasText one then ownText one
        elif deep then sentForm one
        else bodyForm one

    let value =
        if hasText value then
            match written (Walk(Some id, null)) value with
            | :? Props as names when 0 < names.Count -> names :> obj
            | _ -> ownText value
        else
            value

    match value with
    | :? Props as map -> mapOf [ for kv in map -> kv.Key, item kv.Value ]
    | :? Items as list -> Items(list |> Seq.map item)
    | _ -> value

let internal queryForm (query: obj) (point: Props) : Props =
    mapOf
        [ for name, value in pairs (nameMap query) ->
              name, queryValue (isText "deepObject" (prop "style" (queryArg point name))) value ]

/// Whether a value is a list that holds no list or map.
let internal isFlat (value: obj) : bool =
    match value with
    | :? Items as list ->
        list
        |> Seq.forall (function
            | :? Items
            | :? Props -> false
            | _ -> true)
    | _ -> false

/// An entity's match as given, but in its sent form where a value in it has a
/// text of its own or holds itself.
let internal matchForm (matching: obj) : obj =
    let walk = Walk(Some ownText, null)
    let form = plainIn walk matching
    if walk.Owned || 0 < walk.Circles then form else matching

/// The text that goes out: a value's own, or the JSON text of a list or a map.
let internal wireText (value: obj) : string =
    match value with
    | :? Props
    | :? Items ->
        let walk = Walk(None, null)
        let form = plainIn walk value
        if walk.Formless then "" else jsonText form
    | _ when hasText value -> textOf value
    | :? decimal -> textOf value
    | :? JsonElement as el when JsonValueKind.Number = el.ValueKind && isNull (fractionText el) -> el.GetRawText()
    | _ ->
        match fractionText value with
        | null -> StructUtils.stringify value
        | text -> text

let internal headerText (name: string) (value: obj) : string =
    let join = if "cookie".Equals(name, StringComparison.OrdinalIgnoreCase) then "; " else ","
    String.Join(join, simpleItems value |> List.map wireText)

let private kindOf (value: obj) : string =
    match value with
    | :? Circle -> value.ToString()
    | _ -> value.GetType().ToString()

let internal formless (value: obj) (at: string) : string =
    let place = if "" = at then "" else " of \"" + at + "\""
    "request body: the value" + place + " has no JSON form (" + kindOf value + ")"

/// Whether a plain value is of one of JSON's own types.
let private hasForm (value: obj) : bool =
    isJsonScalar value
    || match value with
       | :? Props
       | :? Items
       | :? JsonElement -> true
       | _ -> false

/// The first value that JSON has no form for, by its place.
let rec private firstFormless (at: string) (value: obj) : (string * obj) option =
    if not (hasForm value || value :? (byte[])) then
        Some(at, value)
    else
        itemsOf value
        |> List.tryPick (fun (name, item) -> firstFormless (if "" = at then name else at + "." + name) item)

/// The place where a form holds itself.
let rec private circleIn (at: string) (form: obj) : string option =
    match form with
    | :? Circle -> Some at
    | _ ->
        itemsOf form
        |> List.tryPick (fun (name, item) -> circleIn (if "" = at then name else at + "." + name) item)

/// A copy of what a caller gives to keep. An ArgumentException says where one that
/// holds itself does, which has no copy.
let internal keptCopy (value: obj) : obj =
    let copy =
        try
            Ok(copied value)
        with :? InsufficientExecutionStackException as err ->
            Error err

    match copy with
    | Ok copy -> copy
    | Error err ->
        // Past the handler, which runs on top of the stack that is full.
        match circleIn "" (bodyForm value) with
        | Some at -> raise (ArgumentException $"the value of \"{at}\" has no JSON form ({Circle.Mark})")
        | None -> raise err

/// What of an argument a path, a query, a header or a cookie has no text for,
/// in the words of the call's refusal. None where it has one for all of it. An
/// item goes out by its own text, what is deeper as JSON.
let internal textless (given: obj) (name: string) : string option =
    let refused (at: string) (value: obj) =
        if hasText value then
            None
        else
            firstFormless at (bodyForm value)
            |> Option.map (fun (at, found) -> "the value of \"" + at + "\" has no text (" + kindOf found + ")")

    match plain given with
    | :? Props
    | :? Items as value -> itemsOf value |> List.tryPick (fun (at, item) -> refused (name + "." + at) item)
    | value -> refused name value

/// The names and values of a call's own headers, each value as the text that
/// goes out. A null stays, since it drops the client's header of its name, and
/// so does a value without a text, for the call to refuse.
let internal headerMap (value: obj) : Props =
    match nameMap value with
    | null -> null
    | named ->
        mapOf
            [ for name, value in pairs named ->
                  name,
                  (if isNull value || (textless value name).IsSome then value else headerText name value) ]

/// A part of a form body: letters, digits and `*-._` as they are, a space as `+`,
/// any other byte as %HH.
let internal formEscape (data: byte[]) : string =
    let out = StringBuilder()

    for one in data do
        match char one with
        | ' ' -> out.Append '+'
        | ('*' | '-' | '.' | '_') as plain -> out.Append plain
        | plain when Char.IsAsciiLetterOrDigit plain -> out.Append plain
        | _ -> out.Append('%').Append(Convert.ToHexString [| one |])
        |> ignore

    out.ToString()

/// A URL's or a path's route, its query with the ?, and its fragment with the #.
let internal partUrl (url: string) : string * string * string =
    let bare = url.Split('#')[0]
    let route = bare.Split('?')[0]
    route, bare.Substring route.Length, url.Substring bare.Length

let private withQuery (path: string) (text: string) : string =
    let added = if text.StartsWith '?' || text.StartsWith '&' then text.Substring 1 else text

    if "" = added then
        path
    else
        let route, query, fragment = partUrl path

        let join =
            if "" = query then "?"
            elif query.EndsWith '?' || query.EndsWith '&' then ""
            else "&"

        route + query + join + added + fragment

/// A raw request's arguments as the pipeline reads them: its headers, query and
/// params as maps, and its path and method as text. The path takes a query
/// given as text. An ArgumentException names an argument that is none of these.
let internal directArgs (given: Props) : Props =
    let args = shallow given
    let path = textOf (held "path" args)

    args["path"] <-
        match held "query" args with
        | :? string
        | :? StringBuilder as query ->
            args.Remove "query" |> ignore
            withQuery path (textOf query)
        | _ -> path

    match held "method" args with
    | null -> ()
    | given -> args["method"] <- textOf given

    for name in [ "headers"; "query"; "params" ] do
        match held name args with
        | null -> ()
        | given ->
            match nameMap given with
            | null ->
                raise (
                    ArgumentException(
                        $"raw request: \"{name}\" takes names with their values, got {given.GetType()}"
                    )
                )
            | named -> args[name] <- named

    args

let private refuseFormless (at: string) (value: obj) : unit =
    match firstFormless at value with
    | Some(at, found) -> raise (ArgumentException(formless found at))
    | None -> ()

/// A body's JSON text, or a value that JSON has no form for as a whole, which
/// is the transport's to send where the body is not declared to be JSON. An
/// ArgumentException names the first value JSON has no form for.
let internal jsonBody (body: obj) (declared: bool) : obj =
    let walk = Walk(None, null)
    let value = plainIn walk body

    if walk.Formless && not declared && not (hasForm value || value :? IContent) then
        value
    else
        if walk.Formless then
            refuseFormless "" value

        jsonText value

/// The fields of a form or a multipart body, or its files, as the values JSON
/// has. A file may hold a stream, which is its encoder's to refuse or to send.
/// An ArgumentException names the first value JSON has no form for.
let internal formFields (given: obj) (files: bool) : Props =
    let fields = asProps (plainIn (Walk(None, null, Files = true)) given) |> orElse Props

    let check (at: string) (item: obj) =
        if not (isBytes item || item :? IContent || (files && isRead item)) then
            refuseFormless at item

    for name, value in pairs fields do
        match value with
        | :? IList as list when not (isBytes value) ->
            list |> Seq.cast<obj> |> Seq.iteri (fun at item -> check (name + "." + string at) item)
        | _ -> check name value

    fields
