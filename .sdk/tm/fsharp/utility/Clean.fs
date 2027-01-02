// ProjectName SDK utility: clean - the one place that everything which leaves
// the pipeline passes through. Inside it data stays raw, so a hook can still
// read the header that it must add to.

[<AutoOpen>]
module ProjectNameSdk.Util.Clean

open System
open System.Collections
open System.Collections.Generic
open System.Globalization
open System.IO
open System.Reflection
open System.Text
open System.Text.RegularExpressions
open Voxgig.Struct
open ProjectNameSdk

let private maxDepth = 32

// How deep JSON inside JSON strings is read: each level that is written back
// doubles the backslashes inside it.
let private maxNest = 8

// The search of a text for held links stays linear while no link holds more
// URLs than this.
let private mostUrls = 8

/// What one clean masks by: the client's rules and values, and what the call
/// alone holds beside them.
[<NoEquality; NoComparison>]
type private View =
    { Rules: CleanRules
      Values: string list
      Links: CleanLinks }

/// What stands in a text from one place to another, and what to write there.
[<Struct>]
type private Span =
    { From: int
      To: int
      Clear: string }

let private normal (key: string) : string =
    (lower key).Replace("-", "").Replace("_", "")

let internal textsIn (values: obj) : string list =
    match values with
    | :? IList as list ->
        [ for one in list do
              match one with
              | :? string as text -> text
              | _ -> () ]
    | _ -> []

let private count (value: obj) (alt: int) : int =
    match value with
    | :? int
    | :? int64
    | :? double
    | :? single
    | :? int16
    | :? byte
    | :? decimal ->
        let number = Convert.ToDouble(value, CultureInfo.InvariantCulture)

        if number = floor number && 0.0 <= number && number <= double Int32.MaxValue then
            int number
        else
            alt
    | _ -> alt

/// Each clean option's default: the table's, else the option spec's where that
/// holds a value rather than a type.
let internal cleanDefaults () : Props =
    mapOf
        [ for key in [ "active"; "keys"; "values"; "mask"; "hint"; "min" ] do
              let entry = SdkOption.entry ("clean." + key)
              let path = if isNull entry then "clean." + key else entry.Path

              key,
              (if isNull entry || isNull entry.Default then
                   SdkOption.walk path SdkSchema.optspec
               else
                   entry.Default) ]

let internal makeCleanConfig (options: obj) : CleanConfig =
    let options = asProps options

    CleanConfig
        { Active = not (isFalse (held "active" options))
          Keys = textsIn (held "keys" options) |> List.map normal |> List.filter ((<>) "")
          Mask = textOr "[redacted]" (held "mask" options)
          Hint = count (held "hint" options) 0
          Min = max 1 (count (held "min" options) 4) }

/// A context without a registry, which makeError takes too, masks by the defaults.
let private configOf (ctx: Context) : CleanConfig =
    if isNull ctx || isNull ctx.CleanCfg then
        makeCleanConfig (cleanDefaults ())
    else
        ctx.CleanCfg

let private ownValues (ctx: Context) : string list =
    if isNull ctx then
        []
    else
        match held "clean" ctx.Out with
        | :? (string list) as own -> own
        | _ -> []

// ---- texts as JSON writes them

/// The letters that escape a character in a JSON string, and what each says.
let private escapes = "\"\\/bfnrt"

let private controls = "\"\\/\b\f\n\r\t"

/// An escape that can hide what a JSON string says from a search of the text.
let private escaped = Regex(@"\\[""/u\\]", RegexOptions.CultureInvariant)

/// An escape that the end of a text cuts short.
let private cutShort =
    Regex(@"\\(u[0-9a-fA-F]{0,3})?\z", RegexOptions.CultureInvariant)

/// A string as JavaScript's JSON writer gives it. .NET's escapes more, and in
/// upper case.
let private quote (text: string) : string =
    let out = StringBuilder(text.Length + 2).Append '"'
    let mutable at = 0

    while at < text.Length do
        let char = text[at]
        let control = if '/' = char then -1 else controls.IndexOf char

        if -1 < control then
            out.Append('\\').Append escapes[control] |> ignore
        elif Char.IsSurrogatePair(text, at) then
            at <- at + 1
            out.Append(char).Append text[at] |> ignore
        elif char < ' ' || Char.IsSurrogate char then
            out.Append("\\u").Append((int char).ToString("x4", CultureInfo.InvariantCulture))
            |> ignore
        else
            out.Append char |> ignore

        at <- at + 1

    out.Append('"').ToString()

/// What stands between a string's quotes, the last of which a cut text lacks.
let private between (token: string) : string =
    if 1 < token.Length && token.EndsWith '"' then
        token.Substring(1, token.Length - 2)
    else
        token.Substring 1

/// The character that four hex digits stand for.
let private escapedCode (token: string) (at: int) : char option =
    if at + 4 <= token.Length && Seq.forall Char.IsAsciiHexDigit (token.Substring(at, 4)) then
        Some(char (Convert.ToInt32(token.Substring(at, 4), 16)))
    else
        None

/// What a JSON string says, and None where the text is no whole one.
let private unquote (token: string) : string option =
    let last = token.Length - 1

    if last < 1 || '"' <> token[0] || '"' <> token[last] then
        None
    elif not (token.Contains '\\') then
        Some(token.Substring(1, last - 1))
    else
        let out = StringBuilder last

        let rec read at =
            if last <= at then
                Some(out.ToString())
            elif token[at] < ' ' || '"' = token[at] then
                None
            elif '\\' <> token[at] then
                out.Append token[at] |> ignore
                read (at + 1)
            else
                let letter = if at + 1 < last then escapes.IndexOf token[at + 1] else -1

                if -1 < letter then
                    out.Append controls[letter] |> ignore
                    read (at + 2)
                elif 'u' = token[at + 1] then
                    match escapedCode token (at + 2) with
                    | Some char ->
                        out.Append char |> ignore
                        read (at + 6)
                    | None -> None
                else
                    None

        read 1

/// The same for a string that may run past the end of its text.
let private unquoteCut (token: string) : string option =
    unquote token
    |> Option.orElseWith (fun () -> unquote (token + "\""))
    |> Option.orElseWith (fun () -> unquote (cutShort.Replace(token, "") + "\""))

/// Past the JSON string that begins at a place.
let private stringEnd (text: string) (from: int) : int =
    let rec past at =
        if text.Length <= at then text.Length
        elif '\\' = text[at] then past (at + 2)
        elif '"' = text[at] then at + 1
        else past (at + 1)

    past (from + 1)

let rec private pastSpace (text: string) (at: int) : int =
    if at < text.Length && text[at] <= ' ' then pastSpace text (at + 1) else at

/// Past the JSON value that begins at a place, a list or a map whole.
let private valueEnd (text: string) (from: int) : int =
    let rec past depth at =
        if text.Length <= at then
            text.Length
        else
            match text[at] with
            | '"' ->
                let next = stringEnd text at
                if 0 = depth then next else past depth next
            | '{'
            | '[' -> past (depth + 1) (at + 1)
            | '}'
            | ']' when 0 = depth -> at
            | '}'
            | ']' when 1 = depth -> at + 1
            | '}'
            | ']' -> past (depth - 1) (at + 1)
            | char when 0 = depth && (',' = char || char <= ' ') -> at
            | _ -> past depth (at + 1)

    past 0 from

/// Where the value of a JSON field begins, for a name that ends at a place, and
/// -1 where no value follows it.
let private fieldValue (text: string) (past: int) : int =
    let colon = pastSpace text past
    if colon < text.Length && ':' = text[colon] then pastSpace text (colon + 1) else -1

/// Each place where a JSON string may begin, with the place past it. A text need
/// not begin where a string does, so each quote may open one.
let private strings (text: string) : seq<struct (int * int)> =
    let quoteFrom (at: int) =
        if text.Length <= at then -1 else text.IndexOf('"', at)

    quoteFrom 0
    |> Seq.unfold (fun at ->
        if at < 0 then
            None
        else
            let next = stringEnd text at
            Some(struct (at, next), quoteFrom (max (at + 1) (next - 1))))

/// What a text states, as JSON does, for each field of these names, however it
/// spells them.
let private fieldTexts (names: Set<string>) (text: string) : string list =
    [ for struct (at, next) in strings text do
          let from = fieldValue text next

          if -1 < from && from < text.Length && '"' = text[from] then
              match unquote (text.Substring(at, next - at)) with
              | Some name when names.Contains name ->
                  yield! unquoteCut (text.Substring(from, stringEnd text from - from)) |> Option.toList
              | _ -> () ]

// ---- links

/// Where a URL begins in a text, its scheme in any case: as it stands,
/// percent-encoded or in base64.
let private urlStart =
    Regex(
        @"\G(?:https?(?:://|%3A%2F%2F)|[as][hf]r[0u][cu](?:[hf]m6ly|dovl))",
        RegexOptions.IgnoreCase ||| RegexOptions.CultureInvariant
    )

/// Whether the letters at a place can begin a URL: to try the pattern at every
/// place would take most of the time of a clean.
let private mayStart (text: string) (at: int) : bool =
    let next = if at + 1 < text.Length then text[at + 1] else ' '

    match text[at] with
    | 'h'
    | 'H' -> 't' = next || 'T' = next
    | 'a'
    | 'A'
    | 's'
    | 'S' -> "hHfF".Contains next
    | _ -> false

let private urlStarts (text: string) : int list =
    let rec found at starts =
        if text.Length <= at then
            List.rev starts
        else
            let start = if mayStart text at then urlStart.Match(text, at) else Match.Empty
            if start.Success then found (at + start.Length) (at :: starts) else found (at + 1) starts

    found 0 []

/// The encoded forms that a value travels in.
let private forms (value: string) : string list =
    let encoded (form: unit -> string) =
        try
            form ()
        with _ ->
            ""

    [ value
      encoded (fun () -> Convert.ToBase64String(Encoding.UTF8.GetBytes value))
      encoded (fun () -> StructUtils.escurl value)
      between (quote value) ]
    |> List.filter ((<>) "")
    |> List.distinct

/// The maps and lists of a call's records, each once.
let private nodesIn (values: obj list) : obj list =
    let met = HashSet<obj> ReferenceEqualityComparer.Instance
    let nodes = List<obj>()

    let add (value: obj) =
        match value with
        | :? (byte[]) -> ()
        | :? IDictionary
        | :? IList when met.Add value -> nodes.Add value
        | _ -> ()

    values |> List.iter add
    let mutable at = 0

    while at < nodes.Count do
        match nodes[at] with
        | :? IDictionary as map -> map.Values |> Seq.cast<obj> |> Seq.iter add
        | node -> node :?> IList |> Seq.cast<obj> |> Seq.iter add

        at <- at + 1

    List.ofSeq nodes

let private heldData (entity: obj) : obj =
    match entity with
    | :? IHeld as entity -> entity.HeldData()
    | other -> other

/// The links of the API's answers that a call holds. The model says where a link
/// may stand, for its name need not tell a capability. None is registered: a
/// list holds many, and an entity keeps its own.
let private linksIn (ctx: Context) (least: int) (paths: string list) : CleanLinks =
    let inHeaders, inFields =
        paths
        |> List.partition (fun path -> path.StartsWith("header:", StringComparison.Ordinal))

    let fields = inFields |> List.map (fun path -> path.Split '.' |> List.ofArray)
    let response = ctx.Response
    let result = ctx.Result
    let headers = if isNull response then null else response.Headers
    let body = if isNull result then null else result.Body

    let records: obj list =
        match (if isNull result then null else result.Resdata) with
        | :? (byte[]) -> []
        | :? IList as list -> list |> Seq.cast<obj> |> Seq.map heldData |> List.ofSeq
        | one -> [ heldData one ]

    // An answer already read has its text on the response before a result is made.
    let text =
        if not (isNull result) && not (isNull result.Text) then result.Text :> obj
        elif isNull response then null
        elif Response.IsBinary(ctx.Point, Response.HeaderValue(headers, "content-type")) then null
        else response.Body

    let found: obj list =
        [ for path in inHeaders do
              Response.HeaderValue(headers, path.Substring 7)

          for node in nodesIn (heldData ctx.Entity :: ctx.Reqdata :: body :: records) do
              if node :? IDictionary then
                  for path in fields do
                      (node, path) ||> List.fold (fun at name -> prop name at)

          // An event stream, or an answer that did not parse, has its fields in
          // the text alone.
          match text with
          | :? string as text when isNull body || not (isNull (prop RawBody body)) ->
              yield! fieldTexts (fields |> List.map List.last |> Set.ofList) text |> Seq.cast<obj>
          | _ -> () ]

    let urls, alone =
        found
        |> List.choose (function :? string as link -> Some link | _ -> None)
        |> List.filter (fun link -> least <= link.Length && (link.Contains '/' || link.Contains '?'))
        |> List.distinct
        |> List.collect forms
        |> List.distinct
        |> List.partition (fun form ->
            let starts = urlStarts form
            List.tryHead starts = Some 0 && starts.Length <= mostUrls)

    if urls.IsEmpty && alone.IsEmpty then CleanLinks.None else CleanLinks(urls, HashSet alone)

let private linksOf (ctx: Context) (least: int) : CleanLinks =
    if isNull ctx then
        CleanLinks.None
    elif not (isNull ctx.Links) then
        ctx.Links
    elif isNull ctx.Entity then
        CleanLinks.None
    else
        match propAt [ "entity"; ctx.Entity.GetName(); "links" ] ctx.Config with
        | :? IList as paths -> linksIn ctx least (textsIn paths)
        | _ -> CleanLinks.None

/// The links a call holds, for a copy of it: an attempt that outlives its
/// deadline must not walk records that its caller may change.
let internal callLinks (ctx: Context) : CleanLinks = linksOf ctx (configOf ctx).Rules.Min

/// The longest URL held that a text goes on with from a place. Each one that it
/// does begins the last of them that is sorted before the text, too.
let private linkAt (links: CleanLinks) (text: string) (from: int) : string option =
    let order (url: string) (length: int) =
        String.CompareOrdinal(url, 0, text, from, length)

    let rec last low high =
        if high <= low + 1 then
            low
        else
            let mid = (low + high) / 2

            if order links.Urls[mid] Int32.MaxValue <= 0 then
                last mid high
            else
                last low mid

    let rec begun at =
        if at < 0 then None
        elif 0 = order links.Urls[at] links.Urls[at].Length then Some links.Urls[at]
        else begun links.Inner[at]

    begun (last -1 links.Urls.Length)

// ---- masking

let private viewOf (ctx: Context) : View =
    let config = configOf ctx
    let own = ownValues ctx

    { Rules = config.Rules
      Values =
        if own.IsEmpty then
            config.Values
        else
            config.Values @ own |> List.sortBy (fun value -> -value.Length)
      Links = linksOf ctx config.Rules.Min }

let private isSensitive (rules: CleanRules) (key: string) : bool =
    not (isNull key)
    && (let key = normal key
        rules.Keys |> List.exists key.Contains)

let private masked (rules: CleanRules) (value: string) : string =
    if 0 < rules.Hint && 2 * rules.Hint < value.Length then
        rules.Mask + value.Substring(value.Length - rules.Hint)
    else
        rules.Mask

/// Each place of a text where a value stands.
let private placesOf (value: string) (text: string) : int seq =
    text.IndexOf(value, StringComparison.Ordinal)
    |> Seq.unfold (fun at ->
        if at < 0 then
            None
        else
            Some(at, text.IndexOf(value, at + value.Length, StringComparison.Ordinal)))

/// The secrets of a text are masked at once: a mask could hide a name or a link
/// from the next search. A registered value that holds a field, as a key file
/// does, is masked whole.
let private maskSpans (view: View) (text: string) (spans: Span list) : string =
    let all =
        spans
        @ [ for value in view.Values do
                for at in placesOf value text do
                    { From = at
                      To = at + value.Length
                      Clear = masked view.Rules value } ]

    let out = StringBuilder()

    let write (last: Span) (until: int) =
        out.Append(last.Clear).Append(text, last.To, until - last.To) |> ignore

    let last =
        ({ From = 0; To = 0; Clear = "" }, all |> List.sortBy (fun span -> span.From, -span.To))
        ||> List.fold (fun last span ->
            if last.To <= span.From then
                write last span.From
                span
            elif last.To < span.To then
                { From = last.From
                  To = span.To
                  Clear = view.Rules.Mask }
            else
                last)

    write last text.Length
    out.ToString()

let private linkSpans (view: View) (text: string) : Span list =
    [ for at in urlStarts text do
          match linkAt view.Links text at with
          | Some link ->
              { From = at
                To = at + link.Length
                Clear = masked view.Rules link }
          | None -> () ]

let rec private cleanText (view: View) (nest: int) (text: string) : string =
    if view.Links.Alone.Contains text then
        masked view.Rules text
    else
        let spans =
            fieldSpans view nest text
            @ (if 0 < view.Links.Urls.Length then linkSpans view text else [])

        let clear = if spans.IsEmpty then text else maskSpans view text spans

        (clear, view.Values)
        ||> List.fold (fun text value -> text.Replace(value, masked view.Rules value))

/// JSON inside a text: what stands under a sensitive name, and each string that
/// holds JSON or a link in turn. Every second quote belongs to the same reading,
/// which masks a value within another once.
and private fieldSpans (view: View) (nest: int) (text: string) : Span list =
    let rules = view.Rules
    let spans = List<Span>()
    let named = Dictionary<string, bool>()
    let past = [| 0; 0 |]
    let mutable reading = 0

    let isNamed (token: string) =
        match named.TryGetValue token with
        | true, secret -> secret
        | _ ->
            let secret = unquote token |> Option.toObj |> isSensitive rules
            named[token] <- secret
            secret

    for struct (at, next) in strings text do
        let token = text.Substring(at, next - at)
        let from = fieldValue text next

        if past[reading] <= from && isNamed token then
            let until = valueEnd text from
            past[reading] <- until

            match text.Substring(from, until - from) with
            | ""
            | "null" -> ()
            | value ->
                let clear = unquote value |> Option.map (masked rules) |> Option.defaultValue rules.Mask

                spans.Add
                    { From = from
                      To = until
                      Clear = quote clear }

        if escaped.IsMatch token then
            match unquoteCut token with
            | Some held ->
                let clear = if nest < maxNest then cleanText view (nest + 1) held else rules.Mask

                if held <> clear then
                    spans.Add
                        { From = at
                          To = next
                          Clear = quote clear }
            | None -> ()

        if 0 < view.Links.Alone.Count then
            let link = between token

            if view.Links.Alone.Contains link then
                spans.Add
                    { From = at + 1
                      To = at + 1 + link.Length
                      Clear = masked rules link }

        reading <- 1 - reading

    List.ofSeq spans

// ---- the registry

/// The values with a secret's forms among them: longest first, so that no value
/// breaks another which it begins.
let private withValue (least: int) (value: obj) (values: string list) : string list =
    match value with
    | :? string as text when least <= text.Length ->
        let added =
            forms text
            |> List.filter (fun form -> least <= form.Length && not (List.contains form values))

        if added.IsEmpty then values else values @ added |> List.sortBy (fun value -> -value.Length)
    | _ -> values

let private register (config: CleanConfig) (value: obj) : unit =
    config.Register(withValue config.Rules.Min value)

let internal cleanAdd (ctx: Context) (value: obj) : unit = register (configOf ctx) value

/// For a value that is a secret of this call alone, and ends with it: a client
/// that kept each would hold and search more with every download.
let internal cleanAddCall (ctx: Context) (value: obj) : unit =
    let config = configOf ctx

    if isNull ctx || isNull ctx.Out then
        register config value
    else
        ctx.Out["clean"] <- withValue config.Rules.Min value (ownValues ctx)

/// Every scalar under a sensitive name, at any depth and of any shape: a
/// credential mistyped as a map or a number is still one, and the error that
/// refuses it quotes it. Under a credential's own record, whatever its key.
let internal cleanAddSensitive (ctx: Context) (value: obj) (under: bool) : unit =
    let config = configOf ctx

    let rec add (under: bool) (seen: obj list) (value: obj) : unit =
        let within (under: bool) (item: obj) = add under (value :: seen) item

        if not (isNull value) && seen.Length < maxDepth && not (List.exists (same value) seen) then
            match value with
            | :? string -> if under then register config value
            | :? IDictionary as map ->
                for name, item in entriesOf map do
                    within (under || isSensitive config.Rules name) item
            | :? IList as list -> list |> Seq.cast<obj> |> Seq.iter (within under)
            | _ when under && "number" = SdkOption.kindOf value ->
                for text in [ textOf value; StructUtils.stringify value; wireText value ] do
                    register config text
            | _ -> ()

    add under [] value

// ---- bodies of bytes

/// A live body of this call that is bytes, and its type. An answer read as text
/// does not say how many bytes it was, so it is not sized.
[<NoEquality; NoComparison>]
type private LiveBody =
    { Live: obj list
      Type: string
      Sized: bool }

/// The request body of a point that the model marks binary, and an answer that
/// is bytes. A text shorter than the registry takes is not told from ordinary
/// text.
let private liveBodies (ctx: Context) (rules: CleanRules) : LiveBody list =
    if isNull ctx then
        []
    else
        let known (values: obj list) =
            values
            |> List.filter (function
                | null -> false
                | :? string as text -> rules.Min <= text.Length
                | _ -> true)

        let body = prop "body" ctx.Point
        let sent: obj = if isNull ctx.Spec then null else ctx.Spec.Body
        let response = ctx.Response

        let isFile (field: obj) = isTrue (prop "binary" field)

        [ if isText "raw" (prop "kind" body) && isTrue (prop "binary" body) then
              let raw =
                  held RawBody ctx.Sources |> orElse (fun () -> held RawBody ctx.Reqdata)

              { Live =
                  known
                      [ sent
                        raw
                        // A stream's bytes are on the spec once it was read.
                        match raw with
                        | :? BinarySource as source -> source.Data
                        | _ -> () ]
                Type = textOr null (prop "media" body)
                Sized = true }

          // An encoded multipart body, and a form body that carries a file.
          if
              isText "multipart" (prop "kind" body)
              || (isText "form" (prop "kind" body) && itemsIn (prop "fields" body) |> List.exists isFile)
          then
              let headers: obj = if isNull ctx.Spec then null else ctx.Spec.Headers

              { Live = known [ sent ]
                Type =
                  (match Response.HeaderValue(headers, "content-type") with
                   | "" -> null
                   | mediatype -> mediatype)
                Sized = true }

          if not (isNull response) then
              let mediatype = Response.HeaderValue(response.Headers, "content-type")

              if Response.IsBinary(ctx.Point, mediatype) then
                  { Live = known [ response.Body; (if isNull ctx.Result then null else ctx.Result.Text) ]
                    Type = (if "" = mediatype then null else mediatype)
                    Sized = false } ]
        |> List.filter (fun body -> not body.Live.IsEmpty)

/// The live body that a value is: the same object, or an equal text or value type.
let private liveBody (bodies: LiveBody list) (value: obj) : LiveBody option =
    bodies
    |> List.tryFind (fun body ->
        body.Live
        |> List.exists (fun live -> same live value || ((value :? string || value :? ValueType) && value.Equals live)))

/// Bytes are described, and never copied: their kind, and their size and media
/// type where these are known. A text is bytes only as a live body. A stream is
/// not asked for its length, which it may refuse to give.
let private describedBytes (bodies: LiveBody list) (value: obj) : Props option =
    let body = liveBody bodies value
    let isStream = value :? Stream

    let size =
        match value with
        | :? (byte[]) as data -> Some data.LongLength
        | :? ReadOnlyMemory<byte> as data -> Some(int64 data.Length)
        | :? Memory<byte> as data -> Some(int64 data.Length)
        | :? ArraySegment<byte> as data -> Some(int64 data.Count)
        | :? string as text when body |> Option.exists _.Sized -> Some(int64 (Encoding.UTF8.GetByteCount text))
        | _ -> None

    if isStream || isBytes value || (value :? string && body.IsSome) then
        Some(
            mapOf
                [ "binary$", (if isStream then "stream" else "bytes")
                  match size with
                  | Some size -> "size", size
                  | None -> ()
                  match body with
                  | Some body when not (isNull body.Type) -> "type", body.Type
                  | _ -> () ]
        )
    else
        None

// ---- copies

let private sdk = Assembly.GetExecutingAssembly()

/// A record of this SDK reads through its public properties, any other object
/// through its public fields, as a logger that knows its types would.
let private membersOf (value: obj) : (string * obj) list =
    let kind = value.GetType()

    if sdk = kind.Assembly then
        [ for one in kind.GetProperties(BindingFlags.Public ||| BindingFlags.Instance) do
              if one.CanRead && one.GetMethod.IsPublic && 0 = one.GetIndexParameters().Length then
                  camel one.Name, one.GetValue value ]
    else
        [ for one in kind.GetFields(BindingFlags.Public ||| BindingFlags.Instance) ->
              camel one.Name, one.GetValue value ]

/// Whether the value is a collection that is held whole, as an F# list or a set is.
let private isCounted (value: obj) : bool =
    value.GetType().GetInterfaces()
    |> Seq.exists (fun kind ->
        kind.IsGenericType && typedefof<IReadOnlyCollection<_>> = kind.GetGenericTypeDefinition())

/// Names that mask alike take a counter, so that none is lost.
let private freeName (taken: Props) (name: string) (clear: string) : string =
    if clear = name || not (taken.ContainsKey clear) then
        clear
    else
        Seq.initInfinite (fun at -> clear + "#" + string (at + 1))
        |> Seq.find (taken.ContainsKey >> not)

/// A masked copy as plain data: functions are left out, circles are cut, and
/// nothing is shared with the live value, whose spec must stay raw. None for a
/// function.
let rec private snapshot (view: View) (bodies: LiveBody list) (seen: obj list) (key: string) (value: obj) : obj option =
    let rules = view.Rules
    let secret = isSensitive rules key
    let value = unwrapped value

    match value with
    | null -> Some null
    | _ when same StructUtils.NONE value -> Some value
    | :? string as text ->
        if secret then
            Some(masked rules text)
        else
            match describedBytes bodies text with
            | Some described -> Some described
            | None -> Some(cleanText view 0 text)
    | :? Delegate -> None
    | _ when StructUtils.isfunc value -> None
    | :? bool
    | :? char
    | :? Enum -> Some(if secret then rules.Mask else value)
    | _ when "number" = SdkOption.kindOf value -> Some(if secret then rules.Mask else value)
    | _ when maxDepth <= seen.Length || List.exists (same value) seen -> Some "[circular]"
    | _ when secret -> Some rules.Mask
    | :? IContent as content -> Some(content.Describe())
    | _ ->
        match describedBytes bodies value with
        | Some described -> Some described
        | None -> copyOf view bodies (value :: seen) key value

and private copyOf (view: View) (bodies: LiveBody list) (seen: obj list) (key: string) (value: obj) : obj option =
    let named (entries: (string * obj) seq) : obj option =
        let out = Props()

        for name, item in entries do
            match snapshot view bodies seen name item with
            | Some copy -> out[freeName out name (cleanText view 0 name)] <- copy
            | None -> ()

        Some out

    let listed (held: IEnumerable) : obj option =
        held
        |> Seq.cast<obj>
        |> Seq.map (snapshot view bodies seen null >> Option.toObj)
        |> Items
        |> box
        |> Some

    match value with
    | :? IDictionary as map -> named (entriesOf map)
    | _ when holdsNames value -> snapshot view bodies seen key (formed value)
    | :? IList as list -> listed list
    | :? IEnumerable as held when isCounted value -> listed held
    | :? ProjectNameError as err ->
        mapOf
            [ "message", cleanText view 0 err.Message
              "stack", cleanText view 0 (textOr "" err.StackTrace)
              "sdk", err.Sdk
              "code", cleanText view 0 err.Code
              "status", err.Status
              "result", snapshot view bodies seen "result" err.ResultVal |> Option.toObj
              "spec", snapshot view bodies seen "spec" err.SpecVal |> Option.toObj ]
        |> box
        |> Some
    | :? exn as err ->
        mapOf
            [ "message", cleanText view 0 err.Message
              "stack", cleanText view 0 (textOr "" err.StackTrace) ]
        |> box
        |> Some
    | :? Context as ctx -> snapshot view bodies seen key (ctx.RawRecord())
    | :? IEntity as entity -> Some(entity.GetName())
    | _ ->
        match membersOf value with
        | [] when hasCompilerText (value.GetType()) -> Some(value.GetType().ToString())
        | [] -> Some(cleanText view 0 (textOf value))
        | members -> named members

let private cleanPart (view: View) (bodies: LiveBody list) (key: string) (value: obj) : obj =
    match value with
    | null
    | :? string -> value
    | _ -> snapshot view bodies [ obj () ] key value |> Option.toObj

/// The value without its secrets, as a copy. The SDK's own error is cleaned in
/// place, since it is about to be raised. A foreign exception has a message that
/// cannot be set, so it leaves as an error of the SDK's own, without the raw one
/// as its cause.
let internal clean (ctx: Context) (value: obj) : obj =
    if not (configOf ctx).Rules.Active then
        value
    else
        let view = viewOf ctx

        match value with
        | :? string as text -> cleanText view 0 text
        | :? ProjectNameError as err ->
            let bodies = liveBodies ctx view.Rules
            err.SetMessage(cleanText view 0 err.Message)
            err.Code <- cleanText view 0 err.Code
            err.ResultVal <- cleanPart view bodies "result" err.ResultVal
            err.SpecVal <- cleanPart view bodies "spec" err.SpecVal
            err
        | :? exn as err -> ProjectNameError("", cleanText view 0 err.Message, null)
        | _ -> snapshot view (liveBodies ctx view.Rules) [] null value |> Option.toObj

/// Whether the name of a value says that it is a secret.
let internal cleanKey (ctx: Context) (key: string) : bool = isSensitive (configOf ctx).Rules key

/// Masks by a name as well, from now on.
let internal cleanAddKey (ctx: Context) (key: string) : unit =
    let config = configOf ctx

    if not (isSensitive config.Rules key) then
        config.RegisterKey(normal key)

/// Whether a named value is a secret: by its name, or by what it holds. Answered
/// where clean is off as well: a redirect asks, and not a diagnostic.
let internal cleanSecret (ctx: Context) (key: obj) (value: obj) : bool =
    let view = viewOf ctx

    isSensitive view.Rules (textOr null key)
    || match value with
       | :? string as text -> text <> cleanText view 0 text
       | _ -> false
