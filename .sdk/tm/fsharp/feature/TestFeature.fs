// ProjectName SDK feature: test - a mock transport, in memory. It answers from the
// records that the `entity` option seeds, as a REST server would, and the `net`
// option simulates a network over that: latency, failures, or none at all.

namespace ProjectNameSdk.Feature

open System
open System.Collections.Generic
open System.Globalization
open System.IO
open System.Security.Cryptography
open System.Text
open System.Text.RegularExpressions
open System.Threading
open Voxgig.Struct
open ProjectNameSdk
open ProjectNameSdk.Util

/// A slot's bytes, kept beside the records and never inside one.
[<NoEquality; NoComparison>]
type private StoredSlot =
    { Data: byte[]
      Type: string
      /// No type was given with the bytes.
      Untyped: bool
      Etag: string
      Digest: string }

/// What a point moves, but for records: bytes out of a slot, bytes into one, or a
/// multipart body, whose binary fields each fill one.
[<RequireQualifiedAccess>]
type private Moves =
    | Records
    | Reads
    | Writes
    | Parts

module private Mock =
    let OctetMedia = "application/octet-stream"

    let private matches (pattern: string) (text: string) : string list option =
        let options =
            RegexOptions.IgnoreCase ||| RegexOptions.CultureInvariant ||| RegexOptions.Multiline

        let found = Regex.Match(text, pattern, options)

        if found.Success then
            Some [ for group in Seq.skip 1 found.Groups -> group.Value ]
        else
            None

    // ---- what the model says of a point

    let pointsOf (config: Props) (entname: string) (opname: string) : obj =
        propAt [ "entity"; entname; "op"; opname; "points" ] config

    let actionOf (point: obj) : string =
        propAt [ "select"; "$action" ] point |> textOr null

    let private partsOf (point: obj) : obj list = itemsIn (prop "parts" point)

    let pathParams (point: obj) : string list =
        partsOf point
        |> List.choose (textOr "" >> matches @"\A\{([^{}/]+)\}\z")
        |> List.concat

    /// Whether the route ends in a parameter, which marks that of a record.
    let private isTerminal (point: obj) : bool =
        match List.tryLast (partsOf point) with
        | Some(:? string as last) -> last.StartsWith '{'
        | _ -> false

    /// The entity's own endpoint, not one of another resource that gives it as
    /// well, by the rule that makePoint falls back to: one that no action names,
    /// then the route of a record, then the shorter path.
    let private ownPoint (points: obj) : obj =
        itemsIn points
        |> List.sortBy (fun point -> not (isNull (actionOf point)), not (isTerminal point), (partsOf point).Length)
        |> List.tryHead
        |> Option.toObj

    let private required (kind: string) (point: obj) : string list =
        itemsIn (propAt [ "args"; kind ] point)
        |> List.filter (prop "reqd" >> isTrue)
        |> List.choose (prop "name" >> textOr null >> Option.ofObj)

    /// The parameter that the entity's own route ends in, else the one query
    /// parameter that it requires, else the last parameter of a route that ends in
    /// a literal.
    let private routeIdField (config: Props) (entname: string) : string =
        let routes =
            [ "load"; "remove"; "update"; "patch" ] |> List.map (pointsOf config entname >> ownPoint)

        let last (route: obj) = List.tryLast (pathParams route)

        let own (route: obj) =
            match last route, required "query" route with
            | Some name, _ when isTerminal route -> Some name
            | _, [ name ] -> Some name
            | _ -> None

        List.tryPick own routes
        |> Option.orElse (List.tryPick last routes)
        |> Option.defaultValue "id"

    /// The identity field that the model declares, where it is not the `id` that
    /// every record has.
    let declaredIdField (config: Props) (entname: string) : string option =
        match propAt [ "entity"; entname; "id"; "field" ] config with
        | Filled field when "id" <> field -> Some field
        | _ -> None

    /// The names besides `id` that a record is found by.
    let ownIdFields (config: Props) (entname: string) : string list =
        Option.toList (declaredIdField config entname) @ [ routeIdField config entname ]
        |> List.distinct
        |> List.filter ((<>) "id")

    let private isBinary (kind: string) (part: obj) : bool =
        isText kind (prop "kind" part) && isTrue (prop "binary" part)

    /// An unnamed raw write is a slot only where the entity reads an unnamed one:
    /// elsewhere its bytes are a plain body, which is not kept.
    let movesOf (ctx: Context) : Moves =
        let body = prop "body" ctx.Point

        let readsUnnamed () =
            pointsOf ctx.Config ctx.Op.Entity "load"
            |> itemsIn
            |> List.exists (fun point -> isNull (actionOf point) && isBinary "raw" (prop "response" point))

        match ctx.Op.Name with
        | "load" when isBinary "raw" (prop "response" ctx.Point) -> Moves.Reads
        | "create"
        | "update"
        | "patch" when isBinary "raw" body && (not (isNull (actionOf ctx.Point)) || readsUnnamed ()) -> Moves.Writes
        | "create"
        | "update"
        | "patch" when
            isText "multipart" (prop "kind" body)
            && List.exists (prop "binary" >> isTrue) (itemsIn (prop "fields" body))
            ->
            Moves.Parts
        | _ -> Moves.Records

    // ---- the records that a call means

    let private nested (path: string) (value: obj) : obj =
        List.foldBack (fun name inner -> box (mapOf [ name, inner ])) (List.ofArray (path.Split '.')) value

    /// An id is compared as text: the call or the record may hold it as a number.
    let private idForms (value: obj) : obj list =
        let text = wireText value

        if "" <> text && Seq.forall Char.IsAsciiDigit text then
            [ mapOf [ "`$LIKE`", $"^{text}$" ] ]
        elif 0 <> (StructUtils.T_number &&& StructUtils.typify value) then
            [ value; text ]
        else
            [ sentForm value ]

    /// The query that finds them, by the path and the query alike: a record that
    /// its query addresses (GET /result?trace_id=) has no path parameter at all.
    let queryOf (ctx: Context) (args: Props) : Props =
        let entname = ctx.Entity.GetName()
        let ofId (name: string) = propAt [ "entity"; entname; "id"; name ] ctx.Config
        let point = pointsOf ctx.Config entname ctx.Op.Name |> ownPoint
        let compared = "id" :: required "params" point @ required "query" point

        let isHeld (name: string) (map: Props) =
            match prop name map with
            | null -> false
            | value -> not (isText "__UNDEFINED__" value)

        // With no id in the call, the one that the entity holds stands in, or the
        // parts of one that has several.
        let standing =
            match ofId "parts" with
            | _ when not (isNull (prop "id" args)) -> []
            | :? Items as parts -> List.ofSeq parts |> List.map textOf
            | _ when "list" = ctx.Op.Name -> []
            | _ -> [ "id" ]
            |> List.filter (fun name -> isHeld name ctx.Match || isHeld name ctx.Data)

        let forms (name: string) : obj list =
            [ for value in idForms (paramValue ctx ctx.Point name) do
                  mapOf [ name, value ]

                  match prop name ctx.Op.Alias with
                  | :? string as alias -> mapOf [ alias, value ]
                  | _ -> ()

                  // An alternative, never a replacement: a seed that keeps the
                  // parameter flat is still found.
                  match prop name (ofId "from") with
                  | :? string as path when path <> name -> nested path value
                  | _ -> () ]

        let query =
            mapOf
                [ "`$AND`",
                  List.ofArray (StructUtils.keysof args) @ standing
                  |> List.distinct
                  |> List.filter (fun name -> List.contains name compared)
                  |> Seq.map (fun name -> box (mapOf [ "`$OR`", Items(forms name) ]))
                  |> Items
                  |> box ]

        if not (isNull ctx.Ctrl.Explain) then
            ctx.Ctrl.Explain["test"] <- mapOf [ "query", query ]

        query

    /// The stored records that a call means. Its route may ask for more than the
    /// query reads, or take it from the entity. Most seeds name no parent, so that
    /// rules out only a record that holds another value.
    let found (ctx: Context) (records: Props) (args: Props) : Props list =
        let records =
            StructUtils.select (records, queryOf ctx args) |> mapsIn

        for record in records do
            record.Remove "$KEY" |> ignore

        if isNull ctx.Point || not (isNull (actionOf ctx.Point)) then
            records
        else
            let needs =
                [ for kind in [ "params"; "query" ] do
                      for name in required kind ctx.Point do
                          let value =
                              if "id" = name then null
                              elif "query" = kind then prop name args
                              else paramValue ctx ctx.Point name

                          if not (isNull value) then
                              name, wireText value ]

            let idfrom = propAt [ "entity"; ctx.Op.Entity; "id"; "from" ] ctx.Config

            let fits (record: Props) (name: string, text: string) =
                let held =
                    [ prop name record
                      match prop name idfrom with
                      | :? string as path -> StructUtils.getpath (record, path)
                      | _ -> () ]
                    |> List.filter (fun value -> not (isNull value || StructUtils.isnode value))
                    |> List.map wireText

                held.IsEmpty || List.contains text held

            records |> List.filter (fun record -> List.forall (fits record) needs)

    /// What the mock keeps of a request: its data, without what only the wire
    /// carries. What the path names is the text that it has there.
    let recordOf (ctx: Context) : Props =
        let named = pathNames ctx.Point

        mapOf
            [ for name, value in pairs ctx.Reqdata do
                  if RawBody <> name && "$action" <> name then
                      name, (if List.contains name named then sentForm value else callForm ctx.Point value) ]

    /// Merges what a call gives into a stored record. A list takes the place of the
    /// stored one, where the struct port's merge joins the two item by item.
    let takeOver (record: Props) (given: Props) : unit =
        let rec clear (stored: obj) (given: obj) : unit =
            for name, value in pairs (asProps given) do
                let old = prop name stored

                if StructUtils.islist value && StructUtils.islist old then
                    StructUtils.setprop (stored, name, Items()) |> ignore
                else
                    clear (asProps old) value

        clear record given
        StructUtils.merge (items [ record; given ]) |> ignore

    // ---- the answers

    let private itemKey (form: obj) : string option =
        match itemsIn form with
        | [ each; body; child ] when isText "`$EACH`" each && isText "body" body ->
            textOr "" (held "`$MERGE`" (asProps child)) |> matches @"\A`\.([^.`$]+)`\z" |> Option.map List.head
        | _ -> None

    /// The data as the API answers it, which the point's response transform says: a
    /// point with `body.item` is of an API that answers {"item": {...}}, and the
    /// transform takes that name off again on the way back.
    let private enveloped (point: Props) (data: obj) : obj =
        let form = propAt [ "transform"; "res" ] point

        match data, itemKey form, formPath form with
        | (:? Items as records), Some key, _ -> Items(records |> Seq.map (fun record -> box (mapOf [ key, record ])))
        | data, _, Some path when not (isNull data) && path.StartsWith("body.", StringComparison.Ordinal) ->
            nested (path.Substring 5) data
        | _ -> data

    let reply (ctx: Context) (status: int) (reason: string) (data: obj) : Props =
        let data = enveloped ctx.Point data

        mapOf
            [ "status", status
              "statusText", reason
              "json", box (fun () -> data)
              // Bytes, not text: the mock offers no text.
              "body", Encoding.UTF8.GetBytes "not-used" ]

    let missing (ctx: Context) : Props = reply ctx 404 "Not found" null

    // ---- bytes

    let slotOf (data: byte[]) (mediatype: string) (digest: string) : StoredSlot =
        let sum = SHA256.HashData data

        { Data = data
          Type = (if String.IsNullOrEmpty mediatype then OctetMedia else mediatype)
          Untyped = String.IsNullOrEmpty mediatype
          Etag = "\"" + lower (Convert.ToHexString(sum, 0, 16)) + "\""
          Digest = (if isNull digest then "sha-256=:" + Convert.ToBase64String sum + ":" else digest) }

    /// The bytes of a seed: a text's in UTF-8, bytes, or a list of byte values.
    let seedBytes (value: obj) : byte[] =
        match value with
        | :? (byte[]) as data -> Array.copy data
        | :? Items as list ->
            [| for value in list -> Convert.ToByte(value, CultureInfo.InvariantCulture) |]
        | null -> Array.empty
        | _ -> toBytes value

    /// The whole body of a request, as a copy: the caller keeps its own.
    let bodyBytes (body: obj) : byte[] =
        match body with
        | :? Stream as stream ->
            use all = new MemoryStream()
            stream.CopyTo all
            all.ToArray()
        | null -> Array.empty
        | _ -> Array.copy (toBytes body)

    let describe (slot: StoredSlot) : Props =
        mapOf [ "size", slot.Data.LongLength; "type", slot.Type; "etag", slot.Etag ]

    let header (fetchdef: Props) (name: string) : string =
        fheaderGet (held "headers" fetchdef) name |> Option.toObj |> textOf |> _.Trim()

    let private tagsIn (header: string) : string list =
        header.Split ',' |> List.ofArray |> List.map _.Trim() |> List.filter ((<>) "")

    let private strong (tag: string) : string =
        if tag.StartsWith("W/", StringComparison.Ordinal) then tag.Substring 2 else tag

    /// The 412 or 304 that a request's conditions call for, if any (RFC 9110,
    /// 13.2.2).
    let precondition (slot: StoredSlot option) (fetchdef: Props) (reads: bool) : int option =
        let etag = slot |> Option.map _.Etag

        let refuses =
            match header fetchdef "if-match", etag with
            | "", _ -> false
            | _, None -> true
            | wanted, Some etag -> "*" <> wanted && not (List.contains etag (tagsIn wanted))

        let isHad =
            match header fetchdef "if-none-match", etag with
            | "", _
            | _, None -> false
            | had, Some etag -> "*" = had || tagsIn had |> List.exists (fun tag -> strong tag = strong etag)

        if refuses then Some 412
        elif isHad then Some(if reads then 304 else 412)
        else None

    [<RequireQualifiedAccess>]
    type Asked =
        | Whole
        | Range of first: int64 * last: int64
        | Unsatisfiable

    /// One range of `bytes=a-b`, `bytes=a-` or `bytes=-n`. Anything else is
    /// ignored, as a server may: the whole answers.
    let rangeOf (header: string) (size: int64) : Asked =
        match matches @"\A\s*bytes\s*=\s*([0-9]*)\s*-\s*([0-9]*)\s*\z" header with
        | None
        | Some [ ""; "" ] -> Asked.Whole
        | Some [ ""; count ] ->
            match Int64.Parse(count, CultureInfo.InvariantCulture) with
            | 0L -> Asked.Unsatisfiable
            | _ when 0L = size -> Asked.Unsatisfiable
            | count -> Asked.Range(max 0L (size - count), size - 1L)
        | Some texts ->
            let first = Int64.Parse(texts[0], CultureInfo.InvariantCulture)

            let last =
                if "" = texts[1] then size - 1L else Int64.Parse(texts[1], CultureInfo.InvariantCulture)

            if size <= first then Asked.Unsatisfiable
            elif last < first then Asked.Whole
            else Asked.Range(first, min last (size - 1L))

    /// An upload's Repr-Digest in SHA-256 or SHA-512, where it sends one, must match
    /// what arrived.
    let digestHolds (header: string) (data: byte[]) : bool =
        [ "sha-256", SHA256.HashData(data: byte[]); "sha-512", SHA512.HashData(data: byte[]) ]
        |> List.tryPick (fun (label, sum) ->
            matches (@"(?:^|,)\s*" + label + @"\s*=\s*:([^:]*):") header
            |> Option.map (fun texts -> [ Convert.ToBase64String sum ] = texts))
        |> Option.defaultValue true

    /// An answer of bytes, as a body that the raw codec reads as it arrives.
    let bytesAnswer (status: int) (reason: string) (headers: (string * obj) list) (data: byte[]) : Props =
        mapOf
            [ "status", status
              "statusText", reason
              "headers", mapOf headers
              "body", (if isNull data then null else new MemoryStream(data, false))
              "json", box (fun () -> null: obj) ]

    let readSlot (ctx: Context) (fetchdef: Props) (slot: StoredSlot) : Props =
        let etag = "etag", box slot.Etag
        let size = slot.Data.LongLength

        let mediatype =
            match propAt [ "response"; "media" ] ctx.Point with
            // A file with no type, or one that the point does not declare, is served as
            // the type that it does declare, as a server would.
            | :? string as declared when slot.Untyped || not (isDeclaredType ctx.Point (essence slot.Type)) ->
                declared
            | _ -> slot.Type

        let headers (length: int64) : (string * obj) list =
            [ etag
              "accept-ranges", "bytes"
              "repr-digest", slot.Digest
              "content-type", mediatype
              "content-length", string length ]

        let asked =
            match header fetchdef "if-range" with
            | wanted when "" = wanted || slot.Etag = wanted -> rangeOf (header fetchdef "range") size
            | _ -> Asked.Whole

        match precondition (Some slot) fetchdef true, asked with
        | Some 304, _ -> bytesAnswer 304 "Not Modified" [ etag ] null
        | Some _, _ -> bytesAnswer 412 "Precondition Failed" [] null
        | None, Asked.Unsatisfiable ->
            bytesAnswer 416 "Range Not Satisfiable" [ "content-range", $"bytes */{size}" ] null
        | None, Asked.Range(first, last) ->
            bytesAnswer
                206
                "Partial Content"
                (headers (last - first + 1L) @ [ "content-range", $"bytes {first}-{last}/{size}" ])
                slot.Data[int first .. int last]
        | None, Asked.Whole -> bytesAnswer 200 "OK" (headers size) (Array.copy slot.Data)

    /// The parts of a multipart body: a name, the type it declares, and its bytes.
    /// None where the body is not as its type says.
    let multipartParts (data: byte[]) (mediatype: string) : (string * string * byte[]) list option =
        let text = Encoding.Latin1.GetString data

        let rec partsFrom (delimiter: string) (at: int) (parts: (string * string * byte[]) list) =
            let start = at + delimiter.Length

            if at < 0 then
                None
            elif 0 = String.CompareOrdinal(text, start, "--", 0, 2) then
                Some(List.rev parts)
            else
                let next = text.IndexOf("\r\n" + delimiter, start, StringComparison.Ordinal)

                let split =
                    if next < 0 then -1 else text.IndexOf("\r\n\r\n", start, next - start, StringComparison.Ordinal)

                if split < 0 then
                    None
                else
                    let head = text.Substring(start + 2, split - start - 2)

                    let named =
                        matches "^content-disposition:[^\\r\\n]*;\\s*name=\"([^\"]*)\"" head |> Option.map List.head

                    let declared = matches @"^content-type:\s*([^\r\n]*)" head |> Option.map List.head

                    let parts =
                        match named with
                        | Some name -> (name, Option.toObj declared, data[split + 4 .. next - 1]) :: parts
                        | None -> parts

                    partsFrom delimiter (next + 2) parts

        match matches "boundary=(?:\"([^\"]+)\"|([^;\\s]+))" mediatype with
        | Some texts ->
            let delimiter = "--" + String.Concat texts
            partsFrom delimiter (text.IndexOf(delimiter, StringComparison.Ordinal)) []
        | None -> None

/// The mock transport. Requests at once share its records and its slots.
type TestFeature() =
    inherit BaseFeature(Name = "test")

    let gate = obj ()
    let slots = Dictionary<string * string * string, StoredSlot>()
    let mutable records = Props()
    let mutable calls = 0

    let slotFor (entname: string, id: string, name: string) : StoredSlot option =
        match slots.TryGetValue((entname, id, name)) with
        | true, slot -> Some slot
        | _ -> None

    let explainSlot (ctx: Context) (slot: StoredSlot) : unit =
        let explain = ctx.Ctrl.Explain

        if not (isNull explain) then
            let test = shallow (held "test" explain)
            test["slot"] <- Mock.describe slot
            explain["test"] <- test

    /// The record whose slot a point names by its path. A point that names none is
    /// of the entity's one record: the first by key, where more are held.
    let slotRecord (ctx: Context) (stored: Props) : Props option =
        match Mock.pathParams ctx.Point with
        | [] ->
            StructUtils.keysof stored
            |> Array.tryHead
            |> Option.bind (fun key -> Option.ofObj (asProps stored[key]))
        | names ->
            mapOf [ for name in names -> name, paramValue ctx ctx.Point name ]
            |> Mock.found ctx stored
            |> List.tryHead

    let readSlot (ctx: Context) (fetchdef: Props) (record: Props) (name: string) : Props =
        match slotFor (ctx.Op.Entity, textOf (held "id" record), name) with
        | Some slot ->
            explainSlot ctx slot
            Mock.readSlot ctx fetchdef slot
        | None -> Mock.missing ctx

    let writeSlot (ctx: Context) (fetchdef: Props) (record: Props) (name: string) (data: byte[]) : Props =
        let at = ctx.Op.Entity, textOf (held "id" record), name

        if (Mock.precondition (slotFor at) fetchdef false).IsSome then
            Mock.reply ctx 412 "Precondition Failed" null
        elif not (Mock.digestHolds (Mock.header fetchdef "repr-digest") data) then
            Mock.reply ctx 400 "Digest Mismatch" null
        else
            let slot = Mock.slotOf data (Mock.header fetchdef "content-type") null
            slots[at] <- slot
            explainSlot ctx slot
            let answer = Mock.reply ctx 200 "OK" (copied record)
            answer["headers"] <- mapOf [ "etag", slot.Etag ]
            answer

    /// A multipart write fills a slot for each binary field, under the field's name.
    let fillSlots (ctx: Context) (fetchdef: Props) (record: Props) (data: byte[]) : Props =
        let binary =
            itemsIn (propAt [ "body"; "fields" ] ctx.Point)
            |> List.filter (prop "binary" >> isTrue)
            |> List.map (prop "name" >> textOr "")

        match Mock.multipartParts data (Mock.header fetchdef "content-type") with
        | None ->
            let answer = Mock.reply ctx 400 "Bad Request" null
            answer["body"] <- "not-used"
            answer
        | Some parts ->
            for name, mediatype, data in parts do
                if List.contains name binary then
                    slots[(ctx.Op.Entity, textOf (held "id" record), name)] <- Mock.slotOf data mediatype null

            Mock.reply ctx 200 "OK" (copied record)

    /// The record that a create makes, or, for an action on a stored one, changes.
    let created (ctx: Context) (stored: Props) : Props =
        Mock.queryOf ctx ctx.Reqdata |> ignore

        let id =
            match sentForm (paramValue ctx ctx.Point "id") with
            | null -> box (Random.Shared.NextInt64().ToString("x16", CultureInfo.InvariantCulture))
            | id -> id

        let given = asProps (copied (Mock.recordOf ctx))

        let record =
            match prop (textOf id) stored with
            | :? Props as record when not (isNull (Mock.actionOf ctx.Point)) ->
                Mock.takeOver record given
                record
            | _ -> given

        record["id"] <- id

        for name in Mock.ownIdFields ctx.Config ctx.Op.Entity do
            if isNull (held name record) then
                record[name] <- id

        StructUtils.setprop (stored, id, record) |> ignore
        record

    /// The answer of the mock server, and None where it needs the request's body and
    /// was not given that.
    let answer (ctx: Context) (fetchdef: Props) (body: byte[] option) : Props option =
        let op = ctx.Op

        // A record created for an entity that nothing seeded is kept as well.
        let stored =
            match held op.Entity records with
            | :? Props as stored -> stored
            | _ ->
                let stored = Props()
                records[op.Entity] <- stored
                stored

        let whole (record: obj) = Some(Mock.reply ctx 200 "OK" (copied record))
        let moves = Mock.movesOf ctx
        let slot = Mock.actionOf ctx.Point |> orElse (fun () -> "")

        match moves, op.Name, body with
        | Moves.Reads, _, _ ->
            match slotRecord ctx stored with
            | Some record -> Some(readSlot ctx fetchdef record slot)
            | None -> Some(Mock.missing ctx)
        | Moves.Writes, _, body ->
            match slotRecord ctx stored with
            | Some record -> body |> Option.map (writeSlot ctx fetchdef record slot)
            | None -> Some(Mock.missing ctx)
        | _, "load", _ ->
            match Mock.found ctx stored ctx.Reqmatch with
            | record :: _ -> whole record
            | [] -> Some(Mock.missing ctx)
        | _, "list", _ -> whole (Mock.found ctx stored ctx.Reqmatch |> Seq.map box |> Items)
        | _, "remove", _ ->
            match Mock.found ctx stored ctx.Reqmatch with
            // An action has an endpoint of its own, which leaves the record.
            | record :: _ when isNull (Mock.actionOf ctx.Point) ->
                StructUtils.delprop (stored, held "id" record) |> ignore
            | _ -> ()

            whole null
        | _, ("update" | "patch"), body ->
            match Mock.found ctx stored (Mock.recordOf ctx), body with
            // An update that misses is a 404, and never another record.
            | [], _ -> Some(Mock.missing ctx)
            | _, None when Moves.Parts = moves -> None
            | record :: _, _ ->
                Mock.takeOver record (Mock.recordOf ctx)

                match body with
                | Some data when Moves.Parts = moves -> Some(fillSlots ctx fetchdef record data)
                | _ -> whole record
        | Moves.Parts, "create", None -> None
        | Moves.Parts, "create", Some data -> Some(fillSlots ctx fetchdef (created ctx stored) data)
        | _, "create", _ -> whole (created ctx stored)
        | _ -> Some(Mock.reply ctx 404 "Unknown operation" null)

    let transport (ctx: Context) (_: string) (fetchdef: Props) : obj =
        match lock gate (fun () -> answer ctx fetchdef None) with
        | Some answered -> answered
        | None ->
            // A body is read only for a record that is there, and outside the lock,
            // as its source can make a request of its own. The answer then looks
            // the record up again.
            let data = Mock.bodyBytes (held "body" fetchdef)
            lock gate (fun () -> answer ctx fetchdef (Some data)) |> Option.toObj |> box

    /// The transport under simulated conditions: a latency, fixed or the middle of
    /// `{ min, max }`, the first `errorTimes` calls without a connection, the first
    /// `failTimes` answered by `failStatus`, or no network at all where `offline`.
    /// It counts the calls, so a test gets the same each time.
    let simulated (net: Props) (sleep: (int -> unit) option) : Context -> string -> Props -> obj =
        let latency =
            match held "latency" net with
            | :? Props as range ->
                let least = foptInt range "min" 0
                least + max 0 (foptInt range "max" least - least) / 2
            | _ -> foptInt net "latency" 0

        let faults = bodyFaults (held "body" net) (fwait sleep CancellationToken.None >> ignore)

        fun ctx url fetchdef ->
            let call = Interlocked.Increment &calls

            if fwait sleep (signalOf fetchdef) latency then
                raise (abortError ctx)
            elif isTrue (held "offline" net) then
                raise (ctx.MakeError("netsim_offline", $"Simulated network offline (URL was: \"{url}\")"))
            elif call <= foptInt net "errorTimes" 0 then
                raise (ctx.MakeError("netsim_conn", $"Simulated connection error (call {call})"))
            elif call <= foptInt net "failTimes" 0 then
                mapOf
                    [ "status", foptInt net "failStatus" 503
                      "statusText", "Simulated Failure"
                      "body", Encoding.UTF8.GetBytes "not-used"
                      "json", box (fun () -> null: obj)
                      "headers", Props() ]
            else
                faults ctx (transport ctx url fetchdef) fetchdef

    /// Each slot described, never its bytes: entity, id, slot, and then its `size`,
    /// `type` and `etag`.
    member _.Slots() : Props =
        let within (name: string) (map: Props) : Props =
            match held name map with
            | :? Props as inner -> inner
            | _ ->
                let inner = Props()
                map[name] <- inner
                inner

        lock gate (fun () ->
            let all = Props()

            for kv in slots do
                let entname, id, name = kv.Key
                (all |> within entname |> within id)[name] <- Mock.describe kv.Value

            all)

    /// Seeds the slots of an entity's records, as the `binary` option does:
    /// `[ "planet", [ "p01", [ "photo", content ] ] ]`, where the content is a text,
    /// bytes, or a list of byte values, or a map with that as its `data`, and a
    /// `type` and a `digest`, answered as it is given. The entity's unnamed slot goes
    /// by `$body`.
    member _.SeedSlots(seeds: obj) : unit =
        let within (map: obj) = pairs (asProps map)

        lock gate (fun () ->
            for entname, ids in within (formed seeds) do
                for id, named in within ids do
                    for name, seed in within named do
                        let data, mediatype, digest =
                            match seed with
                            | :? Props as seed ->
                                held "data" seed, textOr null (held "type" seed), textOr null (held "digest" seed)
                            | _ -> seed, null, null

                        slots[(entname, id, (if RawBody = name then "" else name))] <-
                            Mock.slotOf (Mock.seedBytes data) mediatype digest)

    override this.Init(ctx, options) =
        ctx.Client.Mode <- "test"

        // The mock writes its own copy of the records: every request reads the
        // client's options, so they stay as the client was built.
        records <- asProps (copied (held "entity" options)) |> orElse Props
        calls <- 0
        lock gate slots.Clear
        this.SeedSlots(held "binary" options)

        for entname, stored in pairs records do
            let declared = Mock.declaredIdField ctx.Config entname
            let fields = Mock.ownIdFields ctx.Config entname

            for id, record in StructUtils.items stored do
                match record with
                | :? Props as record ->
                    record["id"] <- id

                    for name in fields do
                        // A seed that says what its route's parameter holds keeps it.
                        if declared = Some name || isNull (held name record) then
                            record[name] <- id
                | _ -> ()

        ctx.Utility.Fetcher <-
            match held "net" options with
            | :? Props as net -> simulated net (foptSleep this.Name "net.sleep" options)
            | _ -> transport
