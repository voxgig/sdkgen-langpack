// ProjectName SDK test: the API's credentials go to the API's origins alone, and a
// bare request to any other carries nothing of the client's. No case names an entity.

module ProjectNameSdk.Test.OriginTest

open System
open System.Collections.Generic
open System.Collections.ObjectModel
open System.IO
open System.Net.Sockets
open System.Security.Cryptography.X509Certificates
open System.Text
open System.Threading
open Voxgig.Struct
open ProjectNameSdk
open ProjectNameSdk.Util

let private key = "APIKEY-canary-k4f8w2"
let private bearer = "BEARER-canary-b7d2x5"
let private option = "OPTION-canary-o5h3j7"
let private cookie = "COOKIE-canary-c2m8l6"
let private stated = "STATED-canary-l1k5m3"
let private secret = "SECRET-canary-s9p4v1"
let private linkSignature = "CAPSIG-p9o8i7u6y5"
let private linkKey = "CAPKEY-q1w2e3/20261230/eu-west-1/s3/request"
let private linkToken = "captok-7"

/// As a store signs a download: plain values beside the secret ones.
let private signedPath =
    "/file?X-Amz-Algorithm=HMAC-SHA256&X-Amz-Credential="
    + Uri.EscapeDataString linkKey
    + "&X-Amz-Expires=3600&X-Amz-SignedHeaders=host&X-Amz-Security-Token="
    + linkToken
    + "&X-Amz-Signature="
    + linkSignature
    + "&response-content-type=application%2Foctet-stream"
    + "&response-content-disposition=attachment%3B%20filename%3Dtalk.wav"

/// Under a name that no scheme places its credential in.
let private crumb = "origin-probe=" + cookie

/// The header by which a call names the redirect it wants: an operation's path is the
/// SDK's own.
let private routed = "x-origin-route"

let private answered (status: int) (headers: (string * string) list) (asked: Asked) : Answer =
    let body = if "HEAD" = asked.Method then [||] else Encoding.UTF8.GetBytes "{}"
    bytes status (("Content-Type", "application/json") :: headers) body

/// The API, and one other server by two names: a server that a point declares, and
/// another host.
type private Wire() =
    let other =
        new Origin(fun asked ->
            match asked.Path with
            | "/hop" -> moved 302 ("http://localhost:" + (asked.Header "host").Split(':')[1] + "/landed")
            | "/hop-same" -> moved 302 "/landed"
            | "/denied" -> answered 403 [] asked
            | _ -> answered 200 [] asked)

    let elsewhere = other.Base.Replace("127.0.0.1", "localhost")

    let api =
        new Origin(fun asked ->
            match asked.Path, asked.Header routed with
            | "/signed", _ -> moved 307 (elsewhere + signedPath)
            | "/created", _ -> answered 201 [ "Location", elsewhere + signedPath ] asked
            | "/up", _
            | _, "declared" -> moved 307 (other.Base + "/landed")
            | "/up-other", _
            | _, "elsewhere" -> moved 307 (elsewhere + "/landed")
            | _ -> answered 200 [] asked)

    member _.Api = api.Base
    member _.Declared = other.Base
    member _.Elsewhere = elsewhere
    member _.AtApi = api.Asked
    member _.AtOther = other.Asked

    interface IDisposable with
        member _.Dispose() =
            (api :> IDisposable).Dispose()
            (other :> IDisposable).Dispose()

let private hostOf (url: string) : string = url.Substring "http://".Length

/// A call's context, on a point where one is given.
let private calling (client: ProjectNameSDK) (point: Props) : Context =
    let given =
        mapOf
            [ "opname", "load"
              if not (isNull point) then
                  "point", point ]

    client.GetUtility().MakeContext given (client.GetRootCtx())

let private server (url: string) : Props = mapOf [ "url", url ]
let private servers (all: Props list) : Props = mapOf [ "servers", listOf [ for one in all -> one ] ]
let private statusOf (answer: obj) : int = toInt (held "status" (asProps answer))
let private asking (method: string) (headers: Props) : Props = mapOf [ "method", method; "headers", headers ]

/// What the client masks in every call.
let private keptBy (client: ProjectNameSDK) : string list = client.GetRootCtx().CleanCfg.Values

/// A client without a credential, which a project may require.
let private quiet (given: (string * obj) list) : ProjectNameSDK = client ([ "auth", box off ] @ given)

/// A client whose credential goes where this SDK places one, beside a header and a
/// cookie that are options.
let private loaded (wire: Wire) (given: (string * obj) list) : ProjectNameSDK =
    let own =
        mapOf ([ "base", box wire.Api; "headers", mapOf [ "x-opt", option; "cookie", crumb ] ] @ given)

    keyedClient (over (credential [ key; secret ]) own)

/// Whether the SDK's credential is itself a header named Cookie, which the API is sent
/// in place of the options'.
let private isCookieHeader: bool =
    match keyed placing (asGiven (credential [ key; secret ])) |> Option.bind schemeOf with
    | None -> false
    | Some scheme ->
        let place = textOf (propAt [ "auth"; "in" ] scheme)

        "query" <> place
        && "cookie" <> place
        && "cookie" = lower (textOf (propAt [ "auth"; "name" ] scheme))

let private statedHeaders () : Props =
    mapOf [ "Content-Type", "application/octet-stream"; "Range", "bytes=0-9" ]

// ---- what the API's origins are

let origins =
    suite
        "origin"
        [ test "the base, a server of the point and a link's own origin are the API's" (fun () ->
              let client = tester [ "base", "https://api.example.test/v1" ]
              let none = calling client null

              for url in
                  [ "https://api.example.test/v2/x"
                    "https://API.example.test"
                    "https://api.example.test:443/x"
                    "HTTPS://api.example.test/v1/a?b=c#d" ] do
                  check url (isApiOrigin none url null)

              let pointed = calling client (servers [ server "https://upload.example.test/api/2.0" ])
              check "a server" (isApiOrigin pointed "https://upload.example.test/v1/x" null)
              let link = mapOf [ "origins", items [ "https://files.example.test" ] ]
              check "a link" (isApiOrigin none "https://files.example.test/a/b" link))

          test "another point's server, another host and what is no URL are not" (fun () ->
              use wire = new Wire()
              let client = tester [ "base", "https://api.example.test/v1" ]
              let none = calling client null

              let others: obj list =
                  [ "http://api.example.test/v1/x"
                    "https://api.example.test:8443/v1/x"
                    "https://upload.example.test/v1/x"
                    "https://example.test/v1"
                    "https://api.example.test.evil.test/v1"
                    "https://user:pw@api.example.test.evil.test/"
                    "//api.example.test/x"
                    "/v1/x"
                    "v1/x"
                    ""
                    "not a url"
                    "file:///etc/passwd"
                    42
                    null ]

              for url in others do
                  check (show url) (not (isApiOrigin none url null))

              let upload = "https://upload.example.test/v1/x"
              check "no server" (not (isApiOrigin (calling client (servers [])) upload null))

              let point =
                  servers [ server "https://upload.example.test"; server "https://{region}.example.test" ]

              let pointed = calling client point
              check "http for https" (not (isApiOrigin pointed "http://upload.example.test/v1/x" null))
              check "a server that names a variable" (not (isApiOrigin pointed "https://eu.example.test/x" null))
              let link = mapOf [ "origins", items [ "https://files.example.test" ] ]
              check "no origin" (not (isApiOrigin none "https://files.example.test/a" (mapOf [ "origins", Items() ])))
              check "another port" (not (isApiOrigin none "https://files.example.test:444/a" link))

              let here = calling (tester [ "base", wire.Declared ]) null
              check "127.0.0.1" (isApiOrigin here (wire.Declared + "/x") null)
              check "localhost" (not (isApiOrigin here (wire.Elsewhere + "/x") null)))

          test "without a base, neither it nor a relative server names one" (fun () ->
              use wire = new Wire()
              let client = quiet [ "base", "" ]
              let url = wire.Api + "/x"
              check "the base" (not (isApiOrigin (calling client null) url null))
              check "a server" (not (isApiOrigin (calling client (servers [ server "/relative" ])) url null)))

          test "without a base, the URL that a direct call was given names one" (fun () ->
              use wire = new Wire()

              let direct (start: string) =
                  let ctx = calling (quiet [ "base", start ]) null
                  ctx.Out["direct"] <- mapOf [ "path", $"{wire.Elsewhere}/direct"; "query", Props() ]
                  ctx

              check "its own" (isApiOrigin (direct "") (wire.Elsewhere + "/elsewhere") null)
              check "another" (not (isApiOrigin (direct "") (wire.Api + "/elsewhere") null))
              check "with a base" (not (isApiOrigin (direct wire.Api) (wire.Elsewhere + "/elsewhere") null)))

          test "the client's TLS trust holds there, and where a request that is not bare began" (fun () ->
              let client = quiet [ "base", "https://api.example.test" ]
              let api = "https://api.example.test/x"
              let files = "https://files.example.test/f"
              let sent = "https://eu.example.test/x"
              let plain = Props()
              let bare = markBare files (mapOf [ "headers", Props() ])
              let declared = servers [ server "https://files.example.test" ]

              for url, first, fetchdef, point, holds in
                  [ api, api, plain, null, true
                    files, api, plain, null, false
                    "http://api.example.test/x", api, plain, null, false
                    // A chain that comes back, and a server that the operation declares.
                    api, files, plain, null, true
                    files, api, plain, declared, true
                    // A request that a feature sent elsewhere, credentials and all.
                    sent, sent, plain, null, true
                    files, sent, plain, null, false
                    files, files, bare, null, false
                    api, files, bare, null, true ] do
                  check $"{url} after {first}" (holds = trustHolds (calling client point) url first fetchdef)) ]

// ---- a server as the client reaches it

let private variables (given: (string * obj) list) : string * obj =
    "server", mapOf [ "variable", mapOf given ]

let private regional =
    mapOf
        [ "url", "https://eu.files.example.test/v1"
          "template", "https://{region}.files.example.test/{version}"
          "variables", mapOf [ "region", "eu"; "version", "v1" ] ]

let private reached (given: (string * obj) list) (server: Props) : string * string list =
    serverUrl (calling (quiet ([ "base", box "https://api.example.test" ] @ given)) null) server

let serverUrls =
    suite
        "origin: a server"
        [ test "each variable takes the option's value by its name, else its default" (fun () ->
              equal ("https://eu.files.example.test/v1", []) (reached [] regional)
              let given = [ variables [ "region", "us"; "other", "x" ] ]
              equal ("https://us.files.example.test/v1", []) (reached given regional)
              // Without the template, only a variable that the URL still names can be given.
              let filled = SdkOption.without [ "template" ] regional
              equal ("https://eu.files.example.test/v1", []) (reached given filled))

          test "one with neither is missing, and has a stand-in in test mode" (fun () ->
              let tenant = mapOf [ "url", "https://{tenant}.example.test"; "variables", Props() ]
              equal ("https://{tenant}.example.test", [ "tenant" ]) (reached [] tenant)
              equal ("https://test-tenant.example.test", []) (serverUrl (calling (tester []) null) tenant))

          test "a relative server resolves against the base" (fun () ->
              for start, url, want in
                  [ "https://api.example.test/v2/", "/upload", "https://api.example.test/upload"
                    "https://api.example.test/v2/", "upload", "https://api.example.test/v2/upload"
                    "https://api.example.test/v2/",
                    "/open?next=https://files.example.test/a",
                    "https://api.example.test/open?next=https://files.example.test/a"
                    "https://api.example.test/v2", "?version=2", "https://api.example.test/v2?version=2" ] do
                  equal (want, []) (reached [ "base", start ] (server url)))

          test "one that opens the URL is its origin, of https where its value names no scheme" (fun () ->
              let opens =
                  mapOf
                      [ "url", "https://files.example.test/files"
                        "template", "{origin}/files"
                        "variables", mapOf [ "origin", "files.example.test" ] ]

              equal ("https://files.example.test/files", []) (reached [] opens)
              let local = [ variables [ "origin", "http://localhost:9000" ] ]
              equal ("http://localhost:9000/files", []) (reached local opens)
              let host (value: string) =
                  reached [ "base", "https://api.example.test/v2/"; variables [ "host", value ] ] (server "{host}/v1")

              equal ("https://eu.example.test:8443/v1", []) (host "eu.example.test:8443")
              equal ("https://api.example.test/up/v1", []) (host "/up")
              equal ("{host}/v1", [ "host" ]) (reached [] (server "{host}/v1")))

          test "one whose name has a hyphen is filled too" (fun () ->
              let box' =
                  mapOf
                      [ "url", "https://upload.box.test/api/2.0"
                        "template", "https://{box-upload-server}/api/2.0"
                        "variables", mapOf [ "box-upload-server", "upload.box.test" ] ]

              equal ("https://upload.box.test/api/2.0", []) (reached [] box')
              let given = [ variables [ "box-upload-server", "eu.box.test" ] ]
              equal ("https://eu.box.test/api/2.0", []) (reached given box')
              equal [ "tenant-id" ] (snd (reached [] (server "https://{tenant-id}.example.test"))))

          test "it is an origin of the API as filled, and none while a variable is missing" (fun () ->
              let start: string * obj = "base", "https://api.example.test"
              let given = calling (quiet [ start; variables [ "region", "us" ] ]) (servers [ regional ])
              check "as filled" (isApiOrigin given "https://us.files.example.test/f" null)
              check "as its default" (not (isApiOrigin given "https://eu.files.example.test/f" null))
              let open' = calling (quiet [ start ]) (servers [ server "https://{tenant}.example.test" ])
              check "unfilled" (not (isApiOrigin open' "https://acme.example.test/f" null))) ]

// ---- the bare request

type private Fetch = Context -> string -> Props -> obj

/// A client whose transport, beneath every feature, is this wrapper of its own.
let private wrapping (wire: Wire) (given: (string * obj) list) (wrap: Fetch -> Fetch) : ProjectNameSDK =
    let fetcher: Fetch = wrap (makeUtility().Fetcher)
    let own = [ "base", box wire.Api; "auth", off; "utility", mapOf [ "fetcher", fetcher ] ]
    client (pairs (over (credential [ key; secret ]) (mapOf (own @ given))))

let private with' (name: string) (value: obj) (map: Props) : Props =
    let map = shallow map
    map[name] <- value
    map

let private headersIn (fetchdef: Props) : Props = asProps (held "headers" fetchdef)

/// A definition with one header more, or changed.
let private plus (name: string) (value: obj) (fetchdef: Props) : Props =
    with' "headers" (with' name value (headersIn fetchdef)) fetchdef

/// A request as a wrapper that builds its own would: the method and the headers.
let private rebuilt (fetchdef: Props) : Props =
    mapOf [ "method", held "method" fetchdef; "headers", shallow (headersIn fetchdef) ]

let private okay () : Props =
    answer 200 [ "content-type", "application/json" ] (Props())

/// A signer as the hmac feature is one, which leaves a bare request alone.
let private signing (signed: List<string>) (inner: Fetch) : Fetch =
    fun ctx url fetchdef ->
        if (bareOf ctx url fetchdef).IsSome then
            inner ctx url fetchdef
        else
            signed.Add url
            inner ctx url (plus "x-hmac" "signed" fetchdef)

let private refusedLink (client: ProjectNameSDK) (url: string) (spec: Props) : string =
    (refused "binary_link_refused" (fun () -> bareRequest (calling client null) url spec)).Message

let bares =
    suite
        "origin: a bare request"
        [ test "is sent nothing of the client's" (fun () ->
              use wire = new Wire()
              let client = loaded wire []
              let ctx = calling client null
              let prepared = client.Prepare [ "path", "/ok" ]

              // The control: what the API itself is sent.
              let credentials =
                  [ for _, value in pairs (headersIn prepared) do
                        match value with
                        | :? string as text when ctx.Utility.CleanSecret ctx "x-probe" text -> text
                        | _ -> () ]

              equal 200 (statusOf (ctx.Utility.Fetcher ctx (textOf (held "url" prepared)) prepared))
              let control = wire.AtApi.Head
              equal option (control.Header "x-opt")

              if not isCookieHeader then
                  contains crumb (control.Header "cookie")

              let sent = [ for kv in control.Headers -> kv.Value ]
              equal [] (List.except sent credentials)

              for method in [ "GET"; "HEAD"; "PUT" ] do
                  let spec = asking method (statedHeaders ())
                  let spec = if "PUT" = method then with' "body" "BYTES" spec else spec
                  equal 403 (statusOf (bareRequest ctx (wire.Declared + "/denied") spec))

              equal [ "GET"; "HEAD"; "PUT" ] [ for asked in wire.AtOther -> asked.Method ]

              for asked in wire.AtOther do
                  equal "application/octet-stream" (asked.Header "content-type")
                  equal "bytes=0-9" (asked.Header "range")
                  check "the SDK's user agent" ("PROJECTUSERAGENT" <> asked.Header "user-agent")
                  let names = Set.ofSeq asked.Headers.Keys
                  let own = Set [ "authorization"; "cookie"; "x-opt"; "x-api-key" ]
                  equal [] (List.ofSeq (Set.intersect own names))
                  let all = asked.Target + String.Join("\n", asked.Headers)

                  for canary in [ key; option; cookie ] @ credentials do
                      lacks canary all)

          test "sends a credential that its link states, and masks it from then on" (fun () ->
              use wire = new Wire()
              let ctx = calling (loaded wire [ "auth", off ]) null
              let token = "Token " + stated
              check "masked before" (not (ctx.Utility.CleanSecret ctx "x-note" token))
              let headers = mapOf [ "authorization", token; "x-amz-meta-note", "kept" ]
              equal 200 (statusOf (bareRequest ctx (wire.Declared + "/landed") (asking "GET" headers)))
              equal token (wire.AtOther.Head.Header "authorization")
              equal "kept" (wire.AtOther.Head.Header "x-amz-meta-note")
              check "not masked after" (ctx.Utility.CleanSecret ctx "x-note" token)
              let note = mapOf [ "note", $"the token is {stated}" ]
              lacks stated (StructUtils.jsonify (ctx.Utility.Clean ctx note)))

          test "ends the life of such a credential with its call" (fun () ->
              use wire = new Wire()
              let client = loaded wire [ "auth", off ]
              let kept = keptBy client
              let ctx = calling client null
              let token = "Token " + stated
              let spec = asking "GET" (mapOf [ "authorization", token ])
              equal 200 (statusOf (bareRequest ctx (wire.Declared + "/landed") spec))
              check "its call" (ctx.Utility.CleanSecret ctx "x-note" token)
              check "a later one" (not (ctx.Utility.CleanSecret (calling client null) "x-note" token))
              equal kept (keptBy client))

          test "keeps its credential on its own origin through a redirect" (fun () ->
              use wire = new Wire()
              let ctx = calling (loaded wire [ "auth", off ]) null
              let token = "Token " + stated

              for path in [ "/hop-same"; "/hop" ] do
                  let spec = asking "GET" (mapOf [ "authorization", token ])
                  equal 200 (statusOf (bareRequest ctx (wire.Declared + path) spec))

              let declared = hostOf wire.Declared

              equal
                  [ declared + "/hop-same", token
                    declared + "/landed", token
                    declared + "/hop", token
                    hostOf wire.Elsewhere + "/landed", null ]
                  [ for asked in wire.AtOther -> asked.Header "host" + asked.Target, asked.Header "authorization" ]

              for asked in wire.AtOther do
                  check "the SDK's user agent" ("PROJECTUSERAGENT" <> asked.Header "user-agent"))

          test "sends the bytes of a stream" (fun () ->
              use wire = new Wire()
              let ctx = calling (loaded wire [ "auth", off ]) null
              let spec = asking "PUT" (mapOf [ "content-type", "application/octet-stream" ])
              let spec = with' "body" (streamOf "STREAMED-BYTES") spec
              equal 200 (statusOf (bareRequest ctx (wire.Declared + "/landed") spec))
              equal "STREAMED-BYTES" (List.exactlyOne wire.AtOther).Text)

          test "fails where a wrapper adds, changes or respells a header" (fun () ->
              use wire = new Wire()

              let changes: (string * (Props -> Props)) list =
                  [ "x-added", plus "x-added" "added-value"
                    "x-added",
                    (fun fetchdef ->
                        (headersIn fetchdef)["X-Added"] <- "added-value"
                        fetchdef)
                    "range", plus "range" "bytes=0-99999"
                    "range", plus "range" null
                    "authorization", plus "Authorization" $"Bearer {bearer}" ]

              for name, change in changes do
                  let sent = List<string>()

                  let record (url: string) (_: Props) : obj =
                      sent.Add url
                      okay ()

                  let client =
                      wrapping wire [ transport record ] (fun inner ctx url def -> inner ctx url (change def))

                  for method in [ "GET"; "HEAD"; "PUT" ] do
                      let headers = with' "authorization" $"Token {stated}" (statedHeaders ())
                      let spec = asking method headers
                      let spec = if "PUT" = method then with' "body" "BYTES" spec else spec
                      let said = refusedLink client (wire.Declared + "/landed") spec
                      contains name said

                      for value in [ "added-value"; "99999"; bearer; stated ] do
                          lacks value said

                  equal 0 sent.Count
                  let ctx = calling client null
                  let own = asking "GET" (mapOf [ "x-opt", option ])
                  ctx.Utility.Fetcher ctx (wire.Api + "/ok") own |> ignore
                  equal [ wire.Api + "/ok" ] (List.ofSeq sent))

          test "reads the headers that a wrapper hands on in another container, or refuses them" (fun () ->
              use wire = new Wire()
              let added = $"Bearer {bearer}"
              let more (headers: Props) = with' "authorization" added headers

              let carriers: (string * (Props -> obj)) list =
                  [ "a map without case",
                    (fun headers ->
                        let map = Props(headers, StringComparer.OrdinalIgnoreCase)
                        map["Authorization"] <- added
                        map)
                    "a sorted map", (fun headers -> SortedDictionary<string, obj>(more headers))
                    "a read-only map", (fun headers -> ReadOnlyDictionary<string, obj>(more headers))
                    "an F# map", (fun headers -> Map(pairs (more headers)))
                    "an F# list of pairs", (fun headers -> pairs (more headers))
                    "a map of texts",
                    (fun headers -> dict [ for name, value in pairs (more headers) -> name, textOf value ])
                    "a text", (fun _ -> $"authorization: {added}")
                    "a value that is no text", (fun headers -> with' "authorization" (items [ added ]) headers) ]

              for carrier, change in carriers do
                  let sent = List<string>()

                  let record (url: string) (_: Props) : obj =
                      sent.Add url
                      okay ()

                  let client =
                      wrapping wire [ transport record ] (fun inner ctx url def ->
                          inner ctx url (with' "headers" (change (headersIn def)) def))

                  let said = refusedLink client (wire.Declared + "/landed") (asking "GET" (statedHeaders ()))
                  lacks bearer said
                  check $"{carrier}: {said}" (said.Contains "authorization" || said.Contains "cannot be read")
                  equal 0 sent.Count)

          test "fails where a wrapper moves it to another URL or method" (fun () ->
              use wire = new Wire()

              let wraps: (string * (Fetch -> Fetch)) list =
                  [ "URL", (fun inner ctx _ def -> inner ctx (wire.Elsewhere + "/moved") def)
                    "method", (fun inner ctx url def -> inner ctx url (with' "method" "POST" def)) ]

              for name, wrap in wraps do
                  let client = wrapping wire [] wrap
                  contains name (refusedLink client (wire.Declared + "/landed") (asking "GET" (Props())))

              equal 0 (wire.AtApi.Length + wire.AtOther.Length))

          test "stays bare where a wrapper builds it again without its mark" (fun () ->
              use wire = new Wire()
              let ctx = calling (wrapping wire [] (fun inner ctx url def -> inner ctx url (rebuilt def))) null
              let spec = asking "GET" (mapOf [ "range", "bytes=0-9" ])
              equal 403 (statusOf (bareRequest ctx (wire.Declared + "/denied") spec))
              let asked = List.exactlyOne wire.AtOther
              equal "bytes=0-9" (asked.Header "range")
              let names = Set.ofSeq asked.Headers.Keys
              equal [] (List.ofSeq (Set.intersect (Set [ "authorization"; "cookie"; "x-api-key" ]) names))
              check "the SDK's user agent" ("PROJECTUSERAGENT" <> asked.Header "user-agent")
              equal 0 (held "bare" ctx.Out :?> List<Bare>).Count

              let adding =
                  wrapping wire [] (fun inner ctx url def ->
                      inner ctx url (plus "authorization" $"Bearer {bearer}" (rebuilt def)))

              let said = refusedLink adding (wire.Declared + "/landed") (asking "GET" (Props()))
              contains "authorization" said
              lacks bearer said
              equal 1 wire.AtOther.Length)

          test "fails where a wrapper builds it again and moves it" (fun () ->
              use wire = new Wire()

              for move in [ (fun url -> url + "?added=1"); (fun _ -> wire.Elsewhere + "/moved") ] do
                  for added in [ Props(); mapOf [ "authorization", $"Bearer {bearer}" ] ] do
                      let signed = List<string>()

                      let client =
                          wrapping wire [] (fun inner ctx url def ->
                              let headers = over (headersIn def) added
                              signing signed inner ctx (move url) (with' "headers" headers (rebuilt def)))

                      let said = refusedLink client (wire.Declared + "/landed") (asking "GET" (Props()))
                      contains "URL" said
                      lacks bearer said
                      equal 0 signed.Count

              equal 0 (wire.AtApi.Length + wire.AtOther.Length))

          test "leaves a request to the API beside it, in the same call, the API's" (fun () ->
              use wire = new Wire()
              let signed = List<string>()

              let client =
                  wrapping wire [] (fun inner ctx url def ->
                      let own = signing signed inner ctx (wire.Api + "/ok") (asking "GET" (Props()))
                      equal 200 (statusOf own)
                      signing signed inner ctx url def)

              let spec = asking "GET" (Props())
              equal 200 (statusOf (bareRequest (calling client null) (wire.Declared + "/landed") spec))
              equal "signed" ((List.exactlyOne wire.AtApi).Header "x-hmac")
              equal null ((List.exactlyOne wire.AtOther).Header "x-hmac"))

          test "is checked in front of a caller's transport and of the mock" (fun () ->
              use wire = new Wire()
              let sent = List<string * obj>()
              let url = wire.Declared + "/file"

              let mine: Fetch =
                  fun _ url fetchdef ->
                      sent.Add(url, held "headers" fetchdef)
                      okay ()

              let built () =
                  let record =
                      { Url = url
                        Method = "GET"
                        Headers = Map [ "range", "bytes=0-9" ] }

                  with' "bare" record (asking "GET" (mapOf [ "range", "bytes=0-9" ]))

              let own = loaded wire [ "utility", mapOf [ "fetcher", mine ] ]

              for client in [ own; tester [] ] do
                  let fetcher = client.GetUtility().Fetcher (calling client null)
                  let added () = fetcher url (plus "authorization" $"Bearer {bearer}" (built ()))
                  refused "binary_link_refused" added |> ignore
                  let gone () = fetcher (wire.Elsewhere + "/file") (built ())
                  refused "binary_link_refused" gone |> ignore

              equal 0 sent.Count
              equal 200 (statusOf (own.GetUtility().Fetcher (calling own null) url (built ())))
              equal [ url, mapOf [ "range", "bytes=0-9" ] ] [ for url, headers in sent -> url, headers :?> Props ]) ]

// ---- redirects

let private apiHeaders () : Props =
    mapOf [ "authorization", $"Bearer {bearer}"; "x-api-key", key; "cookie", crumb; "x-opt", option ]

let redirects =
    suite
        "origin: a redirect"
        [ test "to a server that the point declares keeps the credential" (fun () ->
              use wire = new Wire()
              let point = servers [ server (wire.Declared + "/api/2.0") ]
              let ctx = calling (loaded wire [ "auth", off ]) point
              equal 200 (statusOf (ctx.Utility.Fetcher ctx (wire.Api + "/up") (asking "GET" (apiHeaders ()))))
              let landed = List.exactlyOne wire.AtOther
              equal (hostOf wire.Declared) (landed.Header "host")

              for name, value in pairs (apiHeaders ()) do
                  equal value (landed.Header name))

          test "to another host, or from a point that declares no server, carries none" (fun () ->
              for path, hasServer in [ "/up-other", true; "/up", false ] do
                  use wire = new Wire()
                  let point = if hasServer then servers [ server wire.Declared ] else null
                  let ctx = calling (loaded wire [ "auth", off ]) point
                  equal 200 (statusOf (ctx.Utility.Fetcher ctx (wire.Api + path) (asking "GET" (apiHeaders ()))))
                  let landed = List.exactlyOne wire.AtOther
                  let names = Set.ofSeq landed.Headers.Keys
                  equal [] (List.ofSeq (Set.intersect (Set [ "authorization"; "x-api-key"; "cookie" ]) names))
                  equal option (landed.Header "x-opt"))

          test "has what it names masked for its call, and the client keeps none of it" (fun () ->
              use wire = new Wire()
              let client = loaded wire []
              let kept = keptBy client
              let link = wire.Elsewhere + signedPath
              let seen = String.Join(" ", "CAPSIG", linkSignature, linkKey, linkToken, link)
              let plain = "host 3600 application/octet-stream attachment; filename=talk.wav"

              let download = calling client null
              let transfer = mapOf [ "slot", "file"; "direction", "read" ]
              let spec = with' "transfer" transfer (asking "GET" (apiHeaders ()))
              equal 200 (statusOf (download.Utility.Fetcher download (wire.Api + "/signed") spec))
              equal 1 wire.AtOther.Length

              // An answer that names a resource there, as the one that makes an upload
              // session does.
              let create = calling client (Props())
              create.Spec <- Spec(mapOf [ "base", wire.Api; "path", "created"; "method", "POST" ])
              equal 201 (create.Utility.MakeRequest create).Status

              for call in [ download; create ] do
                  equal "CAPSIG [redacted] [redacted] [redacted] [redacted]" (call.Utility.Clean call seen)
                  equal plain (call.Utility.Clean call plain)

              let later = calling client null
              equal seen (later.Utility.Clean later seen)
              equal kept (keptBy client))

          // .NET's Uri decodes an escape that a server need not have written.
          test "has a URL that an answer names masked as it came" (fun () ->
              use wire = new Wire()
              let ctx = calling (loaded wire []) null
              let query = "sig=%7E" + linkSignature + "%2D1"
              let named = wire.Elsewhere + "/file%7E1?" + query
              registerLocation ctx wire.Api (mapOf [ "location", named ])
              equal "[redacted] ?[redacted]" (ctx.Utility.Clean ctx $"{named} ?{query}"))

          test "gives an answer that names the URL it came from" (fun () ->
              use wire = new Wire()
              let ctx = calling (loaded wire [ "auth", off ]) (servers [ server wire.Declared ])
              let from (path: string) =
                  ctx.Utility.Fetcher ctx (wire.Api + path) (asking "GET" (apiHeaders ())) |> asProps |> held "url"

              equal (wire.Declared + "/landed") (from "/up")
              equal (wire.Api + "/ok") (from "/ok")) ]

// ---- what a client sends to another origin through its calls

/// A client whose every call goes to a point with this server besides, as a model that
/// declares it for the operation would give. Without a base it has none, whatever the
/// model's default.
let private serving (wire: Wire) (start: string) (route: string) (server: Props) (given: (string * obj) list) =
    let headers =
        mapOf
            [ "x-opt", option
              "cookie", crumb
              if "" <> route then
                  routed, route ]

    let choose (ctx: Context) : Props =
        let point = shallow (makeUtility().MakePoint ctx)
        point["servers"] <- listOf [ server ]
        ctx.Point <- point
        point

    loaded
        wire
        ([ "base", box start
           "headers", headers
           if not (isNull server) then
               "utility", mapOf [ "makePoint", choose ] ]
         @ given)

/// The headers that this client sends the API with a credential in them, and its
/// cookie, which a scheme may place one beside.
let private credentialsOf (client: ProjectNameSDK) : Props =
    let ctx = calling client null

    let held' =
        mapOf
            [ for name, value in pairs (headersIn (client.Prepare [ "path", "/ok"; "method", "GET" ])) do
                  match value with
                  | :? string as text when "cookie" = lower name || ctx.Utility.CleanSecret ctx "x-probe" text ->
                      lower name, value
                  | _ -> () ]

    if not isCookieHeader then
        contains crumb (textOf (held "cookie" held'))

    held'

let private bears (credentials: Props) (asked: Asked) : unit =
    for name, value in pairs credentials do
        equal value (asked.Header name)

    equal option (asked.Header "x-opt")

let private called (client: ProjectNameSDK) (name: string) : unit =
    let call = calls client |> List.find (fst >> (=) name) |> snd
    call () |> ignore

/// A call of this SDK that sends one request, and no body where a redirect to another
/// origin is to follow it.
let private usable (isBodiless: bool) : string =
    let isOne (name: string) =
        use wire = new Wire()

        try
            called (loaded wire []) name
            let asked = List.exactlyOne wire.AtApi
            not isBodiless || 0 = asked.Body.Length
        with
        | :? ProjectNameError
        | :? ArgumentException -> false

    use wire = new Wire()

    calls (loaded wire [])
    |> List.map fst
    |> List.tryFind isOne
    |> Option.defaultWith (fun () ->
        skip ("no call of this SDK sends one request" + if isBodiless then " without a body" else ""))

let sends =
    suite
        "origin: a call"
        [ test "with an absolute URL and no base sends the credential to that origin" (fun () ->
              use wire = new Wire()
              let client = serving wire "" "" null []
              let answer = client.Direct [ "path", $"{wire.Elsewhere}/direct"; "method", "GET" ]
              equal null (held "err" answer)
              equal 0 wire.AtApi.Length
              let asked = List.exactlyOne wire.AtOther
              equal (hostOf wire.Elsewhere) (asked.Header "host")
              bears (credentialsOf client) asked)

          test "with an absolute URL and a base stays on the base's origin" (fun () ->
              use wire = new Wire()
              let client = serving wire wire.Api "" null []
              client.Direct [ "path", $"{wire.Elsewhere}/direct"; "method", "GET" ] |> ignore
              equal 0 wire.AtOther.Length
              check "another path" ((List.exactlyOne wire.AtApi).Path.EndsWith "/direct"))

          test "redirected to its point's server carries the credential" (fun () ->
              let name = usable true
              use wire = new Wire()
              let client = serving wire wire.Api "declared" (server wire.Declared) []
              called client name
              let asked = List.exactlyOne wire.AtOther
              equal (hostOf wire.Declared + "/landed") (asked.Header "host" + asked.Path)
              bears (credentialsOf client) asked)

          test "redirected elsewhere, or from a point without a server, carries the options' headers alone" (fun () ->
              let name = usable true

              for route, hasServer in [ "elsewhere", true; "declared", false ] do
                  use wire = new Wire()
                  let client = serving wire wire.Api route (if hasServer then server wire.Declared else null) []
                  let names = Set.ofSeq (credentialsOf client).Keys + Set [ "cookie" ]
                  called client name
                  let asked = List.exactlyOne wire.AtOther
                  equal [] (List.ofSeq (Set.intersect names (Set.ofSeq asked.Headers.Keys)))
                  equal option (asked.Header "x-opt"))

          test "goes to its point's server, unless the caller gives a base" (fun () ->
              let name = usable false
              use wire = new Wire()
              let client = serving wire "" "" (server wire.Declared) []
              called client name
              let asked = List.exactlyOne wire.AtOther
              equal (hostOf wire.Declared) (asked.Header "host")
              equal 0 wire.AtApi.Length
              bears (credentialsOf client) asked

              called (serving wire wire.Api "" (server wire.Declared) []) name
              equal (1, 1) (wire.AtApi.Length, wire.AtOther.Length))

          test "fills a variable of the server from the option, and fails where it has no value" (fun () ->
              let name = usable false
              use wire = new Wire()
              called (serving wire (wire.Api + "/control") "" null []) name
              let path = (List.exactlyOne wire.AtApi).Path
              check path (path.StartsWith "/control")
              let own = path.Substring "/control".Length
              let versioned = server (wire.Declared + "/{ver}")
              called (serving wire "" "" versioned [ variables [ "ver", "v9" ] ]) name
              equal ("/v9" + own) (List.exactlyOne wire.AtOther).Path

              let unset = serving wire "" "" versioned []
              let err = refused "server_var_required" (fun () -> called unset name)
              contains "'ver'" err.Message
              contains (SdkOption.path "server.variable") err.Message
              equal 1 wire.AtOther.Length)

          test "takes a variable's value from the option's own default, unless the caller sets the option" (fun () ->
              let name = usable false

              match SdkOption.entry "server.variable" with
              | null -> skip "this SDK has no server.variable option"
              | entry ->
                  match asProps entry.Default with
                  | null -> skip "the server.variable option of this SDK has no default"
                  | defaults when 0 = defaults.Count -> skip "the server.variable option of this SDK has no default"
                  | defaults ->
                      use wire = new Wire()
                      let variable, value = List.head (pairs defaults)
                      let server = server (wire.Declared + "/{" + variable + "}")
                      called (serving wire "" "" server []) name
                      called (serving wire "" "" server [ variables [ variable, "given-value" ] ]) name
                      let firsts = [ for asked in wire.AtOther -> asked.Path.Split('/')[1] ]
                      equal [ textOf value; "given-value" ] firsts
                      let other = serving wire "" "" server [ variables [ "not-" + variable, "v9" ] ]
                      let err = refused "server_var_required" (fun () -> called other name)
                      contains $"'{variable}'" err.Message
                      equal 2 wire.AtOther.Length) ]

// ---- the tls option

/// A client of this server, with these values of the tls option.
let private trusts (origin: Origin) (tls: (string * obj) list) : ProjectNameSDK =
    quiet
        [ "base", origin.Base
          "feature", mapOf [ "retry", off ]
          if not tls.IsEmpty then
              "tls", mapOf tls ]

/// What such a client is answered.
let private trusting (origin: Origin) (tls: (string * obj) list) : Props =
    (trusts origin tls).Direct [ "path", "/x" ]

let private pinOf (certificate: X509Certificate2) : string =
    certificate.GetCertHashString(System.Security.Cryptography.HashAlgorithmName.SHA256)

/// Joins the connection to the server that its CONNECT names.
let private joined (asked: Asked) : Answer =
    fun stream ->
        use server = new TcpClient("127.0.0.1", int (asked.Target.Split(':')[1]))
        send stream "HTTP/1.1 200 OK\r\n\r\n"

        let back () : unit =
            try
                server.GetStream().CopyTo stream
            with
            | :? IOException
            | :? InvalidOperationException -> ()

        Thread(back, IsBackground = true).Start()
        stream.CopyTo(server.GetStream())

/// Whether a request that goes by this proxy comes to the server.
let private arrives (proxy: string) (origin: Origin) (tls: (string * obj) list) : bool =
    let root = (trusts origin tls).GetRootCtx()
    let ctx = root.Utility.MakeContext (mapOf [ "opname", "direct" ]) root
    let asked = origin.Asked.Length

    try
        defaultFetch ctx (origin.Base + "/x") (mapOf [ "method", "GET"; "headers", Props(); "proxy", proxy ])
        |> release
    with _ ->
        ()

    asked < origin.Asked.Length

let trust =
    suite
        "tls"
        [ test "a pinned certificate or a trusted authority is taken, and nothing goes past a refusal" (fun () ->
              use local = selfSigned "127.0.0.1"
              use other = selfSigned "other.example.test"
              use trusted = new Origin(answered 200 [], local)
              use misnamed = new Origin(answered 200 [], other)
              let pin = pinOf local
              let colons = String.Join(":", pin |> Seq.chunkBySize 2 |> Seq.map String)
              let authority: string * obj = "ca", local.ExportCertificatePem()

              for origin, tls, isSent in
                  [ trusted, [ "fingerprint", box colons ], true
                    trusted, [ "fingerprint", $"sha256:{pin.ToLowerInvariant()}" ], true
                    trusted, [ "fingerprint", String('0', 64) ], false
                    trusted, [ authority ], true
                    trusted, [ authority; "fingerprint", pin ], true
                    trusted, [ authority; "fingerprint", String('0', 64) ], false
                    trusted, [ "ca", other.ExportCertificatePem() ], false
                    trusted, [], false
                    misnamed, [ "fingerprint", pinOf other ], false
                    misnamed, [ "ca", other.ExportCertificatePem() ], false
                    trusted, [ "fingerprint", "not-a-fingerprint" ], false ] do
                  let asked = origin.Asked.Length
                  let answer = trusting origin tls
                  let err = textOf (held "err" answer)
                  check $"{show (mapOf tls)}: {err}" (isSent = isTrue (held "ok" answer))
                  equal (if isSent then 1 else 0) (origin.Asked.Length - asked))

          test "the client's trust is none of another origin's" (fun () ->
              use local = selfSigned "127.0.0.1"
              use away = new Origin(answered 200 [], local)
              use api = new Origin((fun asked -> moved 307 (away.Base + asked.Target)), local)

              for tls in
                  [ [ "fingerprint", box (pinOf local) ]; [ "ca", local.ExportCertificatePem() ] ] do
                  let answer = trusting api tls
                  check "followed" (not (isNull (held "err" answer)))
                  lacks "fingerprint" ((held "err" answer :?> exn).Message)

              equal (2, 0) (api.Asked.Length, away.Asked.Length))

          test "a proxy's own certificate is none of the option's to judge" (fun () ->
              use local = selfSigned "127.0.0.1"
              use other = selfSigned "other.example.test"
              use own = selfSigned "127.0.0.1"
              use trusted = new Origin(answered 200 [], local)
              use misnamed = new Origin(answered 200 [], other)
              use plain = new Origin(joined)
              use secure = new Origin(joined, own)

              for origin, tls, isSent in
                  [ trusted, [ "fingerprint", box (pinOf local) ], true
                    trusted, [ "ca", local.ExportCertificatePem() ], true
                    trusted, [ "fingerprint", pinOf own ], false
                    misnamed, [ "fingerprint", pinOf other ], false ] do
                  equal (show tls, isSent) (show tls, arrives plain.Base origin tls)

              equal 4 plain.Asked.Length

              // The platform trusts no certificate of these tests.
              for certificate in [ local; own ] do
                  check "sent" (not (arrives secure.Base trusted [ "fingerprint", pinOf certificate ]))

              equal 0 secure.Asked.Length)

          test "a proxy that asks for them is given the user and the password of its URL" (fun () ->
              let asks (asked: Asked) : Answer =
                  match asked.Header "proxy-authorization" with
                  | null -> bytes 407 [ "Proxy-Authenticate", "Basic realm=\"x\"" ] [||]
                  | _ -> answered 200 [] asked

              use proxy = new Origin(asks)
              use origin = new Origin(answered 200 [])
              check "past the proxy" (not (arrives (proxy.Base.Replace("//", "//us%3Aer:pa%20ss@")) origin []))

              equal
                  [ null; "Basic " + Convert.ToBase64String(Encoding.UTF8.GetBytes "us:er:pa ss") ]
                  [ for asked in proxy.Asked -> asked.Header "proxy-authorization" ]) ]
