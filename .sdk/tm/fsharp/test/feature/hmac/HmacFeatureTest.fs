// ProjectName SDK test: the hmac feature.

module ProjectNameSdk.Test.HmacFeatureTest

open System
open System.Collections.Generic
open System.Globalization
open System.Security.Cryptography
open System.Text
open System.Text.RegularExpressions
open Voxgig.Struct
open ProjectNameSdk
open ProjectNameSdk.Feature
open ProjectNameSdk.Util

// ---- the vendor's published example, and the same request as a POST

let private id' = "api_0c169931aa624727a6d7202ab1e9d320"
let private secret = "6bf6b48e1794489598bbef89aab69948"
let private nonce = "42bb8a1624ce4273adf2f81a3af564386b91512a71f74cf6b2766edaa0d70e67"
let private now = 1664932648L
let private path = "/api/v4/accounts/220614966801/webhooks/wbh_5249941f13564471b3be9f96a6d532c1"
let private posted = """{"url":"https://example.test/hook","events":["payment.created"]}"""

let private header (response: string) : string =
    $"Hmac id=\"{id'}\", nonce=\"{nonce}\", timestamp=\"{now}\", response=\"{response}\""

/// The vendor's format, as the generator compiles it.
let private vendor (own: (string * obj) list) : Props =
    over
        (mapOf
            [ "header", "authorization"
              "value",
              items
                  [ "Hmac id=\""
                    "id"
                    "\", nonce=\""
                    "nonce"
                    "\", timestamp=\""
                    "timestamp"
                    "\", response=\""
                    "signature"
                    "\"" ]
              "sign", items [ ""; "method"; " "; "path"; "\n"; "nonce"; "\n"; "timestamp"; "\n\n"; "bodyhash"; "" ]
              "digest", "sha256"
              "decode", "utf8"
              "output", "hex"
              "body", mapOf [ "digest", "sha256"; "output", "hex" ]
              "nonce", mapOf [ "bytes", 32; "output", "hex" ]
              "time", "unix"
              "path", "path" ])
        (mapOf own)

// ---- what this SDK signs

let private signer = schemes |> List.tryFind (held "kind" >> isText "hmac") |> Option.toObj
let private format = asProps (held "hmac" signer)

/// The header that carries the signature.
let private named = textOr "authorization" (held "header" format)

let private isVendor = not (isNull format) && alike (vendor []) format

let private case (name: string) (body: unit -> unit) : Test =
    test name (fun () ->
        if isNull signer then
            skip "this SDK's API declares no scheme that signs"

        body ())

/// A case of a client that signs as the vendor does, by its own scheme.
let private own (name: string) (body: unit -> unit) : Test =
    case name (fun () ->
        if not isVendor then
            skip "this SDK's scheme does not sign as the vendor's example does"

        body ())

/// A request as the transport had it.
type private Sent =
    { Url: string
      Method: string
      Headers: Props
      Body: obj }

    member this.Signature = textOr "" (held named this.Headers)

/// A server of the test's own, which answers with each status in turn, the last from
/// then on.
type private Wire([<ParamArray>] statuses: int array) =
    let sent = List<Sent>()

    member _.Sent = List.ofSeq sent

    member _.Fetch: string -> Props -> obj =
        fun url fetchdef ->
            lock sent (fun () ->
                sent.Add
                    { Url = url
                      Method = textOf (held "method" fetchdef)
                      Headers = shallow (held "headers" fetchdef)
                      Body = held "body" fetchdef }

                let status = if statuses.Length = 0 then 200 else statuses[min sent.Count statuses.Length - 1]
                answer status [ "content-type", "application/json" ] (mapOf [ "id", "i1" ]))

let private active (name: string) (options: (string * obj) list) : string * obj =
    name, mapOf (("active", box true) :: options)

let private pinned: (string * obj) list = [ "now", now; "nonce", nonce ]

/// The client's options: its credential, its scheme, and its features in the order
/// given, without the mock.
let private signing (id: string) (secret: string) (system: (string * obj) list) (features: (string * obj) list) =
    let features =
        [ yield! features
          if carries "test" then
              "test", off ]

    let listed = [ for name, options in features -> box (over (mapOf [ "name", name ]) (asProps options)) ]

    pairs (credentialOf signer [ id; secret ])
    @ [ "base", "https://api.payconex.net"
        "path", mapOf [ "prefix", ""; "suffix", "" ]
        "auth", mapOf [ "scheme", held "name" signer ]
        "system", mapOf system
        "feature", items listed ]

let private made (isLive: bool) (wire: Wire) (id, secret) system features : ProjectNameSDK =
    let given = signing id secret (("fetch", box wire.Fetch) :: system) features
    client (("test", mapOf [ "active", not isLive ]) :: given)

let private only = [ active "hmac" [] ]

/// A client in test mode, of the vendor's example, that sends what it signs.
let private tested (wire: Wire) (features: (string * obj) list) : ProjectNameSDK =
    made false wire (id', secret) pinned features

let private featureOf (client: ProjectNameSDK) : HmacFeature =
    client.Features |> Seq.pick (function
        | :? HmacFeature as feature -> Some feature
        | _ -> None)

let private counts (client: ProjectNameSDK) : int * int =
    let feature = featureOf client
    feature.Signed, feature.Refused

/// The client, signing in this format in place of its API's.
let private signingAs (given: Props) (client: ProjectNameSDK) : ProjectNameSDK =
    (featureOf client).Format <- given
    client

let private sending (client: ProjectNameSDK) (args: (string * obj) list) : unit =
    let got = client.Direct args
    check (string (held "err" got)) (isTrue (held "ok" got))

let private asking (client: ProjectNameSDK) : unit =
    sending client [ "method", "GET"; "path", path ]

// ---- what .NET itself signs for a request that arrived

let private hex (data: byte[]) : string =
    (Convert.ToHexString data).ToLowerInvariant()

let private utf8 (text: string) : byte[] = Encoding.UTF8.GetBytes text

let private signed (key: string) (text: string) : string =
    hex (HMACSHA256.HashData(utf8 key, utf8 text))

/// The nonce, the timestamp and the signature of a header in the vendor's format.
let private partsOf (header: string) : string * string * string =
    let found =
        Regex.Match(textOr "" header, "nonce=\"([^\"]*)\", timestamp=\"([^\"]*)\", response=\"([^\"]*)\"")

    found.Groups[1].Value, found.Groups[2].Value, found.Groups[3].Value

/// Checks a signature in the vendor's format, and gives its nonce.
let private verified (key: string) (method: string) (path: string) (body: byte[]) (header: string) : string =
    let nonce, timestamp, response = partsOf header
    let text = $"{method} {path}\n{nonce}\n{timestamp}\n\n{hex (SHA256.HashData body)}"
    equal (signed key text) response
    nonce

let private judged (key: string) (sent: Sent) : string =
    let body = if isNull sent.Body then [||] else toBytes sent.Body
    verified key sent.Method (Uri sent.Url).AbsolutePath body (textOf (held "authorization" sent.Headers))

// ---- the suites

let signatures =
    suite
        "hmac"
        [ own "a GET is signed as the vendor's example is" (fun () ->
              let wire = Wire()
              let client = tested wire only
              asking client
              let response = "9c478d98a80468e42c7acdcd070b7a531042725b28752e631d25118099f9460a"
              equal (header response) (List.exactlyOne wire.Sent).Signature
              equal (1, 0) (counts client))

          own "a POST hashes its body as it is sent" (fun () ->
              let wire = Wire()
              let client = tested wire only
              sending client [ "method", "POST"; "path", path; "body", posted ]
              let response = "71defdfbb5d3835c147534dd8f8d35cf17980f63d51984e73254b7641d227882"
              equal (header response) (List.exactlyOne wire.Sent).Signature
              equal posted (List.exactlyOne wire.Sent).Body)

          case "a body of any form is hashed as the bytes that are sent" (fun () ->
              let bodies: (obj * string) list =
                  [ posted, posted
                    42, "42"
                    2.5, "2.5"
                    true, "true"
                    false, "false"
                    utf8 "é\000", "é\000"
                    mapOf [ "a", box "é" ], """{"a":"é"}"""
                    "", "" ]

              for body, text in bodies do
                  let wire = Wire()
                  let client = tested wire only |> signingAs (vendor [])
                  sending client [ "method", "POST"; "path", path; "body", body ]
                  let sent = List.exactlyOne wire.Sent
                  let bytes = if isNull sent.Body then [||] else toBytes sent.Body
                  equal text (Encoding.UTF8.GetString bytes)
                  judged secret sent |> ignore)

          case "each part that a scheme may name is the request's own" (fun () ->
              let tokens = [ "method"; "path"; "query"; "host"; "contenttype"; "nonce"; "timestamp"; "id" ]
              let parts = items [ box ""; for token in tokens do yield! [ box token; "|" ] ]

              let signs (time: string) (path: string) =
                  vendor
                      [ "sign", parts
                        "value", items [ ""; "signature"; "" ]
                        "header", "x-signature"
                        "time", time
                        "path", path ]

              let asked (base': string) (time: string) (within: string) : string * string =
                  let wire = Wire()

                  let given =
                      signing id' secret [ "fetch", box wire.Fetch; "now", now; "nonce", nonce ] only
                      |> List.map (fun (name, value) -> name, (if "base" = name then box base' else value))

                  let client = client (("test", mapOf [ "active", true ]) :: given) |> signingAs (signs time within)

                  sending
                      client
                      [ "method", "post"
                        "path", "/a b/%7Ec"
                        "query", mapOf [ "q", box "x y" ]
                        "headers", mapOf [ "Content-Type", box "text/x; v=1" ]
                        "body", "B" ]

                  let sent = List.exactlyOne wire.Sent
                  sent.Url, textOf (held "x-signature" sent.Headers)

              let rows =
                  [ "https://api.test", "unix", "path", "api.test", "1664932648"
                    "https://api.test:8443", "unixms", "path+query", "api.test:8443", "1664932648000"
                    "http://[::1]:80", "iso", "path", "[::1]", "2022-10-05T01:17:28.000Z"
                    "http://bücher.example", "unix", "path", "xn--bcher-kva.example", "1664932648" ]

              for base', time, within, host, stamp in rows do
                  let url, signature = asked base' time within
                  let at = Uri url
                  let path = at.AbsolutePath + (if "path" = within then "" else at.Query)
                  let query = at.Query.Substring 1
                  check url ("" <> query)
                  let text = String.Join("|", [ "POST"; path; query; host; "text/x; v=1"; nonce; stamp; id'; "" ])
                  equal (signed secret text) signature)

          case "a text without a type is signed with the one that it is sent with" (fun () ->
              use origin = new Origin(fun _ -> json 200 """{"id":"i1"}""")

              let client =
                  client (
                      signing id' secret [] only
                      |> List.map (fun (name, value) -> name, (if "base" = name then box origin.Base else value))
                  )
                  |> signingAs (
                      vendor
                          [ "sign", items [ ""; "method"; " "; "path"; "\n"; "contenttype"; "\n"; "nonce"; "" ] ]
                  )

              // It comes to the signer without one, whatever this SDK's own headers say.
              let utility = client.GetRootCtx().Utility
              let inner = utility.Fetcher

              utility.Fetcher <-
                  fun ctx url fetchdef ->
                      let headers = shallow (held "headers" fetchdef)
                      dropHeaders headers [ "content-type" ]
                      inner ctx url (over fetchdef (mapOf [ "headers", headers ]))

              sending client [ "method", "POST"; "path", "/x"; "body", posted ]
              let asked = List.exactlyOne origin.Asked
              let media = asked.Header "content-type"
              equal "application/json; charset=utf-8" media
              let nonce, _, response = partsOf (asked.Header "authorization")
              equal (signed secret $"POST /x\n{media}\n{nonce}") response)

          test "the client's own header of that name gives way, in any case" (fun () ->
              let given = mapOf [ "X-Mark", "old"; "x-MARK", "older"; "Accept", "text/x" ]
              let fetchdef = mapOf [ "url", "/a"; "headers", given ]
              let made = Signing.withHeader "x-mark" "new" fetchdef
              equal (mapOf [ "url", "/a"; "headers", mapOf [ "Accept", "text/x"; "x-mark", "new" ] ]) made
              equal 3 given.Count)

          test "a URL without a host, as in test mode, is signed with none" (fun () ->
              let at, host = Signing.placeOf "/a%20b?x=1"
              equal ("", "/a%20b", "?x=1") (host, at.AbsolutePath, at.Query))

          test "the digests are RFC 4231's, test case 2" (fun () ->
              let data = utf8 "what do ya want for nothing?"

              equal
                  "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"
                  (hex (Signing.mac "sha256" (utf8 "Jefe") data))

              equal
                  ("164b7a7bfcf819e2e395fbe73b56e0a387bd64222e831fd610270cd7ea2505549758bf75c05a99"
                   + "4a6d034f65f8f0e6fdcaeab1a34d4a6b4b636e070a38bce737")
                  (hex (Signing.mac "sha512" (utf8 "Jefe") data)))

          test "the hashes are those that the standard gives for abc" (fun () ->
              equal
                  "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
                  (hex (Signing.hash "sha256" (utf8 "abc")))

              equal
                  ("ddaf35a193617abacc417349ae20413112e6fa4e89a97ea20a9eeee64b55d39a2192992a274fc1a8"
                   + "36ba3c23a3feebbd454d4423643ce80e2a9ac94fa54ca49f")
                  (hex (Signing.hash "sha512" (utf8 "abc"))))

          test "bytes are written in the alphabet that a scheme states" (fun () ->
              let data = [| 0xfbuy; 0xffuy; 0xfeuy; 0x01uy |]
              equal "fbfffe01" (Signing.encode "hex" data)
              equal "+//+AQ==" (Signing.encode "base64" data)
              equal "-__-AQ" (Signing.encode "base64url" data))

          test "a secret is the key that it spells" (fun () ->
              let spelt (decode: string) (secret: string) = Signing.keyOf decode secret |> Option.map hex

              let rows =
                  [ "utf8", "Jefe", Some "4a656665"
                    "utf8", "é", Some "c3a9"
                    "hex", "4a656665", Some "4a656665"
                    "hex", "4A6566fe", Some "4a6566fe"
                    "hex", "4a6", None
                    "hex", "4a65\n", None
                    "hex", "zz", None
                    "base64", "SmVmZQ==", Some "4a656665"
                    "base64", "SmVmZQ", Some "4a656665"
                    "base64", " SmVm\nZQ == ", Some "4a656665"
                    "base64", "+/+/", Some "fbffbf"
                    "base64", "SmVmZ", None
                    "base64", "SmVm-Q", None
                    "base64", "SmVmZQ=", None
                    "base64", "SmVm=ZQ=", None
                    "base64", "\u00a0SmVm", None ]

              for decode, secret, key in rows do
                  equal (decode, secret, key) (decode, secret, spelt decode secret))

          case "a client signs with the key that its secret spells" (fun () ->
              let headers =
                  [ for secret, decode in [ "Jefe", "utf8"; "4a656665", "hex"; "SmVmZQ==", "base64" ] do
                        let wire = Wire()

                        let client =
                            made false wire (id', secret) pinned only |> signingAs (vendor [ "decode", decode ])

                        asking client
                        equal (1, 0) (counts client)
                        judged "Jefe" (List.exactlyOne wire.Sent) |> ignore
                        (List.exactlyOne wire.Sent).Headers["authorization"] ]

              equal 1 (Set.ofList (List.map textOf headers)).Count) ]

let attempts =
    suite
        "hmac: each attempt"
        [ case "a retry is signed afresh, wherever the signer stands" (fun () ->
              needs [ "retry" ]
              let retry = active "retry" [ "delay", mapOf [ "min", 1 ]; "jitter", false ]

              for features in [ only @ [ retry ]; retry :: only ] do
                  let wire = Wire(503, 200)
                  let client = made false wire (id', secret) [ "now", now ] features
                  asking client

                  match wire.Sent with
                  | [ first; second ] ->
                      check "no signature" ("" <> first.Signature)
                      check "one signature for both" (first.Signature <> second.Signature)

                      if isVendor then
                          check "one nonce for both" (judged secret first <> judged secret second)
                  | sent -> failwith $"{sent.Length} request(s) went out"

                  equal (2, 0) (counts client))

          case "a write keeps its idempotency key where it is signed afresh" (fun () ->
              needs [ "retry"; "idempotency" ]

              let features =
                  [ active "idempotency" []
                    active "retry" [ "delay", mapOf [ "min", 1 ]; "jitter", false ]
                    active "hmac" [] ]

              // Each write of this SDK, with what its endpoint needs.
              let writes =
                  [ for entity in entitiesOf (tested (Wire()) only) do
                        for op in [ "create"; "update"; "remove" ] do
                            for point in mapsIn (propAt [ "entity"; entity.GetName(); "op"; op; "points" ] config) do
                                entity.GetName(), op, neededArgs point ]

              let sent (statuses: int array) (features: (string * obj) list) (name, op, args) : Sent list =
                  let wire = Wire statuses
                  let client = made false wire (id', secret) [ "now", now ] features
                  operate (entityOf client name).Value op args |> ignore
                  wire.Sent

              let completes write =
                  try
                      not (sent [||] only write).IsEmpty
                  with :? ProjectNameError ->
                      false

              match writes |> List.tryFind completes with
              | None -> skip "no write of this SDK completes against a plain 200"
              | Some write ->
                  let key (sent: Sent) =
                      pairs sent.Headers
                      |> List.tryPick (fun (name, value) ->
                          if "idempotency-key" = name.ToLowerInvariant() then Some(textOf value) else None)

                  match sent [| 503; 200 |] features write with
                  | [ first; second ] ->
                      check "no key" (key first).IsSome
                      equal (key first) (key second)
                      check "one signature for both" (first.Signature <> second.Signature)
                  | sent -> failwith $"{sent.Length} request(s) went out")

          case "an answer that the cache gives is not signed" (fun () ->
              needs [ "cache" ]
              let wire = Wire()
              let client = tested wire (active "cache" [ "ttl", 10000 ] :: only)
              asking client
              asking client
              equal 1 wire.Sent.Length
              equal (1, 0) (counts client))

          case "a signature is in nothing that a later attempt starts from" (fun () ->
              let wire = Wire()
              let client = tested wire only
              let root = client.GetRootCtx()
              let given = mapOf [ "method", "GET"; "headers", mapOf [ "x-own", box "1" ] ]
              root.Utility.Fetcher root (Uri(Uri "https://api.test", path)).AbsoluteUri given |> ignore
              equal (mapOf [ "x-own", box "1" ]) (held "headers" given)
              check "no signature" ("" <> (List.exactlyOne wire.Sent).Signature)) ]

/// A live client of a server of the test's own, signing as the vendor does.
let private of' (origin: Origin) : ProjectNameSDK =
    client (
        signing id' secret [] only
        |> List.map (fun (name, value) -> name, (if "base" = name then box origin.Base else value))
    )
    |> signingAs (vendor [])

let private signatureOf (asked: Asked) : string =
    verified secret asked.Method asked.Path asked.Body (asked.Header "authorization")

let private isSigned (asked: Asked) : bool = not (isNull (asked.Header "authorization"))

/// A plain request is followed by the transport's own loop, and a file's by the one
/// around it: each asks for every hop.
let private loops: (string * (string * obj) list) list =
    [ "a request", []
      "a file", [ "transfer", mapOf [ "direction", "read" ] ] ]

let redirects =
    suite
        "hmac: redirects"
        [ case "a hop on the same origin is signed afresh, for its own path" (fun () ->
              for _, ctrl in loops do
                  use origin =
                      new Origin(fun asked ->
                          if "/first" = asked.Path then moved 307 "/second" else json 200 """{"id":"i1"}""")

                  let client = of' origin
                  sending client [ "method", "GET"; "path", "/first"; "ctrl", mapOf ctrl ]

                  match origin.Asked with
                  | [ first; second ] ->
                      equal [ "/first"; "/second" ] [ first.Path; second.Path ]
                      check "one nonce for both" (signatureOf first <> signatureOf second)
                  | asked -> failwith $"{asked.Length} request(s) arrived"

                  equal (2, 0) (counts client))

          case "a chain that has left the API's origins is not signed again, back on them too" (fun () ->
              for loop, ctrl in loops do
                  let back = ref ""

                  use away =
                      new Origin(fun asked -> moved 307 (if "/second" = asked.Path then "/third" else back.Value))

                  use home =
                      new Origin(fun asked ->
                          if "/first" = asked.Path then
                              moved 307 (away.Base + "/second")
                          else
                              json 200 """{"id":"i1"}""")

                  back.Value <- home.Base + "/fourth"
                  let client = of' home
                  sending client [ "method", "GET"; "path", "/first"; "ctrl", mapOf ctrl ]
                  signatureOf home.Asked.Head |> ignore

                  equal
                      (loop, [ "/first", true; "/fourth", false ], [ "/second", false; "/third", false ])
                      (loop,
                       [ for asked in home.Asked -> asked.Path, isSigned asked ],
                       [ for asked in away.Asked -> asked.Path, isSigned asked ])

                  equal (1, 0) (counts client))

          case "a hop to a server that the endpoint declares is signed, until the chain leaves the API" (fun () ->
              for loop, ctrl in loops do
                  let back = ref ""

                  use away =
                      new Origin(fun asked ->
                          if "/landed" = asked.Path then json 200 """{"id":"i1"}""" else moved 307 back.Value)

                  use home =
                      new Origin(fun asked ->
                          match asked.Path with
                          | "/up" -> moved 307 (away.Base + "/landed")
                          | "/over" -> moved 307 (away.Base.Replace("127.0.0.1", "localhost") + "/back")
                          | _ -> json 200 """{"id":"i1"}""")

                  back.Value <- home.Base + "/home"
                  let client = of' home

                  let asked (path: string) =
                      let point = mapOf [ "servers", items [ mapOf [ "url", box (away.Base + "/api/2.0") ] ] ]
                      let map = mapOf [ "opname", "load"; "point", point ]
                      let ctx = client.GetUtility().MakeContext map (client.GetRootCtx())
                      let given = mapOf ([ "method", box "GET"; "headers", mapOf [] ] @ ctrl)
                      equal 200 (toInt (prop "status" (ctx.Utility.Fetcher ctx (home.Base + path) given)))

                  asked "/up"

                  match home.Asked, away.Asked with
                  | [ first ], [ second ] ->
                      check $"{loop}: one nonce for both" (signatureOf first <> signatureOf second)
                  | _ -> failwith "the hop was not taken"

                  equal (2, 0) (counts client)
                  asked "/over"

                  equal
                      (loop, [ "/up", true; "/over", true; "/home", false ], [ "/landed", true; "/back", false ])
                      (loop,
                       [ for asked in home.Asked -> asked.Path, isSigned asked ],
                       [ for asked in away.Asked -> asked.Path, isSigned asked ])

                  equal (3, 0) (counts client))

          case "a bare request is not signed, nor a hop of it" (fun () ->
              for loop, ctrl in loops do
                  use away =
                      new Origin(fun asked -> if "/hop" = asked.Path then moved 302 "/landed" else json 200 "{}")

                  use home = new Origin(fun _ -> json 200 """{"id":"i1"}""")
                  let client = of' home
                  let ctx = client.GetUtility().MakeContext (mapOf [ "opname", "load" ]) (client.GetRootCtx())
                  let headers = mapOf [ "Authorization", box "Token STATED" ]
                  let got = bareRequest ctx (away.Base + "/hop") (mapOf (("headers", box headers) :: ctrl))
                  equal 200 (toInt (prop "status" got))

                  equal
                      (loop, [ "/hop", "Token STATED"; "/landed", "Token STATED" ])
                      (loop, [ for asked in away.Asked -> asked.Path, asked.Header "authorization" ])

                  equal (0, 0) (counts client)
                  sending client [ "method", "GET"; "path", "/own" ]
                  signatureOf (List.exactlyOne home.Asked) |> ignore
                  equal (1, 0) (counts client)) ]

let refusals =
    suite
        "hmac: refusals"
        [ case "a body that the transport would have to read first is refused before it is sent" (fun () ->
              let kinds: (string * (string * obj) list) list =
                  [ "stream", [ "body", streamOf "abc" ]
                    "stream", [ "body", seq { [| 1uy |] } ]
                    "multipart",
                    [ "body", "--b--"
                      "headers", mapOf [ "Content-Type", box "Multipart/Form-Data; boundary=b" ] ] ]

              for kind, args in kinds do
                  let wire = Wire()
                  let client = tested wire only |> signingAs (vendor [])
                  let got = client.Direct([ "method", box "POST"; "path", path ] @ args)
                  equal false (held "ok" got)
                  let err = held "err" got :?> ProjectNameError
                  equal "hmac_body" err.Code

                  contains
                      ($"the hmac scheme hashes the body it signs, and a {kind} body cannot be hashed "
                       + "without buffering it")
                      err.Message

                  equal 0 wire.Sent.Length
                  equal (0, 1) (counts client)

                  // The control: one that hashes no body sends it.
                  let wire = Wire()

                  let client =
                      tested wire only |> signingAs (vendor [ "sign", items [ ""; "method"; " "; "nonce"; "" ] ])

                  let args = if "stream" = kind then [ "body", box (streamOf "abc") ] else args
                  sending client ([ "method", box "POST"; "path", path ] @ args)
                  equal (1, 0) (counts client))

          case "a secret that is not what the scheme decodes is refused, and not shown" (fun () ->
              for decode in [ "hex"; "base64" ] do
                  let wire = Wire()
                  let client = made true wire (id', "not+a=secret!") [] only |> signingAs (vendor [ "decode", decode ])
                  let got = client.Direct [ "method", "GET"; "path", path ]
                  let err = held "err" got :?> ProjectNameError
                  let at = SdkOption.path (slotIds signer |> List.last)
                  equal "hmac_secret" err.Code
                  contains $"the {at} option is not {decode}" err.Message
                  lacks "not+a=secret!" (string err)
                  equal 0 wire.Sent.Length
                  equal (0, 1) (counts client))

          case "without a half of its credential a live client is refused, and a test client's goes unsigned" (fun () ->
              let idAt, secretAt =
                  let slots = held "slot" signer :?> Props
                  SdkOption.path (textOf slots["id"]), SdkOption.path (textOf slots["secret"])

              let required = sets |> List.exists (held "credential" >> textsIn >> List.isEmpty >> not)

              for cred, unset in [ ("", secret), idAt; (id', ""), secretAt; ("", ""), idAt ] do
                  let wire = Wire()
                  let client = made false wire cred pinned only
                  asking client
                  equal "" (List.exactlyOne wire.Sent).Signature
                  equal (0, 0) (counts client)

                  // Where the project requires the credential, no such client is made.
                  if not required then
                      let wire = Wire()
                      let client = made true wire cred [] only
                      let got = client.Direct [ "method", "GET"; "path", path ]
                      let err = held "err" got :?> ProjectNameError
                      equal "hmac_credential" err.Code

                      contains
                          $"the hmac scheme signs with the {idAt} and {secretAt} options, and {unset} is not set"
                          err.Message

                      equal 0 wire.Sent.Length
                      equal (0, 1) (counts client))

          case "the time and the nonce are read in test mode alone" (fun () ->
              let asked (isLive: bool) : string =
                  let wire = Wire()
                  asking (made isLive wire (id', secret) pinned only)
                  (List.exactlyOne wire.Sent).Signature

              equal (asked false) (asked false)
              let live = asked true
              check "no signature" ("" <> live)
              check "pinned" (live <> asked false)
              lacks nonce live
              lacks (string now) live)

          // Switched off by name: an empty map keeps a model's own setting.
          case "a live client whose signer is off is refused only where its credential is required" (fun () ->
              let wire = Wire(401)
              let build () = made true wire (id', secret) [] [ "hmac", off ]

              let required =
                  sets
                  |> List.tryFind (fun set ->
                      match mapsIn (held "scheme" set) with
                      | [ one ] -> Object.Equals(held "name" signer, held "name" one)
                      | _ -> false)
                  |> Option.exists (held "credential" >> textsIn >> List.isEmpty >> not)

              if required then
                  let err = refused "hmac_inactive" build
                  contains "signs every request" err.Message
              else
                  let got = (build ()).Direct [ "method", "GET"; "path", path ]
                  let sent = List.exactlyOne wire.Sent
                  equal "" sent.Signature
                  equal 401 (toInt (held "status" got))
                  let ctx = (build ()).GetUtility().MakeContext (mapOf [ "opname", "list" ]) ((build ()).GetRootCtx())
                  ctx.Point <- mapOf [ "parts", items []; "args", mapOf [ "params", items [] ]; "transform", mapOf [] ]
                  ctx.Utility.MakeSpec ctx |> ignore
                  ctx.Utility.MakeRequest ctx |> ignore
                  ctx.Utility.MakeResponse ctx |> ignore
                  equal 401 ctx.Result.Status

                  check
                      ctx.Result.Err.Message
                      (ctx.Result.Err.Message.EndsWith(": the hmac feature is not active", StringComparison.Ordinal))

                  printfn "hmac: a client without the feature constructed and its 401 named the feature") ]

let diagnostics =
    suite
        "hmac: diagnostics"
        [ case "neither a credential nor a signature is in one" (fun () ->
              let canaries = [ "CANARY-ID-r4t7y1u3i9"; "CANARY-SECRET-o2p5a8s1d4" ]
              let kept = List<obj>()
              let keep: Props -> unit = fun record -> lock kept (fun () -> kept.Add record)

              let watching =
                  [ for name, options in
                        [ "log", [ "logger", box keep ]
                          "debug", [ "trace", box true; "sink", keep ]
                          "audit", [ "sink", box keep ]
                          "telemetry", [ "exporter", box keep ] ] do
                        if carries name then
                            active name options ]

              let wire = Wire(200, 401, 200, 401)
              let client = made false wire (canaries[0], canaries[1]) pinned (only @ watching)
              let results = List<obj>()

              let keeping (call: unit -> obj) =
                  try
                      results.Add(call ())
                  with err ->
                      results.Add err

              let asked = if hasCalls then [ snd (calls client).Head ] else []

              for call in asked @ asked do
                  keeping call

              for body in [ null; box posted ] do
                  let method = if isNull body then "GET" else "POST"
                  let got = client.Direct [ "method", method; "path", path; "body", body ]
                  results.Add got
                  results.Add(held "err" got)

              printfn $"hmac: swept {2 * asked.Length} operation call(s), 2 direct call(s)"
              check "nothing went out" (not wire.Sent.IsEmpty)

              for sent in wire.Sent do
                  check $"{sent.Method} {sent.Url} has no signature" ("" <> sent.Signature)

              if hasCalls && not watching.IsEmpty then
                  check "the features recorded nothing" (0 < kept.Count)

              // What an error's context holds is in no serialiser, so it is not read here.
              let rec forms (value: obj) : string list =
                  match value with
                  | :? ProjectNameError as err -> [ string err; StructUtils.jsonify (err.ToRecord()) ]
                  | :? exn as err -> [ string err ]
                  | :? Props as map -> jsonText map :: List.collect (snd >> forms) (pairs map)
                  | value -> [ textOf value; StructUtils.stringify value ]

              let swept =
                  [ for value in Seq.append kept results -> forms value ]
                  |> List.concat
                  |> String.concat "\n"

              let secrets =
                  [ for canary in canaries do
                        yield! [ canary; Convert.ToBase64String(utf8 canary); Uri.EscapeDataString canary ]

                    for sent in wire.Sent do
                        sent.Signature ]

              for secret in secrets do
                  check ("emitted: " + secret) (not (swept.Contains secret)))

          case "the signature's header is masked by its name, whatever it is called" (fun () ->
              let client = tested (Wire()) only
              let root = client.GetRootCtx()
              equal true (root.Utility.CleanSecret root named "")
              equal true (cleanKey root (named.ToUpperInvariant()))

              // A scheme may sign in a header that no rule of its own calls sensitive.
              let other = ProjectNameSDK.TestSDK()
              equal false (cleanKey root "x-vendor-mark")
              let ctx = root.Copy()
              ctx.Options <- asProps (copied root.Options)

              for scheme in SdkOption.setSchemes (SdkOption.declaredSet ctx) do
                  match asProps (held "hmac" scheme) with
                  | null -> ()
                  | format -> format["header"] <- "X-Vendor_Mark"

              HmacFeature().Init(ctx, Props())
              equal true (cleanKey root "x-vendor-mark")
              equal false (cleanKey (other.GetRootCtx()) "x-vendor-mark")) ]
