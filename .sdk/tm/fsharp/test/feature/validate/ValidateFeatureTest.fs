// ProjectName SDK test: the validate feature.

module ProjectNameSdk.Test.ValidateFeatureTest

open System
open System.Collections.Generic
open ProjectNameSdk
open ProjectNameSdk.Feature
open ProjectNameSdk.Util

/// What the generator writes for a widget that has a text and may have a size. An action
/// of its create has a route of its own.
let private specs: Props =
    readJson
        """{
          "widget": {
            "data": {
              "`$OPEN`": true,
              "id": ["`$NOF`", { "min": 1 }, "`$STRING`", ["`$EXACT`", ""]],
              "size": ["`$NOF`", { "min": 1 }, "`$INTEGER`", "`$NIL`"]
            },
            "op": {
              "create": {
                "`$OPEN`": true,
                "id": ["`$NOF`", { "min": 1 }, "`$STRING`", ["`$EXACT`", ""]],
                "size": ["`$NOF`", { "min": 1 }, "`$INTEGER`", "`$NIL`"],
                "label": ["`$NOF`", { "min": 1 }, "`$STRING`", ["`$EXACT`", ""], "`$NIL`"],
                "maker": ["`$NOF`", { "min": 1 }, "`$MAP`", "`$NIL`"]
              },
              "update": {
                "`$OPEN`": true,
                "size": ["`$NOF`", { "min": 1 }, "`$INTEGER`", "`$NIL`"]
              },
              "patch": {
                "`$OPEN`": true,
                "size": ["`$NOF`", { "min": 1 }, "`$INTEGER`", "`$NIL`"]
              },
              "load": {
                "`$OPEN`": true,
                "id": ["`$NOF`", { "min": 1 }, "`$STRING`", ["`$EXACT`", ""]]
              }
            },
            "action": {
              "create": {
                "publish": {
                  "id": ["`$NOF`", { "min": 1 }, "`$STRING`", ["`$EXACT`", ""], "`$NIL`"],
                  "shelf": ["`$NOF`", { "min": 1 }, "`$STRING`", ["`$EXACT`", ""]],
                  "reason": "`$ANY`"
                }
              }
            }
          },
          "broken": { "data": {}, "op": { "load": { "id": "`$NOSUCH`" } } }
        }"""
    :?> Props

/// An object that has a text of its own.
type Maker(name: string) =
    member _.Name = name
    override _.ToString() = name

/// A client that validates by these specs.
let private holding'
    (specs: Props)
    (options: (string * obj) list)
    (server: Server)
    (before: Context -> unit)
    : Harness =
    needs [ "validate" ]
    let harness = Harness([], server, before = before)
    let feature = ValidateFeature specs
    feature.Init(harness.Root, mapOf (("active", box true) :: options))
    harness.Client.Features.Add feature
    harness

let private held' (options: (string * obj) list) : Harness = holding' specs options fine ignore

/// A call that is refused says so and sends nothing. One with "" goes out.
let private judged (harness: Harness) (wanted: string) (run: unit -> Ran) : unit =
    let before = harness.Sent.Length
    let ran = run ()

    if "" = wanted then
        equal null ran.Code
        equal (before + 1) harness.Sent.Length
    else
        equal "validate_failed" ran.Code
        contains wanted ran.Error.Message
        equal before harness.Sent.Length

/// A sink that keeps what it is told.
let private keeping () : Props list ref * (string * obj) =
    let told = ref []
    told, ("onInvalid", box (fun (record: Props) -> told.Value <- told.Value @ [ record ]))

/// The names that a body goes by at the API.
let private spelt: (string * obj) list =
    [ "transform", mapOf [ "req", mapOf [ "Id", "`reqdata.id`"; "Size", "`reqdata.size`" ]; "res", "`body`" ] ]

let requests =
    suite
        "feature: validate"
        [ test "a call is held to what its operation takes, and one that fails is not sent" (fun () ->
              let harness = held' []

              for op, args, wanted in
                  [ "create", [ "id", box "w1"; "size", 2 ], ""
                    "create", [ "id", "w1"; "size", "two" ], "size"
                    "create", [ "size", 2 ], "id"
                    "create", [ "id", "w1" ], ""
                    "create", [ "id", "" ], ""
                    "create", [ "id", "w1"; "size", null ], ""
                    "create", [ "id", "w1"; "label", "" ], ""
                    "create", [ "id", "w1"; "label", 5 ], "label"
                    "create", [ "id", "w1"; "other", true ], ""
                    "load", [ "id", "w1" ], ""
                    "load", [ "id", 7 ], "id"
                    "load", [], "id"
                    "update", [ "id", "w1"; "size", 3 ], ""
                    "update", [ "id", "w1"; "size", "two" ], "size"
                    "patch", [ "id", "w1"; "size", 3 ], ""
                    "patch", [ "id", "w1"; "size", "two" ], "size"
                    "remove", [ "id", 7 ], "" ] do
                  judged harness wanted (fun () -> harness.Run(op, args = args))

              judged harness "" (fun () -> harness.Run("create", entity = "other", args = [ "junk", 1 ])))

          test "the refusal names the operation, its entity and each error" (fun () ->
              let err = ((held' []).Run("create", args = [ "size", "two" ])).Error
              contains "Invalid create request for entity \"widget\": " err.Message

              for part in [ "id"; "; "; "size" ] do
                  contains part err.Message)

          test "a call's own argument stands over what its entity holds" (fun () ->
              let before (ctx: Context) =
                  ctx.Data["size"] <- "two"
                  ctx.Match["id"] <- "w1"

              let harness = holding' specs [] fine before
              judged harness "size" (fun () -> harness.Run("create", args = [ "id", "w1" ]))
              judged harness "" (fun () -> harness.Run("create", args = [ "id", "w1"; "size", 3 ]))
              judged harness "" (fun () -> harness.Run "load")
              judged harness "id" (fun () -> harness.Run("load", args = [ "id", 7 ])))

          test "a value is held to the form that goes out" (fun () ->
              let harness = held' []
              let id = Guid.NewGuid()

              for args in [ [ "id", box id ]; [ "id", DateTime.UtcNow ]; [ "id", Uri "http://h/a" ] ] do
                  judged harness "" (fun () -> harness.Run("create", args = args))
                  judged harness "" (fun () -> harness.Run("load", args = args))

              let point = [ "args", box (mapOf [ "params", items [ mapOf [ "name", "id"; "orig", "id" ] ] ]) ]
              judged harness "" (fun () -> harness.Run("load", args = [ "id", id ], point = point))
              judged harness "size" (fun () -> harness.Run("create", args = [ "id", "w1"; "size", id ]))

              // An object is its own text in a path, and its members in a body or a query.
              let maker = Maker "w1"
              judged harness "" (fun () -> harness.Run("create", args = [ "id", "w1"; "maker", maker ]))
              judged harness "label" (fun () -> harness.Run("create", args = [ "id", "w1"; "label", maker ]))
              judged harness "" (fun () -> harness.Run("load", args = [ "id", maker ], point = point))
              judged harness "id" (fun () -> harness.Run("load", args = [ "id", maker ])))

          test "a call of an action is held to what the action's own route takes" (fun () ->
              for strict in [ false; true ] do
                  let harness = held' [ "strict", strict ]

                  let create (action: string) (args: (string * obj) list) () =
                      harness.Run(
                          "create",
                          args = ("$action", box action) :: args,
                          point = [ "select", mapOf [ "$action", action ] ]
                      )

                  judged harness "" (create "publish" [ "shelf", "s1"; "reason", "ready" ])
                  judged harness "shelf" (create "publish" [ "reason", "ready" ])
                  judged harness "size" (create "publish" [ "shelf", "s1"; "size", "two" ])
                  judged harness (if strict then "other" else "") (create "publish" [ "shelf", "s1"; "other", 1 ])
                  judged harness "" (create "copy" [ "id", "w1" ])
                  judged harness "id" (create "copy" [ "shelf", "s1" ]))

          test "strict refuses a name that the model does not have" (fun () ->
              let harness = held' [ "strict", true ]
              judged harness "other" (fun () -> harness.Run("create", args = [ "id", "w1"; "other", true ]))
              judged harness "" (fun () -> harness.Run("create", args = [ "id", "w1"; "size", 2 ]))
              // The specs of the SDK are every client's.
              let harness = held' []
              judged harness "" (fun () -> harness.Run("create", args = [ "id", "w1"; "other", true ])))

          test "a field may be given by the name that the API has for it" (fun () ->
              let create (harness: Harness) (wanted: string) (args: (string * obj) list) =
                  judged harness wanted (fun () -> harness.Run("create", args = args, point = spelt))

              let harness = held' []
              create harness "" [ "Id", "w1" ]
              create harness "id" [ "Size", 2 ]
              create harness "size" [ "Id", "w1"; "Size", "two" ]
              create harness "" [ "id", "w1"; "Id", 7 ]
              create harness "id" [ "id", 7; "Id", "w1" ]

              let harness = held' [ "strict", true ]
              create harness "" [ "Id", "w1"; "Size", 2 ]
              create harness "other" [ "Id", "w1"; "other", 1 ])

          test "a transform of another form gives no names" (fun () ->
              let harness = held' []
              let nested = mapOf [ "Id", "`reqdata.id`"; "Meta", mapOf [ "Size", "`reqdata.size`" ] ]
              let joined = mapOf [ "Id", "no `reqdata.id`" ]

              for req in [ nested; joined ] do
                  let point = [ "transform", box (mapOf [ "req", req; "res", "`body`" ]) ]
                  judged harness "id" (fun () -> harness.Run("create", args = [ "Id", "w1" ], point = point)))

          test "the caller's data is left as it is" (fun () ->
              let own = [ "Id", box "w1"; "Size", 2; "$action", "copy" ]
              let given = mapOf own
              let harness = held' [ "strict", true ]

              let ran =
                  let select = "select", box (mapOf [ "$action", "copy" ])
                  harness.Run("create", args = pairs given, point = select :: spelt)

              check "the call failed" ran.Ok
              equal (mapOf own) given
              equal (mapOf own) ran.Ctx.Reqdata)

          test "nothing is checked where the option says so" (fun () ->
              let harness = held' [ "request", false ]
              judged harness "" (fun () -> harness.Run("create", args = [ "size", "two" ])))

          test "a spec that cannot be run refuses its calls" (fun () ->
              let harness = held' []
              judged harness "NOSUCH" (fun () -> harness.Run("load", entity = "broken", args = [ "id", 1 ])))

          test "calls at once are each checked" (fun () ->
              let harness = held' []
              equal 200 (harness.Crowd "remove")
              equal 0 (harness.Crowd "load")) ]

let modes =
    suite
        "feature: validate: the sink and the mode"
        [ test "report tells of the errors, and the request goes out" (fun () ->
              let told, sink = keeping ()
              let harness = held' [ "mode", "report"; sink ]
              let args = [ "id", box "w1"; "size", "two"; "password", "hunter22" ]
              judged harness "" (fun () -> harness.Run("create", args = args))
              let record = List.exactlyOne told.Value
              equal [ "data"; "direction"; "entity"; "errs"; "op" ] (List.sort [ for name in record.Keys -> name ])

              equal
                  [ box "widget"; "create"; "request" ]
                  [ for name in [ "entity"; "op"; "direction" ] -> record[name] ]

              contains "size" (string (List.exactlyOne (itemsIn record["errs"])))
              equal (mapOf [ "id", "w1"; "size", "two"; "password", "[redacted]" ]) record["data"]
              contains "hunter22" (string (held "body" (snd harness.Sent[0]))))

          test "the sink is told of a call that is refused, and of no other" (fun () ->
              let told, sink = keeping ()
              let harness = held' [ sink ]
              judged harness "size" (fun () -> harness.Run("create", args = [ "id", "w1"; "size", "two" ]))
              judged harness "" (fun () -> harness.Run("create", args = [ "id", "w1" ]))
              equal 1 told.Value.Length)

          test "a sink that fails changes nothing" (fun () ->
              let failing = "onInvalid", box failing
              let create (harness: Harness) () = harness.Run("create", args = [ "size", "two" ])
              let harness = held' [ failing ]
              judged harness "size" (create harness)
              let harness = held' [ "mode", "report"; failing ]
              judged harness "" (create harness))

          test "any other mode refuses" (fun () ->
              for mode in [ "throw"; "repot"; "REPORT"; "" ] do
                  let harness = held' [ "mode", mode ]
                  judged harness "id" (fun () -> harness.Run "create")) ]

/// Runs an operation whose answer is this, and gives what it came to.
let private answered (options: (string * obj) list) (op: string) (data: obj) : Ran =
    let harness = holding' specs options (always 200 [] data) ignore
    harness.Run(op, args = [ "id", "w1" ])

let answers =
    suite
        "feature: validate: an answer"
        [ test "is checked only where the option says so" (fun () ->
              let wrong = mapOf [ "id", 7 ]
              check "the call failed" (answered [] "load" wrong).Ok
              let ran = answered [ "response", true ] "load" wrong
              equal "validate_failed" ran.Code
              contains "Invalid response for entity \"widget\": " ran.Error.Message
              contains "id" ran.Error.Message

              let right = mapOf [ "id", "w1"; "size", 3; "other", true ]
              let ran = answered [ "response", true ] "load" right
              check "the call failed" ran.Ok
              equal right (ran.Ctx.Entity.Data()))

          test "that is refused is not taken by the entity" (fun () ->
              let ran = answered [ "response", true ] "load" (mapOf [ "id", 7 ])
              equal (Props()) (ran.Ctx.Entity.Data())
              check "the result is whole" (not ran.Result.Ok)
              equal null ran.Result.Resdata)

          test "of a list is checked record by record" (fun () ->
              let listed (options: (string * obj) list) (records: obj list) =
                  answered (("response", box true) :: options) "list" (listOf records)

              let record (id: obj) : obj = mapOf [ "id", id ]
              check "the call failed" (listed [] [ record "a"; record "b" ]).Ok
              equal "validate_failed" (listed [] [ record "a"; record 2 ]).Code

              let told, sink = keeping ()
              check "the call failed" (listed [ "mode", "report"; sink ] [ record 1; record "b"; record 3 ]).Ok
              equal [ record 1; record 3 ] [ for record in told.Value -> record["data"] ]
              equal [ for _ in told.Value -> box "response" ] [ for record in told.Value -> record["direction"] ])

          test "that is no record is refused, not passed over" (fun () ->
              for data in [ box 42; "text" ] do
                  equal "validate_failed" (answered [ "response", true ] "load" data).Code)

          test "of an operation that failed keeps its own error" (fun () ->
              let harness = holding' specs [ "response", true ] (always 404 [] (mapOf [ "id", 7 ])) ignore
              equal "request_status" (harness.Run("load", args = [ "id", "w1" ])).Code) ]

/// A create of a widget whose audio is a file's content.
let private audioSpecs: Props =
    readJson
        """{ "widget": { "data": {}, "op": { "create": {
             "`$OPEN`": true, "title": "`$STRING`", "audio": "`$STRING`" } } } }"""
    :?> Props

/// Creates a widget in a multipart body, whether or not this SDK has the codec of one.
let private sending (options: (string * obj) list) : Harness * ((string * obj) list -> unit -> Ran) =
    let harness = holding' audioSpecs options fine ignore
    let encode: BodyEncoder = fun _ _ _ -> { Type = "multipart/form-data"; Body = "parts" }
    harness.Root.Utility.Codec["multipart"] <- encode
    let fields = [ mapOf [ "name", "audio"; "binary", true ]; mapOf [ "name", "title" ] ]
    let body = mapOf [ "kind", "multipart"; "fields", Items(Seq.cast<obj> fields) ]
    harness, (fun args () -> harness.Run("create", args = args, point = [ "body", body ]))

let contents =
    suite
        "feature: validate: a file's content"
        [ test "is what a binary field takes, and is told of by its kind and size" (fun () ->
              let told, sink = keeping ()
              let source = BinarySource.Bytes("RIFF-CONTENT"B, mediatype = "audio/wav")
              let bytes (size: int64) = mapOf [ "binary$", "bytes"; "size", size ]
              let typed = bytes 12L
              typed["type"] <- "audio/wav"

              for strict in [ false; true ] do
                  for audio, wanted in
                      [ box source, box typed
                        box "RIFF"B, bytes 4L
                        ReadOnlyMemory "RIFF"B, bytes 4L
                        ArraySegment("RIFF"B, 1, 2), bytes 2L
                        "RIFF-\u00e9", bytes 7L
                        items [ source; "RI"B; "text"; null ], listOf [ typed; bytes 2L; bytes 4L ] ] do
                      let harness, create = sending [ "strict", strict; sink ]
                      told.Value <- []
                      judged harness "" (create [ "title", "t"; "audio", audio ])
                      // One that fails for its title shows how the file is told of.
                      judged harness "title" (create [ "title", 5; "audio", audio ])
                      equal (mapOf [ "title", 5; "audio", wanted ]) (held "data" (List.exactlyOne told.Value)))

          test "in a field that is not declared as one is told of by its size too" (fun () ->
              let told, sink = keeping ()
              let harness, create = sending [ sink ]
              judged harness "title" (create [ "title", ArraySegment "RI"B; "audio", "RIFF"B ])
              let size = propAt [ "data"; "title"; "size" ] (List.exactlyOne told.Value)
              equal "2" (textOf size))

          test "is not any other value" (fun () ->
              let told, sink = keeping ()

              for audio in [ box 7; mapOf [ "a", 1 ]; items [ "RI"B; 7 ]; null ] do
                  for title, errs in [ box "t", 1; 5, 2 ] do
                      for mode, wanted in [ "throw", "field audio to be file content"; "report", "" ] do
                          let harness, create = sending [ "mode", mode; sink ]
                          told.Value <- []
                          judged harness wanted (create [ "title", title; "audio", audio ])
                          let said = itemsIn (held "errs" (List.exactlyOne told.Value))
                          equal errs said.Length
                          contains "field audio to be file content" (string said[0]))

          test "that is left out fails as any field does" (fun () ->
              let harness, create = sending []
              judged harness "audio" (create [ "title", "t" ]))

          test "in the whole of a body is none of the fields" (fun () ->
              for strict in [ false; true ] do
                  for isBinary in [ false; true ] do
                      let harness = held' [ "strict", strict ]
                      let body = mapOf [ "kind", "raw"; "binary", isBinary; "type", "audio/wav" ]

                      for content in [ box "RIFF"B; "RIFF"; 7 ] do
                          let args = [ "$body", content; "id", "w1" ]
                          judged harness "" (fun () -> harness.Run("create", args = args, point = [ "body", body ]))

              // An entity that was loaded as a text holds that.
              let loaded (ctx: Context) = ctx.Data["$body"] <- "text"
              let harness = holding' specs [ "strict", true ] fine loaded
              judged harness "" (fun () -> harness.Run("create", args = [ "id", "w1" ]))) ]

let handles =
    suite
        "feature: validate: a call through a handle"
        [ test "is held to the arguments that it takes from its entity's match" (fun () ->
              let specs =
                  readJson
                      """{ "widget": { "data": {}, "op": { "load": {
                           "id": "`$STRING`", "page_size": ["`$NOF`", { "min": 1 }, "`$INTEGER`", "`$NIL`"] } } } }"""
                  :?> Props

              let arg (name: string) (orig: string) = mapOf [ "name", name; "orig", orig ]

              let point =
                  [ "args",
                    box (
                        mapOf
                            [ "params", items [ arg "id" "id" ]
                              "query", items [ arg "page_size" "pageSize" ]
                              "header", items [ arg "if_match" "If-Match" ] ]
                    )
                    "params", items [ "id" ] ]

              // What the entity's match holds, and what the refusal says.
              for matching, wanted in
                  [ [], "id"
                    [ "id", box "w1" ], ""
                    [ "id", "w1"; "pageSize", 5 ], ""
                    [ "id", "w1"; "page_size", 5; "If-Match", "e1" ], ""
                    [ "id", "w1"; "pageSize", "five" ], "page_size"
                    [ "id", 7 ], "id"
                    [ "id", "w1"; "other", 1 ], "other" ] do
                  let before (ctx: Context) =
                      for name, value in matching do
                          ctx.Match[name] <- value

                  let harness = holding' specs [ "strict", true ] fine before
                  judged harness wanted (fun () -> harness.Run("load", point = point, ctrl = moving "audio" []))

              // What the data of the entity gives is of its path alone.
              for id, wanted in [ box "w1", ""; 7, "id" ] do
                  let before (ctx: Context) =
                      ctx.Data["id"] <- id
                      ctx.Data["pageSize"] <- "five"

                  let harness = holding' specs [ "strict", true ] fine before
                  judged harness wanted (fun () -> harness.Run("load", point = point, ctrl = moving "audio" [])))

          test "is held to a header that its operation asks for" (fun () ->
              let specs =
                  readJson """{ "widget": { "data": {}, "op": { "load": { "if_match": "`$STRING`" } } } }""" :?> Props

              let header = mapOf [ "name", "if_match"; "orig", "If-Match" ]
              let point = [ "args", box (mapOf [ "header", items [ header ] ]) ]

              let load (name: string) (ctrl: (string * obj) list) (args: (string * obj) list) (wanted: string) =
                  let before (ctx: Context) = ctx.Match[name] <- "e1"
                  let harness = holding' specs [ "strict", true ] fine before
                  judged harness wanted (fun () -> harness.Run("load", args = args, point = point, ctrl = ctrl))

              load "If-Match" (moving "audio" []) [] ""
              load "if_match" (moving "audio" []) [] ""
              // No other call sends a header that its entity's match holds.
              load "If-Match" [] [] "if_match"
              load "if_match" [] [ "if_match", "e2" ] "") ]

let generated =
    suite
        "feature: validate: this SDK's own specs"
        [ test "take the arguments that each operation asks for" (fun () ->
              needs [ "validate" ]
              let client = tester [ "feature", mapOf [ "validate", mapOf [ "active", true; "strict", true ] ] ]
              let taken = List<string>()
              let lacking = List<string>()

              for name, call in calls client do
                  match (try ignore (call ()); null with err -> err) with
                  | :? ProjectNameError as err when "validate_failed" = err.Code ->
                      // A write was given no field of its body.
                      for said in err.Message.Split "; " do
                          contains "but found no value" said

                      lacking.Add name
                  | _ -> taken.Add name

              printfn $"validate: {taken.Count} operation(s) took their arguments, {lacking.Count} lack a field"
              check "no operation took its arguments" (0 = lacking.Count || 0 < taken.Count)) ]
