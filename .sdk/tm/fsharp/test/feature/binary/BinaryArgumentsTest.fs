// ProjectName SDK test: each call through a slot's handle takes the query, header and
// cookie arguments of its endpoint from the entity's match.

module ProjectNameSdk.Test.BinaryArgumentsTest

open System
open System.Collections.Generic
open System.IO
open System.Text.RegularExpressions
open ProjectNameSdk
open ProjectNameSdk.Util
open ProjectNameSdk.Test.Slots
open ProjectNameSdk.Test.BinarySupport

let private file = latin.GetBytes("FILE-" + String('z', 995))

/// An argument that an endpoint takes outside its path, with a value of its own.
type private Arg =
    { Kind: string
      Name: string
      Wire: string
      IsNeeded: bool
      Value: obj }

    member this.Changed: Arg =
        let value: obj =
            match this.Value with
            | :? int as number -> box (number + 100)
            | :? string as text -> $"{text}x"
            | value -> value

        { this with Value = value }

let private routed = [ "query"; "header"; "cookie" ]
let private declared (kind: string) (point: Props) : Props list = mapsIn (propAt [ "args"; kind ] point)
let private allOf (point: Props) : Props list = "params" :: routed |> List.collect (fun kind -> declared kind point)
let private nameOf (arg: Props) : string = textOf (held "name" arg)

/// The nth argument's value, where its type is a plain one.
let private plainValue (arg: Props) (at: int) : obj =
    match Regex.Replace(textOf (held "type" arg), "[^A-Z]", "") with
    | "STRING"
    | "ANY" -> $"a{at}"
    | "INTEGER"
    | "NUMBER" -> box (10 + at)
    | "BOOLEAN" -> true
    | _ -> null

/// Those that hold one plain value, each by a name that no other has.
let private argsOf (point: Props) : Arg list =
    let names = allOf point |> List.map nameOf

    [ for kind in routed do
          for arg in declared kind point do
              kind, arg ]
    |> List.fold
        (fun args (kind, arg) ->
            let name = nameOf arg
            let value = plainValue arg args.Length
            let isSet = isTransferHeader arg || List.contains (lower (wireOf arg)) setHeaders

            if isNull value || ("header" = kind && isSet) || 1 <> (names |> List.filter ((=) name)).Length then
                args
            else
                args
                @ [ { Kind = kind
                      Name = name
                      Wire = wireOf arg
                      IsNeeded = List.contains name (chosenBy point)
                      Value = value } ])
        []

let private cased (kind: string) (name: string) : string = if "header" = kind then lower name else name

/// What a request carries of these arguments, each under any name of its own.
let private carried (args: Arg list) (url: string) (headers: Props) : string list =
    let pairsOf (kind: string) (between: char) (text: string) =
        [ for pair in text.Split between do
              let at = pair.IndexOf '='

              if 0 < at then
                  kind, Uri.UnescapeDataString(pair.Substring(0, at).Trim()), Uri.UnescapeDataString(pair.Substring(at + 1)) ]

    let isAsked (kind: string) (name: string) =
        not ("header" = kind && List.contains name setHeaders)
        && args
           |> List.exists (fun arg -> kind = arg.Kind && (name = cased kind arg.Name || name = cased kind arg.Wire))

    List.sort
        [ for kind, name, value in
              [ yield! pairsOf "query" '&' (url.Substring(url.IndexOf '?' + 1))

                for kv in headers do
                    "header", lower kv.Key, textOf kv.Value

                    if "cookie" = lower kv.Key then
                        yield! pairsOf "cookie" ';' (textOf kv.Value) ] do
              if isAsked kind name then
                  $"{kind} {name}={value}" ]

let private expected (args: Arg list) : string list =
    List.sort [ for arg in args -> $"{arg.Kind} {cased arg.Kind arg.Wire}={wireText arg.Value}" ]

let private named (args: Arg list) : Props = mapOf [ for arg in args -> arg.Name, arg.Value ]

/// A slot's handle on an entity that holds this match alone, whose reads are cut short
/// at each of `cuts` in turn. What each request carried is kept.
type private Opened(move: Move, args: Arg list, matching: Props, ?own, ?more, ?cuts: int list) =
    let mutable left = defaultArg cuts []

    let part (fetchdef: Props) : Props =
        let asked = Feature.FeatureOptions.fheaderGet (held "headers" fetchdef) "range" |> Option.toObj |> textOf
        let range = rangeOf file.Length asked
        let first, last = defaultArg range (0, file.Length - 1)
        let whole = file[first..last]

        let given =
            match left with
            | [] -> whole
            | most :: rest ->
                left <- rest
                Array.truncate most whole

        let headers: (string * obj) list =
            [ "content-type", move.Media
              "content-length", string whole.Length
              "etag", "\"v1\""
              if range.IsSome then
                  "content-range", $"bytes {first}-{last}/{file.Length}" ]

        carrying (if range.IsSome then 206 else 200) headers given

    let script =
        Script(fun _ _ fetchdef ->
            if move.IsRead then
                part fetchdef
            else
                answer 200 [ "content-type", "application/json" ] (mapOf [ "id", "p1" ]))

    let client = script.Client (defaultArg own []) (defaultArg more [])
    let entity = (entityOf client move.Entity).Value
    do entity.Match(pairs matching) |> ignore
    let handle = handleOf entity move.Slot
    member _.Entity = entity
    member _.Handle = handle

    member _.Send(?ctrl: (string * obj) list) : unit =
        if move.IsRead then
            equal file (handle.Bytes(ctrl = defaultArg ctrl []))
        else
            handle.Put(BinarySource.Bytes file, ctrl = defaultArg ctrl []) |> ignore

    member _.Sent: string list list =
        [ for url, fetchdef in script.Calls -> carried args url (asProps (held "headers" fetchdef)) ]

let private cases (block: Block) (move: Move) (args: Arg list) : Test list =
    let case (title: string) (body: unit -> unit) = block.Case $"{move.Label}: {title}" body
    let matching (given: Arg list) : Props = over (matchOf move.Point) (named given)
    let needed = args |> List.filter _.IsNeeded
    let all = expected args

    /// Those of a kind changed, where a client's `params` may hold the value.
    let changed (gone: Arg list) : Arg list =
        args |> List.map (fun arg -> if List.exists (same arg) gone then arg.Changed else arg)

    [ case "each argument that the match holds is sent once, by its own name" (fun () ->
          let opened = Opened(move, args, matching args)
          opened.Send()

          if move.IsRead then
              opened.Handle.Bytes [ "range", props [ "start", 0; "length", 5 ] ] |> ignore

              if has "stream" then
                  use stream = opened.Handle.Stream()
                  stream.CopyTo Stream.Null

          let sent = if not move.IsRead then 1 elif has "stream" then 3 else 2
          equal (List.replicate sent all) opened.Sent)

      case "an argument that the match leaves out is not sent" (fun () ->
          let opened = Opened(move, args, matching needed)
          opened.Send()
          equal [ expected needed ] opened.Sent)

      let names = allOf move.Point |> List.map nameOf
      let renamed = args |> List.filter (fun arg -> not (List.contains arg.Wire names))

      if not renamed.IsEmpty then
          case "the match may hold an argument by the name that it is sent under" (fun () ->
              let kept = args |> List.filter (fun arg -> not (List.exists (same arg) renamed))
              let wired = mapOf [ for arg in renamed -> arg.Wire, arg.Value ]
              let given = over (matching kept) wired

              for arg in renamed do
                  given.Remove arg.Name |> ignore

              let opened = Opened(move, args, given)
              opened.Send()
              equal [ all ] opened.Sent)

      case "a call leaves the match as it was, and the next sends what it then holds" (fun () ->
          let others = args |> List.map _.Changed
          let opened = Opened(move, args, matching args)
          opened.Send()
          opened.Send()
          equal (matching args) (opened.Entity.Match())
          opened.Entity.Match(pairs (matching others)) |> ignore
          opened.Send()
          equal [ all; all; expected others ] opened.Sent)

      match args |> List.tryFind (fun arg -> "header" = arg.Kind) with
      | Some header ->
          case "a header of the call's own is sent instead" (fun () ->
              let opened = Opened(move, args, matching args)
              opened.Send [ "headers", mapOf [ header.Wire, "own" ] ]
              let sent = args |> List.map (fun arg -> if same header arg then { arg with Value = "own" } else arg)
              equal [ expected sent ] opened.Sent)
      | None -> ()

      // The client's params are texts and numbers.
      let query = args |> List.filter (fun arg -> "query" = arg.Kind && not (arg.Value :? bool))

      if not query.IsEmpty then
          case "the match comes before the client's params, which give what it lacks" (fun () ->
              let given = named (query |> List.map _.Changed)
              let opened = Opened(move, args, matching args, more = [ "params", given ])
              opened.Send()
              let less = matching args

              for arg in query do
                  less.Remove arg.Name |> ignore

              opened.Entity.Match(pairs less) |> ignore
              opened.Send()
              equal [ all; expected (changed query) ] opened.Sent)

      // An operation's only endpoint is taken whatever the match lacks.
      match List.tryLast needed with
      | Some lacked when "" <> move.Slot && 1 < (pointsOf move.Entity move.Op).Length ->
          case "a required argument that the match lacks stops the call before a request" (fun () ->
              let less = matching args
              less.Remove lacked.Name |> ignore
              let opened = Opened(move, args, less)
              refused "point_no_match" opened.Send |> ignore
              equal [] opened.Sent)
      | _ -> ()

      let plain =
          pointsOf move.Entity "load"
          |> List.tryFind (fun point -> "" = actionOf point && not (isFile "response" point))

      match plain with
      | None -> ()
      | Some plain ->
          let shared =
              args
              |> List.filter (fun arg ->
                  not (List.contains arg.Name (chosenBy plain))
                  && declared arg.Kind plain |> List.exists (nameOf >> (=) arg.Name))

          if not shared.IsEmpty then
              case "the entity's own load takes them from its call alone" (fun () ->
                  let record = answer 200 [ "content-type", "application/json" ] (mapOf [ "id", "p1" ])
                  let script = Script(fun _ _ _ -> record)
                  let entity = (entityOf (script.Client [] []) move.Entity).Value
                  entity.Match(pairs (matching args)) |> ignore
                  operate entity "load" (pairs (matchOf plain)) |> ignore
                  operate entity "load" (pairs (over (matchOf plain) (named shared))) |> ignore

                  equal
                      [ []; expected shared ]
                      [ for url, fetchdef in script.Calls -> carried shared url (asProps (held "headers" fetchdef)) ])

      // What every call gives, each a value of its type where that is a plain one.
      let given =
          [ for arg in allOf move.Point do
                if (matchOf move.Point).ContainsKey(nameOf arg) then
                    nameOf arg, plainValue arg 0 ]

      // sdkgen up to 5.14.0 holds an action's call to what the plain one takes.
      let isHeldToPlain =
          "" <> move.Slot
          && isNull (propAt [ move.Entity; "action"; move.Op; move.Slot ] SdkSchema.entityspec)
          && pointsOf move.Entity move.Op
             |> List.filter (actionOf >> (=) "")
             |> List.collect chosenBy
             |> List.exists (fun name -> not (List.contains name names))

      if carries "validate" && not isHeldToPlain && given |> List.forall (snd >> isNull >> not) then
          case "validate passes what the match holds, strict or not" (fun () ->
              for strict in [ false; true ] do
                  let validate = mapOf [ "validate", mapOf [ "active", true; "strict", strict ] ]
                  let whole = over (over (matchOf move.Point) (mapOf given)) (named args)
                  let opened = Opened(move, args, whole, more = [ "feature", validate ])
                  opened.Send()
                  equal [ all ] opened.Sent)

      if move.IsRead && has "fs" && has "resume" then
          case "a resumed Save sends them on each request, from a kept token too" (fun () ->
              use folder = new Folder()
              let path = folder.File "args.bin"
              let whole = Opened(move, args, matching args, cuts = [ 400 ])
              whole.Handle.Save path |> ignore
              equal file (File.ReadAllBytes path)
              equal [ all; all ] whole.Sent
              File.Delete path
              let first = Opened(move, args, matching args, own = [ "attempts", 1 ], cuts = [ 400 ])
              let save () = first.Handle.Save(path, [ "keepPartial", true ])
              let err = refused "binary_truncated" save
              let next = Opened(move, args, matching args)
              next.Handle.Save(path, [ "resume", err.Resume ]) |> ignore
              equal file (File.ReadAllBytes path)
              equal [ all ] next.Sent) ]

/// The slots whose endpoint takes an argument outside its path, where no other endpoint
/// of the operation serves the slot.
let private argued: (Move * Arg list) list =
    [ for move in moves do
          let args = argsOf move.Point
          let serving = pointsOf move.Entity move.Op |> List.filter (actionOf >> (=) move.Slot)

          if not args.IsEmpty && 1 = serving.Length then
              move, args ]

let private block =
    let lack =
        if argued.IsEmpty then
            Some "this SDK declares no binary slot that takes an argument outside its path"
        else
            None

    Block("arguments", lack)

let arguments =
    block.Suite(fun () ->
        [ for move, args in argued do
              yield! cases block move args ])
