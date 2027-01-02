// ProjectName SDK test: what the suites of bodies and files know of this SDK's
// endpoints. All of it comes from the client's config, so none names an entity.

module ProjectNameSdk.Test.Slots

open System.Text
open ProjectNameSdk
open ProjectNameSdk.Util

let latin = Encoding.Latin1
let entities = asProps (held "entity" config) |> orElse Props
let names = List.sort [ for name in entities.Keys -> name ]
let pointsOf (name: string) (op: string) : Props list = mapsIn (propAt [ name; "op"; op; "points" ] entities)
let actionOf (point: Props) : string = textOf (propAt [ "select"; "$action" ] point)
let kindIn (part: string) (point: Props) : string = textOf (propAt [ part; "kind" ] point)
let mediaOf (part: string) (point: Props) : string = textOf (propAt [ part; "media" ] point)
let isRaw (part: string) (point: Props) : bool = "raw" = kindIn part point
let isFile (part: string) (point: Props) : bool = isRaw part point && isTrue (propAt [ part; "binary" ] point)

let labelOf (name: string) (op: string) (point: Props) : string =
    let action = actionOf point
    $"{name}.{op}" + (if "" = action then "" else ":" + action)

// ---- what a call needs

let wireOf (arg: Props) : string = held "orig" arg |> orElse (fun () -> held "name" arg) |> textOf

/// Headers that state a transfer's length, range or condition. A value of a test's own
/// would spoil it, so a call goes without.
let isTransferHeader (arg: Props) : bool =
    List.contains
        (lower (wireOf arg))
        [ "accept-encoding"; "content-length"; "if-match"; "if-none-match"; "if-range"; "range" ]

/// Headers that the client, a transfer, or a feature that is on, sends by itself.
let setHeaders: string list =
    [ "accept"
      "content-digest"
      "content-type"
      "cookie"
      "idempotency-key"
      "repr-digest"
      "traceparent"
      "user-agent"
      "x-client-id"
      "x-request-id"
      "x-span-id"
      "x-trace-id"
      for name, _ in pairs (asProps (propAt [ "options"; "headers" ] config)) do
          lower name ]

let headersOf (point: Props) : Props list = mapsIn (propAt [ "args"; "header" ] point)
let chosenBy (point: Props) : string list = textsIn (propAt [ "select"; "exist" ] point)

/// The transfer header that a call must give to reach an endpoint among others: the
/// suite leaves that endpoint out.
let leftFor (name: string) (op: string) (point: Props) : string option =
    let rivals =
        pointsOf name op
        |> List.filter (fun one -> "" <> actionOf point || "" = actionOf one)

    if 1 = rivals.Length then
        None
    else
        headersOf point
        |> List.tryFind (fun arg -> isTransferHeader arg && List.contains (textOf (held "name" arg)) (chosenBy point))
        |> Option.map (held "name" >> textOf)

let isReached (name: string) (op: string) (point: Props) : bool = (leftFor name op point).IsNone

/// Whether an endpoint is its operation's only one.
let private isAlone (point: Props) : bool =
    names
    |> List.collect (fun name -> pairs (asProps (propAt [ name; "op" ] entities)))
    |> List.exists (fun (_, op) ->
        match mapsIn (prop "points" op) with
        | [ one ] -> same point one
        | _ -> false)

/// The value of each path parameter, and of each name that chooses the point, less each
/// header that goes out by itself and that no other endpoint makes the call give.
let matchOf (point: Props) : Props =
    let isSkipped =
        if isAlone point then
            fun arg -> isTransferHeader arg || List.contains (lower (wireOf arg)) setHeaders
        else
            isTransferHeader

    let skipped =
        headersOf point |> List.filter isSkipped |> List.map (held "name" >> textOf)

    mapOf
        [ for part in textsIn (held "parts" point) do
              if part.StartsWith '{' then
                  part.Trim('{', '}'), box "p1"

          for arg in mapsIn (propAt [ "args"; "params" ] point) do
              textOf (held "name" arg), "p1"

          for name in chosenBy point do
              if not (List.contains name skipped) then
                  name, "p1" ]

let dataOf (point: Props) : Props =
    let map = matchOf point

    if "" <> actionOf point then
        map["$action"] <- actionOf point

    map

// ---- an entity's slots, as the generator gives it them

/// The action whose points move its bytes, the load that reads them, and each point of
/// the one operation that writes them.
type Slot =
    { Name: string
      Read: Props option
      Writes: (string * Props) list }

let slotsOf (name: string) : Slot list =
    let reads = pointsOf name "load" |> List.filter (isFile "response") |> List.groupBy actionOf
    let isUnnamedRead = reads |> List.exists (fst >> (=) "")

    let writes =
        [ for op in [ "update"; "patch"; "create" ] do
              for point in pointsOf name op do
                  if isFile "body" point && ("" <> actionOf point || isUnnamedRead) then
                      actionOf point, (op, point) ]
        |> List.groupBy fst
        |> List.map (fun (action, all) ->
            let op = all |> List.head |> snd |> fst
            action, all |> List.map snd |> List.filter (fst >> (=) op))

    [ for slot in List.map fst reads @ List.map fst writes |> List.distinct do
          { Name = slot
            Read = reads |> List.tryFind (fst >> (=) slot) |> Option.bind (snd >> List.tryFind (isReached name "load"))
            Writes = writes |> List.tryFind (fst >> (=) slot) |> Option.map snd |> Option.defaultValue [] } ]

let slotOf (name: string) (point: Props) : Slot option =
    slotsOf name |> List.tryFind (fun slot -> actionOf point = slot.Name)

let isSlotWrite (name: string) (point: Props) : bool =
    slotOf name point |> Option.exists (_.Writes >> List.exists (snd >> same point))

/// Whether an entity is an upload session, whose driver sends its bodies.
let isSession (name: string) : bool =
    entityOf (tester []) name |> Option.exists (fun entity -> box entity :? IBinarySession)

let placed (client: ProjectNameSDK) (name: string) (point: Props) : ProjectNameEntityBase =
    let entity = (entityOf client name).Value
    entity.Data(pairs (matchOf point)) |> ignore
    entity.Match(pairs (matchOf point)) |> ignore
    entity

/// A slot of an entity that is no upload session, and a point that moves it.
type Move =
    { Entity: string
      Slot: string
      Op: string
      Point: Props }

    member this.IsRead = "load" = this.Op
    member this.Media = mediaOf (if this.IsRead then "response" else "body") this.Point
    member this.Label = labelOf this.Entity this.Op this.Point

    /// The slot's entity, which holds what its endpoint needs, and its handle.
    member this.On(client: ProjectNameSDK) : ProjectNameEntityBase * IBinaryHandle =
        let entity = placed client this.Entity this.Point
        entity, handleOf entity this.Slot

    member this.Handle(client: ProjectNameSDK) : IBinaryHandle = snd (this.On client)

let moves: Move list =
    [ for name in names do
          if not (isSession name) then
              for slot in slotsOf name do
                  for op, point in [ for point in Option.toList slot.Read -> "load", point ] @ slot.Writes do
                      if isReached name op point then
                          { Entity = name
                            Slot = slot.Name
                            Op = op
                            Point = point } ]

let reads = moves |> List.filter _.IsRead

/// The slots that a client's mock keeps of an entity, by record.
let storeOf (client: ProjectNameSDK) (name: string) : Props =
    let mock = client.Features |> Seq.choose (function :? Feature.TestFeature as mock -> Some mock | _ -> None)
    asProps (held name ((Seq.exactlyOne mock).Slots())) |> orElse Props
