// ProjectName SDK - the types that need each other: the operation context, the
// table of pipeline functions, the features, the client as they reach it, and
// the error.

namespace ProjectNameSdk

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.IO
open System.Text.Json
open System.Text.Json.Serialization
open System.Threading
open Voxgig.Struct
open ProjectNameSdk.Util

/// An operation as it runs. Its fields stay raw, for the pipeline's own use:
/// whatever leaves the SDK is cleaned.
[<AllowNullLiteral; JsonConverter(typeof<ContextJson>)>]
type Context(ctxmap: Props, basectx: Context) =
    let given (name: string) : 'T =
        match held name ctxmap with
        | :? 'T as value -> value
        | _ -> null

    let taken (name: string) (inherited: Context -> 'T) : 'T =
        let own: 'T = given name
        if isNull own && not (isNull basectx) then inherited basectx else own

    let client: SdkClient = taken "client" _.Client
    let utility: Utility = taken "utility" _.Utility
    let config: Props = taken "config" _.Config
    let entity: IEntity = taken "entity" _.Entity

    // A control, a meta map and an op map are made only where the base's is not
    // taken: an entity's context, made for every record of a list, takes all three.
    let ctrl =
        match held "ctrl" ctxmap with
        | :? Props as map -> Context.ControlOf map
        | :? Control as ctrl -> ctrl
        | _ when not (isNull basectx) && isNull (held "opname" ctxmap) -> basectx.Ctrl
        | _ -> Control()

    let meta = taken "meta" _.Meta |> orElse Props

    let opmap =
        taken "opmap" _.Opmap |> orElse ConcurrentDictionary<string, Operation>

    let record (name: string) =
        asProps (plainRecord (held name ctxmap)) |> orElse Props

    let mutable options: Props = taken "options" _.Options

    member val Id = "C" + string (Random.Shared.Next 90000000 + 10000000) with get, set

    /// What a call keeps of its own: a feature's state, and the mark that the
    /// auth step leaves.
    member val Out = Props() with get, set

    /// Whether PreUnexpected has fired, which it does once for each failed operation.
    member val internal UnexpectedFired = false with get, set

    member val Ctrl: Control = ctrl with get, set
    member val Meta = meta with get, set
    member val Client = client with get, set
    member val Utility = utility with get, set

    member val Op = Context.Resolve(textOr "" (held "opname" ctxmap), entity, config, opmap) with get, set

    member val Point: Props = taken "point" _.Point with get, set
    member val Config = config with get, set
    member val Entopts: Props = taken "entopts" _.Entopts with get, set

    /// Read-only outside this SDK. The root context's is a copy, so a write
    /// into it reaches no request.
    member _.Options
        with get () = options
        and internal set (value: Props) = options <- value

    /// The option table that makeOptions builds, read through SdkOption.
    member val internal Optable: obj[] = taken "optable" _.Optable with get, set

    member val internal CleanCfg: CleanConfig = taken "cleancfg" _.CleanCfg with get, set

    /// The links a call held when it was copied for work that may outlive it.
    member val internal Links: CleanLinks = null with get, set

    /// Tells the clock of the file transfer that this copy serves of bytes that moved.
    member val internal Moved: (unit -> unit) = ignore with get, set

    member val internal Opmap = opmap with get, set
    member val Response: Response = taken "response" _.Response with get, set
    member val Result: Result = taken "result" _.Result with get, set
    member val Spec: Spec = taken "spec" _.Spec with get, set
    member val Data: Props = given "data" |> orElse Props with get, set
    member val Reqdata = record "reqdata" with get, set
    member val Match: Props = given "match" |> orElse Props with get, set
    member val Reqmatch = record "reqmatch" with get, set

    /// The values of the point's binary fields, lifted out of Reqdata.
    member val Sources: Props = null with get, set

    /// A binary handle's transfer: the control's own record, counted in place.
    member val Transfer: Props = ctrl.Transfer with get, set

    member val Entity = entity with get, set
    member val Shared: Props = taken "shared" _.Shared with get, set

    static member private ControlOf(map: Props) : Control =
        Control(
            Throw =
                (match held "throw" map with
                 | :? bool as flag -> Some flag
                 | _ -> None),
            Explain = asProps (held "explain" map),
            Actor = textOr "" (held "actor" map),
            Accept = textOr null (held "accept" map),
            Headers = nameMap (held "headers" map),
            Paging = asProps (formed (held "paging" map)),
            Transfer = asProps (held "transfer" map),
            Progress = recordCall (held "progress" map),
            Signal =
                (match held "signal" map with
                 | :? CancellationToken as signal -> Some signal
                 | _ -> None)
        )

    /// An operation's definition, kept under its entity's name and its own.
    static member private Resolve
        (opname: string, entity: IEntity, config: Props, opmap: ConcurrentDictionary<string, Operation>)
        : Operation =
        let entname = if isNull entity then "" else entity.GetName()
        let key = entname + ":" + opname

        match opmap.TryGetValue key with
        | true, op -> op
        | _ when "" = opname -> Operation(Props())
        | _ ->
            let points =
                propAt [ "entity"; entname; "op"; opname; "points" ] config
                |> asItems
                |> orElse Items

            let input =
                match opname with
                | "update"
                | "create"
                | "patch" -> "data"
                | _ -> "match"

            // Requests on other threads share these, and each gets the one
            // that was kept first.
            opmap.GetOrAdd(
                key,
                Operation(mapOf [ "entity", entname; "name", opname; "input", input; "points", points ])
            )

    /// Field for field: what a field holds is shared.
    member internal this.Copy() : Context = this.MemberwiseClone() :?> Context

    member this.MakeError(code: string, msg: string) : ProjectNameError = ProjectNameError(code, msg, this)

    /// What the context says of the operation, and never its client, its
    /// options or its config.
    member internal this.RawRecord() : Props =
        mapOf
            [ "id", this.Id
              "op", this.Op
              "spec", this.Spec
              "entity", (if isNull this.Entity then null else this.Entity.GetName())
              "result", this.Result
              "response", this.Response
              "meta", this.Meta ]

    member this.ToRecord() : Props =
        let record = this.RawRecord()

        if isNull this.Utility then
            record
        else
            asProps (this.Utility.Clean this record) |> orElse (fun () -> record)

    override this.ToString() =
        "Context " + StructUtils.jsonify (this.ToRecord(), 0)

and internal ContextJson() =
    inherit JsonConverter<Context>()

    override _.Read(_, _, _) =
        raise (JsonException "A context is not read from JSON.")

    override _.Write(writer, value, options) =
        JsonSerializer.Serialize(writer, value.ToRecord(), options)

/// The functions of the pipeline. A client has a table of its own, where
/// features and the `utility` option wrap or replace them.
and [<AllowNullLiteral; Sealed>] Utility() =
    member val Clean: Context -> obj -> obj = Unchecked.defaultof<_> with get, set
    member val CleanAdd: Context -> obj -> unit = Unchecked.defaultof<_> with get, set
    member val CleanAddCall: Context -> obj -> unit = Unchecked.defaultof<_> with get, set
    member val CleanSecret: Context -> obj -> obj -> bool = Unchecked.defaultof<_> with get, set
    member val Done: Context -> obj = Unchecked.defaultof<_> with get, set
    member val MakeError: Context -> exn -> obj = Unchecked.defaultof<_> with get, set
    member val FeatureAdd: Context -> BaseFeature -> unit = Unchecked.defaultof<_> with get, set
    member val FeatureHook: Context -> string -> unit = Unchecked.defaultof<_> with get, set
    member val FeatureInit: Context -> BaseFeature -> unit = Unchecked.defaultof<_> with get, set

    /// Sends a request: its context, its URL and its fetch definition. Gives a
    /// map of `status`, `statusText`, `headers`, `body` and `json`, a function;
    /// raises where no answer came.
    member val Fetcher: Context -> string -> Props -> obj = Unchecked.defaultof<_> with get, set

    member val MakeFetchDef: Context -> Props = Unchecked.defaultof<_> with get, set
    member val MakeContext: Props -> Context -> Context = Unchecked.defaultof<_> with get, set
    member val MakeOptions: Context -> Props = Unchecked.defaultof<_> with get, set
    member val MakeRequest: Context -> Response = Unchecked.defaultof<_> with get, set
    member val MakeResponse: Context -> Response = Unchecked.defaultof<_> with get, set
    member val MakeResult: Context -> Result = Unchecked.defaultof<_> with get, set
    member val MakePoint: Context -> Props = Unchecked.defaultof<_> with get, set
    member val MakeSpec: Context -> Spec = Unchecked.defaultof<_> with get, set
    member val MakeUrl: Context -> string = Unchecked.defaultof<_> with get, set
    member val Param: Context -> ParamDef -> obj = Unchecked.defaultof<_> with get, set
    member val PrepareAuth: Context -> Spec = Unchecked.defaultof<_> with get, set
    member val PrepareBody: Context -> obj = Unchecked.defaultof<_> with get, set
    member val PrepareHeaders: Context -> Props = Unchecked.defaultof<_> with get, set
    member val PrepareMethod: Context -> string = Unchecked.defaultof<_> with get, set
    member val PrepareParams: Context -> Props = Unchecked.defaultof<_> with get, set
    member val PreparePath: Context -> string = Unchecked.defaultof<_> with get, set
    member val PrepareQuery: Context -> Props = Unchecked.defaultof<_> with get, set
    member val GraphqlBody: Context -> obj = Unchecked.defaultof<_> with get, set
    member val GraphqlErrors: Context -> bool = Unchecked.defaultof<_> with get, set
    member val ResultBasic: Context -> Result = Unchecked.defaultof<_> with get, set
    member val ResultBody: Context -> Result = Unchecked.defaultof<_> with get, set
    member val ResultHeaders: Context -> Result = Unchecked.defaultof<_> with get, set
    member val TransformRequest: Context -> obj = Unchecked.defaultof<_> with get, set
    member val TransformResponse: Context -> obj = Unchecked.defaultof<_> with get, set
    member val Custom = Props() with get, set

    /// The body codecs this SDK was generated with.
    member val Codec = Props() with get, set

    member val MultipartBoundary: Context -> string = Unchecked.defaultof<_> with get, set

    /// The same functions, with a Custom map of its own.
    member this.Copy() : Utility =
        let copy = this.MemberwiseClone() :?> Utility
        copy.Custom <- Props this.Custom
        copy

/// A feature derives from this, and overrides the hooks it needs.
and [<AllowNullLiteral>] BaseFeature() =
    member val Version = "0.0.1" with get, set
    member val Name = "base" with get, set
    member val Active = true with get, set

    /// Where a feature given by the client's `extend` option goes: `__before__`,
    /// `__after__` or `__replace__`, with the name of one added before it.
    member val AddOpts: Props = null with get, set

    abstract AddOptions: unit -> Props
    default this.AddOptions() = this.AddOpts

    abstract GetVersion: unit -> string
    default this.GetVersion() = this.Version

    abstract GetName: unit -> string
    default this.GetName() = this.Name

    abstract GetActive: unit -> bool
    default this.GetActive() = this.Active

    abstract Init: ctx: Context * options: Props -> unit
    default _.Init(_, _) = ()

    abstract PostConstruct: ctx: Context -> unit
    default _.PostConstruct _ = ()

    abstract PostConstructEntity: ctx: Context -> unit
    default _.PostConstructEntity _ = ()

    abstract SetData: ctx: Context -> unit
    default _.SetData _ = ()

    abstract GetData: ctx: Context -> unit
    default _.GetData _ = ()

    abstract GetMatch: ctx: Context -> unit
    default _.GetMatch _ = ()

    abstract SetMatch: ctx: Context -> unit
    default _.SetMatch _ = ()

    abstract PrePoint: ctx: Context -> unit
    default _.PrePoint _ = ()

    abstract PreSpec: ctx: Context -> unit
    default _.PreSpec _ = ()

    abstract PreRequest: ctx: Context -> unit
    default _.PreRequest _ = ()

    abstract PreResponse: ctx: Context -> unit
    default _.PreResponse _ = ()

    abstract PreResult: ctx: Context -> unit
    default _.PreResult _ = ()

    abstract PreDone: ctx: Context -> unit
    default _.PreDone _ = ()

    abstract PreUnexpected: ctx: Context -> unit
    default _.PreUnexpected _ = ()

/// The credentials that the secrets feature finds.
and [<AllowNullLiteral>] internal ICredentials =
    /// Finds what a request of this call sends, and keeps it on the call's context.
    abstract Resolve: ctx: Context -> unit

    /// What was found for an option's record, by its id, and "" for none.
    abstract Held: ctx: Context * id: string -> string

/// The client, without its entities.
and [<AbstractClass; AllowNullLiteral>] SdkClient() =
    [<JsonIgnore>]
    member val Mode = "live" with get, set

    [<JsonIgnore>]
    member val Features = List<BaseFeature>() with get, set

    /// Signs a redirect hop that the transport follows; a signing feature's.
    [<JsonIgnore>]
    member val Signer: (Context -> string -> Props -> Props) option = None with get, set

    /// The binary feature, where it is active.
    member val internal Binary: IBinaryTransfers = null with get, set

    /// The secrets feature's, where it is active.
    member val internal Credentials: ICredentials = null with get, set

    /// Runs what a call waits for before its request. The wait is given the
    /// milliseconds and the signal that end it, and says whether it ended by itself.
    member val internal Await: Context -> (int -> CancellationToken -> bool) -> unit =
        (fun ctx wait -> wait Timeout.Infinite ctx.Ctrl.Token |> ignore) with get, set

    /// A copy of the client's options.
    abstract Options: unit -> Props

    /// A copy of the client's pipeline functions.
    abstract GetUtility: unit -> Utility

    abstract GetRootCtx: unit -> Context

    /// The fetch definition of a raw request, without sending it.
    abstract Prepare: fetchargs: (string * obj) list -> Props

    /// Sends a raw request: `path`, `method`, `query`, `headers`, `params`,
    /// `body` and `ctrl`. Gives `ok`, `status`, `headers`, `data` and `text`,
    /// and `err` where it failed.
    abstract Direct: fetchargs: (string * obj) list -> Props

    /// Sends a GraphQL document.
    abstract Graphql:
        query: string * ?variables: (string * obj) list * ?ctrl: (string * obj) list -> Props

/// The SDK's error: the code of what failed, and the request and its result,
/// cleaned.
and [<AllowNullLiteral>] ProjectNameError(code: string, msg: string, ctx: Context, ?inner: exn) =
    inherit Exception(msg, Option.toObj inner)

    let mutable message = msg

    member _.IsProjectNameError = true
    member _.Sdk = "ProjectName"
    member val Code = code with get, set

    /// For a debugger, and out of every serialiser: the context holds the live
    /// spec and options.
    [<JsonIgnore>]
    member val Ctx = ctx with get, set

    /// The HTTP status, and -1 where no answer came.
    member val Status = -1 with get, set

    member val ResultVal: obj = null with get, set
    member val SpecVal: obj = null with get, set

    /// The limit of a file transfer that ran out: its `kind`, connect or idle,
    /// and its `ms`.
    member val Timeout: Props = null with get, set

    /// A failed download's resume token, where what came of it was kept.
    member val Resume: Props = null with get, set

    /// What failed beneath this error: an exception or a response.
    [<JsonIgnore>]
    member val Cause: obj = null with get, set

    override _.Message = message

    /// Whether the server had no such record: by the status, or by the errors of
    /// a GraphQL answer, under any status.
    member this.NotFound = 404 = this.Status || "request_notfound" = this.Code

    member internal _.SetMessage(text: string) : unit = message <- text

    member this.ToRecord() : Props =
        let record =
            mapOf
                [ "sdk", this.Sdk
                  "code", this.Code
                  "message", this.Message
                  "status", this.Status
                  "result", this.ResultVal
                  "spec", this.SpecVal ]

        if not (isNull this.Resume) then
            record["resume"] <- this.Resume

        record

    override this.ToString() =
        let code = if "" = this.Code then "" else $"[{this.Code}] "

        let text =
            $"{this.GetType().FullName}: {code}{this.Message} (status {this.Status}) spec="
            + StructUtils.jsonify (this.SpecVal, 0)

        match this.StackTrace with
        | null -> text
        | stack -> text + "\n" + stack

/// The content of a file that a caller gives: its size where that is known,
/// whether it can be read again for another attempt, and a fresh reader of it.
/// It never names a path.
and [<AbstractClass; AllowNullLiteral>] BinarySourceBase(kind: string, name: string, mediatype: string) =
    member _.Kind = kind
    member _.Name = name
    member _.Type = if "" = mediatype then null else mediatype
    abstract Size: int64 option
    abstract Replayable: bool

    /// Whether it was read and cannot be read again.
    abstract Spent: bool

    default _.Spent = false
    abstract Open: ctx: Context -> seq<byte[]>

    /// The content from an offset, for one attempt: read and dropped up to
    /// there, where the source cannot seek.
    abstract OpenAt: ctx: Context * offset: int64 -> seq<byte[]>

    default this.OpenAt(ctx, offset) =
        seq {
            let mutable skip = offset

            for chunk in this.Open ctx do
                if chunk.LongLength <= skip then
                    skip <- skip - chunk.LongLength
                else
                    yield if 0L = skip then chunk else chunk[int skip ..]
                    skip <- 0L
        }

    /// Lets go what the source holds of the caller's, where a request ends
    /// before the source does.
    abstract Release: unit -> unit

    default _.Release() = ()

    member this.Describe() : Props =
        mapOf
            [ "binary$", this.Kind
              match this.Size with
              | Some size -> "size", size
              | None -> ()
              if not (isNull this.Type) then
                  "type", this.Type ]

    override this.ToString() = StructUtils.jsonify (this.Describe(), 0)

    interface IContent with
        member this.Describe() = this.Describe()

/// What a binary handle asks the binary feature for: a run of its entity's own
/// operation.
and [<NoEquality; NoComparison>] BinaryCall =
    { Entity: IEntity
      Ctx: Context
      Slot: string
      Direction: string
      Select: Props
      Run: Props -> Props -> obj }

/// The active binary feature, as the client and a handle reach it.
and [<AllowNullLiteral>] IBinaryTransfers =
    abstract Has: plugin: string -> bool

    abstract Source:
        ctx: Context * kind: string * from: obj * size: int64 option * name: string * mediatype: string ->
            BinarySourceBase

    abstract Bytes: call: BinaryCall * opts: Props * ctrl: Props -> byte[]
    abstract Stream: call: BinaryCall * opts: Props * ctrl: Props -> BinaryDownload
    abstract Pipe: call: BinaryCall * sink: obj * opts: Props * ctrl: Props -> unit
    abstract Save: call: BinaryCall * path: string * opts: Props * ctrl: Props -> unit
    abstract SaveInto: call: BinaryCall * dir: string * opts: Props * ctrl: Props -> unit
    abstract Put: call: BinaryCall * source: obj * opts: Props * ctrl: Props -> unit
    abstract Info: entity: IEntity * slot: string -> Props
    abstract Token: entity: IEntity * slot: string -> Props

    /// The driver of an upload session, for one call.
    abstract Session: session: BinarySession -> IBinarySessionDriver

/// What an upload session's entity asks the binary feature for: the session's dialect,
/// and runs of its own operations that append to it and read its offset.
and [<NoEquality; NoComparison>] BinarySession =
    { Entity: IEntity
      Ctx: Context
      Dialect: string
      Append: Props -> Props -> obj
      Offset: Props -> Props -> obj }

and [<AllowNullLiteral>] IBinarySessionDriver =
    abstract Send: source: obj * opts: Props * ctrl: Props -> IEntity
    abstract Token: unit -> Props
    abstract Resume: token: obj -> IEntity
