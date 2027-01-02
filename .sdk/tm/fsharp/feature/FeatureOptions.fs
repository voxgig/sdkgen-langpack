// ProjectName SDK - what the features share: the readers of their options, a clock
// and a sleep that a program can give, the outcome of a request, and its headers.

[<AutoOpen>]
module ProjectNameSdk.Feature.FeatureOptions

open System
open System.Collections.Generic
open System.Globalization
open System.Runtime.ExceptionServices
open System.Security.Cryptography
open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Util

// ---- options

let internal foptBool (options: Props) (key: string) (alt: bool) : bool =
    match held key options with
    | :? bool as flag -> flag
    | _ -> alt

/// An option's number, whichever numeric type it has.
let internal foptNum (options: Props) (key: string) (alt: float) : float =
    match held key options with
    | :? IConvertible as value when TypeCode.SByte <= value.GetTypeCode() && value.GetTypeCode() <= TypeCode.Decimal ->
        match value.ToDouble CultureInfo.InvariantCulture with
        | number when Double.IsNaN number -> alt
        | number -> number
    | _ -> alt

/// The same as an int. One past an int's range is the nearest that there is: an
/// oversized option is no error in any other target.
let internal foptInt (options: Props) (key: string) (alt: int) : int =
    foptNum options key (float alt)
    |> max (float Int32.MinValue)
    |> min (float Int32.MaxValue)
    |> int

/// A number, or a text that is one, as an answer may give it.
let internal fnumber (value: obj) : float option =
    let number =
        match value with
        | :? string as text ->
            match Double.TryParse(text, NumberStyles.Float, CultureInfo.InvariantCulture) with
            | true, number -> number
            | _ -> nan
        | _ -> foptNum (mapOf [ "value", value ]) "value" nan

    if Double.IsFinite number then Some number else None

let internal foptStr (options: Props) (key: string) (alt: string) : string =
    match held key options with
    | Filled text -> text
    | _ -> alt

/// A list of texts, and None where the option is not set: an empty one is a list.
let internal foptStrList (options: Props) (key: string) : string list option =
    match held key options with
    | null -> None
    | texts -> Some(textsIn texts)

// ---- functions

/// A function given as an option, by the types that it may have. One of other
/// types is refused, as .NET could not call it.
let private foptFn (name: string) (key: string) (form: string) (read: obj -> 'F option) (options: Props) : 'F option =
    match propAt (List.ofArray (key.Split '.')) options with
    | null -> None
    | given ->
        match read given with
        | Some call -> Some call
        | None ->
            let at = SdkOption.featurePath name key
            raise (ProjectNameError("options_invalid", $"the {at} option is not a function {form}", null))

/// The time in milliseconds: the `now` option, or the system's clock.
let internal foptNow (name: string) (options: Props) : unit -> int64 =
    options
    |> foptFn name "now" "unit -> int64" (function
        | :? (unit -> int64) as now -> Some now
        | :? (unit -> int) as now -> Some(now >> int64)
        | :? (unit -> float) as now -> Some(now >> int64)
        | _ -> None)
    |> Option.defaultValue (fun () -> DateTimeOffset.UtcNow.ToUnixTimeMilliseconds())

/// A wait of so many milliseconds that stands in for a real one.
let internal foptSleep (name: string) (key: string) (options: Props) : (int -> unit) option =
    options
    |> foptFn name key "int -> unit" (function
        | :? (int -> unit) as sleep -> Some sleep
        | _ -> None)

/// What a feature hands a record to. F# gives a function whose parameter names no
/// type an obj. One that fails never changes the outcome of the call.
let internal foptSink (name: string) (key: string) (options: Props) : (Props -> unit) option =
    options
    |> foptFn name key "IDictionary<string, obj> -> unit" (function
        | :? (Props -> unit) as sink -> Some sink
        | :? (IDictionary<string, obj> -> unit) as sink -> Some(fun record -> sink record)
        | :? (obj -> unit) as sink -> Some(fun record -> sink record)
        | _ -> None)
    |> Option.map (fun sink record ->
        try
            sink record
        with _ ->
            ())

/// A maker of ids, by the kind of each.
let internal foptIdgen (name: string) (options: Props) : (string -> string) option =
    options
    |> foptFn name "idgen" "string -> string" (function
        | :? (string -> string) as idgen -> Some idgen
        | :? (obj -> string) as idgen -> Some(fun kind -> idgen kind)
        | _ -> None)

let internal foptKeygen (name: string) (options: Props) : (unit -> string) option =
    options
    |> foptFn name "keygen" "unit -> string" (function
        | :? (unit -> string) as keygen -> Some keygen
        | _ -> None)

// ---- waits and outcomes

/// Waits, and ends at once where the caller's signal is cancelled: whether it is.
/// A `sleep` that was given is asked once the signal was read, and then again.
let internal fwait (sleep: (int -> unit) option) (signal: CancellationToken) (ms: int) : bool =
    if not signal.IsCancellationRequested && 0 < ms then
        match sleep with
        | Some sleep -> sleep ms
        | None when signal.CanBeCanceled -> signal.WaitHandle.WaitOne ms |> ignore
        | None -> Thread.Sleep ms

    signal.IsCancellationRequested

let internal faborted (ctx: Context) : exn =
    ctx.MakeError("request_aborted", "request aborted")

/// What a request gave, a failure included, for a wrapper that acts on either.
let internal fattempt (send: unit -> obj) : Result<obj, exn> =
    try
        Ok(send ())
    with err ->
        Error err

/// The answer, or the failure again, with the stack that it came with.
let internal fsettle (outcome: Result<obj, exn>) : obj =
    match outcome with
    | Ok answer -> answer
    | Error err ->
        ExceptionDispatchInfo.Throw err
        null

/// Whether an operation ended well. An answer of status 400 and up reaches PreDone
/// before the pipeline raises.
let internal fsucceeded (ctx: Context) : bool =
    not (isNull ctx.Result) && ctx.Result.Ok && isNull ctx.Result.Err

/// The entity and the name of a call's operation, `_` for what it has not.
let internal fcalled (ctx: Context) : string * string =
    let named (name: string) = if String.IsNullOrEmpty name then "_" else name

    if isNull ctx.Op then
        "_", "_"
    else
        named ctx.Op.Entity, named ctx.Op.Name

/// The newest records of a feature, no more than its `max`.
[<Sealed>]
type internal Newest(most: int) =
    let records = Queue<Props>()

    member _.Add(record: Props) : unit =
        lock records (fun () ->
            records.Enqueue record

            while max 0 most < records.Count do
                records.Dequeue() |> ignore)

    member _.List: Props list = lock records (fun () -> List.ofSeq records)

// ---- headers

/// A header's value under any case of its name.
let internal fheaderGet (headers: obj) (name: string) : obj option =
    pairs (asProps headers)
    |> List.tryPick (fun (key, value) -> if lower name = lower key then Some value else None)

/// Sets a header that the request has under no case: what a caller wrote stands.
let internal fheaderSetDefault (headers: Props) (name: string) (value: string) : unit =
    if not (isNull headers) && (fheaderGet headers name).IsNone then
        headers[name] <- value

/// Writes headers that are each call's own, in place of a caller's. The cache leaves
/// their names out of its key.
let internal fheaderRenew (ctx: Context) (headers: (string * string) list) : unit =
    let names = List.map fst headers
    dropHeaders ctx.Spec.Headers names

    for name, value in headers do
        ctx.Spec.Headers[name] <- value

    ctx.Out["percall"] <- textsIn (held "percall" ctx.Out) @ names |> Seq.map box |> Items

/// A header that a feature names through its `headers` option.
let internal fheaderName (options: Props) (key: string) (alt: string) : string =
    foptStr (asProps (held "headers" options)) key alt

/// The status of an answer, where it has one.
let internal fresStatus (answer: obj) : int option =
    match prop "status" answer with
    | null -> None
    | status -> Some(toInt status) |> Option.filter (fun status -> -1 <> status)

/// A header of an answer, as its text: a program's own transport may give a number.
let internal fresHeader (answer: obj) (name: string) : string option =
    fheaderGet (prop "headers" answer) name
    |> Option.bind Option.ofObj
    |> Option.map (headerText name)

// ---- texts

let internal fparseInt (text: string) (alt: int) : int =
    match Int32.TryParse(text.Trim(), NumberStyles.AllowLeadingSign, CultureInfo.InvariantCulture) with
    | true, number -> number
    | _ -> alt

/// So many random bytes as hex digits, and never all zeros. They are the system's,
/// as Random.Shared repeats in processes restored from one snapshot.
let rec internal frandomHex (count: int) : string =
    let bytes = RandomNumberGenerator.GetBytes count
    if Array.forall ((=) 0uy) bytes then frandomHex count else lower (Convert.ToHexString bytes)

/// A record as a feature emits it: every sink, buffer and logger gets the masked
/// copy.
let internal fclean (ctx: Context) (record: Props) : Props =
    asProps (ctx.Utility.Clean ctx record) |> orElse (fun () -> record)

let internal fcleanStr (ctx: Context) (text: string) : string =
    textOr text (ctx.Utility.Clean ctx text)
