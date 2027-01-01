// ProjectName SDK - what the features share: the readers of their options, a clock
// and a sleep that a test can give, and the headers of a request and of an answer.

[<AutoOpen>]
module ProjectNameSdk.Feature.FeatureOptions

open System
open System.Collections
open System.Collections.Generic
open System.Globalization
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

let internal foptStr (options: Props) (key: string) (alt: string) : string =
    match held key options with
    | Filled text -> text
    | _ -> alt

let internal foptStrList (options: Props) (key: string) : string list = textsIn (held key options)

// ---- time

/// A sleep of so many milliseconds: the `sleep` option, a function of an int.
let internal foptSleep (options: Props) : int -> unit =
    match held "sleep" options with
    | :? (int -> unit) as sleep -> sleep
    | _ ->
        fun ms ->
            if 0 < ms then
                Thread.Sleep ms

/// Sleeps, and ends at once where the caller's signal is cancelled: whether it is.
/// A `sleep` that was given is asked once the signal was read, and then again.
let internal fwait (options: Props) (fetchdef: Props) (ms: int) : bool =
    let signal = signalOf fetchdef

    if not signal.IsCancellationRequested && 0 < ms then
        match held "sleep" options with
        | :? (int -> unit) as sleep -> sleep ms
        | _ when signal.CanBeCanceled -> signal.WaitHandle.WaitOne ms |> ignore
        | _ -> Thread.Sleep ms

    signal.IsCancellationRequested

/// The time in milliseconds: the `now` option, a function of unit.
let internal foptNow (options: Props) : unit -> int64 =
    match held "now" options with
    | :? (unit -> int64) as now -> now
    | :? (unit -> int) as now -> now >> int64
    | :? (unit -> float) as now -> now >> int64
    | _ -> fun () -> DateTimeOffset.UtcNow.ToUnixTimeMilliseconds()

// ---- headers

/// A header's value under any case of its name.
let internal fheaderGet (headers: obj) (name: string) : obj option =
    pairs (asProps headers)
    |> List.tryPick (fun (key, value) -> if lower name = lower key then Some value else None)

/// Sets a header that the request has under no case: what a caller wrote stands.
let internal fheaderSetDefault (headers: Props) (name: string) (value: string) : unit =
    if not (isNull headers) && (fheaderGet headers name).IsNone then
        headers[name] <- value

/// Names the headers that a feature wrote anew for this call, which the cache
/// leaves out of its key.
let internal fpercall (ctx: Context) (names: string list) : unit =
    ctx.Out["percall"] <- textsIn (held "percall" ctx.Out) @ names |> Seq.map box |> Items

/// The status of an answer, where it has one.
let internal fresStatus (answer: obj) : int option =
    match prop "status" answer with
    | null -> None
    | status -> Some(toInt status) |> Option.filter (fun status -> -1 <> status)

/// A header of an answer, where it is a text.
let internal fresHeader (answer: obj) (name: string) : string option =
    fheaderGet (prop "headers" answer) name |> Option.bind (textOr null >> Option.ofObj)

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
