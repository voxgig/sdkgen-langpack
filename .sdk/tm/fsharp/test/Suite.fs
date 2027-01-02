// ProjectName SDK test: the runner, which needs no package. A check that fails
// raises.

[<AutoOpen>]
module ProjectNameSdk.Test.Suite

open System
open System.Collections
open System.Globalization
open System.Reflection
open System.Runtime.CompilerServices
open System.Threading
open Voxgig.Struct
open ProjectNameSdk

/// Raised by a test that this SDK cannot run.
exception Skipped of reason: string

[<NoEquality; NoComparison>]
type Test = { Name: string; Body: unit -> unit }

/// The tests of one file. Any public value of this type is run.
[<NoEquality; NoComparison>]
type Suite = { Title: string; Tests: Test list }

let suite (title: string) (tests: Test list) : Suite = { Title = title; Tests = tests }

let test (name: string) (body: unit -> unit) : Test = { Name = name; Body = body }

let skip (reason: string) : 'a = raise (Skipped reason)

let private whole (value: obj) : int64 option =
    match value with
    | :? int as n -> Some(int64 n)
    | :? int64 as n -> Some n
    | _ -> None

let private number (value: obj) : double option =
    match value with
    | :? int
    | :? int64
    | :? double
    | :? single
    | :? decimal
    | :? int16
    | :? uint64
    | :? byte -> Some(Convert.ToDouble(value, CultureInfo.InvariantCulture))
    | _ -> None

/// Whether two values hold the same: numbers by value, lists of any type and tuples
/// by their items, and absent as null.
let rec alike (want: obj) (got: obj) : bool =
    let absent (value: obj) = isNull value || same value StructUtils.NONE

    match want, got with
    | _ when absent want || absent got -> absent want && absent got
    | (:? string), _
    | _, (:? string) -> want.Equals got
    | (:? IDictionary as want), (:? IDictionary as got) ->
        want.Count = got.Count
        && entriesOf want |> List.forall (fun (name, value) -> got.Contains name && alike value got[name])
    | (:? IEnumerable as want), (:? IEnumerable as got) ->
        let want, got = List.ofSeq (Seq.cast<obj> want), List.ofSeq (Seq.cast<obj> got)
        want.Length = got.Length && List.forall2 alike want got
    | (:? ITuple as want), (:? ITuple as got) ->
        want.Length = got.Length
        && List.forall (fun at -> alike want[at] got[at]) [ 0 .. want.Length - 1 ]
    | _ ->
        match whole want, whole got with
        | Some one, Some other -> one = other
        | _ ->
            match number want, number got with
            | Some one, Some other -> one = other
            | _ -> want.Equals got

/// A value as a failure names it.
let show (value: obj) : string =
    match value with
    | null -> "null"
    | :? string as text -> "\"" + text + "\""
    | :? Props
    | :? Items -> StructUtils.jsonify (value, 0)
    | _ -> $"%A{value}"

let equal (want: obj) (got: obj) : unit =
    if not (alike want got) then
        failwith $"expected {show want}, got {show got}"

/// Raises with this text where a check does not hold.
let check (text: string) (holds: bool) : unit =
    if not holds then
        failwith text

let contains (part: string) (text: string) : unit =
    check $"expected {show part} in {show text}" (not (isNull text) && text.Contains part)

let lacks (part: string) (text: string) : unit =
    check $"expected no {show part} in {show text}" (isNull text || not (text.Contains part))

/// The error that a call raises.
let raised (call: unit -> 'a) : exn =
    let outcome =
        try
            Ok(call ())
        with err ->
            Error err

    match outcome with
    | Error err -> err
    | Ok got -> failwith $"expected an error, got {show (box got)}"

/// The SDK's error that a call raises, with this code.
let refused (code: string) (call: unit -> 'a) : ProjectNameError =
    match raised call with
    | :? ProjectNameError as err when code = err.Code -> err
    | err -> failwith $"expected a ProjectNameError with the code {code}, got {err}"

type private Outcome =
    | Passed
    | Failed of string
    | Left of string

let private limit = TimeSpan.FromMinutes 3.0

let private outcome (name: string) (body: unit -> unit) : Outcome =
    // A test that never ends would name nothing.
    let late _ =
        printfn $"FAIL {name}: it did not end in {limit.TotalSeconds} s"
        exit 1

    use _watch = new Timer(TimerCallback late, null, limit, Timeout.InfiniteTimeSpan)

    try
        body ()
        Passed
    with
    | Skipped reason -> Left reason
    | err -> Failed(string err)

/// Every suite, in the order that the project lists its files.
let private suites () : Suite list =
    [ for kind in Assembly.GetExecutingAssembly().GetTypes() do
          for held in kind.GetProperties(BindingFlags.Static ||| BindingFlags.Public) do
              if typeof<Suite> = held.PropertyType then
                  held.GetValue null :?> Suite ]

/// Runs each test whose name holds one of these texts, or every test where there
/// is none, and gives the program's exit code.
let run (parts: string[]) : int =
    let chosen =
        [ for held in suites () do
              for test in held.Tests do
                  let name = held.Title + ": " + test.Name

                  if Array.isEmpty parts || parts |> Array.exists name.Contains then
                      name, test.Body ]

    let outcomes =
        [ for name, body in chosen do
              let outcome = outcome name body

              match outcome with
              | Passed when Array.isEmpty parts -> ()
              | Passed -> printfn $"ok   {name}"
              | Failed text -> printfn $"FAIL {name}\n{text}"
              | Left reason -> printfn $"skip: {name} ({reason})"

              outcome ]

    let count (kind: Outcome -> int) = outcomes |> List.sumBy kind

    let passed =
        count (function
            | Passed -> 1
            | _ -> 0)

    let failed =
        count (function
            | Failed _ -> 1
            | _ -> 0)

    printfn $"PASS {passed} FAIL {failed} SKIP {outcomes.Length - passed - failed}"
    if 0 < passed && 0 = failed then 0 else 1
