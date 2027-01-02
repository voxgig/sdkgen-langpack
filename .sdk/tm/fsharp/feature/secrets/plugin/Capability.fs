namespace Voxgig.Plugin

open System
open System.Globalization
open System.Runtime.CompilerServices

/// An instance, and one thing it provides: a map of a `name` and, where
/// stated, a `version`, a `priority` and `attrs`.
type Candidate =
    { Ref: string; Pos: int; Provides: obj }

module internal Capability =

    /// A map is matched in part, a list whole.
    let rec matchvalue (want: obj) (got: obj) : bool =
        RuntimeHelpers.EnsureSufficientExecutionStack()

        match want, got with
        | JMap want, JMap got ->
            want
            |> Seq.forall (fun entry ->
                match got.TryGetValue entry.Key with
                | true, item -> matchvalue entry.Value item
                | _ -> false)
        | JList want, JList got -> want.Count = got.Count && Seq.forall2 matchvalue want got
        | _ -> same want got

    /// One key of a requirement's `match`, against a provider's `attrs`.
    let matchattr (want: obj) (attrs: obj) (key: string) : bool =
        match lookup attrs key with
        | ValueSome item -> matchvalue (prop want key) item
        | ValueNone -> false

    let inrange (range: obj) (provided: obj) : bool =
        match lookup provided "version" with
        | ValueSome version -> Version.satisfies version range
        | ValueNone -> false

    let matches (req: obj) (provided: obj) : bool =
        let want = prop req "match"

        same (prop req "name") (prop provided "name")
        && (match lookup req "range" with
            | ValueSome range -> inrange range provided
            | ValueNone -> true)
        && keysof want |> List.forall (matchattr want (prop provided "attrs"))

    // Lenient: an invalid version raises only where a range asks for it.
    let private versionrank (version: obj) : double * double * double =
        let parts = (show version).Split '.'

        let part (index: int) : double =
            match Double.TryParse(Array.tryItem index parts |> Option.toObj, NumberStyles.Float, CultureInfo.InvariantCulture) with
            | true, number when not (Double.IsNaN number) -> -number
            | _ -> 0.0

        part 0, part 1, part 2

    /// The highest version first and none last, then the lowest priority.
    let private rank (candidate: Candidate) =
        let version = prop candidate.Provides "version"

        let priority =
            match prop candidate.Provides "priority" with
            | JNum number when not (Double.IsNaN number) -> number
            | _ -> 0.0

        isNull version, versionrank version, priority, candidate.Pos

    let resolvecapability (req: obj) (candidates: Candidate list) : Candidate list =
        candidates
        |> List.filter (fun candidate -> matches req candidate.Provides)
        |> List.sortBy rank
