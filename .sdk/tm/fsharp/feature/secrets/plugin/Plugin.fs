/// The library's functions, by the names every port gives them.
module Voxgig.Plugin.Plugin

open System.Collections.Generic

let makehost (options: HostOptions) : Host = Host options
let makecatalog (definitions: Definition list) : Catalog = Catalog definitions

let parseref (ref: string) : Ref = Refs.parseref ref
let formatref (name: string) (tag: string) : string = Refs.formatref name tag
let checkname (name: string) : bool = Refs.checkname name
let checktag (tag: string) : bool = Refs.checktag tag

/// One spelling for each ref: `retry$` is `retry`.
let canonref (ref: string) : string = Refs.canonref ref

/// As `canonref`, and none for what is not a ref.
let tryref (ref: string) : string option = Refs.tryref ref

/// A document's instances, as `{instance, order, default}`. Options are not
/// merged: each instance lists the layers the document states.
let normalizeconfig (input: NormalizeInput) : Dictionary<string, obj> = Config.normalizeconfig input

/// The options of one instance: a map, unless a layer is none.
let resolveoptions (input: ResolveInput) : obj = Config.resolveoptions input

let checkshape (shape: obj) : unit = Config.checkshape shape

/// The refs by constraint, then by band, then by position.
let resolveorder (bindings: Binding list) (pin: Map<string, Place>) : string list = Order.resolveorder bindings pin

let resolvecandidates (name: string) (sources: Source list) : string list = Resolve.resolvecandidates name sources
let resolvefrom (from: string) : string list = Resolve.resolvefrom from

let applyenv (input: EnvInput) : EnvResult = Env.applyenv input

/// A ref as the name of an environment variable spells it.
let encoderef (ref: string) : string = Env.encoderef ref

/// `1.2` is every version from it below 2, and `~1.2` every one below 1.3.
let parserange (range: string) : Range = Version.parserange range

let parseversion (version: string) : int64 * int64 * int64 = Version.parseversion version
let satisfies (version: string) (range: string) : bool = Version.satisfies version range

/// The candidates that satisfy a requirement, the best first.
let resolvecapability (req: obj) (candidates: Candidate list) : Candidate list =
    Capability.resolvecapability req candidates

let matches (req: obj) (provided: obj) : bool = Capability.matches req provided
let resolvegraph (nodes: Node list) : Resolution = Graph.resolvegraph nodes

let emit (bindings: Bound list) (mode: Mode) (arg: obj) : obj = Point.emit bindings mode arg
let compose (bindings: Bound list) (start: Next) : Next = Point.compose bindings start
let provider (bindings: Bound list) (spec: PointSpec) : Picked = Point.provider bindings spec

let resolveexport (spec: string) (exported: Exported list) : obj = Export.resolveexport spec exported
