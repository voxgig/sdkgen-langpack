// ProjectName SDK - per-call control block.

namespace ProjectNameSdk

open System.Text.Json.Serialization
open System.Threading

[<AllowNullLiteral; JsonConverter(typeof<RawJson<Control>>)>]
type Control() =
    member val Throw: bool option = None with get, set
    member val Err: exn = null with get, set
    member val Explain: Props = null with get, set
    member val Actor = "" with get, set
    member val Paging: Props = null with get, set

    /// Set by an entity's binary handle: the slot, the direction its bytes
    /// move, and the bytes a read leaves.
    member val Transfer: Props = null with get, set

    /// Called as a binary transfer moves, at most every 100 ms and once at the end.
    member val Progress: (Props -> unit) option = None with get, set

    /// Cancels the request: the transport, every wait and a binary transfer's
    /// body in flight end with it.
    member val Signal: CancellationToken option = None with get, set

    /// The signal, or one that no one cancels.
    member internal this.Token = defaultArg this.Signal CancellationToken.None

    member this.Cancelled = this.Token.IsCancellationRequested

    /// One of the point's declared response types, sent as Accept.
    member val Accept: string = null with get, set

    /// Headers for this call alone, over the client's headers option.
    member val Headers: Props = null with get, set

    /// Field for field: what a field holds is shared.
    member internal this.Copy() : Control = this.MemberwiseClone() :?> Control
