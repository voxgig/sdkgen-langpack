// ProjectName SDK - HTTP request specification.

namespace ProjectNameSdk

open System.Text.Json.Serialization

[<AllowNullLiteral; JsonConverter(typeof<RawJson<Spec>>)>]
type Spec(specmap: Props) =
    let text (name: string) (alt: string) = textOr alt (held name specmap)
    let map (name: string) = asProps (held name specmap) |> orElse Props

    member val Parts: Items = asItems (held "parts" specmap) with get, set
    member val Headers = map "headers" with get, set
    member val Alias = map "alias" with get, set
    member val Base = text "base" "" with get, set
    member val Prefix = text "prefix" "" with get, set
    member val Suffix = text "suffix" "" with get, set
    member val Params = map "params" with get, set
    member val Query = map "query" with get, set
    member val Step = text "step" "" with get, set
    member val Method = text "method" "GET" with get, set
    member val Body: obj = held "body" specmap with get, set
    member val Url = text "url" "" with get, set
    member val Path = text "path" "" with get, set

    /// The query parameters that prepareAuth placed: the credential, which the
    /// request sends and the entity's match leaves out.
    member val AuthQuery: string list = [] with get, set

    /// Whether the path is a followed link's, not the route's.
    member val Followed = false with get, set

    /// Field for field: what a field holds is shared.
    member internal this.Copy() : Spec = this.MemberwiseClone() :?> Spec
