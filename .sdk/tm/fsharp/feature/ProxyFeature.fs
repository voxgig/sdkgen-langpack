// ProjectName SDK feature: proxy - sends requests through an HTTP proxy, from the
// options or, with `fromEnv`, from HTTPS_PROXY, HTTP_PROXY and NO_PROXY. It names the
// proxy in the fetch definition, which the SDK's transport follows and a program's
// own can.

namespace ProjectNameSdk.Feature

open System
open System.Text.RegularExpressions
open System.Threading
open ProjectNameSdk
open ProjectNameSdk.Util

type ProxyFeature() =
    inherit BaseFeature(Name = "proxy")

    static let hostForm =
        Regex(@"^[a-z]+://([^/:]+)", RegexOptions.IgnoreCase ||| RegexOptions.CultureInvariant)

    let mutable target = ""
    let mutable passed: string list = []
    let mutable routed = 0
    let mutable shown = ""

    let firstEnv (names: string list) : string =
        names
        |> List.map Environment.GetEnvironmentVariable
        |> List.tryFind (String.IsNullOrEmpty >> not)
        |> Option.defaultValue ""

    /// The credentials of a proxy's URL stand under no name that is a secret's.
    let register (ctx: Context) : unit =
        match absolute target with
        | Some url when "" <> url.UserInfo ->
            for part in url.UserInfo.Split(':', 2) do
                if "" <> part then
                    ctx.Utility.CleanAdd ctx part
                    ctx.Utility.CleanAdd ctx (Uri.UnescapeDataString part)
        | _ -> ()

    let passes (url: string) : bool =
        let host =
            match hostForm.Match url with
            | found when found.Success -> found.Groups[1].Value
            | _ -> url

        passed
        |> List.exists (fun name ->
            "*" = name
            || host = name
            || host.EndsWith("." + (if name.StartsWith '.' then name.Substring 1 else name), StringComparison.Ordinal))

    /// How many requests went to the proxy, and its URL without its credentials.
    member _.Routed = routed
    member _.Url = shown

    override this.Init(ctx, given) =
        let fromEnv = foptBool given "fromEnv" false

        target <-
            match foptStr given "url" "" with
            | "" when fromEnv -> firstEnv [ "HTTPS_PROXY"; "https_proxy"; "HTTP_PROXY"; "http_proxy" ]
            | url -> url

        passed <-
            match foptStrList given "noProxy" |> Option.defaultValue [] with
            | [] when fromEnv -> (firstEnv [ "NO_PROXY"; "no_proxy" ]).Split ',' |> List.ofArray
            | names -> names
            |> List.map _.Trim()
            |> List.filter ((<>) "")

        register ctx
        shown <- fcleanStr ctx target

        let inner = ctx.Utility.Fetcher

        ctx.Utility.Fetcher <-
            fun ctx url fetchdef ->
                if "" = target || passes url then
                    inner ctx url fetchdef
                else
                    let own = shallow fetchdef
                    own["proxy"] <- target
                    Interlocked.Increment &routed |> ignore
                    inner ctx url own
