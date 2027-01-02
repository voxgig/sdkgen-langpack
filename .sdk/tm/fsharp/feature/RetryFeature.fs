// ProjectName SDK feature: retry - another attempt after a failure that may pass: a
// transport that raises, no answer at all, or one of the option's statuses. The wait
// grows with each, unless the server says how long it is to be.

namespace ProjectNameSdk.Feature

open System
open System.IO
open ProjectNameSdk
open ProjectNameSdk.Util

type RetryFeature() =
    inherit BaseFeature(Name = "retry")

    /// The SDK's own refusals: another attempt would be refused the same way.
    static let refused =
        set
            [ "binary_link_refused"
              "binary_redirect_refused"
              "binary_source_refused"
              "binary_source_spent"
              "fetch_getonly_block"
              "fetch_invalid"
              "fetch_mode_block"
              "fetch_test_block"
              "fetch_tls"
              "hmac_body"
              "hmac_credential"
              "hmac_secret"
              "request_aborted"
              "request_body_encode" ]

    static let transient = [ 408; 425; 429; 500; 502; 503; 504 ]

    let mutable options = Props()
    let mutable sleep: (int -> unit) option = None
    let mutable retries = Newest 0
    let mutable attempts = 0

    let isRetryable (outcome: Result<obj, exn>) : bool =
        match outcome with
        | Error(:? ProjectNameError as err) -> not (refused.Contains err.Code)
        | Error _
        | Ok null -> true
        | Ok answer ->
            // An empty list retries no status.
            let statuses =
                match held "statuses" options with
                | null -> transient
                | given -> itemsIn given |> List.map toInt

            fresStatus answer |> Option.exists (fun status -> List.contains status statuses)

    let backoff (outcome: Result<obj, exn>) (attempt: int) : int =
        let after =
            match outcome with
            | Ok answer -> fresHeader answer "retry-after"
            | Error _ -> None
            |> Option.bind (fun after -> retryAfterMs after (DateTimeOffset.UtcNow.ToUnixTimeMilliseconds()))

        let wait =
            match after with
            | Some ms -> float ms
            | None ->
                let least = foptNum options "minDelay" 50.0

                let jitter =
                    if foptBool options "jitter" true then
                        floor (Random.Shared.NextDouble() * least)
                    else
                        0.0

                least * Math.Pow(foptNum options "factor" 2.0, float attempt) + jitter

        let most = foptNum options "maxDelay" 2000.0
        int (min (float Int32.MaxValue) (if wait < most then wait else most))

    let track (ctx: Context) (attempt: int) (outcome: Result<obj, exn>) (wait: int) : unit =
        Threading.Interlocked.Increment &attempts |> ignore

        retries.Add(
            mapOf
                [ "attempt", attempt
                  match outcome with
                  | Ok answer ->
                      match fresStatus answer with
                      | Some status -> "status", status
                      | None -> ()
                  | Error err -> "error", fcleanStr ctx err.Message
                  "wait", wait ]
        )

    let rec send (inner: Context -> string -> Props -> obj) ctx url (fetchdef: Props) (attempt: int) : obj =
        let outcome = fattempt (fun () -> inner ctx url fetchdef)
        let signal = signalOf fetchdef

        let letGo () =
            match outcome with
            | Ok answer -> release answer
            | Error _ -> ()

        match outcome with
        // Whatever the transport raised for it.
        | Error _ when signal.IsCancellationRequested -> raise (faborted ctx)
        | _ when foptInt options "retries" 2 <= attempt || not (isRetryable outcome) -> fsettle outcome
        | _ when signal.IsCancellationRequested ->
            letGo ()
            raise (faborted ctx)
        // A stream is sent again only from its reopen, and only where the method may
        // be repeated: nothing holds it in memory so that it can be.
        | _ when held "body" fetchdef :? Stream && not (isIdempotent ctx fetchdef) -> fsettle outcome
        | _ when held "body" fetchdef :? Stream && not (held "reopen" fetchdef :? (unit -> Stream)) ->
            letGo ()

            let answer, err =
                match outcome with
                | Ok answer -> answer, null
                | Error err -> null, err

            raise (bodySpent ctx answer err "retried")
        | _ ->
            let wait = backoff outcome attempt
            track ctx (attempt + 1) outcome wait
            letGo ()

            if fwait sleep signal wait then
                raise (faborted ctx)

            let next =
                match held "body" fetchdef, resendBody fetchdef with
                | (:? Stream), Again body ->
                    let next = shallow fetchdef
                    next["body"] <- body
                    next
                | _ -> fetchdef

            send inner ctx url next (attempt + 1)

    /// How many attempts were made again.
    member _.Attempts = attempts

    /// The newest of them: each `attempt`, its `wait`, and the `status` or the
    /// `error` that it followed.
    member _.Retries = retries.List

    override this.Init(ctx, given) =
        options <- given
        sleep <- foptSleep this.Name "sleep" given
        retries <- Newest(foptInt given "max" 1000)

        let inner = ctx.Utility.Fetcher
        ctx.Utility.Fetcher <- fun ctx url fetchdef -> send inner ctx url fetchdef 0
