// ProjectName SDK feature: binary, plugin resume - a download into a partial file that
// outlives a broken body. The rest is asked for again from the offset that is verified,
// with If-Range, so a file never joins one version to another.

namespace ProjectNameSdk.Feature

open System.Text.RegularExpressions
open Voxgig.Struct
open ProjectNameSdk
open ProjectNameSdk.Util

[<RequireQualifiedAccess>]
module private ResumeToken =
    let private strongForm = Regex("^\"[^\"]*\"\\z", RegexOptions.CultureInvariant)
    let private digestForm = Regex(@"^[A-Za-z0-9+/]{43}=\z", RegexOptions.CultureInvariant)

    /// Only a strong validator names one version of a file.
    let isStrong (etag: string) : bool = strongForm.IsMatch(etag.Trim())

    let invalid (ctx: Context) (why: string) : ProjectNameError =
        ctx.MakeError("binary_resume_invalid", $"The resume token does not fit this download: {why}.")

    /// A match as text, whatever the order of its names.
    let private textIn (matching: obj) : string =
        let rec sorted (value: obj) : obj =
            match value with
            | :? Props -> mapOf [ for name, part in StructUtils.items value -> name, sorted part ]
            | :? Items as parts -> listOf [ for part in parts -> sorted part ]
            | _ -> value

        jsonText (sorted (matching |> orElse (fun () -> box (Props()))))

    /// A token that the caller kept, checked against the call that would use it. The one
    /// that an error carries is a cleaned copy, its match too.
    let check (call: BinaryCall) (given: obj) : Props =
        let ctx = call.Ctx
        let token = asProps (formed given)
        let refuse (why: string) : 'a = raise (invalid ctx why)
        let isHeld (name: string) (text: string) = isText text (held name token)

        if not (isHeld "binary$" "resume") then
            refuse "it is not a resume token"

        if not (isHeld "entity" (call.Entity.GetName()) && isHeld "slot" call.Slot) then
            refuse "it is for another entity or slot"

        let matching = call.Entity.Match()

        if
            [ matching; ctx.Utility.Clean ctx matching ]
            |> List.forall (fun matching -> textIn matching <> textIn (held "match" token))
        then
            refuse "it is for another record"

        if not (isStrong (textOr "" (held "etag" token))) then
            refuse "it holds no strong validator"

        let offset, size = wholeOr (held "offset" token) -1L, wholeOr (held "size" token) -1L

        if offset < 1L || size <= offset then
            refuse "its offset is not within its size"

        if not (digestForm.IsMatch(textOr "" (held "sha256" token))) then
            refuse "it does not bind its partial file's content"

        mapOf
            [ "offset", offset
              "size", size
              for name in [ "part"; "etag"; "sha256" ] do
                  name, textOf (held name token) ]

    /// The size of the file that a partial answer goes on with to its end: under the same
    /// strong validator, from this offset. None where it does not.
    let continues (answer: FileAnswer) (offset: int64) (total: int64 option) (etag: string) : int64 option =
        match contentRange (answer.Header "content-range") with
        | Some range when 206 = answer.Status && isStrong etag && etag = answer.Etag && offset = range.First ->
            let size = total |> Option.orElse range.Total |> Option.defaultValue (range.Last + 1L)

            if (total.IsNone || range.Total = total) && range.Last = size - 1L then
                Some size
            else
                None
        | _ -> None

/// One download. It runs in the receive step, so its operation is still one.
type private Download
    (env: ResumeEnv, ctx: Context, first: FileAnswer, transfer: Props, expect: Expect, out: IPartSink) =

    /// Failures that another attempt cannot mend.
    static let final =
        [ "binary_truncated"
          "binary_too_large"
          "binary_digest_mismatch"
          "binary_type_unexpected"
          "binary_changed"
          "binary_range_ignored"
          "binary_resume_invalid"
          "binary_path_refused"
          "binary_exists"
          "request_aborted"
          "request_status" ]

    let token = asProps (held "resumeFrom" transfer)

    // A range that the caller asked for is one answer, never resumed.
    let attempts =
        if isNull token && not (isNull (held "range" transfer)) then
            1L
        else
            wholeFrom 1L (held "attempts" env.Options) 5L

    let mayRestart = not (isFalse (held "restart" env.Options))

    let hashed (digest: StatedDigest option) : (IHasher * StatedDigest) option =
        Option.map2 (fun hasher (digest: StatedDigest) -> hasher digest.Algorithm, digest) env.Hasher digest

    let mutable answer = first
    let mutable expect = expect
    let mutable etag = first.Etag
    let mutable total = expect.Length
    let mutable offset = 0L
    let mutable attempt = 1L

    // Of the whole file, and of a continuation's own part.
    let mutable whole = hashed expect.Digest
    let mutable part: (IHasher * StatedDigest) option = None

    let truncated (why: string) : exn = ctx.MakeError("binary_truncated", why)

    /// Lets the answer go, and keeps the partial where the caller asked for that, it holds
    /// what a token can bind, and the file has more.
    let fail (failure: exn) : 'a =
        let err = bodyFailure ctx failure offset total
        answer.Release()

        match total with
        | Some total when
            isTrue (held "keepPartial" transfer)
            && 0L < offset
            && offset < total
            && offset = out.Size
            && ResumeToken.isStrong etag
            && "binary_digest_mismatch" <> err.Code
            ->
            out.Keep()

            let token =
                mapOf
                    [ "binary$", "resume"
                      "entity", ctx.Entity.GetName()
                      "match", ctx.Entity.Match()
                      "slot", held "slot" transfer
                      "part", out.Part
                      "offset", offset
                      "size", total
                      "etag", etag
                      "sha256", out.Sha256() ]

            env.KeepToken token
            err.Resume <- asProps (copied token)
        | _ ->
            out.Abort()
            env.DropToken out.Part

        raise err

    let orFail (work: unit -> 'T) : 'T =
        try
            work ()
        with err ->
            fail err

    /// Lets the answer go, and leaves the partial as it was.
    let leave (err: exn) : 'a =
        answer.Release()
        out.Keep()
        raise err

    /// A continuation's own digest, which covers its part alone.
    let partOf () : (IHasher * StatedDigest) option =
        match (if "" = contentCoding answer.Response.Headers then env.Hasher else None) with
        | None -> None
        | Some _ ->
            match offeredDigest (answer.Header "content-digest") with
            | Malformed algorithm -> fail (malformedDigest ctx algorithm)
            | Offered digest -> hashed (Some digest)
            | NoDigest -> None

    /// A whole answer takes the place of what the partial held.
    let replace (expected: Expect) : unit =
        out.Truncate()
        expect <- expected
        etag <- answer.Etag
        total <- expected.Length
        offset <- 0L
        whole <- hashed expected.Digest
        part <- None
        transfer["restarted"] <- true

    /// A token's partial takes only its own continuation, or a whole file where a restart
    /// is allowed.
    let goOn (token: Props) : unit =
        let start, size = toLong (held "offset" token), toLong (held "size" token)
        let kept = textOr "" (held "etag" token)

        if (ResumeToken.continues answer start (Some size) kept).IsSome then
            offset <- start
            total <- Some size

            whole <-
                match (if expect.IsCoded then NoDigest else offeredDigest (answer.Header "repr-digest")) with
                | Malformed algorithm -> fail (malformedDigest ctx algorithm)
                | Offered digest -> hashed (Some digest)
                | NoDigest -> None

            // Only a digest of the whole file can stand for it.
            if whole.IsNone && isTrue (held "requireDigest" env.Options) then
                leave (
                    ctx.MakeError(
                        "binary_digest_required",
                        "The server offered no digest of the whole file with the rest of it, and this SDK "
                        + $"""requires one (option {SdkOption.featurePath "binary" "requireDigest"})."""
                    )
                )

            part <- partOf ()
            transfer["restarted"] <- false
        elif 206 = answer.Status then
            leave (ResumeToken.invalid ctx "the server answered a range other than the rest of the file")
        elif mayRestart then
            orFail (fun () -> replace expect)
        elif etag <> kept then
            leave (ctx.MakeError("binary_changed", "The file changed since the partial was kept."))
        else
            leave (ResumeToken.invalid ctx "the server answered the whole file where the rest was asked for")

    /// Appends the answer's body to the partial: how it broke, and whether it only ended
    /// short, and none where it is whole.
    let drain () : struct (exn * bool) option =
        try
            for chunk in answer.Chunks do
                let reach = offset + chunk.LongLength

                match total, expect.Cap with
                | Some total, _ when total < reach ->
                    raise (truncated $"The server sent more than the {total} bytes it declared.")
                | _, Some cap when cap < reach ->
                    raise (
                        ctx.MakeError(
                            "binary_too_large",
                            $"response: body is longer than {expect.CapName} ({cap} bytes)"
                        )
                    )
                | _ -> ()

                for hash, _ in Option.toList whole @ Option.toList part do
                    hash.Update chunk

                out.Write chunk
                offset <- reach
                transfer["count"] <- offset
                tick transfer false

            match total with
            | Some total when offset <> total ->
                Some(struct (truncated $"The server sent {offset} of the {total} bytes it declared.", true))
            | _ -> None
        with err ->
            Some(struct (err, false))

    let isMendable (err: exn) : bool =
        not ctx.Ctrl.Cancelled
        && (match err with
            | :? ProjectNameError as err -> not (List.contains err.Code final)
            | _ -> true)

    let ask () : Result<FileAnswer, exn> =
        try
            let fetchdef = ctx.Utility.MakeFetchDef ctx
            let last = total |> Option.map (fun total -> string (total - 1L)) |> Option.defaultValue ""

            fetchdef["headers"] <-
                mapOf
                    [ for name, value in entriesOf (asProps (held "headers" fetchdef)) do
                          if "range" <> lower name && "if-range" <> lower name then
                              name, value
                      "range", $"bytes={offset}-{last}"
                      "if-range", etag ]

            match fetched ctx (textOr "" (held "url" fetchdef)) fetchdef with
            | :? Props as answer -> Ok(FileAnswer(ctx, Response answer))
            | _ -> Error(ctx.MakeError("request_no_response", "response: undefined"))
        with err ->
            Error err

    /// Takes the answer to a resume, which gives the rest of the file or a whole one.
    let take (next: FileAnswer) : unit =
        answer <- next

        match next.Status with
        | 206 ->
            match ResumeToken.continues next offset total etag with
            | None -> fail (truncated "The server answered a resume with a range other than the rest of the file.")
            | Some size ->
                total <- Some size
                let isPlain = not (isFalse (held "identity" env.Options))
                orFail (fun () -> answeredFile ctx next.Response.Headers isPlain) |> ignore
                part <- partOf ()
                transfer["restarted"] <- false
        | 200 when not mayRestart && etag <> next.Etag ->
            fail (
                ctx.MakeError(
                    "binary_changed",
                    "The file changed during the download, and this SDK does not restart one (option "
                    + "restart: false)."
                )
            )
        | 200 ->
            let asked = held "range" transfer
            transfer["range"] <- null

            let expected =
                try
                    orFail (fun () -> env.Expect next)
                finally
                    transfer["range"] <- asked

            try
                replace expected
            with _ ->
                next.Release()
                out.Abort()
                env.DropToken out.Part
                reraise ()
        | status ->
            let size = total |> Option.map (fun total -> $" of {total}") |> Option.defaultValue ""
            let broke = $"The download broke at {offset}{size} bytes"
            fail (truncated $"{broke}, and a resume was answered with status {status}.")

    let rec again () : unit =
        attempt <- attempt + 1L
        transfer["attempt"] <- attempt

        match ask () with
        | Ok next -> take next
        | Error err when attempts <= attempt || not (isMendable err) -> fail err
        | Error _ -> again ()

    let hold () : unit =
        transfer["total"] <- total |> Option.map box |> Option.toObj
        transfer["count"] <- offset

    let mismatched (what: string) (digest: StatedDigest) : 'a =
        fail (ctx.MakeError("binary_digest_mismatch", $"{what} does not match its {digest.Algorithm} digest."))

    member _.Run() : unit =
        if not (isNull token) then
            goOn token

        // A digest of the whole file begins with what the partial holds already.
        match whole with
        | Some(hash, _) when 0L < offset ->
            answer.Guard(fun () ->
                for chunk in out.Read() do
                    hash.Update chunk)
        | _ -> ()

        transfer["attempt"] <- attempt
        hold ()
        let mutable broken = drain ()

        while broken.IsSome do
            let struct (err, isShort) = broken.Value

            if
                not (isMendable err || (isShort && not ctx.Ctrl.Cancelled))
                || 0L = offset
                || not (ResumeToken.isStrong etag)
                || attempts <= attempt
            then
                fail err

            again ()
            hold ()
            broken <- drain ()

        match part with
        | Some(hash, digest) when hash.Digest() <> digest.Value -> mismatched "The rest of the file" digest
        | _ -> ()

        match whole with
        | Some(hash, digest) when hash.Digest() <> digest.Value -> mismatched "The file" digest
        | Some(_, digest) ->
            (asProps (held "info" transfer))["digest"] <-
                mapOf [ "algorithm", digest.Algorithm; "verified", true ]
        | None -> ()

        try
            out.Commit()
        with _ ->
            out.Abort()
            reraise ()

        env.DropToken out.Part

[<RequireQualifiedAccess>]
module internal BinaryResume =
    let plugin =
        Resumes
            { Check = ResumeToken.check
              Receive =
                fun env ctx answer transfer expect out ->
                    Download(env, ctx, answer, transfer, expect, out).Run() }
