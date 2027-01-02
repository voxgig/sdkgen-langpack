// ProjectName SDK feature: debug - a record of each of the newest operations: its
// request, its status, how long it took and why it failed. With `trace` it holds what
// was asked and what was sent as well.

namespace ProjectNameSdk.Feature

open System
open ProjectNameSdk
open ProjectNameSdk.Util

type DebugFeature() =
    inherit BaseFeature(Name = "debug")

    let mutable now: unit -> int64 = fun () -> 0L
    let mutable traces = false
    let mutable hidden: string list = []
    let mutable onEntry: (Props -> unit) option = None
    let mutable entries = Newest 0

    let entryOf (ctx: Context) : Props = asProps (held "debug_entry" ctx.Out)

    let opened (ctx: Context) : Props =
        match entryOf ctx with
        | null ->
            let entity, op = fcalled ctx

            let entry =
                mapOf
                    [ "op", $"{entity}.{op}"
                      "correlationId", ctx.Id
                      "start", now ()
                      if traces then
                          "trace", Props() ]

            ctx.Out["debug_entry"] <- entry
            entry
        | entry -> entry

    /// The names that `redact` adds to those that are always masked.
    let redacted (ctx: Context) (headers: obj) : Props =
        fclean
            ctx
            (mapOf
                [ for name, value in pairs (asProps headers) ->
                      name, (if List.contains (lower name) hidden then box "[redacted]" else value) ])

    /// Names, never values: bounded whatever the call carries.
    let summary (ctx: Context) : Props =
        let names (map: Props) : Items =
            pairs map |> List.map fst |> List.sort |> Seq.map box |> Items

        mapOf
            [ if not (isNull ctx.Op) then
                  "op", ctx.Op.Name
                  "entity", ctx.Op.Entity
              for name, map in
                  [ "match", ctx.Match
                    "data", ctx.Data
                    "reqmatch", ctx.Reqmatch
                    "reqdata", ctx.Reqdata ] do
                  name, names map ]

    /// Once for each operation: one that fails after PreDone finds no entry here.
    let finish (ctx: Context) (isOk: bool) : unit =
        match entryOf ctx with
        | null -> ()
        | entry ->
            ctx.Out.Remove "debug_entry" |> ignore
            entry["ok"] <- isOk && (isNull ctx.Result || ctx.Result.Ok)
            entry["durationMs"] <- max 0L (now () - toLong entry["start"])

            if isNull (held "status" entry) && not (isNull ctx.Result) then
                entry["status"] <- ctx.Result.Status

            // The URL and the error's message can hold a credential as well.
            let record = fclean ctx entry
            entries.Add record
            onEntry |> Option.iter (fun onEntry -> onEntry record)

    /// The newest operations.
    member _.Entries = entries.List

    override this.Init(_, given) =
        now <- foptNow this.Name given
        traces <- foptBool given "trace" false
        hidden <- foptStrList given "redact" |> Option.defaultValue [] |> List.map lower
        onEntry <- foptSink this.Name "onEntry" given
        entries <- Newest(foptInt given "max" 100)

    // A trace opens the entry with the call, so one that stops before its request
    // has an entry too.
    override _.PrePoint(ctx) =
        if traces then
            let trace = asProps (held "trace" (opened ctx))
            trace["context"] <- summary ctx

    override _.PreRequest(ctx) =
        let entry = opened ctx

        if not (isNull ctx.Spec) then
            let spec = ctx.Spec
            let headers = redacted ctx spec.Headers
            entry["method"] <- spec.Method
            entry["url"] <- (if String.IsNullOrEmpty spec.Url then spec.Path else spec.Url)
            entry["headers"] <- headers

            match held "trace" entry with
            | :? Props as trace ->
                // Copied now: a later hook adds to the spec.
                trace["spec"] <-
                    mapOf
                        [ "method", spec.Method
                          if not (String.IsNullOrEmpty spec.Url) then
                              "url", spec.Url
                          "path", spec.Path
                          "params", shallow spec.Params
                          "query", shallow spec.Query
                          "headers", headers
                          if not (isNull spec.Body) then
                              "body", spec.Body ]
            | _ -> ()

    override _.PreResponse(ctx) =
        match entryOf ctx with
        | null -> ()
        | entry ->
            if not (isNull ctx.Response) then
                entry["status"] <- ctx.Response.Status

                if String.IsNullOrEmpty(textOr "" (held "url" entry)) && not (isNull ctx.Spec) then
                    entry["url"] <- ctx.Spec.Url

            match held "trace" entry, held "fetchdef" ctx.Out with
            | (:? Props as trace), (:? Props as fetchdef) ->
                trace["fetchdef"] <-
                    mapOf
                        [ "url", held "url" fetchdef
                          "method", held "method" fetchdef
                          "headers", redacted ctx (held "headers" fetchdef)
                          // A text, whose fields no name masks: the trace's spec has
                          // the body itself.
                          match held "body" fetchdef with
                          | :? string as text -> "bodySize", text.Length
                          | :? (byte[]) as data -> "bodySize", data.Length
                          | _ -> () ]
            | _ -> ()

    override _.PreDone(ctx) = finish ctx true

    override _.PreUnexpected(ctx) =
        match entryOf ctx with
        | null -> ()
        | entry when not (isNull ctx.Ctrl || isNull ctx.Ctrl.Err) -> entry["error"] <- ctx.Ctrl.Err.Message
        | _ -> ()

        finish ctx false
