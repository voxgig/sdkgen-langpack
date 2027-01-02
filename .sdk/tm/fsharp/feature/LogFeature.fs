// ProjectName SDK feature: log - a record for each hook of the pipeline, to the
// `logger` option, or as a line of JSON to the standard error stream. Every one is of
// the level info, which the `level` option can leave out.

namespace ProjectNameSdk.Feature

open System
open Voxgig.Struct
open ProjectNameSdk
open ProjectNameSdk.Util

type LogFeature() =
    inherit BaseFeature(Name = "log")

    static let info = 30

    static let levels =
        Map [ "trace", 10; "debug", 20; "info", info; "warn", 40; "error", 50; "fatal", 60; "silent", 70 ]

    let mutable logger: (Props -> unit) option = None

    let writeLine (record: Props) : unit =
        let line =
            mapOf
                [ "level", info
                  "time", DateTimeOffset.UtcNow.ToUnixTimeMilliseconds()
                  "name", "log"
                  yield! pairs record ]

        Console.Error.WriteLine(StructUtils.jsonify (line, 0))

    /// A record leaves the pipeline, so it is cleaned: the spec holds the credential,
    /// and a logger writes all that it is given.
    let log (hook: string) (ctx: Context) : unit =
        match logger with
        | Some logger ->
            logger (fclean ctx (mapOf [ "hook", hook; "op", ctx.Op; "spec", ctx.Spec; "ctx", ctx.RawRecord() ]))
        | None -> ()

    override this.Init(_, given) =
        logger <-
            match foptSink this.Name "logger" given with
            | Some logger -> Some logger
            | None ->
                // An unknown level is read as info.
                let level = levels |> Map.tryFind (foptStr given "level" "info")
                if info < Option.defaultValue info level then None else Some writeLine

    override _.PostConstruct(ctx) = log "PostConstruct" ctx
    override _.PostConstructEntity(ctx) = log "PostConstructEntity" ctx
    override _.SetData(ctx) = log "SetData" ctx
    override _.GetData(ctx) = log "GetData" ctx
    override _.SetMatch(ctx) = log "SetMatch" ctx
    override _.GetMatch(ctx) = log "GetMatch" ctx
    override _.PrePoint(ctx) = log "PrePoint" ctx
    override _.PreSpec(ctx) = log "PreSpec" ctx
    override _.PreRequest(ctx) = log "PreRequest" ctx
    override _.PreResponse(ctx) = log "PreResponse" ctx
    override _.PreResult(ctx) = log "PreResult" ctx
