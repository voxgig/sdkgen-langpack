// ProjectName SDK feature: clienttrack - headers that say which client sent a request:
// its name and version, its session, and an id for each request.

namespace ProjectNameSdk.Feature

open ProjectNameSdk
open ProjectNameSdk.Util

type ClienttrackFeature() =
    inherit BaseFeature(Name = "clienttrack")

    let gate = obj ()
    let mutable options = Props()
    let mutable idgen: string -> string = id
    let mutable name = ""
    let mutable session = ""
    let mutable requests = 0
    let mutable last = ""

    member _.Session = session
    member _.ClientName = name

    /// How many requests were sent, and the id of the last one.
    member _.Requests = requests
    member _.LastRequestId = last

    override this.Init(_, given) =
        options <- given
        name <- foptStr given "clientName" "ProjectName-SDK" + "/" + foptStr given "clientVersion" "0.0.1"

        idgen <-
            foptIdgen this.Name given
            |> Option.defaultValue (fun kind -> kind.Substring(0, 1) + "-" + frandomHex 9)

        session <-
            match foptStr given "sessionId" "" with
            | "" -> idgen "session"
            | session -> session

    override _.PreRequest(ctx) =
        if not (isNull ctx.Spec) then
            let id =
                lock gate (fun () ->
                    requests <- requests + 1
                    last <- idgen "request"
                    last)

            // What a caller wrote stands.
            fheaderSetDefault ctx.Spec.Headers (fheaderName options "agent" "User-Agent") name
            fheaderSetDefault ctx.Spec.Headers (fheaderName options "client" "X-Client-Id") session
            let request = fheaderName options "request" "X-Request-Id"
            ctx.Spec.Headers[request] <- id
            fpercall ctx [ request ]
