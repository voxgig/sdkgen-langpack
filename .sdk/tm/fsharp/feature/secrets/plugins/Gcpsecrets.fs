namespace Voxgig.Sekreto.Plugins

open System
open Voxgig.Plugin
open Voxgig.Sekreto

/// Google Cloud's Secret Manager.
module Gcpsecrets =

    /// The provider that a spec states. With no token it takes that of the
    /// machine's own account.
    let provider (spec: ProviderSpec) : Provider =
        let project = textof spec "project"
        let addr = textor "https://secretmanager.googleapis.com" spec "addr"
        let refuse = refusal spec
        let variable name = string (Environment.GetEnvironmentVariable name)

        let login () : Token =
            match textor (variable "GOOGLE_OAUTH_ACCESS_TOKEN") spec "token" with
            | "" ->
                let host =
                    match variable "GCE_METADATA_HOST" with
                    | "" -> "metadata.google.internal"
                    | host -> host

                let url =
                    slashless (textor ("http://" + host) spec "metadataaddr")
                    + "/computeMetadata/v1/instance/service-accounts/default/token"

                let res = Http.fetchjson "GET" url [ "Metadata-Flavor", "Google" ] None refuse
                let given = prop res.Body "access_token"

                if 200 <> res.Status || not (truthy given) then
                    fail "gcp: no token and metadata server did not answer"

                Token.Leased (stringof given) (prop res.Body "expires_in")
            | token -> Token.Lasting token

        let token = Token.Source login

        { Lookup =
            fun name ->
                if "" = project then
                    fail "gcp: no project"

                Addr.checkaddr addr
                let live = token ()

                let url =
                    slashless addr
                    + "/v1/projects/"
                    + project
                    + "/secrets/"
                    + Names.flatname name "_"
                    + "/versions/latest:access"

                let res = Http.fetchjson "GET" url [ bearer live ] None refuse

                match res.Status, at res.Body [ "payload"; "data" ] with
                | 404, _ -> None
                | 200, (:? string as data) ->
                    match unbase64 data with
                    | None -> fail "gcp: undecodable secret"
                    | text -> text
                | 200, _ -> None
                | status, _ -> fail ("gcp error: " + string status + ": " + url)
          Describe = fun () -> "gcpsecrets:" + project }

    let plugin: Definition = Providers.providerplugin "gcpsecrets" provider
