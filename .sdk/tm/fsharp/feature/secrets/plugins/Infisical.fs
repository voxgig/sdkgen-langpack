namespace Voxgig.Sekreto.Plugins

open Voxgig.Plugin
open Voxgig.Sekreto

/// Infisical, hosted or one's own.
module Infisical =

    /// The provider that a spec states. With no token it logs in as the
    /// machine identity that the spec names.
    let provider (spec: ProviderSpec) : Provider =
        let addr = slashless (textor "https://app.infisical.com" spec "addr")
        let project = textof spec "project"
        let environment = textof spec "environment"
        let refuse = refusal spec

        let login () : Token =
            match textof spec "token", textof spec "clientid", textof spec "clientsecret" with
            | "", "", _
            | "", _, "" -> fail "infisical: no token and no client credentials"
            | "", clientid, clientsecret ->
                let res =
                    Http.fetchjson
                        "POST"
                        (addr + "/api/v1/auth/universal-auth/login")
                        [ "content-type", "application/json" ]
                        (Some(Json.text (Json.map [ "clientId", clientid; "clientSecret", clientsecret ])))
                        refuse

                let given = prop res.Body "accessToken"

                if 200 <> res.Status || not (truthy given) then
                    fail ("infisical login failed: " + string res.Status)

                Token.Leased (stringof given) (prop res.Body "expiresIn")
            | token, _, _ -> Token.Lasting token

        let token = Token.Source login

        { Lookup =
            fun name ->
                Addr.checkaddr addr

                if "" = project || "" = environment then
                    fail "infisical: no project/environment"

                let live = token ()

                let url =
                    addr
                    + "/api/v3/secrets/raw/"
                    + Names.envkey name ""
                    + "?workspaceId="
                    + Http.encode project
                    + "&environment="
                    + Http.encode environment
                    + "&secretPath="
                    + Http.encode (textor "/" spec "path")

                let res = Http.fetchjson "GET" url [ bearer live ] None refuse

                match res.Status with
                | 404 -> None
                | 200 -> answer (at res.Body [ "secret"; "secretValue" ])
                | status -> fail ("infisical error: " + string status)
          Describe = fun () -> "infisical:" + project + "/" + environment }

    let plugin: Definition = Providers.providerplugin "infisical" provider
