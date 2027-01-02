namespace Voxgig.Sekreto.Plugins

open System
open Voxgig.Plugin
open Voxgig.Sekreto

/// Azure Key Vault.
module Azuresecrets =

    let private RESOURCE = "https://vault.azure.net"

    /// The provider that a spec states. With no token it logs in as the client
    /// that the spec names, or takes that of the machine's own identity.
    let provider (spec: ProviderSpec) : Provider =
        let vault = textof spec "vault"
        let refuse = refusal spec

        let leased (res: Answer) (failed: string) : Token =
            let given = prop res.Body "access_token"

            if 200 <> res.Status || not (truthy given) then
                fail failed

            Token.Leased (stringof given) (prop res.Body "expires_in")

        let client (tenant: string) (clientid: string) (clientsecret: string) : Token =
            let addr = textor "https://login.microsoftonline.com" spec "loginaddr"
            Addr.checkaddr addr

            let form =
                "grant_type=client_credentials&client_id="
                + Http.encode clientid
                + "&client_secret="
                + Http.encode clientsecret
                + "&scope="
                + Http.encode (RESOURCE + "/.default")

            let url = slashless addr + "/" + tenant + "/oauth2/v2.0/token"
            let headers = [ "content-type", "application/x-www-form-urlencoded" ]
            let res = Http.fetchjson "POST" url headers (Some form) refuse
            leased res ("azure login failed: " + string res.Status)

        let machine () : Token =
            let url =
                slashless (textor "http://169.254.169.254" spec "imdsaddr")
                + "/metadata/identity/oauth2/token?api-version=2018-02-01&resource="
                + Http.encode RESOURCE

            let res = Http.fetchjson "GET" url [ "Metadata", "true" ] None refuse
            leased res "azure: no token, no client credentials, and IMDS did not answer"

        let login () : Token =
            match textof spec "token", List.map (textof spec) [ "tenant"; "clientid"; "clientsecret" ] with
            | "", ([ tenant; clientid; clientsecret ] as stated) when not (List.contains "" stated) ->
                client tenant clientid clientsecret
            | "", _ -> machine ()
            | token, _ -> Token.Lasting token

        let token = Token.Source login

        { Lookup =
            fun name ->
                if "" = vault then
                    fail "azure: no vault"

                let schemed (scheme: string) = vault.StartsWith(scheme, StringComparison.Ordinal)

                // A vault may be named `httpvault`.
                let addr =
                    if schemed "http://" || schemed "https://" then
                        vault
                    else
                        "https://" + vault + ".vault.azure.net"

                Addr.checkaddr addr
                let live = token ()
                let url = slashless addr + "/secrets/" + Names.flatname name "-"
                let version = textor "7.4" spec "apiversion"
                let res = Http.fetchjson "GET" (url + "?api-version=" + version) [ bearer live ] None refuse

                match res.Status with
                | 404 -> None
                | 200 -> answer (prop res.Body "value")
                | status -> fail ("azure error: " + string status + ": " + url)
          Describe = fun () -> "azuresecrets:" + vault }

    let plugin: Definition = Providers.providerplugin "azuresecrets" provider
