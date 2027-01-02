namespace Voxgig.Sekreto.Plugins

open Voxgig.Plugin
open Voxgig.Sekreto

/// A boru vault: through its command, or, with an address, its server.
module Boru =

    let private served (spec: ProviderSpec) : Provider =
        let addr = slashless (textof spec "addr")
        let mount = textor "secret" spec "mount"
        let space = textof spec "namespace"
        let token = textof spec "token"
        let refuse = refusal spec

        { Lookup =
            fun name ->
                let alias = (if "" = space then "" else space + "/") + Names.checkname name
                Addr.checkaddr addr
                let url = addr + "/v1/" + mount + "/data/" + alias
                let res = Http.fetchjson "GET" url [ "X-Vault-Token", token ] None refuse

                match res.Status with
                | 404 -> None
                | 200 -> answer (at res.Body [ "data"; "data"; "value" ])
                | status -> fail ("boru serve error: " + string status + ": " + url)
          Describe = fun () -> "boru:" + addr }

    let private run (spec: ProviderSpec) : Provider =
        let command = textor "boru" spec "command"
        let space = textof spec "namespace"

        let env =
            match textof spec "home" with
            | "" -> []
            | home -> [ "BORU_HOME", home ]

        { Lookup =
            fun name ->
                let alias = (if "" = space then "" else space + ":") + Names.checkname name

                // This alone is a miss. A locked vault or a wrong passphrase
                // is a store that cannot tell.
                Child.ask "boru vault" command [ "vault"; "get"; "--reveal"; alias ] env _.Contains("no alias named")
          Describe = fun () -> if "" = space then "boru" else "boru:" + space }

    /// The provider that a spec states.
    let provider (spec: ProviderSpec) : Provider =
        if "" = textof spec "addr" then run spec else served spec

    let plugin: Definition = Providers.providerplugin "boru" provider
