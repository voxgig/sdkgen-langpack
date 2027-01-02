namespace Voxgig.Sekreto.Plugins

open System.IO
open Voxgig.Plugin
open Voxgig.Sekreto

/// HashiCorp Vault's key-value store, in either version.
module Hashicorp =

    let private kvof (spec: ProviderSpec) : int =
        match prop spec "kv" with
        | stated when not (truthy stated) -> 2
        | JNum 1.0 -> 1
        | JNum 2.0 -> 2
        | stated -> fail ("hashicorp: unsupported kv version: " + stringof stated)

    let private jwtof (auth: ProviderSpec) : obj =
        match auth.TryGetValue "jwt" with
        | true, jwt -> jwt
        | _ ->
            let file = textor "/var/run/secrets/kubernetes.io/serviceaccount/token" auth "jwtfile"

            try
                trim (File.ReadAllText file)
            with _ ->
                fail ("hashicorp: cannot read jwt file " + file)

    let private credentials (auth: obj) : obj =
        match auth, prop auth "method" with
        | (:? ProviderSpec as auth), (:? string as "kubernetes") ->
            Json.map [ "role", textof auth "role"; "jwt", jwtof auth ]
        | _, (:? string as "approle") ->
            Json.map [ "role_id", textof auth "roleid"; "secret_id", textof auth "secretid" ]
        | _ -> fail ("hashicorp: unknown auth method: " + shown auth "method")

    /// The provider that a spec states.
    let provider (spec: ProviderSpec) : Provider =
        let addr = textof spec "addr"
        let mount = textor "secret" spec "mount"
        let kv = kvof spec
        let refuse = refusal spec

        let tenant =
            match textof spec "vaultnamespace" with
            | "" -> []
            | space -> [ "X-Vault-Namespace", space ]

        let login () : Token =
            match textof spec "token", prop spec "auth" with
            | "", auth when truthy auth ->
                let path = textor (shown auth "method") auth "mount"
                let url = slashless addr + "/v1/auth/" + path + "/login"
                let res = Http.fetchjson "POST" url tenant (Some(Json.text (credentials auth))) refuse
                let given = at res.Body [ "auth"; "client_token" ]

                if 200 <> res.Status || not (truthy given) then
                    fail ("hashicorp login failed: " + string res.Status + ": " + url)

                Token.Leased (stringof given) (at res.Body [ "auth"; "lease_duration" ])
            | "", _ -> fail "hashicorp: no token and no auth method"
            | token, _ -> Token.Lasting token

        let token = Token.Source login

        { Lookup =
            fun name ->
                Addr.checkaddr addr
                let live = token ()
                let ref = Names.vaultref name
                let url = slashless addr + "/v1/" + mount + (if 1 = kv then "/" else "/data/") + ref.Path
                let res = Http.fetchjson "GET" url (("X-Vault-Token", live) :: tenant) None refuse

                match res.Status with
                | 404 -> None
                | 200 -> answer (at res.Body ((if 1 = kv then [ "data" ] else [ "data"; "data" ]) @ [ ref.Field ]))
                | status -> fail ("hashicorp error: " + string status + ": " + url)
          Describe = fun () -> "hashicorp:" + addr + "/" + mount }

    let plugin: Definition = Providers.providerplugin "hashicorp" provider
