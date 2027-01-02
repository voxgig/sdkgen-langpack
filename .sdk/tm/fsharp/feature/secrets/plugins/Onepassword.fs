namespace Voxgig.Sekreto.Plugins

open System.Collections.Generic
open Voxgig.Plugin
open Voxgig.Sekreto

/// A 1Password Connect server.
module Onepassword =

    let private itemsof (body: obj) : obj list =
        match body with
        | :? List<obj> as items -> List.ofSeq items
        | _ -> []

    /// The provider that a spec states. Its vault is named by name or by id.
    let provider (spec: ProviderSpec) : Provider =
        let addr = slashless (textof spec "addr")
        let vault = textof spec "vault"
        let headers = [ bearer (textof spec "token") ]
        let refuse = refusal spec
        let vaultid = ref None

        // A list that the server gives, or an error that names what it was for.
        let listed (path: string) (doing: string) : obj list =
            let res = Http.fetchjson "GET" (addr + "/v1/vaults" + path) headers None refuse

            match res.Status, res.Body with
            | 200, (:? List<obj> as items) -> List.ofSeq items
            | status, _ -> fail ("onepassword error: " + string status + ": " + doing)

        let resolved () : string =
            if "" = vault then
                fail "onepassword: no vault"

            let named (entry: obj) =
                [ "id"; "name" ]
                |> List.exists (fun key ->
                    match prop entry key with
                    | :? string as text -> vault = text
                    | _ -> false)

            match listed "" "listing vaults" |> List.tryFind named with
            | Some entry -> shown entry "id"
            | None -> fail ("onepassword: no vault named " + vault)

        { Lookup =
            fun name ->
                let title = Http.encode ("title eq \"" + Names.checkname name + "\"")

                if "" = addr then
                    fail "onepassword: no addr"

                Addr.checkaddr addr

                if Option.isNone vaultid.Value then
                    vaultid.Value <- Some(resolved ())

                let items = "/" + vaultid.Value.Value + "/items"

                match listed (items + "?filter=" + title) ("finding " + name) with
                | [] -> None
                | found :: _ ->
                    let url = addr + "/v1/vaults" + items + "/" + shown found "id"
                    let res = Http.fetchjson "GET" url headers None refuse

                    if 200 <> res.Status then
                        fail ("onepassword error: " + string res.Status + ": reading " + name)

                    let fields = itemsof (prop res.Body "fields")

                    let marked key (mark: string) =
                        fields
                        |> List.tryFind (fun field ->
                            match prop field key with
                            | :? string as text -> mark = text
                            | _ -> false)

                    marked "purpose" "PASSWORD"
                    |> Option.orElse (marked "label" "value")
                    |> Option.bind (fun field -> answer (prop field "value"))
          Describe = fun () -> "onepassword:" + vault }

    let plugin: Definition = Providers.providerplugin "onepassword" provider
