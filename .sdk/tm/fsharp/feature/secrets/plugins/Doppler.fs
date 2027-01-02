namespace Voxgig.Sekreto.Plugins

open System
open System.Collections.Generic
open System.Threading
open Voxgig.Plugin
open Voxgig.Sekreto

/// Doppler, which gives all secrets of a config at once.
module Doppler =

    /// The provider that a spec states. It asks once.
    let provider (spec: ProviderSpec) : Provider =
        let addr = slashless (textor "https://api.doppler.com" spec "addr")
        let project = textof spec "project"
        let config = textof spec "config"
        let refuse = refusal spec

        let download () : Dictionary<string, obj> =
            Addr.checkaddr addr
            let stated key value = if "" = value then "" else "&" + key + "=" + Http.encode value

            let url =
                addr
                + "/v3/configs/config/secrets/download?format=json"
                + stated "project" project
                + stated "config" config

            let res = Http.fetchjson "GET" url [ bearer (textof spec "token") ] None refuse

            match res.Status, res.Body with
            | 200, (:? Dictionary<string, obj> as values) -> values
            | status, _ -> fail ("doppler error: " + string status)

        // This mode keeps no failure: the next lookup asks again.
        let values = Lazy<Dictionary<string, obj>>(download, LazyThreadSafetyMode.PublicationOnly)

        { Lookup = fun name -> answer (prop values.Value (Names.envkey name ""))
          Describe =
            fun () ->
                if "" = project then
                    "doppler"
                else
                    "doppler:" + project + "/" + config }

    let plugin: Definition = Providers.providerplugin "doppler" provider
