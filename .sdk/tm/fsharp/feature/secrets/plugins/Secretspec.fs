namespace Voxgig.Sekreto.Plugins

open Voxgig.Plugin
open Voxgig.Sekreto

/// The secretspec command, in front of the stores it knows.
module Secretspec =

    /// The provider that a spec states.
    let provider (spec: ProviderSpec) : Provider =
        let command = textor "secretspec" spec "command"
        let backend = textof spec "backend"

        let flag (name: string) (key: string) : string list =
            match textof spec key with
            | "" -> []
            | value -> [ name; value ]

        { Lookup =
            fun name ->
                let key = Names.envkey name (textof spec "prefix")

                let args =
                    flag "--file" "file"
                    @ [ "get"; key ]
                    @ flag "--provider" "backend"
                    @ flag "--profile" "profile"
                    @ [ "--reason"; textor "sekreto" spec "reason" ]

                Child.ask "secretspec" command args [] _.Contains("Secret '" + key + "' not found")
          Describe = fun () -> if "" = backend then "secretspec" else "secretspec:" + backend }

    let plugin: Definition = Providers.providerplugin "secretspec" provider
