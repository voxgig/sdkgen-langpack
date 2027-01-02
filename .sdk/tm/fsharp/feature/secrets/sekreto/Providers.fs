namespace Voxgig.Sekreto

open System
open System.Collections.Generic
open System.IO
open System.Text
open System.Text.RegularExpressions
open System.Threading
open Voxgig.Plugin
// Again: compiled into one assembly with voxgig/plugin, this would else see that
// library's internal helpers in place of its own.
open Voxgig.Sekreto

/// The kinds of provider this library has, built in and as plugins.
type Kinds =
    { Builtin: string list
      Plugin: string list }

/// The four kinds that are built in, and how a kind becomes a plugin.
module Providers =

    /// What a plugin exports the provider it built as.
    [<Literal>]
    let PROVIDER_EXPORT = "provider"

    /// The code under which a `SekretoError` passes through the plugin host.
    [<Literal>]
    let ERROR_CODE = "sekreto_error"

    /// Builds from an instance's options. The host keeps an error that has a
    /// code, and would wrap a `SekretoError` as it is.
    let internal build (inst: Instance) (make: ProviderSpec -> 'made) : 'made =
        try
            make inst.Options
        with :? SekretoError as err ->
            raise (PluginError(ERROR_CODE, err.Message, Json.map [ "ref", inst.Ref; "cause", err.Message ], err))

    /// The plugin of a provider kind.
    let providerplugin (kind: string) (make: ProviderSpec -> Provider) : Definition =
        { Definition.Named kind with
            Define = fun inst -> inst.Export(PROVIDER_EXPORT, build inst make) }

    /// The text of a file, or none where there is no such file. Any other
    /// failure is a store that cannot tell.
    let private readtext (kind: string) (file: string) : string option =
        try
            Some(Encoding.UTF8.GetString(File.ReadAllBytes file))
        with
        | :? FileNotFoundException
        | :? DirectoryNotFoundException -> None
        | err -> fail (kind + " provider cannot read " + file + ": " + err.Message)

    let private suffixed (kind: string) (prefix: string) : string =
        if String.IsNullOrEmpty prefix then kind else kind + ":" + prefix

    /// The environment's variables: `api.token` is `API_TOKEN`.
    let envprovider (prefix: string) : Provider =
        { Lookup = fun name -> Option.ofObj (Environment.GetEnvironmentVariable(Names.envkey name prefix))
          Describe = fun () -> suffixed "env" prefix }

    /// Values as they are, by the keys the environment would have them under.
    let memoryprovider (values: Dictionary<string, obj>) (prefix: string) : Provider =
        { Lookup = fun name -> answer (prop values (Names.envkey name prefix))
          Describe = fun () -> suffixed "memory" prefix }

    /// A `.env` file, which is read once. Without the file it has no secrets.
    let dotenvprovider (file: string) (prefix: string) : Provider =
        // This mode keeps no failure: the next lookup reads again.
        let values =
            Lazy<Map<string, string>>(
                (fun () ->
                    match readtext "dotenv" file with
                    | Some text -> Dotenv.parsedotenv text
                    | None -> Map.empty),
                LazyThreadSafetyMode.PublicationOnly
            )

        { Lookup = fun name -> Map.tryFind (Names.envkey name prefix) values.Value
          Describe = fun () -> "dotenv:" + file }

    /// A folder with a file for each secret, as a container has them mounted.
    let fileprovider (dir: string) (prefix: string) : Provider =
        { Lookup =
            fun name ->
                readtext "file" (Path.Join(dir, Names.envkey name prefix))
                |> Option.map (fun text -> Regex.Replace(text, @"\r?\n\z", ""))
          Describe = fun () -> "file:" + dir }

    let private valuesof (spec: ProviderSpec) : Dictionary<string, obj> =
        match prop spec "values" with
        | :? Dictionary<string, obj> as values -> values
        | stated when truthy stated -> fail "memory: the values are not a map"
        | _ -> Dictionary()

    /// The plugins of the built-in kinds, which every `Sekreto` has.
    let BUILTINS: Definition list =
        [ providerplugin "env" (fun spec -> envprovider (textof spec "prefix"))
          providerplugin "memory" (fun spec -> memoryprovider (valuesof spec) (textof spec "prefix"))
          providerplugin "dotenv" (fun spec -> dotenvprovider (textor ".env" spec "file") (textof spec "prefix"))
          providerplugin "file" (fun spec -> fileprovider (textof spec "dir") (textof spec "prefix")) ]

    /// Every kind, by which an unknown one is told from one not passed in.
    let KINDS: Kinds =
        { Builtin = [ "env"; "memory"; "dotenv"; "file" ]
          Plugin =
            [ "hashicorp"
              "boru"
              "awssecrets"
              "awsparams"
              "gcpsecrets"
              "azuresecrets"
              "onepassword"
              "doppler"
              "infisical"
              "secretspec"
              "minivault" ] }
