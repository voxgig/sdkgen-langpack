namespace Voxgig.Sekreto.Plugins

open System
open System.Collections.Generic
open System.Globalization
open Voxgig.Plugin
open Voxgig.Sekreto

/// AWS: Secrets Manager, and the Parameter Store of Systems Manager.
module Aws =

    /// An option, or the first environment variable that states it.
    let private setting (spec: ProviderSpec) (key: string) (variables: string list) : string =
        textof spec key :: List.map (Environment.GetEnvironmentVariable >> string) variables
        |> List.tryFind (fun text -> "" <> text)
        |> Option.defaultValue ""

    let private call (spec: ProviderSpec) (refuse: Refuse option) (service: string) (target: string) (payload: obj) =
        let region = setting spec "region" [ "AWS_REGION"; "AWS_DEFAULT_REGION" ]
        let keyid = setting spec "keyid" [ "AWS_ACCESS_KEY_ID" ]
        let secret = setting spec "secret" [ "AWS_SECRET_ACCESS_KEY" ]

        if "" = region then
            fail "aws: no region (set region or AWS_REGION)"

        if "" = keyid || "" = secret then
            fail "aws: no credentials (set keyid/secret or AWS_ACCESS_KEY_ID/AWS_SECRET_ACCESS_KEY)"

        // China is a partition of its own, under its own domain.
        let domain =
            if region.StartsWith("cn-", StringComparison.Ordinal) then
                ".amazonaws.com.cn"
            else
                ".amazonaws.com"

        let addr = textor ("https://" + service + "." + region + domain) spec "addr"
        Addr.checkaddr addr

        let url = slashless addr + "/"
        let body = Json.text payload

        let headers =
            [ "content-type", "application/x-amz-json-1.1"; "x-amz-target", target ]

        let signature =
            Sigv4.sigv4
                { Method = "POST"
                  Url = url
                  Headers = headers
                  Body = body
                  Service = service
                  Region = region
                  KeyId = keyid
                  Secret = secret
                  Session = setting spec "session" [ "AWS_SESSION_TOKEN" ]
                  DateTime = DateTime.UtcNow.ToString("yyyyMMdd'T'HHmmss'Z'", CultureInfo.InvariantCulture) }

        Http.fetchjson "POST" url (headers @ signature) (Some body) refuse

    /// The body of an answer, or none where its error is this one.
    let private found (store: string) (missing: string) (res: Answer) : obj option =
        match res.Status, prop res.Body "__type" with
        | 200, _ -> Some res.Body
        | 400, (:? string as error) when error.Contains missing -> None
        | status, _ -> fail (store + " error: " + string status)

    let private parsed (text: string) : obj =
        try
            Json.parse text
        with _ ->
            null

    let private field (body: obj) (name: string) : string option =
        match prop body "SecretString", prop body "SecretBinary" with
        | (:? string as text), _ ->
            match parsed text with
            | :? Dictionary<string, obj> as fields -> answer (prop fields name)
            | _ -> if "value" = name then Some text else None
        | _, (:? string as bytes) when "value" = name ->
            match unbase64 bytes with
            | None -> fail "aws secretsmanager: undecodable secret"
            | text -> text
        | _ -> None

    /// The Secrets Manager provider that a spec states. A secret of several
    /// fields is a JSON object, and one that is no JSON is the field `value`.
    let secretsprovider (spec: ProviderSpec) : Provider =
        let refuse = refusal spec

        { Lookup =
            fun name ->
                let ref = Names.vaultref name

                Json.map [ "SecretId", ref.Path ]
                |> call spec refuse "secretsmanager" "secretsmanager.GetSecretValue"
                |> found "aws secretsmanager" "ResourceNotFoundException"
                |> Option.bind (fun body -> field body ref.Field)
          Describe = fun () -> "awssecrets:" + textof spec "region" }

    /// The Parameter Store provider that a spec states.
    let paramsprovider (spec: ProviderSpec) : Provider =
        let refuse = refusal spec
        let prefix = textof spec "prefix"

        { Lookup =
            fun name ->
                Json.map [ "Name", Names.awsparam name prefix; "WithDecryption", true ]
                |> call spec refuse "ssm" "AmazonSSM.GetParameter"
                |> found "aws ssm" "ParameterNotFound"
                |> Option.bind (fun body -> answer (at body [ "Parameter"; "Value" ]))
          Describe = fun () -> "awsparams:" + textof spec "region" + prefix }

    let awssecrets: Definition =
        Providers.providerplugin "awssecrets" secretsprovider

    let awsparams: Definition = Providers.providerplugin "awsparams" paramsprovider
