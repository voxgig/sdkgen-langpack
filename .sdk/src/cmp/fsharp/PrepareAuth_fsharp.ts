
import {
  Content,
  File,
  Folder,
  cmp,
  fact,
} from '@voxgig/sdkgen'

import {
  KIT,
} from '@voxgig/apidef'


const PrepareAuth = cmp(async function PrepareAuth(props: any) {
  const { target } = props
  const { model } = props.ctx$

  const authFact = fact(model.main[KIT], 'auth')
  // Every scheme a set names is placed as its entry says, so each placement
  // one of them uses needs its code. A project's auth alone is the primary's.
  const placed = fact(model.main[KIT], 'schemes').filter((s: any) => 'hmac' !== s.kind)
  const wheres = [...new Set([authFact.in, ...placed.map((s: any) => s.in)])]
  const basic = (authFact.basic && 'header' === authFact.in) ||
    placed.some((s: any) => 'basic' === s.kind && 'header' === s.in)

  Folder({ name: 'utility' }, () => {
    File({ name: 'PrepareAuth.' + target.ext }, () => {
      Content(render({ Name: model.const.Name, suppressed: authFact.suppressed, wheres, basic }))
    })
  })
})


function render(spec: { Name: string, suppressed: boolean, wheres: string[], basic: boolean }): string {
  const Name = spec.Name
  const query = spec.wheres.includes('query')
  const cookie = spec.wheres.includes('cookie')

  // makeSpec calls prepareAuth unconditionally, so it stays where a project
  // switches auth off.
  if (spec.suppressed) {
    return `// ${Name} SDK utility: prepareAuth - this SDK is built with auth switched off,
// so there is no credential to place.

[<AutoOpen>]
module ${Name}Sdk.Util.PrepareAuth

open ${Name}Sdk

let internal prepareAuth (ctx: Context) : Spec =
    if isNull ctx.Spec then
        raise (ctx.MakeError("auth_no_spec", "Expected context spec property to be defined."))

    ctx.Spec
`
  }

  const place = `/// Sets the credential where its scheme places it.
let private place (spec: Spec) (at: Placement) (value: string) : unit =
    let inHeader () =
        dropHeaders spec.Headers [ at.Name ]
        spec.Headers[at.Name] <- value
` + (query || cookie ? `
    match at.Where with
` + (query ? `    | "query" -> spec.Query[at.Name] <- value
` : '') + (cookie ? `    | "cookie" ->
        // A cookie has no header of its own: its pair sits in the cookie header.
        setCookies spec.Headers (sentCookies spec.Headers [ at.Name ] @ [ at.Name + "=" + value ])
` : '') + `    | _ -> inHeader ()
` : `
    inHeader ()
`)

  const basic = `/// HTTP Basic joins the user and the password, base64-encoded. The password may
/// be empty (RFC 7617): Lob, for one, documents the key as the user with a blank
/// password (\`curl -u key:\`).
let private basicCredential (ctx: Context) (scheme: Props) : string option =
    let given (slot: string) : string =
        match SdkOption.slotId slot scheme with
        | null -> ""
        | id -> SdkOption.text ctx id

    match given "user" with
    | "" -> None
    | user ->
        let pair = Encoding.UTF8.GetBytes(user + ":" + given "pass") |> Convert.ToBase64String
        // The joined, encoded pair is a wire form neither credential's own
        // registration covers.
        ctx.Utility.CleanAdd ctx pair
        Some pair

`

  return `// ${Name} SDK utility: prepareAuth - place each credential of the client's set of
// schemes where its scheme declares it, from the client options.

[<AutoOpen>]
module ${Name}Sdk.Util.PrepareAuth

open System
${spec.basic ? `open System.Text
` : ''}open ${Name}Sdk

type private Placement =
    { Where: string
      Name: string
      Prefix: string }

/// Where a scheme sends its credential, and under what name. A set of one scheme
/// takes the client's auth.name and auth.prefix options, beneath which makeOptions
/// sets the scheme's own.
let private placement (ctx: Context) (scheme: Props) (lone: bool) : Placement =
    let auth = held "auth" scheme
    let where = prop "in" auth |> textOr "header"
    let asked = if lone then SdkOption.text ctx "auth.name" else ""
    let name = if "" = asked then prop "name" auth |> textOr "" else asked

    { Where = where
      Name = if "header" = where then lower name else name
      Prefix =
        if lone then
            SdkOption.text ctx "auth.prefix"
        else
            prop "prefix" auth |> textOr "" }

${place}
${spec.basic ? basic : ''}/// What a scheme sends, from the option of its record. Not the held value, as in
/// ts: the secrets feature resolves at the transport, after this step, and places
/// there what it holds.
let private credential (ctx: Context) (scheme: Props) : string option =
${spec.basic ? `    if isText "basic" (held "kind" scheme) then
        basicCredential ctx scheme
    else
        SdkOption.credentialOption ctx scheme |> (|Filled|_|)
` : `    SdkOption.credentialOption ctx scheme |> (|Filled|_|)
`}
/// Whether one of these names is one the scheme sends under.
let private carries (ctx: Context) (scheme: Props) (lone: bool) (names: string list) : bool =
    schemeNames ctx [ scheme ] lone |> List.exists (fun name -> List.contains name names)

/// Whether the set's credential went onto this request, kept on the call's context
/// for the error a 401 or 403 becomes, with the feature it needed and lacked. A
/// scheme this step did not place counts as sent where what the caller set carries
/// it, and with every one so carried there is no mark. None where the secrets or
/// station feature places the credential, later and perhaps on another thread.
let private credentialMark
    (ctx: Context)
    (set: Props)
    (lacking: (Props * string option) list)
    (carried: string list)
    : unit =
    let lone = 1 = (SdkOption.setSchemes set).Length
    let missing = lacking |> List.map fst |> List.filter (fun scheme -> not (carries ctx scheme lone carried))

    if SdkOption.secretsActive ctx then
        ()
    elif lacking.IsEmpty then
        ctx.Out["credential"] <- mapOf [ "sent", true ]
    elif not missing.IsEmpty then
        let paths (ids: obj list) = ids |> List.choose (|Filled|_|) |> List.map SdkOption.path
        let needs = held "option" set |> itemsIn |> paths

        let theirs =
            missing
            |> List.collect (fun scheme -> held "slot" scheme |> asProps |> pairs |> List.map snd |> paths)

        let isUnset (need: string) =
            List.contains need theirs && "" = textOr "" (SdkOption.optionAt ctx need)

        ctx.Out["credential"] <-
            mapOf
                [ "sent", false
                  "off", isFalse (SdkOption.option ctx "auth.active")
                  "needs", Items(Seq.map box needs)
                  "unset", Items(needs |> Seq.filter isUnset |> Seq.map box)
                  match List.tryPick snd lacking with
                  | Some feature -> "feature", feature
                  | None -> () ]

/// What a scheme's turn comes to.
[<NoEquality; NoComparison>]
type private Turn =
    /// A call passes the credential itself.
    | Owned
    /// The hmac feature writes the signature on each attempt, after this step.
    | Signed
    | Sends of Placement * string
    | Lacking of Props * feature: string option

let private turnOf (ctx: Context) (lone: bool) (off: bool) (own: string list) (scheme: Props) : Turn =
    let signs = isText "hmac" (held "kind" scheme)
    let owned = carries ctx scheme lone own

    if not off && signs && isTrue (SdkOption.featureOption ctx "hmac" "active") then
        Signed
    elif owned then
        Owned
    elif off then
        Lacking(scheme, None)
    elif signs then
        Lacking(scheme, Some "hmac")
    else
        match credential ctx scheme with
        | Some value ->
            let at = placement ctx scheme lone
            // A raw credential (an empty prefix, as an apiKey scheme has) goes in
            // as it is; only another prefix (Bearer, Basic) is joined by a space.
            Sends(at, (if "header" = at.Where && "" <> at.Prefix then at.Prefix + " " + value else value))
        // The secrets feature refreshes a token where the caller holds none.
        | None when isText "secrets" (held "feature" scheme) -> Lacking(scheme, Some "secrets")
        | None -> Lacking(scheme, None)

let internal prepareAuth (ctx: Context) : Spec =
    let spec = ctx.Spec

    if isNull spec then
        raise (ctx.MakeError("auth_no_spec", "Expected context spec property to be defined."))

    let set = SdkOption.declaredSet ctx
    let schemes = SdkOption.setSchemes set
    let off = isFalse (SdkOption.option ctx "auth.active")
    let own = ownNames ctx
    let turns = schemes |> List.map (turnOf ctx (1 = schemes.Length) off own)

    let sends =
        turns
        |> List.choose (function
            | Sends(at, value) -> Some(at, value)
            | _ -> None)

    let lacking =
        turns
        |> List.choose (function
            | Lacking(scheme, feature) -> Some(scheme, feature)
            | _ -> None)

    let isSigned =
        function
        | Signed -> true
        | _ -> false

    if List.exists isSigned turns || not sends.IsEmpty then
        for name in dropCaller ctx spec.Headers own (List.map fst lacking) do
            spec.Query.Remove name |> ignore

    // What the caller set carries, read before the credentials go in.
    registerCaller ctx own
    let carried = sentNames ctx

    for at, value in sends do
        place spec at value

    // A client with auth switched off sends no credential, and is marked as such.
    if off || not (List.forall isSigned turns) then
        credentialMark ctx set lacking carried

    spec
`
}


export {
  PrepareAuth
}
