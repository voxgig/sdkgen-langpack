# @voxgig/sdkgen-langpack

Additional **language targets** for the
[Voxgig SDK Generator](https://github.com/voxgig/sdkgen): **Dart**, **Haskell**
and **Lean**.

```bash
npm install --save-dev @voxgig/sdkgen-langpack
voxgig-sdkgen package add @voxgig/sdkgen-langpack
npm run generate
```

That installs all three targets. The pack needs `@voxgig/sdkgen` 5.13.0 or
later, so a project updates sdkgen before it updates the pack. To take just
one:

```bash
voxgig-sdkgen target add @voxgig/sdkgen-langpack/dart
```

Generation is unchanged from there. These are ordinary language targets: they
produce a full SDK with the same entity model, the same operation pipeline and
the same feature set as any bundled target.

## Why a pack rather than three packages

Three languages that nobody releases separately do not need three release
trains. One package means one version, one test suite and one type-check lane,
and a consumer still installs exactly the targets they name.

The trade is real and worth stating: a fix to Dart bumps the version Haskell
and Lean ship under. If any of these languages later grows its own cadence and
its own maintainer, splitting it out is the same move that brought it here.

## Parity

Declared per target in `sdkgen-package.json`:

| target | tier | what that means |
|---|---|---|
| `dart` | `FULL` | drives the shared corpus for every section |
| `haskell` | `FULL` | drives the shared corpus for every section |
| `lean` | `FULL` | drives the shared corpus for every section |

`haskell` was `MIRRORED` until it gained an omni port: driving the shared
corpus needs the shared runner, and hand-written cases cannot fail when the
reference changes. Its first corpus run found two real defects — see
`.sdk/tm/haskell/test/TPrimaryCorpus.hs`.

A tier here is checked, not just declared: `test/parity.test.js` reads the
`parity` map and verifies each claim against what the target's suite actually
does.

**Where the corpus runs.** The shared corpus is materialised into each project
as `.sdk/test/test.json`, so a real generated SDK executes it. The `sdks`
workflow does the same here: it takes the corpus from the published
`@voxgig/create-sdkgen`, generates the three SDKs with every feature their
targets carry, builds each and runs its suite. The `build` workflow covers
generation, component type-checking and per-target behaviour on Node alone, so
a green `build` is not a green corpus.

## A client without its credential

As in sdkgen's own targets, a client built without a credential is created and
sends none, unless the project sets `main: kit: config: auth: required: true`.
Then construction refuses a client that lacks an option the generated
config's `credential` list names, naming each one it lacks (an HTTP Basic
scheme names `username` and `password`), unless its `auth.active` option is
false, it is in test mode, or its `secrets` or `station` feature is active,
which supplies the credential. dart and haskell raise the refusal with the code
`auth_required`; lean, whose construction errors carry no code, throws an
`IO.userError` with the same message.

Where several sets of schemes carry a credential and the client names none,
the refusal names each set in declared order, joining the sets with "or" and
each set's options with "and": ``set `apiemail` and `apikey`, or `token` ``.
A client whose set signs is refused with `hmac_inactive` only where the
project requires its credential, as in sdkgen's own targets from 5.4.0. The
pack carries no hmac feature, so elsewhere such a client is built and sends
its requests unsigned.

## A 401 or 403 sent without a credential

As in sdkgen's own targets from 4.65.0, the auth step marks the call's
context, `out.credential`, with whether it put a credential on the request,
and the error a `401` or `403` becomes names what the client lacks:
`request: 401: Unauthorized: the token option is not set` under a bearer
scheme (`the username and password options are not set` for HTTP Basic, `the
apikey option is not set` for an API key), or `auth is switched off for this
client`. Only the options in the config's `needs` list that the client
has not set as a non-empty string are named, and with each of them set there
is no ending. The auth step leaves no mark where the client's `secrets` or
`station` feature is active, which places the credential later, at the
transport, where the config declares no auth, or where the request goes out
without a credential of the client's but with one the caller wrote, in the
header, the cookie or the query parameter that the scheme names. No feature
writes the mark. A config without `needs`, as an sdkgen before 4.65.0 writes it,
reads as before.

A set that signs, or that refreshes its token and holds none while the `secrets`
feature is off, is marked with the feature it needs, and the message ends by
naming that feature after any options it names: `request: 401: Unauthorized:
the hmac feature is not active`. The pack carries no hmac feature, so a
signing set's message always ends that way. Each target's generated README
describes the ending for `secrets` where the target carries that feature.

## An answer that breaks off

A connection can drop before the whole of an answer has come. In `dart`, and in
`lean`, where `curl` is the transport, such a call fails as one that got no
answer: where fewer bytes came than the answer's `Content-Length` states, or
where its last chunk did not come. `dart` fails too where gzip data stops before
its end. In `haskell` the transport is your `system.fetch`, so it, or the `json`
that it gives, has to raise where an answer breaks off.

An answer that states no length and comes in no chunks ends with its connection,
and nothing tells the whole of it from a part. JSON that ends early is no JSON,
and fails with the code `response_json_invalid`. A text, such as an event stream
that answers a call for JSON, ends early without an error. `dart` still finds
the end of gzip data there, unless the data has several gzip members.

## Whole numbers past 2^53

In `dart` a whole number is an `int` of 64 bits, so an id or a time that a program
passes back goes out in the digits it came in, up to 9223372036854775807. A longer
one is a `BigInt` where a program gives it, and is rounded where an answer holds
it.

In `haskell` and `lean` every number is a double, as in JavaScript. A double holds
each whole number up to 9007199254740992, which is 2^53, and rounds the larger
ones, whether an answer or a program gives them. No error says so:

| the number | goes out from `haskell` | goes out from `lean` |
|---|---|---|
| 1234567890123456 | as it is | as it is |
| 9007199254740993 | 9007199254740992 | 9007199254740992 |
| 9223372036854775807 | 9223372036854776000, or 9.223372036854776e18 in a JSON body | 9223372036854776000 |

A call with such an id can reach another record. An id given as text goes out as it
is, so give it as text where your program knows it. Where it comes from an answer, a
transport of your own can hand it on as text.

## Each target states its own language

sdkgen reads what it needs to know of a language from the target, so each
target here carries two modules among its components:

| module | exports | holds |
|---|---|---|
| `Language_<target>.ts` | `LANG` | the language's type names, and what its SDK lacks that a shared document would otherwise describe |
| `Wording_<target>.ts` | `WORDING` | what the target says in a README section every target shares |

A component passes its own `LANG` to an sdkgen helper that reads a language,
as in `canonToType(type, LANG)`, and sdkgen loads both modules for its shared
components. `dart` declares its type names. `lean` declares that it has no
entity object, no direct call and a fixed feature order. `haskell` and `lean`
declare that the station library has no port for them, and `dart` what its
port leaves out.

This is one reason the pack needs sdkgen 4.76.0 or later: an older generator
kept these answers itself, and reads a `LANG` as a language it does not know.

## Lean is deliberately different

Lean has no entity object. Its operations are namespaced free functions over
the client value (`Planet.load c m co`), dispatched by the config-driven
`SdkRuntime`, so there is no instance to return, no per-entity data or match
state, and no `.data()` hop. Every other target resolves an operation to an
entity instance.

That is a boundary, not a gap. Giving Lean the entity-returning contract means
designing an entity layer for the language, which is a decision in its own
right rather than a port of an existing one. The suite pins the current shape
so the difference stays deliberate.

The live transport is not different. `SdkRuntime.runOp` runs the same
pipeline as every other target, stage by stage through `SdkUtility`:
makeContext, makePoint, makeSpec (method, path, params, query, headers, the
body or the GraphQL envelope, then the credential), makeUrl, makeFetchDef,
the transport, makeResponse and the response transform, with the feature
hooks dispatched between them and `PreUnexpected` on the error exit. A hook
that has already done a stage's work says so on `ctx.out` — `point`, `spec`,
`request`, `response` or `result` — and that stage is then skipped, as the
matching reference utility skips it.

Constructing a client resolves the options through `makeOptions`, so what
the API model declares in `config.options` is in force from the first
operation: its `headers`, `prefix` and `suffix`, and `base` where the model
names none. `allow.op` and `allow.method` are defaulted there too, a list that
is null, undefined or missing taking the default as it does in the other
targets, and `makePoint` and `makeSpec` enforce them. An `allow` given as
anything but a map refuses the client, with the validation message that names
it, as in the other targets.

The transport is `curl -i`: every prepared header is sent, and the response
status, headers and body come back for the result and for the features that
read them (the cost feature's pricing header, for one). Reading that stream
means skipping what precedes the response — an interim `100 Continue`, and a
proxy's own `200 Connection Established` block, which curl prints for every
https request tunnelled through an HTTP proxy, `https_proxy` in the
environment included. `SdkRuntime.mkClientWith` builds a live client over a
caller-supplied transport, which is how `.sdk/tm/lean/test/TFeature.lean`
pins the wire without a server.

Each operation runs in voxgig/struct's `scope`, so it releases the heap
slots and the function, modify and injection ids it made, keeping only its
result and what it wrote into the caller's options and the client's `track`
records; a failed operation releases too. A handle kept past its operation
raises rather than reading another node. So a caller builds a client outside
any scope of its own, keeps nothing an operation made in Lean state (nor may
a transport or a project's own feature keep a node it was handed), uses one
struct context per thread, and runs long-lived work in scopes of its own,
since a node that outlives one scope is never released later. The generated
README says this in full, with what each recording feature keeps.
`.sdk/tm/lean/test/TMemory.lean` measures it: with the features that keep no
records on, the heap grows by exactly what the results and errors hold, and
the function, modify and injection arrays not at all; the same calls in the
caller's own scopes leave all four arrays where they were; and each recording
feature grows by its stated count.

**What the shared corpus covers, and what it does not.** The corpus pins the
utility FUNCTIONS one at a time — `makeSpec`, `makeUrl`, `prepareMethod` and
the rest, each against its own fixture. It says nothing about how `runOp`
composes them, so a stage left out or called in the wrong order passes it.
That composition is pinned by the lean feature suite instead, over a
recording transport: the url, the method, the headers and the body that
reach the wire, the stages a failure dispatches, and each stage's
`ctx.out` short-circuit.

## dart, haskell and lean carry the secrets feature

All three declare `provides: { sekreto: true }` and ship a vendored
[sekreto](https://github.com/voxgig/sekreto) port — dart under
`.sdk/tm/dart/lib/feature/secrets/` (34 files), haskell under
`.sdk/tm/haskell/src/feature/secrets/{sekreto,plugin}` (40 files), lean under
`.sdk/tm/lean/src/feature/secrets/{sekreto,plugin}` (38 files). Every file
keeps the `VENDORED:` provenance header naming its upstream tag. A project
that turns the feature on in its own model —

```
main: kit: feature: secrets: { active: true plugin: vault: active: true }
```

— gets exactly the plugin definitions its active groups name, the inactive
groups' files trimmed from the tree, the secrets suite registered, and a
`secrets()` accessor on the SDK. A project without the feature, or with it
`active: false`, generates exactly as before.

**The feature MODEL is sdkgen's, not this package's.**
`model/feature/secrets.aontu` in `@voxgig/sdkgen` carries the `path` lists and
the `def: dart:`, `def: haskell:` and `def: lean:` maps; packs consume core
feature models rather than copying them. The dart and lean entries ship from
4.10.0 on and the haskell ones from 4.60.0; `engines.sdkgen` here requires
`>=5.13.0`. Against an sdkgen without a target's entries the feature emits no
plugin definitions for it, and that target's secrets test says so by name.

**Haskell links OpenSSL for a group that needs it.** sekreto's haskell
plugins reach the network through `tls.c`, and the mini vault through
`minivault.c`. A generated SDK carries one of them only when a group on needs
it, its provenance header rewritten as C comments, and both the Makefile and
the cabal manifest compile it and link the OpenSSL libraries it needs
(`-lssl -lcrypto` for `tls.c`, `-lcrypto` for `minivault.c`). The cabal
manifest also names the secrets modules the build compiles and the boot
packages they import. Secrets on with no group, off, or absent: no C, and the
build takes the GHC boot libraries alone.

**Lean builds through make.** A plugin GROUP (vault, aws, ...) binds libcurl
through two sdkgen-owned C stubs under `src/feature/secrets/ffi/`. Lake TOML
cannot compile C, so `make ffi` uses the system compiler and writes a link
response file that the lakefile reads — which means a plugin-bearing lean SDK
is built and run with `make build`, `make test`, `make exe EXE=secrets`, not
bare `lake exe`, which fails at link. Secrets on with no group, off, or
absent: no libcurl, and the target's zero-dependency promise holds.

**A lean build warns only in vendored files.** sekreto's, plugin's and
omni's Lean ports use names the Lean release a generated SDK pins
deprecates: `String.mk` and `List.asString` for `String.ofList`,
`String.dropRight` and `String.dropRightWhile` for `String.dropEnd` and
`String.dropEndWhile`, and `String.trim` and `String.Slice.trim` for their
`trimAscii`. A vendored file is never edited here, so those warnings stay
until upstream renames them and a resync brings the change. Every other file
of a generated lean SDK builds without a warning.

**Vendoring is tag-pinned and guarded.** `vendor/routes.json` is this pack's
own route table — which upstream file, from which repository at the shared
tag, lands where, and how it is adapted on the way in. `make vendor` executes
it, stamping each file's `VENDORED:` provenance header and recording a sha256
in `test/vendored.json`; `make vendor-check` verifies without writing, and
`test/vendored.test.js` runs that same check under `npm test`, so an edited or
stale vendored file fails the suite. sdkgen's own route table records dart,
haskell and lean as excluded precisely because they need a route root here —
this is it. Resyncing is a tag bump in `routes.json` followed by `make
vendor`, not a hand copy. `make vendor-audit` lists what upstream ships, in
a directory a route draws from, that no route takes and no `ignore` pattern
in `routes.json` excuses; a write run deletes a vendored file no route
produces any more.

## Moving a project from 0.23 to 0.24

0.24.0 needs `@voxgig/sdkgen` 5.14.0 or later, so update sdkgen first. It gives the
three targets what sdkgen's own targets do from that version. The first four entries
change what a call sends, and can ask you for an edit. Each entry names its targets:

- **`dart`, `haskell` and `lean`: `paging` asks under the names that an endpoint
  declares.** The first request of a list now carries a page number only where the query
  or the body of its endpoint declares one. Every list that takes no cursor was sent
  `page=1`, and a server that checks its parameters refused the call. A model that
  apidef 11.10.0 or later wrote also states what an endpoint calls its cursor, its page
  number and its page size, and whether it counts its pages from zero. `paging` now
  follows it: an endpoint that calls its cursor `pageToken` is asked `?pageToken=t1`,
  where it was asked `?cursor=t1`. A server that ignored the old name sent its first page
  again, and the walk ended there. It now goes on to the last page, so a program can send
  more requests and read more records than before. The options `param.cursor`,
  `param.page`, `param.limit` and `start` have no default any more. One that you set
  still wins, and the client's options hold it only then. If your server needs a page
  number that its definition leaves out, set `start` to 1.
- **`dart`, `haskell` and `lean`: a `deepObject` goes out in brackets.** Where the API
  declares a query parameter with this style, only a map of plain values went out in
  brackets. A list went out as `q=x&q=y`, and a map inside the map as its JSON text,
  `q[a]={"b":1}`. A server that reads brackets can read neither. They now go out as
  `q[]=x&q[]=y` and `q[a][b]=1`, and a list that holds maps as `q[0][a]=1&q[1][a]=2`. A
  null or an empty map inside such a value sends nothing. One list stays as it was: a list
  of plain values under one of the names, `range[hp]=500,1000`. To see whether your API
  declares the style, search `.sdk/model/entity` for `deepObject`. If a server of yours
  reads the old text, let it read the brackets, or take the style out of its definition.
- **`dart`: a call fails for an argument that was given without its `await`.** A `Future`
  in place of the match of a `list` was read as a match that holds nothing, so the call
  asked for every record. It now fails before it sends anything, with the code
  `request_param_encode`, and its message names the argument and the type: `the value of
  "match" has no text (Future<Map<String, String>>)`. So does a `Future` in place of the
  data or the headers of a call, and so does a function or an object of a class without a
  `toJson`. Add the `await`. In `haskell` and `lean` the compiler refuses such a call.
- **`haskell`: a name that a call gives without a value is left out of the request.** An
  update with `("note", VNoval)` sent `"note":null`, and many servers clear a field that
  they receive as null. The request now holds no `note`, so the server keeps the field.
  If a program of yours clears a field in this way, give the name a `VNull`.
- **`dart`, `haskell` and `lean`: a next link that repeats a name is followed with each of
  its values.** For a link such as `?type=a&type=b`, the request for the next page carried
  `type=b` alone, so the server filtered the later pages by that value.
- **`dart`, `haskell` and `lean`: an argument that is `.` or `..` is refused only where a
  path holds it.** There it would name another route. An argument of a GraphQL operation,
  and a parameter that stands in the query of a raw request, were refused as well. They now
  go out.
- **`dart`, `haskell` and `lean`: in test mode, a list that an `update` gives replaces the
  stored one, and a map is merged with the stored one name by name.** `dart` joined the two
  lists item by item: with `['a', 'b', 'c']` stored, `['x']` left `['x', 'b', 'c']`.
  `haskell` and `lean` replaced the whole map, so a name that the call left out was lost.
  The same holds for a `patch`, and for a `create` whose action names a stored record. A
  test that expects the old record has to expect the new one.
- **`haskell`: in test mode, a record is found again when a call gave one of its names
  without a value.** The mock stored such a name as `VNoval`, and no later call found the
  record by its id. The mock now leaves the name out of a new record, and an `update` that
  gives one keeps the stored field.

## Moving a project from 0.22 to 0.23

0.23.0 needs `@voxgig/sdkgen` 5.13.0 or later, so update sdkgen first. It gives the
three targets what sdkgen's own targets do from that version. The first three entries
change what a call sends, and can ask you for an edit. Each entry names its targets:

- **`dart`, `haskell` and `lean`: a call that fits two endpoints goes to the one that
  asks for more.** An accounting API, for example, deletes a payment with
  `DELETE /payments/{id}`, and undoes the match of a payment and an invoice with
  `DELETE /reconcile`, which requires an `id` and a `type` in its query. A `remove`
  that gave both deleted the payment. It now undoes the match. The same holds where a
  call names a record by the field that holds its identity, such as `sku`, and another
  endpoint requires that field in its query. Few APIs have such a pair of endpoints. To
  see whether yours does, search the generated config for the word `unless`: it is in
  `lib/Config.dart`, `src/SdkConfig.hs` or `src/SdkConfig.lean`. If a program of yours
  gives the further argument and means the other endpoint, leave that argument out.
- **`dart`, `haskell` and `lean`: a list or a map inside another goes out as its JSON
  text.** In a path, a query, a header and a cookie, the inner one went out as a text
  such as `{b:1}` or `[x,y]`, and in a query of `lean` as `[object Object]` or `x,y`. No
  server can read those back. It now goes out as `{"b":1}` or `["x","y"]`. Where the API
  declares a query parameter as a `deepObject`, a list of plain values under one of its
  names goes out as its items: `range[hp]=500,1000`, where `dart` and `haskell` sent
  `range[hp]=[500,1000]`. If a server of yours takes the old text apart, let it read the
  new one.
- **`dart`: a call fails for a value that has no text.** A function, a file, a stream
  or an object of a class with neither a `toJson` nor a `toString` of its own went out
  in a path, a query, a header or a cookie as what Dart prints for it, such as
  `Instance of 'Money'`. The call now fails before it sends anything, with the code
  `request_param_encode`, and its message names the place and the type:
  `the value of "id" has no text (Money)`. So does a raw request, and `retry` repeats
  neither. Look for an object given as an id, and pass its text or give its class a
  `toString`. Look also for a function among the arguments of a call, such as a
  callback that the API ignores, and leave it out. `haskell` and `lean` take only
  values of the SDK's own type, so nothing changes there.
- **`dart`: an object with a `toString` of its own is that text in more places.** It
  was so in a URL and in a header. Test mode now finds the record that such an id
  names, and the client's `params` option and an argument of a GraphQL operation read
  it so.
- **`lean`: a header whose value is blanks alone goes out with an empty value.** `curl`
  left it out of the request.
- **`dart` and `haskell`: in test mode, a null that an `update` gives clears the
  field**, as on a server. `dart` kept the stored value, so a test that expects it has
  to expect a null. In `haskell`, a `load` after such an `update` did not find the
  record.
- **`dart`, `haskell` and `lean`: the README of an API with custom actions.** In `dart`
  and `haskell` the tutorial took the first entity, and stopped at the client where
  each call of that one names an action. It now takes the first that a plain call
  reaches. Where the API has custom actions alone, the tutorials of `haskell` and
  `lean` showed a program that does not compile, and the raw request that `dart` and
  `haskell` show for test mode left a name in its path without a value. Both are
  repaired.
- **`dart`, `haskell` and `lean`: the generated tests find an operation to call in any
  API.** Where each operation needs a query argument or an action, the secrets tests of
  `haskell` and `lean` failed, and in all three the sweep for leaked credentials could
  call nothing. A suite that still finds nothing to call says so by name.

## Moving a project from 0.22.0 to 0.22.1

Generate a `dart` or `haskell` SDK again to get one correction to its test mode. It
needs no newer generator, and no program needs an edit.

In test mode, a record that a program created was lost where the test had seeded
nothing for that entity. The `create` returned the record with its id, and a `load`
or a `list` after it did not find it. The client now keeps the record, as it does in
every other target. A test no longer has to seed an empty map for each entity that
it creates. One that expects the old result, an error from that `load` or a `list`
that is empty, has to expect the record.

## Moving a project from 0.21 to 0.22

With `exchange.active`, the `secrets` feature sends a long-lived credential to a
token endpoint and gets a short-lived access token. 0.22.0 changes which refresh
token an SDK sends there. That request also has one name now, a refresh, in the
feature's code, its documents and its tests. The last entry is about another
change, to a body that is a number or a boolean. Each entry names its targets:

- **`dart`, `haskell` and `lean`: a new refresh token takes the old one's place.**
  Some endpoints answer with a new refresh token beside the access token. The SDK
  dropped the new one and sent the first one again, so an endpoint that takes each
  refresh token once refused the second refresh. The SDK now sends the new one at
  its next refresh. It reads the field that `exchange.request` names, or else
  `refresh_token`, and only where that name holds `refresh`. An exchange that sends
  another kind of credential, such as an API key in the field `api_key`, sends the
  same value each time, as before.
- **`dart`, `haskell` and `lean`: the SDK holds the new token in memory only.** It
  writes it to no store, so a new client starts from the token that your store
  holds. If your endpoint refuses a refresh token once its successor has been used,
  give each process a refresh token of its own. Store each new one as the endpoint
  returns it: every answer of the endpoint passes through a transport that you give
  the client, `system.fetch` in `dart` and `haskell` or the one of
  `SdkRuntime.mkClientWith` in `lean`. With `cache` off, a store that changes its
  token has the changed one sent next.
- **`haskell`: calls at once share one refresh.** Calls on several threads of one
  client that need a new access token take the token of one refresh, or its error.
  Before, each of them could refresh a token of its own. If a test of yours counts
  the requests to the token endpoint while calls run at once, expect fewer.
- **`haskell` and `lean`: the count of refreshes is `refreshes`.** It was
  `purchases` in the `secrets` record of the client's `track`.
- **`dart`, `haskell` and `lean`: a secrets test prints new text.** A script of
  yours that reads one of these lines looks for `after a refresh: N` in `secrets:
  401 bare with a resolved credential: N,`, and for `refreshed N token(s)` in the
  lines that begin with `secrets: client credentials grant` or `secrets:
  exchange.url`. The line that begins with `secrets: re-placed N` goes on with
  `refreshed token(s)`.
- **`dart`, `haskell` and `lean`: the private names changed with it**, such as
  `_refreshNow` in `dart`. An SDK that keeps an edited copy of the feature takes
  them in the merge that `package update` makes.
- **`haskell`: a body that is a number or a boolean goes out as its text.** Where an
  operation declares a body of a type other than JSON, a transport given as
  `system.fetch` found the number or boolean itself in the `body` of the fetch
  definition, as it did for a `direct` request. It now finds the text, such as `42`
  or `true`, so one that reads a number there has to read text. What `prepare`
  returns holds that text too.

## Moving a project from 0.20 to 0.21

0.21.0 needs `@voxgig/sdkgen` 5.11.0 or later, so update sdkgen first. It gives the
three targets what sdkgen's own targets do from 5.10.0 and 5.11.0. The first four
entries can ask you for an edit. Each entry names its targets:

- **`dart`, `haskell` and `lean`: an error of a GraphQL server has the code of its
  kind.** A missing record that GitHub reports as `NOT_FOUND`, a refusal such as
  `ACCESS_DENIED`, and a rate limit that Shopify reports as `THROTTLED` all had the
  code `request_graphql`. They now have `request_notfound`, `request_auth` and
  `request_ratelimit`. A program that looks for one of them under
  `request_graphql` must look for the new code. An error whose kind the SDK doesn't
  know keeps it.
- **`dart` and `haskell`: a raw GraphQL request that fails gives the code of its
  failure.** The `err` of `graphql` was a bare `Exception` in `dart`, and is now the
  SDK's own error, a `DemoError` in an SDK named `Demo`. In `haskell` it was a text,
  and is now a map of `code`, `message` and `status`, so a program that reads the
  text reads `message` instead.
- **`haskell`: a number goes out in a URL and in a header as JavaScript writes it.**
  `1e21` went out as `1000000000000000000000` and now goes out as `1e+21`, and
  `0.0000001` as `1e-7`. A whole number past 2^53, which is rounded in any case,
  ends in zeros where it ended in other digits: `9223372036854776000` in place of
  `9223372036854775808`. Every number between those bounds goes out as before.
- **`dart`, `haskell` and `lean`: test mode finds the record of a custom action.** In
  some APIs a call that names an action with `$action` found no seeded record. A call
  now acts on the record that its `id` names: a `load` and a `list` answer it, an
  `update`, a `patch` and a `create` write into it, and a `remove` leaves it. The
  record no longer holds the `$action`. Change a test that expects otherwise.
- **`dart` and `haskell`: the error of a raw request has the status of its answer.**
  The `err` of `direct` and `graphql` gave -1 although the server had answered. It is
  now the status that the result has. A request that got no answer still gives -1.
- **`haskell` and `lean`: an error says whether the record is missing.** Ask
  `errNotFound` of it, and in `haskell` `errStatus` for the HTTP status, which only
  the error's `result` had. `dart` has both, as `err.notFound` and `err.status`.
- **`dart`, `haskell` and `lean`: the documents say more.** Each README says what an
  error holds, and, for a GraphQL API, which codes tell a rate limit from a missing
  record. Each REFERENCE lists the custom actions and how a call names one. For a
  GraphQL API, `dart` and `haskell` show how to send a document of your own, in
  place of a path that no such API has.
- **`dart`, `haskell` and `lean`: the tests of a GraphQL SDK pass.** In each target
  one test expected the requests of a REST API, so `make test` failed for an SDK made
  from a GraphQL schema. The SDK itself was right.

## Moving a project from 0.19 to 0.20

0.20.0 needs `@voxgig/sdkgen` 5.9.0 or later, so update sdkgen first. It gives
the three targets what sdkgen's own targets do from that version. Read the
first four entries if a `dart` program passes dates, enums or other types of its
own, and the later ones on hooks and on `system.fetch` if your project has either:
they can ask you for an edit. Each entry names its targets:

- **`dart`: a call sends each value in the form that JSON has for it.** A date, an
  enum, a set or an object of a class of your own went out as its printed text,
  such as `2026-01-02 03:04:05.000Z`, `Level.high` or `{1, 2}`, and no error said
  so. A `DateTime` now goes out as ISO 8601 text, an enum as its name, a `Set` or
  another `Iterable` as a list, an object with a `toJson` as what that gives, and
  an entity of the SDK as its data. This holds in a body, a path, a query and a
  header, and in the client's own `headers`, `params` and server variables. Check
  the records that such a program wrote before. A `DateTime` in local time states
  no offset, so call `toUtc()` where the API expects a moment in time. The SDK's
  data types now have a `toJson`, so an operation takes one as its data. The
  generated REFERENCE lists the types under "Values a call takes".
- **`dart`: a hook finds those forms too.** `ctx.reqdata` and `ctx.reqmatch` hold
  the text of a date and not the date. A hook or a feature of your own that reads
  the type there needs an edit.
- **`dart`: a body with a value that has no JSON form is refused.** The call fails
  with the code `request_body_encode` before anything is sent, and the message
  names the place, as in `the value of "items.0.v" has no JSON form`. `retry`
  doesn't repeat it. A map that holds itself is refused so too.
- **`dart`: `direct` and `prepare` read every kind of map.** They dropped a
  `query`, `params` or `headers` that was no `Map`, and no error said so. Each can
  now be a map with keys of any type or a list of pairs, and the query a text as
  well, such as `a=1&b=2`. Anything else fails with the code
  `request_args_invalid`.
- **`haskell`: a raw request no longer drops an argument that is no map.** A
  `query`, `params` or `headers` of another type was dropped, and no error said so.
  A query given as text now goes out, after the one in the path. Anything else but
  a map fails with the code `request_args_invalid`.
- **`dart`, `haskell` and `lean`: a list in a path or a header goes out as its
  items**, with commas between them, such as `a,b`. A map goes out as its names and
  values in turn. In a path, `dart` sent the printed text of a list, `lean` encoded
  the commas, and `haskell` left the place empty. In a header, `dart` sent the
  printed text, `lean` left the header out, as it did one given as a boolean, and
  `haskell` gave your `system.fetch` the list itself, as it did a number or a
  boolean. An empty list fills nothing, so a call that gives one for a path
  parameter fails with the code `url_param_missing`.
- **`dart` and `lean`: a null inside a list or a map of a query goes out as an
  empty value.** The items `a`, null and `b` under the name `q` go out as
  `q=a&q=&q=b`. `dart` sent the text `null` in its place, and `lean` sent `null` in
  a list and `undefined` in a map. To send nothing for such an item, leave it out
  of the list.
- **`dart`, `haskell` and `lean`: a GraphQL input object holds only the names that
  are its own.** Where a mutation takes the id beside the input, an update of the
  issue `i1` sent the id in both, `{"id":"i1","input":{"id":"i1","title":"T"}}`,
  and a GraphQL server refuses an input with a name it does not declare. A name
  that another variable takes now stays out of the input.
- **`haskell`: text outside ASCII goes out in a URL as its UTF-8.** A `load` of the
  id `café` asked for `/planet/caf%E9` and now asks for `/planet/caf%C3%A9`, which
  is what a server reads as `café`. It is the same in a query and in a cookie.
  Check the records that such a program changed or deleted.
- **`haskell`: a `list` makes the entity of each record once.** It made each twice
  and dropped one, so a hook of yours at `PostConstructEntity` ran twice for each
  record. It now runs once.
- **`haskell` and `lean`: the cache tells such headers apart.** Two calls that
  differed only in a map in a header, or in `haskell` only in a list, shared one
  answer.
- **`haskell`: a body that is a list goes out as JSON.** Your `system.fetch` was
  handed the list, and now gets its text, as it does for a map. One that wrote the
  JSON of a list itself no longer needs to.
- **`dart` and `haskell`: a text goes out in quotes where the endpoint declares a
  JSON body**, since that is its JSON. Such a text went out as given. One for an
  endpoint that declares another type still does.
- **`haskell`: a failure while an event stream is read fails the call.** Where the
  `json` of your `system.fetch` failed on an answer sent as an event stream, the
  call returned the text as its record, and the failure was lost. It now fails with
  the code `response_body_read`. Only a text that is no JSON still becomes the
  record. In `dart` it was so already.
- **`dart`, `haskell` and `lean`: a record is its answer's own value.** The SDK
  copied each answer to read the record out of it, and no longer does. So a hook
  that writes into the `resdata` of a result writes into the `body` of that result
  as well. A transport that gives one value for several answers now shares it
  between their records: have it give each answer a value of its own.
- **`haskell`: `eDataGet` gives a copy of an entity's data, and `eDataSet` takes
  one**, as in sdkgen's own targets. A program that wrote into the map from
  `eDataGet` to change the entity now hands it to `eDataSet`.
- **`haskell` and `lean`: the generated README says what becomes of a large whole
  number**, which this version does not change. [Whole numbers past
  2^53](#whole-numbers-past-253) has the numbers that go out. In test mode,
  `haskell` now finds a record by an id given as a number of 17 digits or more.

## Moving a project from 0.19.0 to 0.19.1

If your SDK uses the `idempotency` feature in `haskell` or `lean`, generate it
again, then update the programs that use it. No program needs an edit.

With that feature on, an SDK sends an `Idempotency-Key` with each write. A server
that knows such keys answers a second write under a known key with the first
one's answer. In these two targets two runs of a program sent the same keys:
`haskell` drew them from a generator that every program started from the same
number, and `lean` counted them, `k1`, `k2` and so on. A `create` then returned a
record of an earlier run: nothing was created, and no error said so.

Each key now comes from the system's random source and has 24 hex digits, as in
every other target. So do the ids that `clienttrack` sends, which repeated in the
same way: `s-` or `r-`, then 18 hex digits. `dart`, whose keys the system already
seeded anew in each run, reads that source too. A `keygen` or an `idgen` of your
own is called as before.

If you ran such a `haskell` or `lean` program more than once, check the records it
was to create. A server keeps a key for some time, often a day, and the first
writes of a program that started again within that time may be missing.

## Moving a project from 0.18 to 0.19

0.19.0 gives the three targets what sdkgen's own targets do from 5.7.0 and
5.8.0. It needs no newer generator: `@voxgig/sdkgen` 5.4.0 and `@voxgig/apidef`
9.0.0 or later still serve, and a change that comes with sdkgen 5.7.0 says so.
Read the first four entries if a program gives the SDK a transport of its own, or
a test of yours uses test mode: they can ask you for an edit. A caller, a
project's own code and a test run can see the other changes too, each in the
targets it names:

- **`haskell` and `lean`: a transport finds its deadline in milliseconds.** The
  `timeout` that the fetch definition carries was in seconds in these two targets,
  and is in milliseconds now, as in `dart` and in sdkgen's own targets. The
  `timeout` feature puts it there, and so does the `secrets` feature where it
  refreshes a token. A program that gives a transport of its own, as
  `system.fetch` in `haskell` or to `SdkRuntime.mkClientWith` in `lean`, and
  reads `timeout` there now divides it by 1000 where it needs seconds. Left as
  it is, such a program takes a deadline of 30 seconds for one of more than eight
  hours.
- **`dart` and `haskell`: an answer that names no `body` is read by its `json`.**
  Where a `system.fetch` left `body` out, an operation returned an empty record
  and no error, while `direct` returned the data. Both give the data now. A
  `system.fetch` that leaves `body` out to say there is nothing to read, and still
  gives a `json`, passes a null `body` instead: `null` in `dart`, `VNull` in
  `haskell`.
- **`dart` and `haskell`: a `json` that fails gives one error.** An operation and
  `direct` report it by the same code: `request_status` where the status is no
  success, `response_json_invalid` or `response_content_type` where the body is
  not JSON, and `response_body_read` where it could not be read. An error of the
  SDK's own that `json` raises stays as it is. A program that catches what the
  `json` of its own `system.fetch` raises reads the error's code instead.
- **`dart`, `haskell` and `lean`: test mode compares a call with the endpoint it
  takes.** An operation can have several, such as `GET /books` and
  `GET /authors/{author_id}/books`, and the mock compared each call with one of
  them. So a `list` or a `remove` by one author reached the books of another. A
  record that holds another `author_id` is now left out, and one that holds none
  is found as before. An id is compared as text, whichever of the call and the
  record holds it as a number, and a seed that says what its route's own
  parameter holds keeps it. A mock record no longer holds the `$body` of the call
  that wrote it. In `lean`, a `load` that finds no record now fails with the
  status 404, as it does against a server, where it returned no value. A test
  that reads a record through a parent other than the one its seed names needs the
  seed or the expectation corrected.
- **`dart`, `haskell` and `lean`: an event stream reaches the caller as its
  text.** A server can answer with a `text/event-stream` where the API declares
  JSON, as a chat API does when a request sets its `stream` field. Such a call
  failed with the code `response_content_type`. It now returns once the server has
  ended the stream, and its record holds the text under `$body`. `direct`, which
  `dart` and `haskell` have, gives the text as its `data`. A `list` still fails,
  because a stream is no list of records. A text longer than the `limit.buffer`
  option, which is 16 MiB unless the client sets it, fails the operation with the
  code `response_too_large`, and so does JSON sent under this type. `dart` and
  `lean` stop reading there and close the connection. `haskell`, where the
  transport is yours, measures the text it is given.
- **`dart`, `haskell` and `lean`: a page walk ends where the list ends.** The
  `paging` feature reads the cursor, the next link, the total and the count of
  pages where the API's definition puts them, and sends a cursor or a page number
  in the place the endpoint declares for it. It goes on where an answer only
  counts its pages, as in `meta: { page: 1, totalPages: 3 }`, and follows a next
  page given as an object by its `href`, `url` or `uri`. It took the first page
  for all of such a list. It asks for each page once, so a program that calls for
  as long as `hasMore` is true no longer goes round without end. Where the server
  says that another page exists and gives nothing new to ask for it with,
  `hasMore` is false and the record holds `unreachable: true`. [sdkgen's upgrade
  guide](https://github.com/voxgig/sdkgen/blob/main/docs/how-to/upgrade-the-generator.md)
  lists each rule, under 5.7.0 and 5.8.0.
- **`dart` and `haskell`: the `timeout` feature covers the body of an answer.** A
  `system.fetch` can return before its `json` has the body, and the deadline ended
  there. A call whose body comes later than `ms` now fails with the code
  `timeout`. Set a larger `ms` where an API takes that long, as one that answers
  with an event stream often does. `haskell` does not interrupt your function, so
  such a call fails once the body is there.
- **`dart`: gzip data that breaks off is an error.** Where a connection dropped
  inside a compressed answer, the part that had come was read as all of it. The
  call now fails, as it did for an answer shorter than its stated length. [An
  answer that breaks off](#an-answer-that-breaks-off) says which breaks go
  unreported.
- **`haskell` and `lean`: JSON after a byte-order mark is read.** Some servers
  begin a JSON body with one, and the call failed with the code
  `response_json_invalid`. `dart` read it already.
- **`dart`, `haskell` and `lean`: a write without a body states no
  `Content-Type`.** 0.18.0 did this for a `DELETE`. A `POST`, a `PUT` or a `PATCH`
  without a body now does the same, since some servers refuse an empty body that
  is declared as JSON. A type that the call passes in its own `headers` still goes
  out.
- **`dart`, `haskell` and `lean`: a feature keeps its last 1000 records.** The
  lists that `retry`, `telemetry` and `netsim` keep of what they did grew for as
  long as the client lived. A program that reads more of them raises the feature's
  new `max` option. `haskell` and `lean`, whose `retry` only counted, now list its
  retries. In `dart`, `audit` and `debug` take a `max` below zero as zero, which
  keeps no record, where it failed the client's first call.
- **`dart`, `haskell` and `lean`: the cache holds at most 32 MiB of text.** Its
  new `size.max` option sets another bound. The oldest entry goes first, and a
  body longer than the bound by itself is not stored. In `dart` and `haskell` each
  answer from the cache is a value of its own, so a program that changes one no
  longer changes what the next call gets. `size.max`, and the `max` of the three
  features above, come with sdkgen 5.7.0. With an earlier one the bounds hold, and
  a client that sets either option is refused.
- **`dart`, `haskell` and `lean`: the cache answers beside `clienttrack` and
  `telemetry`.** Each writes a header whose value is new for each call, and the
  key of the cache covered it, so no call was ever answered from the cache. An
  answer from the cache sends no request, so its request id is in no log of the
  server.
- **`dart`, `haskell` and `lean`: `retry` gives up at once on what the SDK itself
  refuses**, such as a write that the GET-only guard blocks. It tried again until
  its attempts ran out. A connection that fails is tried again as before.
- **`dart`, `haskell` and `lean`: `cost` reads a price only from the API's own
  answer.** Where a redirect took the request to another origin, that origin could
  set the price of the call. In `haskell` and `lean`, the `url` of your
  transport's answer says where it came from.
- **`dart`, `haskell` and `lean`: a feature has your model's settings wherever its
  switch is.** A project can move the switch of a feature, such as
  `feature.retry.active` to `repeat`. A client that set only the moved switch ran
  the feature with the generator's defaults, and left out what your model sets.
- **`dart` and `lean`: an entity can have the name of a type or a word of the
  language.** An SDK with an entity such as `string`, `list` or `future` in
  `dart`, or `type`, `prop` or `sort` in `lean`, did not compile. Its accessor in
  `dart` now ends in an underscore, as in `client.String_()`, and so does its
  namespace in `lean`, as in `Type_.load`. A `dart` data type of a name that the
  SDK uses ends in `Type`. An SDK that compiled before keeps its names.
- **`haskell`: a small fraction in a URL goes out in digits.** A value of `0.05`
  in a path or a query went out as `5.0e-2`.
- **`lean`: a `HEAD` waits for no body.** An operation sent as a `HEAD` failed at
  its deadline where the answer stated a length.
- **`lean`: a client can be made inside a `scope`.** Where the first client of a
  context was, the next one failed with `a node handle was used after the scope
  that made it ended`.
- **The generated tests pass on more projects.** Four of them failed on an SDK
  with nothing wrong in it: `dart`'s test of an entity that is updated and never
  created, where its route names the id after the entity; `haskell`'s test that a
  client refuses an option its SDK does not declare, where `test` is the
  project's only feature; and in all three targets, the sweep that sends a file,
  where the file's endpoint requires a header or a query argument, and a test
  that makes a live client, where the address of the API's server names a
  variable without a default. If your project changed its copy of such a test to
  get past this, take the change out.

## Moving a project from 0.17 to 0.18

0.18.0 gives the three targets what sdkgen's own targets do from 5.5.0 and
5.6.0. It needs no newer generator: `@voxgig/sdkgen` 5.4.0 and `@voxgig/apidef`
9.0.0 or later still serve, and a change that comes with sdkgen 5.6.0 or apidef
11 says so. A caller, a project's own code and a test run can see these changes,
each in the targets it names:

- **`dart`, `haskell` and `lean`: a credential you set yourself goes out where
  the client places none.** An application can set the header, the cookie or the
  query parameter that its API takes the credential in, such as `Authorization`,
  in the client's `headers` or `params` option. Where the client places a
  credential, yours gives way to it. Where it places none, because it holds none
  or `auth.active` is `false`, yours goes out as set, and the message of a `401`
  to it names no option that is not set. The client removed such a cookie, such
  a parameter and a header written in lower case, and sent a header in any other
  spelling beside its own credential. A header's name has no case now, while a
  cookie's and a parameter's have one. The value is registered as a secret, so
  no error or log line shows it.
- **`dart`, `haskell` and `lean`: what a call passes itself is left as it is.** A
  call can pass the credential itself: as a header or a cookie in the `headers`
  of its control, as a header or a cookie argument that its operation declares,
  and in `dart` and `haskell` in the `headers` or the `query` of `direct`. It now
  goes out in place of the client's, whether the client holds one or the
  `secrets` feature resolves one, and the client refreshes no token when the API
  refuses it. A query argument that the operation declares still gives way to the
  client's credential, since the types and the README asked for one on every
  call. `direct` and `prepare` leave the `query` map you pass them as it is.
- **`dart`, `haskell` and `lean`: one header of a name goes out.** The client's
  `headers` option replaces a default header of the project's whatever the case
  of either, and in `dart` and `haskell` the `headers` of a direct call replace
  the client's in the same way. Two spellings of one name both went out. One
  `cookie` header goes out too, with your cookies and the client's.
- **`dart`, `haskell` and `lean`: a path keeps the query it holds.** The route of
  an operation can hold a query, and so can the `path` of `direct` and `prepare`
  in `dart` and `haskell`. The request's own parameters now follow it, where they
  started a second query with another `?`, and a fragment ends the URL. A server
  URL with nothing after its host takes a `/`, as a URL is sent.
- **`dart`: a path parameter is filled at every place the route names it.** A
  route such as `/authors/{author_id}/books/{author_id}` took its value at the
  first place alone, so each call to it was refused with `url_param_missing`.
- **`dart`, `haskell` and `lean`: a request without a body says so.** A `DELETE`
  without one no longer states the client's `Content-Type`, since some servers
  refuse an empty body that is declared as JSON. One that the call passes in its
  own `headers` still goes out. In `dart` and `lean` a `POST`, `PUT` or `PATCH`
  without a body states `Content-Length: 0`, since some servers answer `411` to
  one that states no length. In `haskell` the function you pass as `system.fetch`
  sends the request, and states it.
- **`dart`, `haskell` and `lean`, with sdkgen 5.6.0 and apidef 11: an argument
  has the name its API declares, and an operation that declares no body sends
  none.** apidef 11 names a query, header or cookie argument as its parameter is
  declared, such as `pageSize`, `page[size]` or `X-Request-Id`, where apidef 9
  and 10 wrote `page_size` and `x_request_id`. Once apidef has moved, change
  every call that passes one, since a client sends an earlier name as a parameter
  or a field that the API does not know. A `POST`, `PUT` or `PATCH` whose
  definition declares no body sends one only for a name beyond its arguments.
  [sdkgen's upgrade guide](https://github.com/voxgig/sdkgen/blob/main/docs/how-to/upgrade-the-generator.md)
  says how to move apidef, how to keep an earlier name, and what to do where the
  definition forgot a body.
- **`dart`: a type holds every field and argument.** One whose name is no
  identifier, or is a word that Dart keeps, had no member. It now has one made of
  its words, with a number where two meet: `page[size]` is `page_size`, or
  `page_size2` beside a `page_size`, `$filter` is `filter`, and `for` is `for_`.
  A comment gives the name on the wire, which `fromMap` and `toMap` read and
  write. The other members keep their names.
- **`dart`, `haskell` and `lean`: a path parameter that is `.` or `..` is
  refused.** The call fails with the code `url_param_invalid` and sends no
  request, as in every target of sdkgen's own. A URL takes such a value as a step
  to another path, so the call reached a route other than its operation's. A
  value with more in it, such as `a.b`, is sent as before.
- **`dart`, `haskell` and `lean`: an active `station` feature supplies the
  credential**, as an active `secrets` feature does: a project that requires its
  credential builds a client without one, and the message of a `401` names no
  option.
- **`dart`: a call that times out is charged to its operation.** The `cost`
  feature priced an attempt when its answer arrived, so a call that timed out
  had spent nothing, and its attempt was charged as a second call, under
  `_.direct`, when it landed. It is now charged to its operation at the
  deadline, at the price in `rates` or at `unit`, and an answer that arrives
  later changes nothing. With `overrun: 'deny'` such a call uses up its share of
  the budget.
- **`dart`: a wait ends with the call's deadline.** The simulated latency of
  test mode and of `netsim`, the queue of `ratelimit`, the backoff of `retry`
  and the chain of `secrets` waited on after the `timeout` feature had given up
  on the attempt, and then sent a request that nobody read, or wrote in the
  `explain` record of a call that had ended.
- **`dart`: `httpFetch` called directly sends another origin less.** Where a
  redirect names another origin, only `Accept` and `Content-Type` go with it: no
  client says which other header is a secret, and one under a name of its own
  went along. A `timeout` in the fetch definition now covers the whole chain of
  redirects, where each hop had one to itself. Neither changes a call that a
  client makes.
- **`lean`: test mode finds a record by the parameter its route names it by.** A
  route such as `/user/{user_id}/profile` names a profile by its user, and a
  `load` or a `patch` that gives only `user_id` found no record.
- **`lean`: no request reads a `.curlrc`.** curl read the one in the home
  directory of whoever runs the program, so a header, a credential, a redirect
  or an output file named there reached every request. What you want of it goes
  elsewhere now: a header in the client's `headers` option, a proxy in the
  `proxy` feature or in `https_proxy`, and a certificate file in
  `CURL_CA_BUNDLE`.
- **`dart`, `haskell` and `lean`: a test-mode example seeds the record its call
  reads**, under a key that is text and with an id of the type the model gives,
  so it runs as printed. An example that updates or patches names the record it
  changes. `lean`'s README shows a whole program.
- **`dart` and `haskell`: the documents say what the code does.** In
  `REFERENCE.md`, "Field Usage by Operation" marks each operation whose call takes
  the field, where it marked only one that gives the field a type or a need of its
  own, and "Features" switches on the features that start off, and no other. In
  `haskell`, that part lists the options of each feature too, and each example
  that lists records passes the parameters its operation requires.
- **`dart`, `haskell` and `lean`: a feature's required option is asked for only
  where the feature is on.** Where your model marks an option of a feature as
  required, such as `feature.retry.jitter`, a client that has the feature off is
  now made without it.
- **`dart`, `haskell` and `lean`: the generated tests and examples set each
  option your project requires.** They made clients without it, and each was
  refused outside test mode. A test sets a value of the option's type, or the
  record's `example` where sdkgen 5.6.0 generates. With that release the examples
  in the README and the reference set it too.
- **`dart`: the record of `retry` holds a masked error.** The message of a failed
  attempt can quote the URL of the request, and with it a key that goes in the
  query.
- **Tests without a credential skip where a feature supplies it.** Where your
  model starts the `secrets` or the `station` feature, the tests that build a
  client without its credential skip and name the feature:
  `keyless: skipped, the secrets feature resolves the credential`. They failed
  on an SDK with nothing wrong in it. If your project changed its copy of such a
  test to get past this, take the change out.
- **`dart`, `haskell` and `lean`: the runtime's helpers for a credential's name
  changed**, which only a feature or a template of your project's own can call.
  `ownNames`, `schemeNames`, `sentNames`, `dropCaller` and `registerCaller` give
  each name after the place it is sent in, a header, a cookie or the query. In
  `haskell` and `lean` they stand for `ownHeaders`, `setHeaderNames` and
  `carriedHeaders`, which are gone, as is `setCookie`. In `dart` they are
  exported from `utility/PrepareHeadersUtility.dart`.

## Moving a project from 0.16 to 0.17

0.17.0 needs no newer generator: `@voxgig/sdkgen` 5.4.0 and `@voxgig/apidef`
9.0.0 or later still serve. A caller, a project's own code and a test run can
see these changes, each in the targets it names:

- **`dart`: a request body is sent in UTF-8**, or in the charset its content type
  names. It was sent in Latin-1, so a body with a character outside that, such as
  `€`, failed with `Contains invalid characters`, and an `é` arrived as a byte
  that is no UTF-8. The `$body` of a raw request and the `body` of `direct` can
  also be a `Uint8List`, a `ByteBuffer` or a stream of bytes, sent as the bytes
  they hold. A `Uint8List` went out as a JSON list of numbers.
- **`haskell`: a client takes less time to create.** Its options were checked
  against every option a client can set, and are now checked against the ones
  this client sets. What is accepted and what is refused stay as they were.
- **`dart`, `haskell` and `lean`: a path parameter travels in the URL alone.**
  The body of a `create`, an `update` or a `patch` leaves out each parameter
  its path carries and the field that holds the record's identity, unless the
  definition's JSON body declares the name. Where the model does not say what
  the body declares, a parameter that is also a field of the record is still
  sent. A test that compares the whole body of such a call expects those
  properties gone.
- **`dart`, `haskell` and `lean`: the `log` feature honours its `level`.** Every
  hook logs at `info`, so `trace`, `debug` and `info` write one line per hook,
  and `warn`, `error`, `fatal` and `silent` write none. Any other name reads as
  `info`. The level was a label in `dart`, whose lines now all start with
  `[info]`, and the other two did not read it. It is the built-in logger's: a
  `logger` the caller supplies takes every record, whatever the level.
- **`haskell` and `lean`: the `log` feature has a built-in logger.** With the
  feature on and no `logger` supplied, `haskell` recorded nothing, and `lean`,
  whose options cannot carry one, kept the last record in `track.log`, as it
  still does. Both now write
  `name=log hook=<hook> op=<operation> spec=<method and path>` to stderr. Set
  `level` to `silent` where those lines are not wanted.
- **`dart` and `haskell`: `log` reports `SetMatch`.** It reported every other
  hook of an entity.
- **`dart`, `haskell` and `lean`: a route's trailing slash reaches the server.**
  Where an operation's route ends in a slash, as the routes of a Django API do,
  the path of its request ends in one too, unless the client sets
  `path.suffix`. The slash was dropped. A path given to `direct`, which `dart`
  and `haskell` have, keeps its own in the same way.
- **`dart`, `haskell` and `lean`: a followed link's path is sent as the server
  wrote it.** In the path of a next link that the `paging` feature follows, a
  double slash was sent as a single one, so `/v1//items?page=2` was asked for as
  `/v1/items?page=2`, and a slash at the end was dropped. Where the client's
  `base` names no host, as `/api` names none, the path now starts with one
  slash. In `lean` it could start with two, which reads as a URL on another
  host, and in `dart` and `haskell` it started with none.
- **`haskell`: what a transport throws is the operation's error.** An exception
  that a `system.fetch` raises fails the call with the code `request_fetch` and
  the operation's name in the message, and the `retry` feature tries the request
  again, as it does one the transport reports as failed. Such a call failed at
  once, with the code `unexpected` and no name. An asynchronous exception, such
  as the one `System.Timeout.timeout` sends, ends the call as before.
- **`lean`: `retry` tries again what a transport throws.** An error that the
  transport given to `SdkRuntime.mkClientWith` throws was caught outside the
  features, so `retry` did not see it.
- **`haskell` and `lean`: `throw: false` holds for every error.** With `throw`
  set to `false` in its control map, a call returns after an error that a hook
  threw, as it does after the SDK's own, and the map's `err` holds the error.
  Such an error was raised whatever the map said.
- **`haskell`: the caller can read that `err`.** It was left on a copy of the
  control map, so a call that failed under `throw: false` looked like one that
  found nothing. A `remove` that failed so marked its entity as deleted, and no
  longer does.
- **`haskell`: `eStream` reads the stream of a failed result.** Where a project's
  own feature puts a stream on such a result, its items are now yielded and no
  error is raised. The error came first. The `streaming` feature puts none on a
  failed result, which raises its error as before.
- **`dart`: an explain record of any map type is masked in place.** A record
  typed more narrowly than `Map<String, dynamic>`, such as `<String, Object>{}`,
  kept what the pipeline wrote in it, the credential included, and only the
  copy that replaced it on the control map was masked. The caller's own record
  is now masked too. It loses an entry whose masked value its type has no room
  for, and the control map then holds the whole masked copy.
- **`haskell` and `lean`: the `proxy` feature follows its options.** With
  `env` on, a `url` or a `bypass` left empty is read from `HTTPS_PROXY`,
  `HTTP_PROXY` and `NO_PROXY`, or from their lower-case spellings. `lean` read
  neither `env` nor `bypass`, and `haskell` took an empty `url`, the default,
  for a proxy: it never asked the environment for one, and marked each request
  handed to a `system.fetch` with an empty `proxy`. A client that sets `env`
  and reached its server directly now goes through the environment's proxy. In
  `lean`, which sends a request with curl, a host that the environment's
  `NO_PROXY` names no longer bypasses the `url` a client sets.
- **`lean`: the README says which options do nothing.** No feature of a `lean`
  SDK calls a function that an option holds, such as the `agent` of `proxy`, a
  clock or a sink. The options table lists them, and the text now says so.
- **`dart`, `haskell` and `lean`: test mode finds a record by a number.** A seed's
  keys are text, so `load({ id: 8 })` found no record seeded under `8`. A number
  is now also compared by its text. A record created with a number as its id is
  kept under it, where `haskell` did not keep it and `lean` gave it another id.
- **`dart`, `haskell` and `lean`: a seed keeps what it says beside the id.** The
  mock writes a record's key over the parameter that ends its route. It now
  leaves the seed's own value in place where the route takes `{id}` as well, as
  with `filename` in `/files/{id}/{filename}`.
- **`dart`, `haskell` and `lean`: the root README calls the entity sdkgen
  names.** Its quick starts call the first entity with a `list`, else the first
  with a `load`, else the first with any other operation. They called the first
  entity of all, so a quick start can move to another one, and it shows a
  `create`, an `update`, a `patch` or a `remove` where that entity does not
  read. `lean`'s stopped at the client it made, and now shows the calls.

## Moving a project from 0.16.0 to 0.16.1

0.16.1 needs no newer generator: `@voxgig/sdkgen` 5.4.0 and `@voxgig/apidef`
9.0.0 or later still serve. All three targets now send a set of security
schemes correctly in four cases where 0.16.0 did not:

- **A call's own header stands in only for a header.** A header a call sets
  under a scheme's name still takes the place of the client's credential
  under that name. A query parameter or a cookie of the same name is now the
  auth step's to place or clear, as on any other call, where 0.16.0 left it
  on the request.
- **Each value given in code reaches its own scheme.** The `secrets` feature
  keeps each credential given in code under its record's own name. Two
  records whose names meet as environment names, such as `key.one` and
  `key_one`, now keep a value each, where 0.16.0 sent one of the two values
  under both schemes.
- **A client credentials scheme asks for the scope its exchange declares**
  where its `scope` has an option of its own. The declared scope is now that
  option's default, so the token request carries it unless the client sets
  the option. 0.16.0 sent no scope there.
- **A set the chain resolves in part is asked again.** With the cache on, a
  resolution that left a credential of the set unsupplied is no longer held
  as complete: the next request asks the chain again, and a key that reaches
  the chain later goes out from then on. 0.16.0 held the first resolution,
  so such a key never went out. Both grants, client credentials and refresh,
  behave this way.

A scheme whose own name ends in `+`, such as `edge+`, was already chosen by
that name and never as `edge`; the new `bound` lane pins it in all three
targets.

## Moving a project from 0.15 to 0.16

0.16.0 needs `@voxgig/sdkgen` 5.4.0 and `@voxgig/apidef` 9.0.0 or later.
sdkgen 5.4.0 lists in the generated config the sets of security schemes an
API declares, and all three targets now send a set, as sdkgen's own targets
do from 5.4.0:

- **A client sends the set it holds a credential for.** It sends the set its
  `auth.scheme` option names, else the set the chosen server names, else the
  first set whose every credential option holds a value, else the first set.
  A client that sets only the option of a scheme other than the first now
  sends that scheme, where 0.15 sent no credential. A set of several schemes
  sends each of them.
- **Each scheme goes where the API declares it**, under its own name and with
  its own prefix, so `scheme_placement` is gone. `auth.name` and
  `auth.prefix` still apply to a set of one scheme; a client whose set holds
  several and that sets either is refused with `set_placement`.
- **`auth.scheme` names a set**: a scheme sent alone by its declared name,
  schemes sent together by their names joined by `+` in any order, or a kind
  that only one scheme has. `client` and `refresh` are the new kinds of an
  OAuth scheme that refreshes its token, which 0.15 called `bearer`, so a client
  that names such a scheme `bearer` is now refused with `scheme_unknown`, or
  sends another bearer scheme where the API declares one: name it by its
  declared name or by its new kind. `scheme_unknown` and `scheme_ambiguous`
  list the sets, and HTTP Basic counts as held only with both its values.
- **`hmac_inactive` refuses only where the project requires its
  credential.** Elsewhere a client whose set signs is built and sends its
  requests unsigned, and a `401` or `403` names the hmac feature, as
  [A 401 or 403 sent without a credential](#a-401-or-403-sent-without-a-credential)
  says.
- **The `secrets` feature asks for each credential of the set** by its
  option's id, and a set of several schemes refuses `feature.secrets.name`
  with `secrets_name`. A scheme that refreshes its token reads its own
  `client.id`, `client.secret` and `client.scope`, spends a `token` given in
  code first, and refreshes it at the exchange the definition declares for it.
  A refresh scheme asks the chain for its `refresh` record by its own id, then
  by the credential's name. A set with no scheme to place a refreshed token
  refreshes none, so a signing set's requests go out with the exchange on and
  nothing refreshed.

lean's construction errors carry the message alone, as before; dart and
haskell raise the codes named above.

## Moving a project from 0.14 to 0.15

Two changes in sdkgen's upgrade guide for 5.3.0 reach all three targets:

- **A value given where an option takes a map refuses the client.** `allow`
  and `clean` are maps that hold options with defaults, and a value of
  another kind given in place of one was replaced by a map of those defaults,
  so `allow: 123` built a client as if `allow` had not been given.
  Construction now refuses such a value where it used to accept it with
  defaults. dart and haskell raise `options_invalid` with the validation
  message that names the option, `Expected field allow to be map, but found
  integer: 123.`; lean's construction error carries the message alone.
  Beside `test: { active: true }`, a `feature` or a `feature.test` that is
  not a map was replaced by the switch that turns the mock on, and is now
  refused as well. A map given there is read as before, an empty one
  included, and `null` still reads as an option left out.
- **The `secrets` feature names its secret by the declared scheme with auth
  off.** With `auth: { active: false }` it named the secret `''`, so it could
  not seat a refresh token given as the `refresh` option: a client built with
  the refresh grant, auth off and no `name` refused every request with
  `sekreto: invalid name:`. The secret now has the same name with auth on or
  off. Auth off still means what it did: the feature asks the chain for
  nothing, refreshes no access token and retries no refusal. An SDK whose config
  declares no auth has no scheme to name the secret by. There an empty
  `name` names no secret, construction goes ahead, and a `refresh` given in
  code stays out of the chain unless `name` is set.

## Moving a project from 0.13 to 0.14

sdkgen 5.0.0 refuses to generate a target that does not declare `provides: {
option: 5 }`. All three targets declare it and read the option records of
5.0.0, so 0.14.0 needs that sdkgen, and a project updates both together. A
caller and a project's own code can see the changes sdkgen's upgrade guide
lists for 5.0.0, in all three targets unless one is named:

- **The credential option is named for its scheme**: `apikey` for an API key,
  `token` for a bearer token, and `username` and `password` for HTTP Basic in
  a header. A client refuses a credential option that no scheme reads with
  `option_unused`, and `apikey` or `secret` where another option took the key
  over with `option_moved`.
- **`auth: { active: false }` switches auth off.** A client given `auth: null`
  refuses it with `option_retyped`. `auth.in`, `auth.basic`, `entity` and
  `test.entity` are retired, refused with `option_retired`: the scheme in the
  model says where the credential goes.
- **Server variables go under `server.variable`**, and `server.name` chooses
  a named server.
- **An option whose type changed refuses its 4.x form** with
  `option_retyped`, naming the form to pass: the allow and clean lists and
  `feature.proxy.bypass` take lists, `clean.hint` and `clean.min` integers,
  and a latency a map of `min` and `max`.
- **Every refusal has the code and words of sdkgen's `ts` target**, among them
  `options_invalid` for a value the option spec refuses, `server_var_required`,
  and `feature_unknown` for an active feature the SDK does not generate. dart
  and haskell raise the code with the message. lean's construction errors
  carry ts's words without a code: each is an `IO.userError`, which holds a
  message alone.
- **`test.active` puts a client in test mode** as `feature.test.active` does,
  and switches the `test` feature on unless the caller sets
  `feature.test.active: false`. In dart and haskell that feature's mock
  transport answers. lean has no `test` feature: there `Sdk.newSdk` and
  `SdkRuntime.mkClientWith` build the client `Sdk.testSdk` builds, answered
  from a store seeded with `feature.test.entity`, and the transport given to
  `mkClientWith` is sent nothing, as ts's mock replaces a caller's fetcher.
- **The options of a client are read through `options`.** haskell's
  `SdkRuntime.clientOptionsMap` is `options`, which `SdkClient` exports too,
  and lean gains `Sdk.options`. Each returns a copy of the options the client
  reads, as dart's `options()` already did. A haskell module of the project's
  own that imports `SdkClient` or `SdkRuntime` unqualified and defines an
  `options` of its own qualifies one of them.

In `dart` and `haskell`, the `secrets` feature places the credential it
resolves or refreshes where the scheme places one, as ts does and as `lean` does
from 0.13.0: in a header, the query or a cookie. Before 0.14.0 both wrote it
to a header under the scheme's name, so an API that reads its key from the
query or a cookie did not receive it.

## Moving a project from 0.12 to 0.13

0.13.0 needs sdkgen 4.78.0 or later, as 0.12 did. A caller, a project's own
code and a test run can see these changes, each in the targets it names:

- **`lean`: a JSON request body carries no white space outside its strings.**
  It was indented by two spaces, and sdkgen's own targets send it without them
  since voxgig/sdkgen#822. The value is the same and its bytes are fewer: a
  server or a recorded fixture that compares the bytes sees the change.
- **`lean`: the `secrets` feature places its credential where the scheme
  does.** Under a query or cookie scheme, a key the chain resolves and a token
  the exchange refreshes go in the URL's query or in the cookie, as the `apikey`
  option does. Such an API was sent them where it reads no credential.
- **`lean`: a project's own `clean` defaults apply.** A default its model gives
  one of the `clean` options, such as `clean.mask`, reaches the SDK, which held
  a copy of sdkgen's own.
- **`lean`: a character JSON writes as two `\u` escapes is read whole.** An
  emoji the server escaped, as Python's `json.dumps` does by default, reached
  the caller as two NUL characters. Half of a pair on its own reads as U+FFFD.
- **`dart`: a request type names every route's parameters.** The classes
  such as `PlanetListMatch` in `<Name>Types.dart` follow the rule of the
  bundled targets' types: the members they had, in their order, then each
  parameter only another route of the operation declares. A class can gain
  members, and a member whose routes declare different types is `dynamic`.
- **`haskell`: one config per process.** `SdkConfig.makeConfig` builds the
  config on its first call and returns that same value after, and every
  client reads it. A project's own code that changes what `makeConfig`
  returns changes it for every client, so it changes a `clone` instead.
- **`haskell`: `SdkJson.jsonRead` takes a `Data.Text`.** It took a `String`. It
  reads a surrogate pair as the one character it encodes, and raises on
  malformed JSON, some of which it read past.
- **`haskell`: `make` caps its memory.** The test runner may use 512 MB of
  heap, where it could use 2 GB, and the compiler 3 GB, where it had no limit.
  `GHCRTS=-M<size>` raises the first and `GHC_HEAP=<size>` the second.
- **`dart`, `haskell` and `lean`: a primary corpus section says what it ran.**
  Each section the suites run prints `primary.<section>: ran N of M case(s)`.
  One whose cases did not each run once fails, as it already did in `dart`:
  `haskell` counted it as a pass, and `lean` counted every case it declares. A
  section that declares no cases now fails in `haskell` too, and `lean` still
  names it as skipped.

## Moving a project from 0.12.0 to 0.12.1

0.12.1 changes each target's struct corpus runner and nothing else. The runner
also runs the `validate` groups `keys`, `match`, `contains`, `unique`, `if` and
`defs`, which pin the commands `struct` gained at the checkpoint 0.11.0 took,
each with `null: false` as `struct`'s own runners run them. A project corpus
from before these groups does not hold them, so the runner skips each one by
name until a re-scaffold refreshes `.sdk/test/struct` from create-sdkgen:
`dart` and `haskell` print `corpus predates struct.validate.<group>`, and
`lean` lists the group as absent from the corpus. A group the corpus holds and
the runner does not name still fails it.

## Moving a project from 0.11 to 0.12

0.12.0 reads each target's client options through the table sdkgen generates
from the model's option records, as the bundled targets do, and needs sdkgen
4.78.0 or later. In a model that moves no option, a caller and a project's own
code can see these changes, in all three targets unless one is named:

- **A client's options are a copy.** A write into the options a client or a
  context holds, after construction, no longer changes a request: pass every
  option to the constructor. The options of a dart or haskell client no longer
  carry `__derived__`, and a dart subclass that overrides `options()` no
  longer changes requests.
- **A call's own `headers`.** `headers` in a call's control is merged over the
  client's headers for that call alone. A name matches in any case, a null
  value leaves the header out of that call, and a value under the scheme's
  credential header, there or in a header argument the operation declares, is
  sent in place of the client's credential.
- **A feature's `init` receives a new map** of its options, with the keys and
  values it received before. `lean`'s `client.featureopts` holds each
  feature's options as `SdkOption.featureOptions` gives them and leaves out a
  feature with none, so a `retry: true` given as a feature is no longer there.
- **A refusal comes only from the model.** A client of a project that moves an
  option refuses the old key, naming the new one. One that retires an option
  refuses it, and one that requires an option refuses a client without it.
- **`lean` reads the array form of `feature`.** It ignored it before. Its
  features now start, and a key a feature does not declare refuses the client,
  as in the map form.
- **A project's own code that calls the runtime.**
  - `dart`: `PrepareAuthUtility.dart` no longer has `OPTION_apikey`,
    `OPTION_secret` or `NOTFOUND`, and `showsText(ctx, options)` is
    `showsText(ctx)`.
  - `haskell`: `credentialMark` and `ownSpelled` no longer take the options,
    and `addSensitiveOptions` no longer takes a list of names. The new
    `SdkOption` module has a `secretsActive` of its own, so a module that
    imports both it and `SdkRuntime` unqualified qualifies that name.
  - `lean`: `SdkUtility.secretsActive` is `SdkOption.secretsActive ctx`,
    `SdkUtility.allowListHas` and `allowRefuses` give way to
    `SdkOption.allowSet`, `allowAt` and `allows`, and
    `SdkRuntime.resolveFeatureOpts` is `SdkOption.featureOptions`.
    `ownSpelled` and `credentialMark` take the context in place of the
    options, and the lakefile has four more `lean_lib` entries.
- **The documents.** Each README's option rows come from the option records,
  so their wording is the bundled targets', and dart's REFERENCE lists the
  client options in a section of their own.

## Moving a project from 0.10 to 0.11

0.11.0 takes voxgig/struct, omni, plugin and sekreto from the checkpoint
`sdk-20261216-1154-0`. Two targets change for code a project wrote itself:

- **`haskell` holds a string as `Data.Text`.** The `VStr` constructor takes a
  `Text`, and so does each key of a map, so code that builds or matches a
  `VStr` with a `String` no longer compiles. Write the `Str` pattern in its
  place, which takes and gives a `String`: `Str "mercury"`, in a module that
  turns on `PatternSynonyms` and imports `pattern Str` from `VoxgigStruct`. A
  `VStr` with a literal also compiles under `OverloadedStrings`. `jo` and
  `getp` still take `String` keys, and the generated cabal file depends on
  `text`.
- **`lean` releases what each operation made.** A `Value` handle kept past
  its operation raises when it is next used, and a transport or a feature of
  the project's own may not keep a node it was handed.
  [Lean is deliberately different](#lean-is-deliberately-different) says
  what an operation keeps, and the generated README gives the rules in full.

In all three targets the vendored `transform` now copies a map in the order
of its keys, where it sorted them by name. A request body shows the change
wherever the target's maps keep the order their keys were added in. `dart`
changes in its vendored files alone.

## Developing

```bash
npm install
npm run build     # type-checks every target's components
npm test          # the comment and dependency gates, then the suite
```

The suite runs on `@voxgig/sdkgen/testkit`: it installs this package into a
staged consumer through the real `package add`, compiles the components under
the tsconfig create-sdkgen scaffolds, as a consumer's `npm run generate` does,
and generates. `npm run build` compiles with the same options, and the suite
fails when they, or the TypeScript range this package installs, differ from the
scaffold's.

All of that is Node and nothing else — no `dart`, no `lake`, no `ghc` is needed
or looked for, so the suite is green on a machine that could not build a single
generated SDK. Read a green build as what it is: components that type-check and
targets that generate. Whether you can compile the output is a question about
your own machine, and `command -v` is the way to ask it.

Where `dart`, `ghc` or `lean` is installed, the `sdks` workflow's commands
build and run that target's SDK. `CREATE_SDKGEN` names an unpacked
`@voxgig/create-sdkgen` package, whose test data writer and corpus a scaffolded
project carries:

```bash
CREATE_SDKGEN=/path/to/create-sdkgen npm run sdks -- generate /tmp/sdk
npm run sdks -- run haskell /tmp/sdk   # or dart, or lean
```

`run` fails when a command fails, and when the suite prints no pass and fail
counts or a count of no passes, since a suite that runs nothing exits cleanly.
It fails too when the SDK's keyless construction and secrets tests do not print
the lines its model names; when its construction test does not print
`construction: refused N value(s) given where a map is expected` with N above
zero, or, where the SDK generates the secrets feature, its secrets test
`secrets: auth off with an unnamed exchange: 2 client(s) built`; and when its
clean sweep does not print `clean: content swept N surface(s), 0 leak(s)` and
the same line for `response` with N above zero, for the same reason: a sweep
with no operation to drive skips, and its suite passes. And it fails when a
primary corpus section prints `primary.<section>: ran N of M case(s)` with N
other than M, or with none to run, and when `makePoint` or `clean` prints no
such line, since `lean` skips by name a section its corpus lacks. The same holds
for a line of each test that counts what it covered, in the targets that have
the test: the paging table, the settings of a feature that starts, an event
stream past its bound, the methods of a direct request and the answers cut
short, which `COVERED` in `test/sdks.js` lists, and the requests that share a
refresh and the values that threads register at once, which `SHARED` lists.
`run haskell` fails as well when its tests allocate more memory on average than
the harness allows, because that figure rises first when a client takes longer
to create. A command that prints nothing for eight minutes is stopped, and the
failure names the last line it printed. After the suite it builds and runs the
test-mode examples of the READMEs, which under `required` show each operation
but `remove`, and fails where one does not print the record its call reads or
writes. It reports the toolchain it ran under.

`generate` turns every secrets plugin group on, and every feature unless the
model names fewer, so each suite compiles the vendored sekreto and plugin
sources its groups ship. Its second argument names the model: `open`, the
default, an API with a bearer `token` it does not require; `required`, an API
key in an `api_key` header that the project requires, so a client built without
it is refused, and an entity whose ids are numbers; `public`, an API declaring
no credential at all, where the cases that need one skip, and entities named as
a type, a word of the language or a member of the client is; `pair`, an HTTP
Basic API that requires both `username` and `password`; `basic`, the same API
requiring neither, whose construction test reads a `401` with only `password`
set; `query` and `cookie`, an API key the scheme places in the query or in a
cookie, where each secrets suite re-places a refreshed token; `moved`, `open`
with every option a caller sets moved to a path of the model's own, and a
variable without a default in the address of its server; `few`, `open` with only `debug`,
`idempotency`, `metrics`, `paging`, `ratelimit`, `retry`, `secrets` and
`timeout` on, and `secrets` started for every client; `bare`, `open` with no
feature beside `test`; or `graphql`, `open` over the one entity of a GraphQL
schema. A client that switches on a feature its SDK does not
generate is refused, so under `few` and `bare` each test that would do so skips,
naming the feature. Three more have shapes that many APIs have, for the tests that
look for an operation to call: `argued`, where every list and load needs an
argument, `acts`, where every call names an action, and `keyed`, `open` with an
entity whose key is not called `id` and with one whose operations each have two
endpoints. Seven more are sdkgen's set models, each generating the
`secrets` feature alone: `two-required`, a token, a pair of keys sent together
and a key of its own, each a set, that the project requires; `two-served`, the
same API without the requirement and with servers naming two of its sets;
`signing` and `signing-required`, a signer beside HTTP Basic, without and with
the requirement; `client` and `refresh`, a key beside an OAuth scheme that
refreshes its token with the client's credentials or with a refresh token; and
`bound`, two keys bound to records whose names meet as environment names, two
client schemes that each declare a scope, a key beside each kind of scheme that
refreshes its token, and a scheme whose name is another's with a `+` after it. Under
these, a secrets case whose set the model lacks skips by name, and any other
secrets skip fails the run. Five more hold a set of another form, and all but the first
generate no feature beside `test`: `together`, two keys that go out with every request;
`alike`, two tokens that would go out in one header; `three`, three keys at once, two of
them under one name; `grant`, an OAuth scheme alone, which gets its token with the
client's credentials; and `login`, a login, a key, and both at once. Two hold the entities
of real definitions that a generated test has to pass by or to give more than its usual
arguments: `shapes`, sixteen of them, such as a create that only an action reaches or a
load that answers a text, and `files`, an API whose operations send and answer files. The
workflow runs all but `pair`, `basic`, `bare`, `graphql`, `argued`, `acts`, `keyed` and the
seven just named.

lean's groups compile C against libcurl: where the C compiler finds no
`libcurl.so`, `generate` builds lean without them and says so, and `run lean`
warns that their sources went uncompiled. `SDKS_LIBCURL=required` makes that a
failure instead.

A lean SDK pins its release in the generated `lean-toolchain`, and `run`
builds it under that release and no other, read from the SDK root it is given.
The release is looked for unpacked under `LEAN_TOOLCHAINS`, a directory that
`install` fills from the Lean release archives, and otherwise the `lean` on
PATH serves, refused when it reports another version. `elan` honours the pin by
itself, so with it on PATH nothing more is needed:

```bash
LEAN_TOOLCHAINS=/tmp/lean-toolchains npm run sdks -- install lean /tmp/sdk
LEAN_TOOLCHAINS=/tmp/lean-toolchains npm run sdks -- run lean /tmp/sdk
```

When a pull request's suite fails, the workflow generates the base branch's
SDKs and runs `compare`, which installs and runs the base branch's SDK under
the release that SDK pins, then names the toolchain each side ran under in its
verdict. A base branch release that cannot be installed gives no verdict
rather than a wrong one.

Validate the package itself with:

```bash
npx voxgig-sdkgen package check .
```

## Provenance

All three targets were generated from the same trees that shipped inside
`@voxgig/sdkgen`. Before each moved, its output was compared file by file
against the bundled version from the same model:

| target | files generated | differences |
|---|---|---|
| `dart` | 77 | 0 |
| `lean` | 26 | 0 |
| `haskell` | 29 | 0 |

Byte-identical, with no placeholder leaks on either side. Nothing about a
generated SDK changed in the move.
