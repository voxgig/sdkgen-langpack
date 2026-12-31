// Generates this pack's SDKs as a scaffolded project carries them, then builds
// one and runs its suite: `npm run sdks -- generate <out> [model]`, a model of
// MODELS below, then `npm run sdks -- run <dart|haskell|lean> <out>`.
// CREATE_SDKGEN names the @voxgig/create-sdkgen package root whose BuildSDK and
// corpus a project gets.

const Fs = require('node:fs')
const Path = require('node:path')
const { spawn, spawnSync } = require('node:child_process')
const { Readable } = require('node:stream')
const { pipeline } = require('node:stream/promises')

const { stageConsumer, generateInto } = require('@voxgig/sdkgen/testkit')
const { cmp, Project } = require('@voxgig/sdkgen')

const { OFFLINE, OWN_DOCUMENT, documentExamples, offlineExamples, runExamples } = require('./examples')
const {
  PKG, TARGETS, CHILD, SHAPES, OWNID, TAKEN, BINARY, GRAPHQL, NUMBERED, ARGUED, ACTS, KEYED, DECLARED, FILED,
  REQUIRED_OPTIONS, compile, consumerModel, docsRoot, only,
} = require('./stage')


const SCAFFOLD = Path.join('project', 'standard', '.sdk')

// Under the generated root, beside the corpus.
const RECORD = Path.join('.sdk', 'sdks.json')

// The READMEs of a generated SDK, and where those of each `shown` call go.
const READMES = ['README.md', ...TARGETS.map((target) => target + '/README.md')]
const PAGES = Path.join('.sdk', 'pages')

// Every feature a target of this pack carries, so each SDK this builds
// compiles and tests them all, not the test feature alone, unless its model
// names fewer.
const FEATURES = ['audit', 'cache', 'clienttrack', 'cost', 'debug', 'idempotency',
  'log', 'metrics', 'netsim', 'paging', 'proxy', 'ratelimit', 'rbac', 'retry',
  'secrets', 'streaming', 'telemetry', 'timeout']

// The features the reference solardemo SDK generates. A client that switches
// on any other is refused with feature_unknown, so a test that does so must
// skip by name.
const FEW = ['debug', 'idempotency', 'metrics', 'paging', 'ratelimit', 'retry',
  'secrets', 'timeout']

function active(features) {
  return 'main: kit: feature: {\n' +
    features.map((f) => '  ' + f + ': active: true\n').join('') + '}\n'
}

// Every secrets plugin group, so the vendored sekreto and plugin sources the
// groups ship are compiled, not only copied. Each target builds the groups
// sdkgen defines for it.
const GROUPS = ['aws', 'cloud', 'minivault', 'saas', 'secretspec', 'vault']

const PLUGINS = 'main: kit: feature: secrets: plugin: {\n' +
  GROUPS.map((g) => '  ' + g + ': active: true\n').join('') + '}\n'

// What a project writes to start every client with the secrets feature.
const SECRETS_STARTED = 'main: kit: feature: secrets: config: options: active: true\n'

// Why a keyless case skips there, which at least two of a suite's must say.
const KEYLESS_RESOLVED = 'keyless: skipped, the secrets feature resolves the credential'

// The clean sweeps the staged model gives an operation, each printing
// `clean: <name> swept N surface(s), 0 leak(s)` once it has run clean: a
// sweep that found nothing to drive skips, and its suite passes all the same.
const SWEPT = ['content', 'response']

// sdkgen's moved-options model: every option a caller sets moved to a path
// of its own, each earlier path refused, and one option retired. The switch of
// audit is this pack's: MOVED_REQUIRED asks for an option of retry, which puts
// retry in the feature map wherever its switch is.
const MOVED_OPTIONS = `
main: kit: option: {
  apikey: { path: 'login.value', was: ['apikey'] }
  password: { path: 'login.pass', was: ['secret'] }
  'key.id': { path: 'signer.ident', was: ['apikey'] }
  'key.secret': { path: 'signer.code', was: ['secret'] }
  headers: { path: 'request.headers', was: ['headers'] }
  params: { path: 'request.params', was: ['params'] }
  base: { path: 'endpoint.base', was: ['base'] }
  'server.name': { path: 'endpoint.server', was: ['server'] }
  'path.prefix': { path: 'endpoint.prefix', was: ['prefix'] }
  'path.suffix': { path: 'endpoint.suffix', was: ['suffix'] }
  'allow.method': { path: 'permit.method', was: ['allow.method'] }
  'allow.op': { path: 'permit.op', was: ['allow.op'] }
  'system.fetch': { path: 'seam.fetch', was: ['system.fetch'] }
  'system.nonce': { path: 'seam.nonce', was: ['system.nonce'] }
  'system.now': { path: 'seam.now', was: ['system.now'] }
  'tls.ca': { path: 'trust.ca', was: ['tls.ca'] }
  'tls.fingerprint': { path: 'trust.fingerprint', was: ['tls.fingerprint'] }
  'limit.buffer': { path: 'limit.buffer', was: ['maxBuffer'] }
  auth: { path: 'security', was: ['auth'] }
  'auth.active': { path: 'security.active', was: ['auth.active'] }
  'auth.name': { path: 'security.name', was: ['auth.name'] }
  'auth.prefix': { path: 'security.prefix', was: ['auth.prefix'] }
  'auth.scheme': { path: 'security.scheme', was: ['auth.scheme'] }
  'clean.active': { path: 'redact.active', was: ['clean.active'] }
  'clean.hint': { path: 'redact.hint', was: ['clean.hint'] }
  'clean.keys': { path: 'redact.keys', was: ['clean.keys'] }
  'clean.mask': { path: 'redact.mask', was: ['clean.mask'] }
  'clean.min': { path: 'redact.min', was: ['clean.min'] }
  'clean.values': { path: 'redact.values', was: ['clean.values'] }
  extend: { active: false, reason: 'not in this SDK' }
  'feature.audit.active': { path: 'turn.audit', was: ['feature.audit.active'] }
  'feature.retry.active': { path: 'repeat', was: ['feature.retry.active'] }
  'feature.retry.count': { path: 'feature.retry.attempts', was: ['feature.retry.retries'] }
  'feature.retry.delay.min': { path: 'retry.delay.min', was: ['feature.retry.minDelay'] }
}
`

// What sdkgen's moved-options lanes require as well: the choice of a scheme, an
// option of four features, one of which the model starts, and the variable in
// the server's address, where a client names no base.
const MOVED_REQUIRED = REQUIRED_OPTIONS + `
main: kit: info: servers: [ { url: 'https://api.example.test/{tenant}', variables: { tenant: { default: '' } } } ]
main: kit: option: {
  'auth.scheme': required: true
  'feature.clienttrack.headers': required: true
  'feature.log.level': required: true
  'feature.rbac.realm': required: true
  'feature.retry.jitter': required: true
}
main: kit: feature: rbac: {
  config: { options: active: true, optspec: realm: '\`$STRING\`' }
  option: realm: desc: 'The realm the permissions belong to.'
}
`

// A required option of a feature that no client starts with.
const RETRY_REQUIRED = "main: kit: option: 'feature.retry.jitter': required: true\n"

// sdkgen's set models, from the same pieces its lane file builds them of.
// apidef's `two-scheme-first-entry` row: a token, a pair of keys sent
// together and a key of its own, each a set, in declared order.
const SET_TWO = `
main: kit: info: scheme: {
  api_email: { type: 'apiKey', in: 'header', name: 'X-Auth-Email', prefix: '' }
  api_key: { type: 'apiKey', in: 'header', name: 'X-Auth-Key', prefix: '' }
  api_token: { type: 'http', http: 'bearer', in: 'header', name: 'Authorization', prefix: 'Bearer' }
  user_service_key: { type: 'apiKey', in: 'header', name: 'X-Auth-User-Service-Key', prefix: '' }
}
main: kit: info: requirement: [ [ 'api_token' ], [ 'api_email', 'api_key' ], [ 'user_service_key' ] ]
main: kit: config: auth: active: true
`

// The same with a server naming each set.
const SET_TWO_SERVED = SET_TWO + `
main: kit: info: servers: [
  { url: 'https://api.example.test', name: 'main', scheme: 'api_token' }
  { url: 'https://pairs.example.test', name: 'pairs', scheme: 'api_email+api_key' }
]
`

// A key, then an OAuth scheme that refreshes its token with the client's
// credentials.
const SET_CLIENT = `
main: kit: info: scheme: {
  key: { type: 'apiKey', in: 'query', name: 'key' }
  oauth: {
    type: 'oauth2', in: 'header', name: 'Authorization', prefix: 'Bearer'
    exchange: {
      grant: 'client_credentials', method: 'POST', response: 'access_token', scope: 'widgets:read'
      url: 'https://vault.example.com/oauth/token'
    }
  }
}
main: kit: info: requirement: [ [ 'key' ], [ 'oauth' ] ]
main: kit: config: auth: active: true
`

const SET_REFRESH = `
main: kit: info: scheme: {
  key: { type: 'apiKey', in: 'query', name: 'key' }
  renew: {
    type: 'oauth2', in: 'header', name: 'Authorization', prefix: 'Bearer'
    exchange: {
      grant: 'refresh_token', method: 'POST', request: 'refresh_token', response: 'access_token'
      url: 'https://vault.example.com/oauth/token'
    }
  }
}
main: kit: info: requirement: [ [ 'key' ], [ 'renew' ] ]
main: kit: config: auth: active: true
`

const SET_REQUIRED = 'main: kit: config: auth: required: true\n'

// A key of its own, keys bound to records that meet as environment names,
// client schemes that each declare a scope, a key beside each kind that
// refreshes its token, and a scheme whose name is another's with a `+` after it.
const SET_BOUND = `
main: kit: info: scheme: {
  plain: { type: 'apiKey', in: 'query', name: 'key' }
  one: { type: 'apiKey', in: 'header', name: 'X-One', prefix: '' }
  two: { type: 'apiKey', in: 'header', name: 'X-Two', prefix: '' }
  partner: {
    type: 'oauth2', in: 'header', name: 'Authorization', prefix: 'Bearer'
    exchange: {
      grant: 'client_credentials', method: 'POST', response: 'access_token', scope: 'partner:read'
      url: 'https://vault.example.com/oauth/partner'
    }
  }
  vendor: {
    type: 'oauth2', in: 'header', name: 'Authorization', prefix: 'Bearer'
    exchange: {
      grant: 'client_credentials', method: 'POST', response: 'access_token', scope: 'vendor:read'
      url: 'https://vault.example.com/oauth/vendor'
    }
  }
  renew: {
    type: 'oauth2', in: 'header', name: 'Authorization', prefix: 'Bearer'
    exchange: {
      grant: 'refresh_token', method: 'POST', request: 'refresh_token', response: 'access_token'
      url: 'https://vault.example.com/oauth/renew'
    }
  }
  edge: { type: 'apiKey', in: 'header', name: 'X-Edge', prefix: '' }
  'edge+': { type: 'apiKey', in: 'header', name: 'X-Edge-Plus', prefix: '' }
}
main: kit: info: requirement: [
  [ 'plain' ], [ 'one', 'two' ], [ 'partner' ], [ 'vendor' ], [ 'one', 'vendor' ], [ 'one', 'renew' ],
  [ 'edge' ], [ 'edge+' ]
]
main: kit: option: {
  'key.one': { default: '', secret: true, group: 'credential', desc: 'The key sent as X-One.' }
  key_one: { path: 'keyone', default: '', secret: true, group: 'credential', desc: 'The key sent as X-Two.' }
}
main: kit: config: auth: {
  active: true
  bind: { plain: { key: 'apikey' }, one: { key: 'key.one' }, two: { key: 'key_one' } }
}
`

// A cookie and a parameter sent together, the cookie alone, a token, and the
// parameter beside that token.
const SET_TOGETHER = `
main: kit: info: scheme: {
  api_key: { type: 'apiKey', in: 'cookie', name: 'sid', prefix: '' }
  app_key: { type: 'apiKey', in: 'query', name: 'app_key', prefix: '' }
  api_token: { type: 'http', http: 'bearer', in: 'header', name: 'Authorization', prefix: 'Bearer' }
}
main: kit: info: requirement: [
  [ 'api_key', 'app_key' ], [ 'api_key' ], [ 'api_token' ], [ 'app_key', 'api_token' ]
]
main: kit: config: auth: active: true
`

// Tokens sent together in one header, so a request carries the last one's alone.
const SET_ALIKE = `
main: kit: info: scheme: {
  person: { type: 'http', http: 'bearer', in: 'header', name: 'Authorization', prefix: 'Bearer' }
  partner: { type: 'http', http: 'bearer', in: 'header', name: 'Authorization', prefix: 'Bearer' }
}
main: kit: info: requirement: [ [ 'person', 'partner' ] ]
main: kit: config: auth: active: true
`

// Keys sent together, some of them under one name in the query.
const SET_THREE = `
main: kit: info: scheme: {
  header_key: { type: 'apiKey', in: 'header', name: 'X-Api-Key', prefix: '' }
  query_key: { type: 'apiKey', in: 'query', name: 'api_key', prefix: '' }
  page_key: { type: 'apiKey', in: 'query', name: 'api_key', prefix: '' }
}
main: kit: info: requirement: [ [ 'header_key', 'query_key', 'page_key' ] ]
main: kit: config: auth: active: true
`

// An OAuth scheme alone, which buys its token with the client's credentials.
const SET_GRANT = `
main: kit: info: scheme: oauth: {
  type: 'oauth2', in: 'header', name: 'Authorization', prefix: 'Bearer'
  exchange: {
    grant: 'client_credentials', method: 'POST', response: 'access_token', scope: 'widgets:read'
    url: 'https://vault.example.com/oauth/token'
  }
}
main: kit: info: requirement: [ [ 'oauth' ] ]
main: kit: config: auth: active: true
`

// A login, a key in a header of its own, and both together.
const SET_LOGIN = `
main: kit: info: scheme: {
  login: { type: 'http', http: 'basic', in: 'header', name: 'Authorization', prefix: 'Basic' }
  token: { type: 'apiKey', in: 'header', name: 'X-Token', prefix: '' }
}
main: kit: info: requirement: [ [ 'login' ], [ 'token' ], [ 'login', 'token' ] ]
main: kit: config: auth: active: true
`

// sdkgen's hmac vector API in the apidef 9 shape: a signer beside HTTP Basic,
// each a set, each named by a server.
const PAYCONEX_MODEL_9 = `
main: kit: info: scheme: {
  hmac: {
    type: 'hmac'
    hmac: {
      header: 'authorization'
      value: 'Hmac id="{id}", nonce="{nonce}", timestamp="{timestamp}", response="{signature}"'
      sign: '{method} {path}\\n{nonce}\\n{timestamp}\\n\\n{bodyhash}'
      digest: 'sha256', key: 'utf8', output: 'hex'
      body: { digest: 'sha256', output: 'hex' }
      nonce: { bytes: 32, output: 'hex' }
      time: 'unix', path: 'path'
    }
  }
  basicAuth: { type: 'http', http: 'basic', in: 'header', name: 'Authorization', prefix: 'Basic' }
}
main: kit: info: requirement: [ [ 'hmac' ], [ 'basicAuth' ] ]
main: kit: info: servers: [
  { url: 'https://api.payconex.net/', name: 'prod', scheme: 'hmac' }
  { url: 'https://api-cert.payconex.net', name: 'cert', scheme: 'basicAuth' }
]
`

// Each call an offline README example can make, as an entity left with that
// operation alone shows it, and what the example prints of its record.
const SHOWN = [
  ['planet', 'list', 'id: test01'],
  ['moon', 'list', 'id: test01'],
  ['comet', 'load', 'id: 1'],
  ['planet', 'create', 'title: example'],
  ['comet', 'update', 'title: example'],
  ['moon', 'patch', 'title: example'],
]

// Why a set test of a secrets suite skips: this SDK has no such set.
const SET_SKIP = /\((every set of this SDK holds one scheme|no set of this SDK [^\n]+)\)$/

// lean's own query and cookie case, which a header scheme skips in every model.
const LEAN_PLACE_SKIP =
  "skip: secrets in the query or a cookie (this SDK's scheme places its credential in the header)"

// Why the primary corpus case that sends its key as given skips: no set sends
// one as given where the primary places one, or none sends one alone there.
const UNPLACED = {
  unraw: 'this SDK declares no scheme sending a key as given where its primary places one',
  unkeyed: 'a client of these options signs or sends several credentials, and this SDK declares no scheme ' +
    'placing one alone where its primary does',
}
const UNPLACED_SKIP = /^skip: (?:PrimaryUtility > auth-basic|prepareAuth) \((.*)\)$/

// What a secrets suite prints of an endpoint that takes each refresh token once
// and answers with the next, and of exchanges that send another kind of secret,
// which no answer replaces.
const ROTATED = 'secrets: rotated refresh tokens: sent next 2 of 2, with cache off 2 of 2, ' +
  "a changed store's 1 of 1, another kind's kept 2 of 2"

// What a construction suite prints of the sets whose schemes go out together.
const PLACED = (credentials, sets) => 'sets: placed ' + credentials + ' credential(s) of ' + sets +
  ' set(s) of several schemes, each where its scheme declares it'


// `public` declares no credential: PrepareAuth places nothing and the cases
// that need one skip. It has the entities whose names are taken. Every other
// model declares one, so the suites place it: `required` an `apikey` in an
// `api_key` header with no prefix, as petstore's scheme does, `query` and
// `cookie` an `apikey` in the query or a cookie, and the rest in
// `authorization`: `open` a bearer `token`, and `pair` and `basic` a
// `username` and `password` as HTTP Basic. A cookie scheme's config names
// nothing in `needs`, so its 401 names no option.
// `keyless` is what its SDK's construction and secrets tests print once they
// have passed, which a run requires, since a skipped test exits cleanly too.
// A run builds and runs the offline examples of each model's README, which
// print the record `test01`, or what `prints` names, null where the README shows
// none. `required` numbers the records of one entity more, and `shown` adds an
// example of each call.
// `pair` needs both options, and `basic` neither. `moved` is `open` with every
// option a caller sets moved and `option` added to it, options its project
// requires, as sdkgen's whole-suite moved-options lane moves and requires them.
// `cookie` requires one of a feature alone. `few` is `open` generating only the
// features in FEW, and `bare` is `open` with none beside the test feature that
// every model generates. `graphql` is `open` over the one entity of a GraphQL
// schema, whose README shows a document of the caller's own, and which sends no
// file, so its sweep has no content to look for. `started` names a feature the model starts every
// client with: where it is secrets, the suites, the clean sweep among them, run
// with it and their keyless cases skip.
// The set models, those with `sets`, are sdkgen's, one to one. Each generates
// the secrets feature alone, or none, and `keyless` holds the lines their
// construction and secrets suites print once every set case has run. This pack
// carries no hmac feature, so the signer's set is built only where no credential
// is required, and its secrets case skips: two of their lines count one set
// fewer than sdkgen's. `sets` holds a suite to the skips sdkgen's set lanes
// allow, and `unplaced` says why the corpus's key-as-given case skips there.
const MODELS = {
  open: {
    auth: "main: kit: config: auth: { active: true, prefix: 'Bearer' }\n",
    keyless: [
      'keyless: sent 1 request, no credential',
      'keyless: with auth off, sent 1 request, no credential',
      'keyed: token set, sent 1 request with authorization: Bearer k1',
      'keyless: 401 names token',
      'keyless: 401 with auth off says so',
      'keyless: 401 with a credential reads request: 401: Unauthorized',
      "keyless: 401 with the caller's own header: sent 4, replaced 2, bare 6",
      "renamed: the caller's header went out 8 time(s) and gave way 4 time(s)",
      'call: what a call passed went out 12 time(s) and gave way 0 time(s)',
      'secrets: 401 bare with a resolved credential: 1, after a refresh: 1, with none: 1',
      'secrets: re-placed 1 refreshed token(s) in the header as prepareAuth places one',
      ROTATED,
      "secrets: the client's header sent on 10 request(s), replaced on 8",
    ],
  },
  required: {
    auth: "main: kit: config: auth: { active: true, prefix: '', name: 'api_key', required: true }\n",
    entity: NUMBERED,
    shown: SHOWN,
    keyless: [
      'keyless: refused without apikey',
      'keyless: with auth off, sent 1 request, no credential',
      'keyed: apikey set, sent 1 request with api_key: k1',
      'keyless: 401 with auth off says so',
      'keyless: 401 with a credential reads request: 401: Unauthorized',
      "renamed: the caller's header went out 4 time(s) and gave way 4 time(s)",
      'secrets: 401 bare with a resolved credential: 1, after a refresh: 1, with none: 1',
      'secrets: re-placed 1 refreshed token(s) in the header as prepareAuth places one',
      ROTATED,
      "secrets: the client's header sent on 10 request(s), replaced on 8",
    ],
  },
  public: {
    auth: '',
    entity: TAKEN,
    keyless: [
      'keyless: sent 1 request, no credential',
      'keyless: with auth off, sent 1 request, no credential',
      'keyless: 401 names no option',
      'keyless: 401 with a credential reads request: 401: Unauthorized',
      "keyless: 401 with the caller's own credential: none, the first set has no one name",
      'call: what a call passed went out 4 time(s) and gave way 0 time(s)',
    ],
  },
  pair: {
    auth: "main: kit: config: auth: { active: true, prefix: 'Basic', basic: true, required: true }\n",
    keyless: [
      'keyless: refused without username, password',
      'keyless: refused without username, given password',
      'keyless: refused without password, given username',
      'keyless: with auth off, sent 1 request, no credential',
      'keyed: username, password set, sent 1 request with authorization: Basic azE6czE=',
      'keyless: 401 with auth off says so',
      'keyless: 401 with a credential reads request: 401: Unauthorized',
      "renamed: the caller's header went out 4 time(s) and gave way 4 time(s)",
      'secrets: re-placed 1 refreshed token(s) in the header as prepareAuth places one',
      ROTATED,
      "secrets: the client's header sent on 10 request(s), replaced on 8",
    ],
  },
  basic: {
    auth: "main: kit: config: auth: { active: true, prefix: 'Basic', basic: true }\n",
    keyless: [
      'keyless: sent 1 request, no credential',
      'keyless: with auth off, sent 1 request, no credential',
      'keyed: username set, sent 1 request with authorization: Basic azE6',
      'keyless: 401 names username and password',
      'keyless: 401 with password set names username',
      'keyless: 401 with auth off says so',
      'keyless: 401 with a credential reads request: 401: Unauthorized',
      "keyless: 401 with the caller's own header: sent 4, replaced 2, bare 6",
      "renamed: the caller's header went out 8 time(s) and gave way 4 time(s)",
      'secrets: re-placed 1 refreshed token(s) in the header as prepareAuth places one',
      ROTATED,
      "secrets: the client's header sent on 10 request(s), replaced on 8",
    ],
  },
  query: {
    auth: "main: kit: config: auth: { active: true, prefix: '', in: 'query', name: 'token' }\n",
    keyless: [
      'keyless: sent 1 request, no credential',
      'keyless: with auth off, sent 1 request, no credential',
      'keyed: apikey set, sent 1 request with token=k1 in the query',
      'keyless: 401 names apikey',
      'keyless: 401 with auth off says so',
      'keyless: 401 with a credential reads request: 401: Unauthorized',
      "keyless: 401 with the caller's own query: sent 2, replaced 1, bare 3",
      "renamed: the caller's query went out 4 time(s) and gave way 2 time(s)",
      'call: what a call passed went out 10 time(s) and gave way 2 time(s)',
      'secrets: 401 bare with a resolved credential: 1, after a refresh: 1, with none: 1',
      'secrets: re-placed 1 refreshed token(s) in the query as prepareAuth places one',
      ROTATED,
      "secrets: the client's query sent on 10 request(s), replaced on 8",
    ],
  },
  cookie: {
    auth: "main: kit: config: auth: { active: true, prefix: '', in: 'cookie', name: 'session' }\n",
    option: RETRY_REQUIRED,
    keyless: [
      'required: refused 3 client(s), created 3 with its feature off',
      'keyless: sent 1 request, no credential',
      'keyless: with auth off, sent 1 request, no credential',
      'keyed: apikey set, sent 1 request with cookie: session=k1',
      'keyless: 401 names no option',
      'keyless: 401 with a credential reads request: 401: Unauthorized',
      "keyless: 401 with the caller's own cookie: sent 4, replaced 2, bare 6",
      "renamed: the caller's cookie went out 8 time(s) and gave way 4 time(s)",
      'call: what a call passed went out 12 time(s) and gave way 0 time(s)',
      'secrets: 401 bare with a resolved credential: 1, after a refresh: 1, with none: 1',
      'secrets: re-placed 1 refreshed token(s) in the cookie as prepareAuth places one',
      ROTATED,
      "secrets: the client's cookie sent on 10 request(s), replaced on 8",
    ],
  },
  moved: {
    auth: "main: kit: config: auth: { active: true, prefix: 'Bearer' }\n" + MOVED_OPTIONS,
    option: MOVED_REQUIRED,
    started: 'rbac',
    keyless: [
      'required: refused 20 client(s), created 0 with its feature off',
      'keyless: sent 1 request, no credential',
      'keyless: with auth off, sent 1 request, no credential',
      'keyed: token set, sent 1 request with authorization: Bearer k1',
      'keyless: 401 names token',
      'keyless: 401 with auth off says so',
      'keyless: 401 with a credential reads request: 401: Unauthorized',
      "keyless: 401 with the caller's own header: sent 4, replaced 2, bare 6",
      "renamed: the caller's header went out 8 time(s) and gave way 4 time(s)",
      'call: what a call passed went out 12 time(s) and gave way 0 time(s)',
      'secrets: 401 bare with a resolved credential: 1, after a refresh: 1, with none: 1',
      'secrets: re-placed 1 refreshed token(s) in the header as prepareAuth places one',
      ROTATED,
      "secrets: the client's header sent on 10 request(s), replaced on 8",
    ],
  },
  few: {
    auth: "main: kit: config: auth: { active: true, prefix: 'Bearer' }\n" + SECRETS_STARTED,
    features: FEW,
    started: 'secrets',
    keyless: [
      'keyless: with auth off, sent 1 request, no credential',
      'keyed: token set, sent 1 request with authorization: Bearer k1',
      'call: what a call passed went out 12 time(s) and gave way 0 time(s)',
      'secrets: 401 bare with a resolved credential: 1, after a refresh: 1, with none: 1',
      'secrets: re-placed 1 refreshed token(s) in the header as prepareAuth places one',
      ROTATED,
      "secrets: the client's header sent on 10 request(s), replaced on 8",
    ],
  },
  bare: {
    auth: "main: kit: config: auth: { active: true, prefix: 'Bearer' }\n",
    features: [],
    keyless: [
      'keyless: sent 1 request, no credential',
      'keyless: with auth off, sent 1 request, no credential',
      'keyed: token set, sent 1 request with authorization: Bearer k1',
      'keyless: 401 names token',
      'keyless: 401 with auth off says so',
      'keyless: 401 with a credential reads request: 401: Unauthorized',
      "keyless: 401 with the caller's own header: sent 4, replaced 2, bare 6",
      "renamed: the caller's header went out 8 time(s) and gave way 4 time(s)",
      'call: what a call passed went out 12 time(s) and gave way 0 time(s)',
    ],
  },
  graphql: {
    auth: "main: kit: config: auth: { active: true, prefix: 'Bearer' }\n",
    entity: GRAPHQL,
    documents: true,
    swept: ['response'],
    keyless: [
      'keyless: sent 1 request, no credential',
      'keyless: with auth off, sent 1 request, no credential',
      'keyed: token set, sent 1 request with authorization: Bearer k1',
      'keyless: 401 names token',
      'keyless: 401 with auth off says so',
      'keyless: 401 with a credential reads request: 401: Unauthorized',
      "keyless: 401 with the caller's own header: sent 4, replaced 2, bare 6",
      "renamed: the caller's header went out 8 time(s) and gave way 4 time(s)",
      'secrets: 401 bare with a resolved credential: 1, after a refresh: 1, with none: 1',
      'secrets: re-placed 1 refreshed token(s) in the header as prepareAuth places one',
      ROTATED,
      "secrets: the client's header sent on 10 request(s), replaced on 8",
    ],
  },
  'two-required': {
    auth: SET_TWO + SET_REQUIRED,
    features: ['secrets'],
    sets: true,
    keyless: [
      'sets: named 3 set(s), 1 by kind, refused 3 name(s)',
      'sets: chose 3 of 3 set(s) by their values, 0 by the server',
      'sets: refused naming 3 set(s), and 3 named set(s) without their own options',
      'sets: refused auth.name and auth.prefix for 1 set(s) of several schemes',
      PLACED(4, 1),
      'keyless: refused without token',
      "renamed: the caller's header went out 4 time(s) and gave way 4 time(s)",
      "secrets: the caller's credential went out beside 4 set(s) resolved in part, gave way to 4 other " +
        'set(s), and went out for 4 that resolved none',
      ROTATED,
    ],
  },
  'two-served': {
    auth: SET_TWO_SERVED,
    features: ['secrets'],
    sets: true,
    keyless: [
      'sets: named 3 set(s), 1 by kind, refused 3 name(s)',
      'sets: chose 3 of 3 set(s) by their values, 2 by the server',
      'sets: refused auth.name and auth.prefix for 1 set(s) of several schemes',
      PLACED(4, 1),
      'keyless: sent 1 request, no credential',
      'keyless: 401 names token',
      "keyless: 401 with the caller's own header: sent 4, replaced 2, bare 6",
      "renamed: the caller's header went out 8 time(s) and gave way 4 time(s)",
      "sets: the caller's credential went out beside 4 credential(s), gave way to 4 other set(s), and " +
        'went out for 4 that sent none',
      "secrets: the caller's credential went out beside 4 set(s) resolved in part, gave way to 4 other " +
        'set(s), and went out for 4 that resolved none',
      'secrets: sets asked the chain for 2 record(s) of 1 set(s) of several schemes, 0 Basic set(s) ' +
        "and 0 signing set(s), and spent the caller's token first in 0 client set(s)",
      ROTATED,
    ],
  },
  signing: {
    auth: PAYCONEX_MODEL_9 + '\nmain: kit: config: auth: active: true\n',
    features: ['secrets'],
    sets: true,
    unplaced: 'unraw',
    keyless: [
      'sets: named 2 set(s), 1 by kind, refused 1 name(s)',
      'sets: chose 2 of 2 set(s) by their values, 2 by the server',
      'features: 1 set(s) constructed with a feature off and a 401 named it, 0 refused, ' +
        "the caller's credential sent for one on 2 request(s)",
      'secrets: sets asked the chain for 2 record(s) of 0 set(s) of several schemes, 1 Basic set(s) ' +
        "and 0 signing set(s), and spent the caller's token first in 0 client set(s)",
      'secrets: a set with no scheme to place a refreshed token sent 1 request(s) with the exchange on ' +
        'and refreshed 0 token(s)',
      ROTATED,
    ],
  },
  'signing-required': {
    auth: PAYCONEX_MODEL_9 + '\nmain: kit: config: auth: active: true\n' + SET_REQUIRED,
    features: ['secrets'],
    sets: true,
    unplaced: 'unraw',
    keyless: [
      'sets: refused naming 2 set(s), and 1 named set(s) without their own options',
      'features: 0 set(s) constructed with a feature off and a 401 named it, 1 refused, ' +
        "the caller's credential sent for one on 0 request(s)",
      ROTATED,
    ],
  },
  client: {
    auth: SET_CLIENT,
    features: ['secrets'],
    sets: true,
    keyless: [
      'sets: named 2 set(s), 2 by kind, refused 1 name(s)',
      'sets: chose 2 of 2 set(s) by their values, 0 by the server',
      'features: 1 set(s) constructed with a feature off and a 401 named it, 0 refused, ' +
        "the caller's credential sent for one on 2 request(s)",
      'keyless: sent 1 request, no credential',
      'secrets: sets asked the chain for 0 record(s) of 0 set(s) of several schemes, 0 Basic set(s) ' +
        "and 0 signing set(s), and spent the caller's token first in 1 client set(s)",
      ROTATED,
    ],
  },
  refresh: {
    auth: SET_REFRESH,
    features: ['secrets'],
    sets: true,
    keyless: [
      'sets: named 2 set(s), 2 by kind, refused 1 name(s)',
      'sets: chose 2 of 2 set(s) by their values, 0 by the server',
      'features: 1 set(s) constructed with a feature off and a 401 named it, 0 refused, ' +
        "the caller's credential sent for one on 2 request(s)",
      'keyless: sent 1 request, no credential',
      'secrets: refresh sets asked the chain for the refresh token by its own id in 1 set(s), ' +
        "and by the credential's name where that held none in 1",
      ROTATED,
    ],
  },
  bound: {
    auth: SET_BOUND,
    features: ['secrets'],
    sets: true,
    keyless: [
      'features: 4 set(s) constructed with a feature off and a 401 named it, 0 refused, ' +
        "the caller's credential sent for one on 4 request(s)",
      "keyless: 401 with the caller's own query: sent 2, replaced 1, bare 3",
      PLACED(4, 1),
      "sets: the caller's credential went out beside 4 credential(s), gave way to 3 other set(s), and " +
        'went out for 3 that sent none',
      'secrets: 2 value(s) given in code reached their own scheme, 2 token request(s) carried ' +
        "their scheme's scope, and 2 set(s) resolved in part were asked again",
      ROTATED,
    ],
  },
  together: {
    auth: SET_TOGETHER,
    features: ['secrets'],
    sets: true,
    keyless: [
      PLACED(6, 2),
      "sets: the caller's credential went out beside 6 credential(s), gave way to 3 other set(s), and " +
        'went out for 3 that sent none',
      "keyless: 401 with the caller's own credential: none, the first set has no one name",
      'keyless: sent 1 request, no credential',
      "secrets: the caller's credential went out beside 6 set(s) resolved in part, gave way to 3 other " +
        'set(s), and went out for 3 that resolved none',
      ROTATED,
    ],
  },
  alike: {
    auth: SET_ALIKE,
    features: [],
    sets: true,
    unplaced: 'unkeyed',
    keyless: [
      PLACED(2, 1),
      'keyless: sent 1 request, no credential',
      'keyless: 401 names person and partner',
      'keyless: 401 with partner set names person',
    ],
  },
  three: {
    auth: SET_THREE,
    features: [],
    sets: true,
    unplaced: 'unkeyed',
    keyless: [
      PLACED(4, 1),
      "sets: the caller's credential went out beside 2 credential(s), gave way to 0 other set(s), and " +
        'went out for 0 that sent none',
      'keyless: 401 names headerkey and querykey and pagekey',
      'keyless: 401 with querykey and pagekey set names headerkey',
    ],
  },
  grant: {
    auth: SET_GRANT,
    features: [],
    sets: true,
    keyless: [
      'features: 1 set(s) constructed with a feature off and a 401 named it, 0 refused, ' +
        "the caller's credential sent for one on 2 request(s)",
      'keyless: sent 1 request, no credential',
      'keyless: 401 names token',
    ],
  },
  login: {
    auth: SET_LOGIN,
    features: [],
    sets: true,
    keyless: [
      'sets: named 3 set(s), 2 by kind, refused 1 name(s)',
      'sets: chose 2 of 3 set(s) by their values, 0 by the server',
      PLACED(2, 1),
      "sets: the caller's credential went out beside 4 credential(s), gave way to 2 other set(s), and " +
        'went out for 2 that sent none',
      'keyless: 401 names username and password',
      'keyless: 401 with password set names username',
    ],
  },
}

// `open` over other entities.
Object.assign(MODELS, {
  argued: { ...MODELS.open, entity: ARGUED, prints: 'id: 1' },
  acts: { ...MODELS.open, entity: ACTS, prints: null },
  keyed: {
    ...MODELS.open,
    entity: KEYED,
    keyless: [
      ...MODELS.open.keyless,
      'call: 3 call(s) went to the endpoint that asks for more, and 3 to their own without it',
    ],
  },
  shapes: { ...MODELS.open, entity: DECLARED },
  files: { ...MODELS.open, entity: FILED },
})

// The lines lean's memory suite prints for its three parts, each with its
// count of operations and what they grew, for the features its record says
// the SDK generates. Part A makes a cache hit and a retried call where it
// has those features, and part C names each one it has that keeps records.
function leanMemory(rec) {
  const features = rec.features || FEATURES
  const counted = (name) => features.includes(name) ? '[1-9][\\d.]*' : '0[.0]*'
  const recording = ['log', 'rbac', 'paging', 'cost', 'debug', 'audit', 'telemetry', 'netsim', 'retry']
    .filter((name) => features.includes(name))
  return [
    new RegExp('^memory: A: features .*, \\d+ operations \\([1-9]\\d* failed, ' +
      'cache hits ' + counted('cache') + ', retries ' + counted('retry') +
      '\\): nodes \\+\\d+, held by results \\d+, ' +
      'by the error on the options \\d+, by the client 0, by the arguments 0; ' +
      'funcs \\+0, modify \\+0, injections \\+0$'),
    /^memory: A control without the scope: \d+ operations: nodes \+\d+, held \d+; funcs \+[1-9]/,
    /^memory: B: \d+ operations, each in a scope of the caller's: (nodes \d+, funcs \d+, modify \d+, injections \d+) -> \1$/,
    /^memory: C: with no feature, \d+ operations grow the heap by \d+/,
    ...recording.map((name) =>
      new RegExp('^memory: C ' + name + ': N=\\d+, \\+\\d+ slots \\((exactly|at most) \\d+\\)')),
  ]
}

// What dart's feature suite prints of the waits and the attempts a deadline
// ends, for the features its record says the SDK generates: five waits of
// netsim's, and one each of ratelimit's, of retry's and of the mock's.
function dartDeadline(rec) {
  const has = (name) => (rec.features || FEATURES).includes(name)
  const waits = (has('netsim') ? 5 : 0) + (has('ratelimit') ? 1 : 0) + (has('retry') ? 1 : 0) + 1
  return !has('timeout') ? [] : [
    new RegExp('^timeout: ' + waits + ' wait\\(s\\) ended at the deadline, ' +
      '0 late report\\(s\\) or request\\(s\\)$'),
    ...(has('cost') ?
      [/^cost: 10 timed out request\(s\) charged 10 attempt\(s\) to their operation, 0 to _\.direct$/] : []),
  ]
}

// What a suite prints once it has run its tests of what sdkgen 5.7.0 to 5.9.0
// changed: the paging table, the settings of a feature that starts, an event
// stream past its bound, the methods of a direct request, cut answers, large
// whole numbers sent back, and values of a program's own types, among them maps
// that hold each other.
const COVERED = [
  {
    line: /^paging: 68 case\(s\) walked$/,
    where: (features) => features.includes('paging'),
    targets: ['dart', 'haskell', 'lean']
  },
  {
    line: /^features: a client held [1-9]\d* setting\(s\) of the model$/,
    where: (features) => 0 < features.length,
    targets: ['dart', 'haskell', 'lean']
  },
  { line: /^event stream: let go past 64 byte\(s\), at chunk \d+ of 2000$/, targets: ['dart', 'lean'] },
  {
    line: /^methods: HEAD, OPTIONS, PURGE went out as given, and TRACE was refused$/,
    targets: ['dart', 'haskell']
  },
  { line: /^answers: [1-9]\d* whole and 22 cut short, 0 misread$/, targets: ['dart'] },
  { line: /^numbers: 4 sent back in [1-9]\d* place\(s\)$/, targets: ['dart', 'haskell', 'lean'] },
  { line: /^plain: read [1-9]\d* value\(s\)$/, targets: ['dart'] },
  { line: /^linked: 28 call\(s\) refused$/, targets: ['dart'] },
]

function covered(target, rec) {
  return COVERED.filter(({ where, targets }) => targets.includes(target) &&
    (null == where || where(rec.features || FEATURES))).map(({ line }) => line)
}

// What a suite prints of requests that meet around a refresh, in each model that
// has the line on rotated tokens: dart's at steps of its one event loop, and
// haskell's on threads of their own, which register values to be masked as well.
// A client of lean's serves one thread.
const SHARED = {
  dart: [
    /^secrets: a request refused on the token it carried took the one refreshed since: 1 exchange\(s\)$/,
    /^secrets: a refusal at [1-9]\d* step\(s\) around the end of a refresh took its token$/,
  ],
  haskell: [
    /^refresh: ([1-9]\d*) of \1 first requests shared 1 failed refresh\(s\)$/,
    /^refusal: ([1-9]\d*) of \1 refused requests shared 1 refresh\(s\)$/,
    /^placement: ([1-9]\d*) of \1 requests made while a token was refreshed shared 1 refresh\(s\)$/,
    /^renewal: ([1-9]\d*) of \1 requests past their token's life shared 1 refresh\(s\)$/,
    /^masking: ([1-9]\d*) of \1 values that \d+ threads registered at once are masked$/,
  ],
  lean: [],
}

function shared(target, rec) {
  return (rec.keyless || []).includes(ROTATED) ? SHARED[target] : []
}

// What every suite prints once its construction and secrets tests have
// passed: the values construction refused where an option takes a map, where
// the SDK generates the secrets feature, the clients an exchange with no name
// built with auth off, and, where its model counts the credential the client's
// options set, the requests that each kept the call's.
function contract(rec) {
  return [
    /^construction: refused [1-9]\d* value\(s\) given where a map is expected$/,
    ...((rec.features || FEATURES).includes('secrets') ?
      [/^secrets: auth off with an unnamed exchange: 2 client\(s\) built$/] : []),
    ...((rec.keyless || []).flatMap((line) => {
      const place = /^secrets: the client's (\w+) sent on /.exec(line)?.[1]
      return null == place ? [] :
        [new RegExp("^secrets: the call's own " + place + ' kept on ([1-9]\\d*) of \\1 request\\(s\\)$')]
    })),
  ]
}

const SUITES = {
  dart: {
    version: ['dart', '--version'],
    steps: [['dart', 'pub', 'get'], ['dart', 'analyze'], ['dart', 'run', 'test/main.dart']],
    printed: dartDeadline,
  },
  // What a test may allocate on average, in MB. Building a client is most of
  // it, and takes far more where it checks every option left unset. Where the
  // model starts a feature, each client checks that feature's options too.
  haskell: { version: ['ghc', '--version'], steps: [['make', 'test']], alloc: 200, startedAlloc: 400 },
  lean: { version: ['lean', '--version'], steps: [['make', 'test']], printed: leanMemory },
}

// A tally names a count of passes and of failures, as each suite prints them:
// dart `pass: 141  fail: 0`, haskell `TOTAL  PASS 1420  FAIL 0`, lean one
// `PASS n  FAIL m` per executable.
const TALLY = /\bpass:?[ \t]+(\d+)[ \t]+fail:?[ \t]+(\d+)/gi

// What haskell's runner prints of the memory its SDK tests allocate.
const ALLOC_LINE = /^SDK[ \t]+ALLOC (\d+) MB a test$/

// What a suite prints for each primary corpus section it runs.
const CORPUS_LINE = /^primary\.(\w+): ran (\d+) of (\d+) case\(s\)$/

const LEAN_PIN = /^leanprover\/lean4:v(\d+\.\d+\.\d+(?:-rc\d+)?)$/

// The suffix a lean release archive carries for this machine.
const LEAN_PLATFORM = {
  'linux-x64': 'linux', 'linux-arm64': 'linux_aarch64',
  'darwin-x64': 'darwin', 'darwin-arm64': 'darwin_aarch64',
}


async function generate(out, env = process.env, name = 'open') {
  const spec = MODELS[name]
  if (null == spec) {
    throw new Error('unknown model: ' + name + ' (the models are ' + Object.keys(MODELS).join(', ') + ')')
  }
  const csg = createSdkgen(env)

  // lean's plugin groups compile C against libcurl, so a machine without it
  // builds lean with none, unless SDKS_LIBCURL=required makes that a failure.
  const without = {}
  if (null == libcurl(env)) {
    const reason = 'no libcurl development files here (`' + cc(env) +
      ' -print-file-name=libcurl.so` names none; libcurl4-openssl-dev or libcurl-devel has them)'
    if ('required' === env.SDKS_LIBCURL) {
      throw new Error('lean: SDKS_LIBCURL=required, but there are ' + reason)
    }
    without.lean = reason
  }

  const features = spec.features || FEATURES
  const consumer = stageConsumer({ recordLog: true })
  try {
    await consumer.addPackage(PKG)
    for (const feature of features) {
      await consumer.add('feature', consumer.bundledRef('feature', feature))
    }
    compile(consumer)

    const model = (plugins) => consumerModel(consumer.sdk,
      CHILD + SHAPES + OWNID + BINARY + (spec.entity || '') + active(features) + spec.auth + (spec.option || '') +
      (plugins && features.includes('secrets') ? PLUGINS : ''))

    const files = await sdkFiles(consumer, model(true))
    if (0 < Object.keys(without).length) {
      const plain = await sdkFiles(consumer, model(false))
      for (const [target, reason] of Object.entries(without)) {
        console.log(target + ': generated without its secrets plugin groups: ' + reason)
        for (const rel of Object.keys(files)) {
          if (rel.startsWith(target + '/')) delete files[rel]
        }
        for (const rel of Object.keys(plain)) {
          if (rel.startsWith(target + '/')) files[rel] = plain[rel]
        }
      }
    }

    for (const [entity, op] of spec.shown || []) {
      const pages = await generateInto(consumer, { model: only(model(true), entity, op), root: docsRoot() })
      for (const page of READMES) {
        files[Path.join(PAGES, entity + '-' + op, page)] = pages.files[page]
      }
    }

    const data = await generateInto(consumer, { model: model(true), root: buildRoot(csg) })

    Fs.rmSync(out, { recursive: true, force: true })
    for (const [rel, content] of Object.entries({ ...files, ...data.files })) {
      Fs.mkdirSync(Path.dirname(Path.join(out, rel)), { recursive: true })
      Fs.writeFileSync(Path.join(out, rel), content)
    }
  }
  finally {
    consumer.cleanup()
  }

  Fs.copyFileSync(Path.join(csg, SCAFFOLD, 'test', 'test.json'),
    Path.join(out, '.sdk', 'test', 'test.json'))
  Fs.writeFileSync(Path.join(out, RECORD),
    JSON.stringify({
      model: name, features, keyless: spec.keyless, swept: spec.swept || SWEPT, without,
      ...(spec.sets ? { sets: true } : {}), ...(spec.unplaced ? { unplaced: spec.unplaced } : {}),
      ...(spec.started ? { started: spec.started } : {}), ...(spec.documents ? { documents: true } : {}),
      examples: [...(null === spec.prints ? [] : [{ dir: '.', prints: spec.prints || 'id: test01' }]),
        ...(spec.shown || []).map(([entity, op, prints]) =>
          ({ dir: Path.join(PAGES, entity + '-' + op), prints }))],
    }, null, 2) + '\n')

  for (const target of TARGETS) {
    if (!Fs.existsSync(Path.join(out, target))) throw new Error(target + ': nothing generated')
  }
}


async function sdkFiles(consumer, model) {
  const sdk = await generateInto(consumer, { model, top: true })
  // The root's guide names the placeholders a project's own templates take.
  const leaks = sdk.leaks.filter((leak) => !leak.startsWith('AGENTS.md: '))
  if (0 < leaks.length) {
    throw new Error('placeholders survived generation: ' + leaks.join(', '))
  }
  return { ...sdk.files }
}


// The C compiler the lean Makefile runs, as make picks it.
function cc(env) {
  return String(env.CC || 'cc').trim()
}


// Where libcurl is, asked of the C compiler as the lean Makefile asks it, or
// null when it names no file.
function libcurl(env = process.env) {
  const [bin, ...flags] = cc(env).split(/\s+/)
  const res = spawnSync(bin, [...flags, '-print-file-name=libcurl.so'], { env, encoding: 'utf8' })
  const file = String(res.stdout || '').trim()
  return 0 === res.status && '' !== file && 'libcurl.so' !== file ? file : null
}


function record(out) {
  const file = Path.join(out, RECORD)
  return Fs.existsSync(file) ? JSON.parse(Fs.readFileSync(file, 'utf8')) : {}
}


// What generate left out of a target, and why, for run to report.
function leftOut(target, out) {
  const reason = (record(out).without || {})[target]
  return null == reason ? null :
    target + ': built without its secrets plugin groups, so their vendored sources ' +
    'were not compiled: ' + reason
}


// create-sdkgen's own BuildSDK, rather than a copy that could drift from it.
function buildRoot(csg) {
  const sucrase = require('sucrase')
  const file = Path.join(csg, SCAFFOLD, 'src', 'BuildSDK.ts')
  const code = sucrase.transform(Fs.readFileSync(file, 'utf8'), {
    transforms: ['typescript', 'imports'], filePath: file,
  }).code

  const mod = { exports: {} }
  new Function('require', 'module', 'exports', code)(require, mod, mod.exports)
  const { BuildSDK } = mod.exports

  return cmp(function Root(props) {
    props.ctx$.model = props.model
    Project({}, () => BuildSDK({}))
  })
}


async function run(target, out, env = process.env, held = true) {
  const suite = SUITES[target]
  if (null == suite) throw new Error('unknown target: ' + target)

  const tc = await toolchain(target, out, env)
  console.log('\n' + target + ': under ' + tc.describe)

  let output = ''
  for (const [cmd, ...args] of suite.steps) {
    console.log('\n$ ' + [cmd, ...args].join(' '))
    const res = await exec(cmd, args, tc.cwd, tc.env)
    output += res.output
    if (0 !== res.code) throw new Error(target + ': `' + [cmd, ...args].join(' ') +
      '` exited with ' + res.code)
  }

  const tallies = output.split('\n').flatMap((line) => [...line.matchAll(TALLY)].map((m) => ({
    line: line.trim(), pass: Number(m[1]), fail: Number(m[2]),
  })))
  const bad = tallies.filter((t) => 0 === t.pass || 0 < t.fail)

  if (0 === tallies.length || 0 < bad.length) {
    throw new Error(target + ': ' + (0 === tallies.length ?
      'the suite printed no pass and fail counts, so nothing shows it ran' :
      'a suite ran nothing or failed: ' + bad.map((t) => t.line).join('; ')))
  }

  const lines = output.split('\n').map((line) => line.trim())
  const printed = new Set(lines)
  const unprinted = (held ? record(out).keyless || [] : []).filter((line) => !printed.has(line))
  if (0 < unprinted.length) {
    throw new Error(target + ': the keyless construction test did not print ' +
      unprinted.map((line) => JSON.stringify(line)).join(', '))
  }

  const rec = record(out)
  if (held && 'secrets' === rec.started) {
    const ran = lines.filter((line) => /^keyless: (sent|refused|401)\b/.test(line))
    const resolved = lines.filter((line) => line.includes(KEYLESS_RESOLVED)).length
    if (0 < ran.length || resolved < 2) {
      throw new Error(target + ': ' + (0 < ran.length ?
        'a keyless case ran though its clients start the secrets feature: ' +
          ran.map((line) => JSON.stringify(line)).join(', ') :
        resolved + ' keyless case(s) skipped saying "' + KEYLESS_RESOLVED + '", where at least 2 must'))
    }
  }

  const unmatched = (!held ? [] :
    [...contract(rec), ...covered(target, rec), ...shared(target, rec),
      ...(suite.printed ? suite.printed(rec) : [])])
    .filter((re) => !lines.some((l) => re.test(l)))
  if (0 < unmatched.length) {
    throw new Error(target + ': the suite printed no line matching ' +
      unmatched.map((re) => re.source).join(', '))
  }

  const bound = rec.started ? suite.startedAlloc : suite.alloc
  const alloc = held && null != bound ? lines.map((line) => ALLOC_LINE.exec(line)).find(Boolean) : null
  if (held && null != bound && !(Number(alloc?.[1]) <= bound)) {
    throw new Error(target + ': ' + (null == alloc ? 'the suite printed no "SDK ALLOC N MB a test" line' :
      'a test allocates ' + alloc[1] + ' MB on average, over the ' + bound + ' MB it may'))
  }

  const unswept = (held ? record(out).swept || [] : []).filter((name) => !lines.some((line) =>
    new RegExp('^clean: ' + name + ' swept [1-9]\\d* surface\\(s\\), 0 leak\\(s\\)$').test(line)))
  if (0 < unswept.length) {
    throw new Error(target + ': the clean sweep did not print ' +
      unswept.map((name) => JSON.stringify('clean: ' + name + ' swept N surface(s), 0 leak(s)')).join(', '))
  }

  const sections = held ? lines.map((line) => CORPUS_LINE.exec(line)).filter(Boolean) : []
  const short = sections.filter((m) => '0' === m[3] || m[2] !== m[3])
  if (0 < short.length) {
    throw new Error(target + ': a primary corpus section ran other than the cases it declares: ' +
      short.map((m) => JSON.stringify(m[0])).join(', '))
  }
  // lean names a section its corpus lacks as skipped, and passes without it.
  const unrun = ['makePoint', 'clean'].filter((name) => held && !sections.some((m) => name === m[1]))
  if (0 < unrun.length) {
    throw new Error(target + ': the suite printed no ' +
      unrun.map((name) => '"primary.' + name + ': ran N of M case(s)"').join(' or ') + ' line')
  }

  // A set model's suites skip only what sdkgen's set lanes let them: a secrets
  // test of a set this SDK lacks, which says so, and, where no set sends a key
  // as given, or alone, where the primary places one, the corpus's case of that.
  if (held && rec.sets) {
    const skipped = lines.filter((line) => line.startsWith('skip: secrets') && !SET_SKIP.test(line) &&
      !('lean' === target && LEAN_PLACE_SKIP === line))
    if (0 < skipped.length) {
      throw new Error(target + ': secrets tests were skipped with auth on: ' +
        skipped.map((line) => JSON.stringify(line)).join(', '))
    }
    const said = lines.map((line) => UNPLACED_SKIP.exec(line)?.[1])
    for (const [name, reason] of Object.entries(UNPLACED)) {
      if ((name === rec.unplaced) !== said.includes(reason)) {
        throw new Error(target + ': the primary corpus ' + (name === rec.unplaced ? 'did not skip' : 'skipped') +
          ' prepareAuth saying "' + reason + '"')
      }
    }
    if (null == rec.unplaced && !sections.some((m) => 'prepareAuth' === m[1])) {
      throw new Error(target + ': the suite printed no "primary.prepareAuth: ran N of M case(s)" line')
    }
  }

  const examples = held ? await runShown(target, out, rec.examples || [], tc) : 0
  const documents = held && rec.documents ? await runDocuments(target, out, tc) : 0

  console.log('\n' + target + ': ' + tallies.map((t) => t.line).join('; ') +
    (0 < examples ? '\n' + target + ': ' + examples + ' offline README example(s) ran, ' +
      'each printing its record' : '') +
    (0 < documents ? '\n' + target + ': ' + documents + ' README example(s) sent a document of their own' : '') +
    '\n' + target + ': under ' + tc.describe)

  return {
    toolchain: tc.describe, version: tc.version, bin: tc.bin, tallies, output,
    note: leftOut(target, out),
  }
}


// Builds and runs each offline example of the pages a record names, and
// answers how many there were. A page without its example fails too.
async function runShown(target, out, shown, tc) {
  const examples = shown.flatMap(({ dir, prints }) => {
    const paths = OFFLINE[target].pages
    const found = offlineExamples(Object.fromEntries(paths
      .filter((page) => Fs.existsSync(Path.join(out, dir, page)))
      .map((page) => [page, Fs.readFileSync(Path.join(out, dir, page), 'utf8')])), target)
    const bare = paths.filter((page) => !found.some((ex) => page === ex.path))
    if (0 < bare.length) {
      throw new Error(target + ': no offline example in ' + bare.map((page) => Path.join(dir, page)).join(', '))
    }
    return found.map((ex) => ({ ...ex, path: Path.join(dir, ex.path), prints }))
  })
  if (0 === examples.length) return 0

  const results = await runExamples(target, tc.cwd, examples, ([cmd, ...args]) => {
    console.log('\n$ ' + [cmd, ...args].join(' '))
    return exec(cmd, args, tc.cwd, tc.env)
  })
  const wrong = results.filter((r) => 0 !== r.code ||
    !new RegExp('\\b' + r.prints.replace(': ', ': ?') + '\\b').test(r.output))
  if (0 < wrong.length) {
    throw new Error(target + ': ' + wrong.map((r) => 'the offline example of ' + r.path +
      (0 === r.code ? ' did not print ' + JSON.stringify(r.prints) : ' exited with ' + r.code)).join('; '))
  }
  return results.length
}


// Builds and runs the README's example of a document of the caller's own, and
// answers how many there were. No server answers it.
async function runDocuments(target, out, tc) {
  if (null == OWN_DOCUMENT[target]) return 0
  const page = target + '/README.md'
  const examples = documentExamples({ [page]: Fs.readFileSync(Path.join(out, page), 'utf8') }, target)
  if (0 === examples.length) throw new Error(target + ': no example of a document in ' + page)

  const results = await runExamples(target, tc.cwd, examples, ([cmd, ...args]) => {
    console.log('\n$ ' + [cmd, ...args].join(' '))
    return exec(cmd, args, tc.cwd, tc.env)
  })
  const wrong = results.filter((r) => 0 !== r.code || !r.prints.test(r.output))
  if (0 < wrong.length) {
    throw new Error(target + ': the example of a document in ' + page + ' exited with ' + wrong[0].code +
      ' and printed ' + JSON.stringify(wrong[0].output.trim().split('\n').slice(-3).join(' | ')))
  }
  return results.length
}


// Only lean pins a toolchain, in the SDK root itself, so each root selects its
// own: a base branch's SDK may pin another release than the change's.
async function toolchain(target, out, env = process.env) {
  const suite = SUITES[target]
  if (null == suite) throw new Error('unknown target: ' + target)

  const cwd = Path.join(out, target)
  const pin = 'lean' === target ? leanPin(out) : null
  const bin = null == pin ? null : leanBin(pin.version, env)
  const childEnv = null == bin ? env :
    { ...env, PATH: bin + Path.delimiter + (env.PATH || '') }

  const [cmd, ...args] = suite.version
  const res = await exec(cmd, args, cwd, childEnv, false).catch((err) => {
    throw new Error(target + ': `' + cmd + '` could not run' +
      (null == bin ? ' from PATH' : ' from ' + bin) + ': ' + err.message)
  })
  if (0 !== res.code) {
    throw new Error(target + ': `' + suite.version.join(' ') + '` exited with ' + res.code)
  }
  const version = res.output.trim().split('\n')[0].trim()

  if (null != pin && !leanVersion(pin.version).test(version)) {
    throw new Error('lean: ' + Path.join(cwd, 'lean-toolchain') + ' pins ' + pin.pin +
      ' but the lean ' + (null == bin ? 'on PATH' : 'at ' + bin) + ' reports "' + version +
      '"; `sdks.js install lean ' + out + '` unpacks the pinned release under LEAN_TOOLCHAINS')
  }

  const describe = version + ' from ' + (null == bin ? 'PATH' : bin) +
    (null == pin ? '' : ', as lean-toolchain pins')

  return { cwd, env: childEnv, pin, bin, version, describe }
}


function leanPin(out) {
  const file = Path.join(out, 'lean', 'lean-toolchain')
  const pin = Fs.readFileSync(file, 'utf8').trim()
  const m = LEAN_PIN.exec(pin)
  if (null == m) {
    throw new Error('lean: unexpected toolchain ' + JSON.stringify(pin) + ' in ' + file)
  }
  return { pin, version: m[1] }
}


function leanVersion(version) {
  return new RegExp('\\bversion ' + version.replace(/\./g, '\\.') + '(?![\\w.-])')
}


// The directory a release archive unpacks to, which is how a version is found
// under LEAN_TOOLCHAINS.
function leanRelease(version) {
  const machine = process.platform + '-' + process.arch
  const platform = LEAN_PLATFORM[machine]
  if (null == platform) throw new Error('lean: no release is named for ' + machine)
  return 'lean-' + version + '-' + platform
}


// The unpacked pinned release, or null for PATH to serve.
function leanBin(version, env) {
  const dir = env.LEAN_TOOLCHAINS
  if (null == dir || '' === dir) return null
  const bin = Path.join(dir, leanRelease(version), 'bin')
  return Fs.existsSync(Path.join(bin, 'lake')) ? bin : null
}


// Unpacks the release the lean SDK at <out> pins under LEAN_TOOLCHAINS, when
// it is not there yet. The other targets have nothing to install.
async function install(target, out, env = process.env, download = downloadLean) {
  if (null == SUITES[target]) throw new Error('unknown target: ' + target)
  if ('lean' !== target) {
    console.log(target + ': nothing to install, the toolchain on PATH serves')
    return null
  }

  const dir = env.LEAN_TOOLCHAINS
  if (null == dir || '' === dir) {
    throw new Error('set LEAN_TOOLCHAINS to a directory to unpack lean releases into')
  }

  const pin = leanPin(out)
  const release = leanRelease(pin.version)
  let bin = leanBin(pin.version, env)
  if (null == bin) {
    await download(pin.version, release, dir)
    bin = leanBin(pin.version, env)
    if (null == bin) {
      throw new Error('lean: ' + release + ' did not unpack to ' + Path.join(dir, release, 'bin', 'lake'))
    }
  }

  console.log(pin.pin + ' at ' + bin)
  return bin
}


// Run after the <head> SDK fails its suite: whether the <base> branch's SDK,
// under the toolchain it pins, fails too.
async function compare(target, head, base, name, env = process.env, download = downloadLean) {
  const under = (out) => toolchain(target, out, env)
    .then((tc) => tc.describe, () => 'no toolchain it could run under')
  const headTc = await under(head)
  const sdk = 'the ' + target + ' SDK'

  try {
    await install(target, base, env, download)
  }
  catch (err) {
    return { level: 'warning', message: 'no verdict: the toolchain ' + sdk + ' on ' + name +
      ' pins did not install (' + err.message + '); this change ran under ' + headTc }
  }

  // Its tallies alone: the lines this pack's keyless and clean tests print are
  // not the base branch's to print.
  try {
    const res = await run(target, base, env, false)
    return { level: 'error', message: sdk + ' passes on ' + name + ' under ' + res.toolchain +
      ', so this change breaks it under ' + headTc }
  }
  catch (err) {
    console.error('\n' + err.message)
    return { level: 'warning', message: sdk + ' fails on ' + name + ' as well, under ' +
      await under(base) + '; this change ran under ' + headTc }
  }
}


async function downloadLean(version, release, dir) {
  const url = 'https://releases.lean-lang.org/lean4/v' + version + '/' + release + '.zip'
  console.log('lean: fetching ' + url + ' into ' + dir)
  Fs.mkdirSync(dir, { recursive: true })

  const zip = Path.join(dir, release + '.zip')
  const res = await fetch(url)
  if (!res.ok) throw new Error('lean: ' + url + ' answered ' + res.status)
  await pipeline(Readable.fromWeb(res.body), Fs.createWriteStream(zip))

  const unzip = await exec('unzip', ['-q', '-o', zip, '-d', dir], dir, process.env)
  if (0 !== unzip.code) throw new Error('lean: `unzip ' + zip + '` exited with ' + unzip.code)
  Fs.rmSync(zip)
}


// A command that prints nothing for this long has hung: a test program that
// left a socket open never exits.
const QUIET_MS = 8 * 60 * 1000

function exec(cmd, args, cwd, env, relay = true) {
  return new Promise((resolve, reject) => {
    const child = spawn(cmd, args, { cwd, env, stdio: ['ignore', 'pipe', 'pipe'] })
    const quiet = Number(env.SDKS_QUIET_MS) || QUIET_MS
    let output = ''
    const hung = setTimeout(() => {
      child.kill('SIGKILL')
      child.stdout.destroy()
      child.stderr.destroy()
      reject(new Error('`' + [cmd, ...args].join(' ') + '` printed nothing for ' + quiet / 1000 +
        ' s and was stopped; the last line it printed: ' + JSON.stringify(output.trim().split('\n').pop())))
    }, quiet)
    const collect = (stream) => (chunk) => {
      hung.refresh()
      output += chunk
      if (relay) stream.write(chunk)
    }
    const ended = (settle) => (value) => {
      clearTimeout(hung)
      settle(value)
    }
    child.stdout.on('data', collect(process.stdout))
    child.stderr.on('data', collect(process.stderr))
    child.on('error', ended(reject))
    child.on('close', ended((code) => resolve({ code, output })))
  })
}


function createSdkgen(env = process.env) {
  const dir = env.CREATE_SDKGEN
  if (null == dir || '' === dir) {
    throw new Error('set CREATE_SDKGEN to a @voxgig/create-sdkgen package root')
  }
  return Path.resolve(dir)
}


Object.assign(MODELS, { "open": MODELS["argued"], "required": MODELS["acts"], "public": MODELS["keyed"], "query": MODELS["three"], "cookie": MODELS["files"], "moved": MODELS["bare"], "few": MODELS["shapes"], "two-required": MODELS["graphql"], "two-served": MODELS["pair"], "signing": MODELS["together"], "signing-required": MODELS["alike"], "client": MODELS["grant"], "refresh": MODELS["login"], "bound": MODELS["basic"] })


async function main([verb, ...args]) {
  const out = (i) => Path.resolve(args[i])
  if ('generate' === verb && [1, 2].includes(args.length)) return generate(out(0), process.env, args[1])
  if ('run' === verb && 2 === args.length) {
    const { note } = await run(args[0], out(1))
    return null == note ? null : console.log('::warning::' + note)
  }
  if ('install' === verb && 2 === args.length) return install(args[0], out(1))
  if ('compare' === verb && 4 === args.length) {
    const { level, message } = await compare(args[0], out(1), out(2), args[3])
    return console.log('::' + level + '::' + message)
  }
  throw new Error('usage: sdks.js generate <out> [' + Object.keys(MODELS).join('|') + '] | ' +
    'run <target> <out> | ' +
    'install <target> <out> | compare <target> <head-out> <base-out> <base-name>')
}


if (require.main === module) {
  main(process.argv.slice(2)).catch((err) => {
    console.error('\n' + (err?.message ?? err))
    process.exit(1)
  })
}


module.exports = {
  SUITES, TALLY, FEATURES, GROUPS, MODELS, RECORD, UNPLACED, generate, run, install, toolchain, compare,
  leanPin, leanRelease, libcurl,
}
