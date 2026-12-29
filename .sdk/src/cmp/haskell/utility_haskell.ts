import * as Path from 'node:path'

import {
  clone,
  walk,
} from '@voxgig/struct'

import {
  canonScalarKey,
  credentialIds,
  each,
  entityIdField,
  fact,
  matchExampleItems,
  optionDocs,
  optionPairs,
  optionPath,
  requiredItems,
  serverVariableOption,
  targetFeatures,
} from '@voxgig/sdkgen'
import * as Sdkgen from '@voxgig/sdkgen'

import { KIT } from '@voxgig/apidef'

import { mockExample } from './mockExample_haskell'
import type { MockPairs } from './mockExample_haskell'


function projectPath(suffix?: string): string {
  return Path.normalize(Path.join(__dirname, '../../..', suffix ?? ''))
}


// The cabal package name, which the manifest, its file and the docs share.
function pkgName(model: any): string {
  const org = (model.origin || 'voxgig-sdk').replace(/-sdk$/, '')
  return `${org}-${model.name}-sdk`.toLowerCase().replace(/[^a-z0-9-]/g, '-')
}


// Haskell reserved words that cannot be used as identifiers.
const HS_RESERVED = new Set<string>([
  'case', 'class', 'data', 'default', 'deriving', 'do', 'else', 'foreign',
  'if', 'import', 'in', 'infix', 'infixl', 'infixr', 'instance', 'let',
  'module', 'newtype', 'of', 'then', 'type', 'where', 'as', 'hiding',
  'qualified',
])


// What the Prelude exports by name. An accessor of the same name is ambiguous
// wherever both are in scope, and a local binding of it hides the Prelude's.
const HS_PRELUDE = new Set<string>([
  'abs', 'acos', 'acosh', 'all', 'and', 'any', 'appendFile', 'asTypeOf',
  'asin', 'asinh', 'atan', 'atan2', 'atanh', 'break', 'ceiling', 'compare',
  'concat', 'concatMap', 'const', 'cos', 'cosh', 'curry', 'cycle',
  'decodeFloat', 'div', 'divMod', 'drop', 'dropWhile', 'either', 'elem',
  'encodeFloat', 'enumFrom', 'enumFromThen', 'enumFromThenTo', 'enumFromTo',
  'error', 'errorWithoutStackTrace', 'even', 'exp', 'exponent', 'fail',
  'filter', 'flip', 'floatDigits', 'floatRadix', 'floatRange', 'floor',
  'fmap', 'foldMap', 'foldl', 'foldl1', 'foldr', 'foldr1', 'fromEnum',
  'fromInteger', 'fromIntegral', 'fromRational', 'fst', 'gcd', 'getChar',
  'getContents', 'getLine', 'head', 'id', 'init', 'interact', 'ioError',
  'isDenormalized', 'isIEEE', 'isInfinite', 'isNaN', 'isNegativeZero',
  'iterate', 'last', 'lcm', 'length', 'lex', 'liftA2', 'lines', 'log',
  'logBase', 'lookup', 'map', 'mapM', 'mapM_', 'mappend', 'max', 'maxBound',
  'maximum', 'maybe', 'mconcat', 'mempty', 'min', 'minBound', 'minimum',
  'mod', 'negate', 'not', 'notElem', 'null', 'odd', 'or', 'otherwise', 'pi',
  'pred', 'print', 'product', 'properFraction', 'pure', 'putChar', 'putStr',
  'putStrLn', 'quot', 'quotRem', 'read', 'readFile', 'readIO', 'readList',
  'readLn', 'readParen', 'reads', 'readsPrec', 'realToFrac', 'recip', 'rem',
  'repeat', 'replicate', 'return', 'reverse', 'round', 'scaleFloat', 'scanl',
  'scanl1', 'scanr', 'scanr1', 'seq', 'sequence', 'sequenceA', 'sequence_',
  'show', 'showChar', 'showList', 'showParen', 'showString', 'shows',
  'showsPrec', 'significand', 'signum', 'sin', 'sinh', 'snd', 'span',
  'splitAt', 'sqrt', 'subtract', 'succ', 'sum', 'tail', 'take', 'takeWhile',
  'tan', 'tanh', 'toEnum', 'toInteger', 'toRational', 'traverse', 'truncate',
  'uncurry', 'undefined', 'unlines', 'until', 'unwords', 'unzip', 'unzip3',
  'userError', 'words', 'writeFile', 'zip', 'zip3', 'zipWith', 'zipWith3'
])


// SdkClient's own names, and those it takes unqualified from other modules.
const HS_SDK_NAMES = new Set<string>([
  'cCleancfg', 'cClient', 'cConfig', 'cCtrl', 'cData', 'cEntity', 'cEntopts',
  'cId', 'cMatch', 'cMeta', 'cOp', 'cOpmap', 'cOptable', 'cOptions', 'cOut',
  'cPoint', 'cReqdata', 'cReqmatch', 'cResponse', 'cResult', 'cScratch',
  'cShared', 'cSpec', 'cUtility', 'clConfig', 'clFeatures', 'clHeld',
  'clMakeFeature', 'clMode', 'clOptions', 'clRootctx', 'clTrack', 'clUtility',
  'clientMode', 'csClient', 'csConfig', 'csCtrl', 'csData', 'csEntity',
  'csEntopts', 'csMatch', 'csMeta', 'csOpmap', 'csOpname', 'csOptions',
  'csPoint', 'csReqdata', 'csReqmatch', 'csResponse', 'csResult', 'csShared',
  'csSpec', 'csUtility', 'defaultCtxSpec', 'eClient', 'eCreate', 'eData',
  'eDataGet', 'eDataSet', 'eDeleted', 'eEntctx', 'eEntopts', 'eList', 'eLoad',
  'eMake', 'eMarkDeleted', 'eMatch', 'eName', 'ePatch', 'eRemove', 'eStream',
  'eUpdate', 'eUtility', 'fActive', 'fHook', 'fInit', 'fName', 'fOptions',
  'fVersion', 'makeConfig', 'makeFeature', 'newSdk', 'newSdk0', 'opAlias',
  'opEntity', 'opInput', 'opName', 'opPoints', 'options', 'readIORef', 'sClone',
  'sEscre', 'sEscurl', 'sGetelem', 'sGetpath', 'sGetprop', 'sIsempty',
  'sItems', 'sJsonify', 'sKeysof', 'sMerge', 'sSelect', 'sSetprop', 'sSize',
  'sStringify', 'sTransform', 'sValidate', 'sWalk', 'testSdk', 'testSdk0',
  'uCustom', 'uFetcher', 'uParam', 'uStruct'
])


// A collision-free lower-camel Haskell identifier for a model name.
function hsVarName(name: string): string {
  let s = String(name).replace(/[^a-zA-Z0-9_]/g, '_')
  if (s.length === 0) {
    s = 'x'
  }
  s = s.charAt(0).toLowerCase() + s.slice(1)
  if (!/^[a-z_]/.test(s)) {
    s = 'e_' + s
  }
  return HS_RESERVED.has(s) || HS_PRELUDE.has(s) || HS_SDK_NAMES.has(s) ? s + '_' : s
}


// A Haskell string literal (7-bit safe: non-printable / non-ASCII use the
// decimal numeric escape with a `\&` separator so digits never merge).
function hsString(s: string): string {
  let out = '"'
  for (const ch of String(s)) {
    const code = ch.codePointAt(0) as number
    if (ch === '"') out += '\\"'
    else if (ch === '\\') out += '\\\\'
    else if (ch === '\n') out += '\\n'
    else if (ch === '\t') out += '\\t'
    else if (ch === '\r') out += '\\r'
    else if (code >= 32 && code < 127) out += ch
    else out += '\\' + code + '\\&'
  }
  return out + '"'
}


function formatHsValue(val: any): string {
  if (val === null || val === undefined) {
    return 'CVNull'
  }
  if (typeof val === 'string') {
    return '(CVStr ' + hsString(val) + ')'
  }
  if (typeof val === 'number') {
    return '(CVNum (' + (Number.isFinite(val) ? String(val) : '0') + '))'
  }
  if (typeof val === 'boolean') {
    return '(CVBool ' + (val ? 'True' : 'False') + ')'
  }
  if (Array.isArray(val)) {
    const items = val.map((v) => formatHsValue(v)).join(', ')
    return '(CVList [' + items + '])'
  }
  if (typeof val === 'object') {
    const items = Object.keys(val)
      .map((k) => '(' + hsString(k) + ', ' + formatHsValue(val[k]) + ')')
      .join(', ')
    return '(CVMap [' + items + '])'
  }
  return 'CVNull'
}


const MODEL_META = ['index$', 'key$', 'val$']

// Keys whose value IS the default the runtime already assumes when the key is
// absent, so emitting them is pure payload.
const CONFIG_DEFAULT: Record<string, any> = {
  active: true,
  req: false,
  reqd: false,
}

// Subtrees carrying user payload rather than schema. An active:true inside an
// OpenAPI example is DATA, not a default, so default-pruning stops at these
// keys and everything below them is passed through untouched.
const PAYLOAD_KEYS = ['default', 'example', 'examples']

function clean(o: any, dropDefaults?: boolean): any {
  const prune = (node: any, defaults: boolean): any => {
    if (Array.isArray(node)) {
      return node.map((n: any) => prune(n, defaults))
    }
    if (null != node && 'object' === typeof node) {
      const out: any = {}
      for (const k of Object.keys(node)) {
        if (MODEL_META.includes(k)) {
          continue
        }
        if (defaults && k in CONFIG_DEFAULT && CONFIG_DEFAULT[k] === node[k]) {
          continue
        }
        out[k] = prune(node[k], defaults && !PAYLOAD_KEYS.includes(k))
      }
      return out
    }
    return node
  }
  return prune(o, true === dropDefaults)
}


// A string is a link by path parameter, and so is a record of kind `param`.
function hasParamAncestors(ent: any): boolean {
  const chains = ent?.relations?.ancestors
  return Array.isArray(chains) && chains.some((chain: any) =>
    (Array.isArray(chain) ? chain : [chain]).some((link: any) =>
      'string' === typeof link || ('param' === link?.kind && 'string' === typeof link.entity)))
}


// Whether a call of an operation gives its arguments alone, and no body.
function bodyless(op: any): boolean {
  const points = each(op?.points || []).filter((pt: any) => false !== pt?.a)
  return 0 < points.length &&
    points.every((pt: any) => true === pt.nb && 'graphql' !== pt.k)
}


// A type-correct Haskell `Value` literal for a field's canonical type. No
// list or map can be built inside `jo`, so either is left without a value.
function hsLit(type: any, text: string = 'example'): string {
  const k = canonScalarKey(type)
  if ('NULL' === k) return 'VNull'
  if ('INTEGER' === k || 'NUMBER' === k) return 'VNum 1'
  if ('BOOLEAN' === k) return 'VBool True'
  if ('ARRAY' === k || 'OBJECT' === k) return 'VNoval'
  return 'Str ' + hsString(text)
}


// An example call's argument: a list's required parameters, else the
// operation's and the entity's id.
function hsOpArg(ent: any, op: string): string {
  const idF = entityIdField(ent)
  const items = 'list' === op ? requiredItems(ent, 'list') : matchExampleItems(ent, op, idF)
  if (0 === items.length) return 'emptyMap'
  return 'jo [' + items.map((it: any) => '(' + hsString(it.name) + ', ' +
    hsLit(it.type, it.name === idF ? 'example_id' : 'example') + ')').join(', ') + ']'
}


// The do-block lines that bind `sdk` to a test-mode example's client, seeded
// with the record its call reads where it reads one, and the call's argument:
// testSdk0 starts with an empty mock.
function hsTestCall(ent: any, op: string, indent: string): { client: string, argExpr: string } {
  const { key, record, call } = mockExample(ent, op, (it) => {
    const value = hsLit(it.type, it.text)
    return 'VNoval' === value ? null : value
  })
  const jo = (pairs: MockPairs) =>
    'jo [' + pairs.map(([name, value]) => '(' + hsString(name) + ', ' + value + ')').join(', ') + ']'

  return {
    client: (null == record ? ['sdk <- Sdk.testSdk0'] : [
      '-- The offline mock starts empty: seed the record the call reads.',
      'seedRecord <- ' + jo(record),
      'seedRecords <- ' + jo([[key, 'seedRecord']]),
      'seedEntities <- ' + jo([[ent.name, 'seedRecords']]),
      'seed <- ' + jo([['entity', 'seedEntities']]),
      'sdk <- Sdk.testSdk seed VNoval',
    ]).map((line) => indent + line).join('\n'),
    argExpr: null == call ? 'emptyMap' : jo(call),
  }
}


// The client options a README lists: each the project requires, and the others
// the SDK reads. It has no live transport, no signing feature, no feature
// instances of a caller's and no utility a caller replaces.
function hsOptionDocs(model: any, target: any): any[] {
  const kit = model.main[KIT]
  const unread = ['extend', 'system.nonce', 'system.now', 'tls', 'utility',
    ...(0 === fact(kit, 'server').length ? ['server'] : [])]
  const required: string[] = kit.fact.required ?? []
  const omit = Object.values(fact(kit, 'optdoc')).map((row: any): string => row.id ?? row.name)
    .filter((id) => unread.some((name) => id === name || id.startsWith(name + '.')) &&
      !required.some((name) => name === id || name.startsWith(id + '.')))
  return optionDocs(model, omit, target)
}

// One table row per option, `| <name> | <type> | <description> |`, named by
// the path a caller sets it at.
function hsOptionRows(model: any, key: (name: string) => string, target: any): string {
  return hsOptionDocs(model, target)
    .map((o: any) => '| ' + key(o.name) + ' | `' + ('string' === o.type ? 'String' : 'Value') +
      '` | ' + o.desc + ' |\n').join('')
}


// What a reader learns of a dotted name in the rows, as the shared options
// table says it; '' where no row has one.
function hsDottedNote(model: any, target: any): string {
  const dotted = hsOptionDocs(model, target).find((o: any) => o.name.includes('.'))?.name
  return null == dotted ? '' : '\nA dotted name is a key inside a map, so `' + dotted + '` is the `' +
    dotted.slice(dotted.lastIndexOf('.') + 1) + '` key of `' + dotted.slice(0, dotted.lastIndexOf('.')) +
    '`.\n'
}


// What `hsBind` takes: a map as pairs, a list as `list`, else an expression.
type HsValue = string | [string, HsValue][] | { list: HsValue[] }

function hsValue(val: any): HsValue {
  if (Array.isArray(val)) return { list: val.map(hsValue) }
  if (null != val && 'object' === typeof val) {
    return Object.entries(val).map(([k, v]): [string, HsValue] => [k, hsValue(v)])
  }
  return 'string' === typeof val ? 'Str ' + hsString(val) :
    'boolean' === typeof val ? 'VBool ' + (val ? 'True' : 'False') :
      'number' === typeof val ? 'VNum ' + (0 > val ? '(' + val + ')' : val) : 'VNull'
}


// Do-block lines binding `name` to a map of the pairs, nested as the pairs
// are: each inner map or list is bound first, to a variable named by its keys.
function hsBind(pairs: [string, HsValue][], name: string): string[] {
  const lines: string[] = []
  const held = (value: HsValue, keys: string[]): string => {
    if ('string' === typeof value) return value
    const as = hsVarName(keys.map((k, i) =>
      0 === i ? k : k.charAt(0).toUpperCase() + k.slice(1)).join(''))
    bind(value, keys, as)
    return as
  }
  const bind = (value: [string, HsValue][] | { list: HsValue[] }, keys: string[], as: string) => {
    const items = Array.isArray(value) ?
      value.map(([key, val]) => '(' + hsString(key) + ', ' + held(val, [...keys, key]) + ')') :
      value.list.map((val, i) => held(val, [...keys, String(i + 1)]))
    const line = as + ' <- ' + (Array.isArray(value) ? 'jo' : 'ja') + ' ['
    lines.push(100 > line.length + items.join(', ').length ? line + items.join(', ') + ']' :
      line.replace(/ \[$/, '\n    [ ') + items.join('\n    , ') + '\n    ]')
  }
  bind(pairs, [], name)
  return lines
}


// The do-block lines that bind `opts` to `given` and each other option that the
// project, or a feature in `on`, requires; `helpers` is what they import.
function hsOptions(model: any, target: any, given: [string, HsValue][], on: string[] = []): {
  helpers: string, lines: string[],
} {
  const required: [string, any][] = (Sdkgen as any).requiredOptions?.(model, target, on) ?? []
  const pairs = optionPairs(model, [...given, ...required
    .filter(([id]) => !given.some(([have]) => id === have))
    .map(([id, val]): [string, HsValue] => [id, hsValue(val)])])
    .map(([key, val]): [string, HsValue] => [key, val])
  const lines = 0 === pairs.length ? [] : hsBind(pairs, 'opts')
  return { helpers: lines.some((line) => line.includes(' <- ja [')) ? ', ja' : '', lines }
}


// The do-block lines that construct `sdk` with what the API needs from its
// caller, and the imports they need.
function hsClient(model: any, target: any): { imports: string, helpers: string, lines: string } {
  const auth = fact(model.main[KIT], 'auth')
  return hsClientWith(model, target, auth.apikey, auth.secret)
}


// The same, with the credential where shown and options of the example's `own`.
function hsClientWith(model: any, target: any, showKey: boolean, showSecret: boolean,
  own: [string, HsValue][] = [], on: string[] = []): { imports: string, helpers: string, lines: string } {
  const kit = model.main[KIT]
  const env = fact(kit, 'env')
  const [credId, secretId] = credentialIds(model)
  const lines: string[] = []
  const values: [string, HsValue][] = []
  if (showKey && null != credId) {
    lines.push('mkey <- lookupEnv ' + hsString(env.apikey))
    values.push([credId, 'maybe VNoval Str mkey'])
  }
  if (showSecret && null != secretId) {
    lines.push('msecret <- lookupEnv ' + hsString(env.secret))
    values.push([secretId, 'maybe VNoval Str msecret'])
  }
  const svars = fact(kit, 'server').filter((v: any) => v.required)
  if (0 < svars.length) {
    values.push([serverVariableOption(model),
      svars.map((v: any) => [v.name, 'Str ' + hsString('<' + v.name + '>')])])
  }
  const opts = hsOptions(model, target, [...values, ...own], on)
  return {
    imports: 0 < lines.length ? 'import System.Environment (lookupEnv)\n' : '',
    helpers: opts.helpers,
    lines: [...lines, ...(0 === opts.lines.length ? ['sdk <- Sdk.newSdk0'] :
      [...opts.lines, 'sdk <- Sdk.newSdk opts'])].map((line) => '  ' + line + '\n').join(''),
  }
}


// The do-block lines that bind `opts` to `values` and, where the project
// refuses a client outside test mode without its credential, each option the
// credential needs, read from the environment as the quick start reads it.
function hsCredential(model: any, target: any, values: [string, HsValue][]): {
  imports: string, helpers: string, lines: string,
} {
  const kit = model.main[KIT]
  const env = fact(kit, 'env')
  const required: string[] = fact(kit, 'auth').credential
  const [credId, secretId] = credentialIds(model)
  const credential = [[credId, env.apikey, 'mkey'], [secretId, env.secret, 'msecret']]
    .filter(([id]) => null != id && required.includes(optionPath(model, id) as string))
  const opts = hsOptions(model, target, [
    ...credential.map(([id, , local]) => [id, 'maybe VNoval Str ' + local] as [string, HsValue]),
    ...values,
  ])
  return {
    imports: 0 === credential.length ? '' : 'import System.Environment (lookupEnv)\n',
    helpers: opts.helpers,
    lines: [
      ...credential.map(([, name, local]) => local + ' <- lookupEnv ' + hsString(name)),
      ...opts.lines,
    ].map((line) => '  ' + line + '\n').join(''),
  }
}


// The secrets feature's selected plugin groups: the module each definition
// lives in, the definitions, and the C each needs. Every fetching group
// reaches sekreto's HTTP client, which binds OpenSSL through tls.c.
function hsSecrets(model: any, target: any): {
  active: boolean, imports: string[], defs: string[], csrc: string[], libs: string[],
} {
  const secrets = targetFeatures(model, target).secrets

  if (null == secrets) {
    return { active: false, imports: [], defs: [], csrc: [], libs: [] }
  }

  const imports = new Set<string>()
  const defs: string[] = []
  const csrc = new Set<string>()
  let ssl = false
  let crypto = false

  each(secrets.plugin, (plugin: any) => {
    if (true !== plugin.active) return

    for (const [sym, one] of Object.entries(plugin.def?.haskell || {})) {
      imports.add(String(one)
        .replace(/^src\/feature\/secrets\/sekreto\/plugins\//, '')
        .replace(/\.hs$/, '')
        .replace(/\//g, '.'))
      defs.push(sym)
    }

    if (true === plugin.needs?.fetch) {
      csrc.add('src/feature/secrets/sekreto/plugins/tls.c')
      ssl = true
      crypto = true
    }

    for (const one of plugin.stub?.haskell || []) {
      csrc.add(String(one))
      crypto = true
    }
  })

  return {
    active: true,
    imports: Array.from(imports).sort(),
    defs: defs.sort(),
    csrc: Array.from(csrc).sort(),
    libs: [...(ssl ? ['-optl-lssl'] : []), ...(crypto ? ['-optl-lcrypto'] : [])],
  }
}


// The most entities one generated test module holds, so that no module's
// compile grows with the model.
const TEST_GROUP = 20

function testGroups<T>(items: T[]): T[][] {
  const groups: T[][] = []
  for (let i = 0; i < items.length; i += TEST_GROUP) groups.push(items.slice(i, i + TEST_GROUP))
  return groups
}


export {
  bodyless,
  clean,
  formatHsValue,
  hasParamAncestors,
  hsClient,
  hsClientWith,
  hsCredential,
  hsDottedNote,
  hsOpArg,
  hsOptionRows,
  hsSecrets,
  hsLit,
  hsString,
  hsTestCall,
  hsVarName,
  pkgName,
  projectPath,
  testGroups,
}
