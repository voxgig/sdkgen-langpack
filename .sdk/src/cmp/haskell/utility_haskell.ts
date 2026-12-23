import * as Path from 'node:path'

import {
  clone,
  walk,
} from '@voxgig/struct'

import {
  canonKey,
  each,
  entityIdField,
  fact,
  opRequestShape,
  optionDocs,
  optionPairs,
  optionPath,
  requiredItems,
  serverVariableOption,
  targetFeatures,
} from '@voxgig/sdkgen'

import type { OptionPairs } from '@voxgig/sdkgen'

import { KIT } from '@voxgig/apidef'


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
  'opEntity', 'opInput', 'opName', 'opPoints', 'readIORef', 'sClone',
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
  // Identifiers must start with a lowercase letter.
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


// A type-correct Haskell `Value` literal for a field's canonical type.
function hsLit(type: any): string {
  const k = canonKey(type)
  if ('INTEGER' === k || 'NUMBER' === k) return 'VNum 1'
  if ('BOOLEAN' === k) return 'VBool True'
  if ('ARRAY' === k || 'OBJECT' === k) return 'VNoval'
  return 'Str "example"'
}


const TEST_ID = 'test01'


// A test-mode example's call argument, and the do-block lines that bind
// `seed` to a mock seed holding the record that call reads: testSdk0 starts
// with an empty mock.
function hsTestCall(ent: any, op: string, indent: string): { argExpr: string, seedLines: string } {
  const idF = entityIdField(ent)
  const isId = (it: any) => it.name === idF || 'id' === it.name
  const idLit = 'Str ' + hsString(TEST_ID)
  const lit = (it: any) => isId(it) ? idLit : hsLit(it.type)

  const data = 'create' === op || 'update' === op || 'patch' === op
  let items: any[] = []
  if ('load' === op || 'remove' === op) {
    items = opRequestShape(ent, op).items.filter((it: any) => !it.optional || it.name === idF)
  }
  else if ('list' === op) {
    items = requiredItems(ent, 'list')
  }
  else if (data) {
    const own = opRequestShape(ent, op).items.filter((it: any) => !isId(it))
    const required = own.filter((it: any) => !it.optional)
    items = required.length ? required : own.slice(0, 3)
  }
  items = [...items].sort((a: any, b: any) => (a.name === idF ? 0 : 1) - (b.name === idF ? 0 : 1))

  const jo = (entries: [string, string][]) =>
    'jo [' + entries.map(([name, value]) => '(' + hsString(name) + ', ' + value + ')').join(', ') + ']'
  const call: [string, string][] = items.map((it: any) => [it.name, lit(it)])

  const record = new Map<string, string>([['id', idLit]])
  if (null != idF) record.set(idF, idLit)
  if (!data) call.forEach(([name, value]) => record.set(name, value))

  const seedLines = [
    'seedRecord <- ' + jo([...record]),
    'seedRecords <- ' + jo([[TEST_ID, 'seedRecord']]),
    'seedEntities <- ' + jo([[ent.name, 'seedRecords']]),
    'seed <- ' + jo([['entity', 'seedEntities']]),
  ].map((line) => indent + line).join('\n')

  return { argExpr: 0 < call.length ? jo(call) : 'emptyMap', seedLines }
}


// The client options a README lists: those SdkRuntime reads, which has no
// `extend`, by record id. It reads `server.name` only as the values of a
// templated base URL's variables, never as a server's name.
const HS_OPTIONS = ['server.name', 'apikey', 'password', 'base', 'path.prefix', 'path.suffix',
  'headers', 'params', 'feature', 'system.fetch']

function hsOptionDocs(model: any): any[] {
  const svars = fact(model.main[KIT], 'server')
  return optionDocs(model).filter((o: any) => HS_OPTIONS.includes(o.id) &&
    ('server.name' !== o.id || 0 < svars.length))
}

function hsServerDesc(model: any): string {
  const svars = fact(model.main[KIT], 'server')
  const named = [...svars.filter((v: any) => v.required).map((v: any) => '`' + v.name + '`'),
    ...svars.filter((v: any) => !v.required).map((v: any) => '`' + v.name + '` (default `' + v.dflt + '`)')]
  return (svars.some((v: any) => v.required) ? '**Required.** ' : '') +
    'Values for the variables in the base URL, keyed by variable name: ' + named.join(', ') + '.'
}

// One table row per option, `| <name> | <type> | <description> |`, named by
// the path a caller sets it at.
function hsOptionRows(model: any, key: (name: string) => string): string {
  return hsOptionDocs(model)
    .map((o: any) => '| ' + key(o.name) + ' | `' + ('string' === o.type ? 'String' : 'Value') +
      '` | ' + ('server.name' === o.id ? hsServerDesc(model) : o.desc) + ' |\n').join('')
}


// What a reader learns of a dotted name in the rows, as the shared options
// table says it; '' where no row has one.
function hsDottedNote(model: any): string {
  const dotted = hsOptionDocs(model).find((o: any) => o.name.includes('.'))?.name
  return null == dotted ? '' : '\nA dotted name is a key inside a map, so `' + dotted + '` is the `' +
    dotted.slice(dotted.lastIndexOf('.') + 1) + '` key of `' + dotted.slice(0, dotted.lastIndexOf('.')) +
    '`.\n'
}


// Do-block lines binding `name` to a map of the pairs, nested as the pairs
// are: each inner map is bound first, to a variable named by its keys.
function hsBind(pairs: OptionPairs, name: string): string[] {
  const lines: string[] = []
  const bind = (items: OptionPairs, keys: string[], as: string) => {
    const entries = items.map(([key, value]) => {
      if (!Array.isArray(value)) {
        return '(' + hsString(key) + ', ' + value + ')'
      }
      const inner = hsVarName([...keys, key].map((k, i) =>
        0 === i ? k : k.charAt(0).toUpperCase() + k.slice(1)).join(''))
      bind(value, [...keys, key], inner)
      return '(' + hsString(key) + ', ' + inner + ')'
    })
    lines.push(as + ' <- jo [' + entries.join(', ') + ']')
  }
  bind(pairs, [], name)
  return lines
}


// The do-block lines that construct `sdk` with what the API needs from its
// caller, and the import they need.
function hsClient(model: any): { imports: string, lines: string } {
  const kit = model.main[KIT]
  const auth = fact(kit, 'auth')
  const env = fact(kit, 'env')
  const lines: string[] = []
  const values: [string, any][] = []
  if (auth.apikey) {
    lines.push('mkey <- lookupEnv ' + hsString(env.apikey))
    values.push(['apikey', 'maybe VNoval Str mkey'])
  }
  if (auth.secret) {
    lines.push('msecret <- lookupEnv ' + hsString(env.secret))
    values.push(['password', 'maybe VNoval Str msecret'])
  }
  const svars = fact(kit, 'server').filter((v: any) => v.required)
  if (0 < svars.length) {
    values.push([serverVariableOption(model),
      svars.map((v: any) => [v.name, 'Str ' + hsString('<' + v.name + '>')])])
  }
  const pairs = optionPairs(model, values)
  lines.push(...(0 === pairs.length ? ['sdk <- Sdk.newSdk0'] :
    [...hsBind(pairs, 'opts'), 'sdk <- Sdk.newSdk opts']))
  return {
    imports: auth.apikey ? 'import System.Environment (lookupEnv)\n' : '',
    lines: lines.map((line) => '  ' + line + '\n').join(''),
  }
}


// The do-block lines that bind `opts` to `values` and, where the project
// refuses a client outside test mode without its credential, each option the
// credential needs, read from the environment as the quick start reads it.
function hsCredential(model: any, values: [string, any][]): { imports: string, lines: string } {
  const kit = model.main[KIT]
  const env = fact(kit, 'env')
  const required: string[] = fact(kit, 'auth').credential
  const credential = [['apikey', env.apikey, 'mkey'], ['password', env.secret, 'msecret']]
    .filter(([id]) => required.includes(optionPath(model, id) as string))
  return {
    imports: 0 === credential.length ? '' : 'import System.Environment (lookupEnv)\n',
    lines: [
      ...credential.map(([, name, local]) => local + ' <- lookupEnv ' + hsString(name)),
      ...hsBind(optionPairs(model, [
        ...credential.map(([id, , local]) => [id, 'maybe VNoval Str ' + local] as [string, any]),
        ...values,
      ]), 'opts'),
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
  clean,
  formatHsValue,
  hasParamAncestors,
  hsClient,
  hsCredential,
  hsDottedNote,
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
