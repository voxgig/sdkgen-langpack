import * as Path from 'node:path'

import {
  clone,
  walk,
} from '@voxgig/struct'

import {
  canonScalarKey,
  credentialIds,
  each,
  fact,
  optionDocs,
  optionPairs,
  optionPath,
  serverVariableOption,
  targetFeatures,
} from '@voxgig/sdkgen'
import * as Sdkgen from '@voxgig/sdkgen'

import { KIT } from '@voxgig/apidef'

import { mockExample } from './mockExample_lean'


function projectPath(suffix?: string): string {
  return Path.normalize(Path.join(__dirname, '../../..', suffix ?? ''))
}


// A Lean 4 string literal: non-ASCII text and backticks pass through as is.
function leanString(s: string): string {
  let out = '"'
  for (const ch of String(s)) {
    if (ch === '"') out += '\\"'
    else if (ch === '\\') out += '\\\\'
    else if (ch === '\n') out += '\\n'
    else if (ch === '\t') out += '\\t'
    else if (ch === '\r') out += '\\r'
    else out += ch
  }
  return out + '"'
}


const LEAN_RESERVED = new Set<string>([
  'do', 'let', 'fun', 'match', 'with', 'if', 'then', 'else', 'by', 'end',
  'namespace', 'section', 'open', 'import', 'def', 'partial', 'mutual',
  'structure', 'inductive', 'class', 'instance', 'where', 'deriving', 'return',
  'try', 'catch', 'for', 'in', 'while', 'have', 'show', 'from', 'set_option',
])


function leanVarName(name: string): string {
  let s = String(name).replace(/[^a-zA-Z0-9_]/g, '_')
  if (s.length === 0) {
    s = 'x'
  }
  s = s.charAt(0).toLowerCase() + s.slice(1)
  if (!/^[a-z_]/.test(s)) {
    s = 'e_' + s
  }
  return LEAN_RESERVED.has(s) ? s + '_' : s
}


// The lowercase-hyphenated package name (used for the lake package + repo).
function pkgName(model: any): string {
  const org = (model.origin || 'voxgig-sdk').replace(/-sdk$/, '')
  return `${org}-${model.name}-sdk`.toLowerCase().replace(/[^a-z0-9-]/g, '-')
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



function leanSecrets(model: any, target: any): {
  active: boolean, imports: string[], defs: string[], ffi: boolean,
} {
  const feature = targetFeatures(model, target)
  const secrets = feature.secrets

  if (null == secrets) {
    return { active: false, imports: [], defs: [], ffi: false }
  }

  const imports = new Set<string>()
  const defs: string[] = []

  each(secrets.plugin, (plugin: any) => {
    // Filter on `active` HERE rather than trusting the feature object to
    // arrive filtered (see Config_ts.pluginImports): the wrong reading
    // emits an import for a module the plugin trim just deleted.
    if (false === plugin.active || null == plugin.active) return

    for (const [sym, one] of Object.entries(plugin.def?.lean || {})) {
      const mod = String(one)
        .replace(/^src\/feature\/secrets\/sekreto\/plugins\//, '')
        .replace(/\.lean$/, '')
        .replace(/\//g, '.')
      imports.add(mod)
      defs.push(sym)
    }
  })

  return {
    active: true,
    imports: Array.from(imports).sort(),
    defs: defs.sort(),
    ffi: 0 < defs.length,
  }
}


// How a reader builds this SDK and runs its executables: through make where a
// secrets plugin group links C stubs that only `make ffi` compiles.
function leanCommands(model: any, target: any): {
  ffi: boolean, build: string, exe: (name: string, args?: string) => string,
} {
  const ffi = leanSecrets(model, target).ffi
  return {
    ffi,
    build: ffi ? 'make build' : 'lake build',
    exe: (name: string, args: string = '') => ffi
      ? 'make exe EXE=' + name + ('' === args ? '' : ' ARGS=' + args)
      : 'lake exe ' + name + ('' === args ? '' : ' ' + args),
  }
}


// The options a README lists: none a Lean value cannot carry (a function), and
// no TLS setting, which the transport does not read. One the project requires
// stays, since a client is refused without it.
function leanOptionDocs(model: any, target: any): any[] {
  const kit = model.main[KIT]
  const unread = ['extend', 'system', 'tls', 'utility',
    ...(0 === fact(kit, 'server').length ? ['server'] : [])]
  const required: string[] = kit.fact.required ?? []
  const omit = Object.values(fact(kit, 'optdoc')).map((row: any): string => row.id ?? row.name)
    .filter((id) => unread.some((name) => id === name || id.startsWith(name + '.')) &&
      !required.some((name) => name === id || name.startsWith(id + '.')))
  return optionDocs(model, omit, target)
}

const LEAN_OPTION_DESC: Record<string, string> = {
  params: 'Defaults for the path and query parameters an operation declares, keyed by ' +
    'the model\'s name or the API\'s: used where the call gives none. ' +
    'A parameter no operation declares is never sent. Where the API takes its ' +
    'credential in a parameter, a default for it goes out only while the client ' +
    'places no credential there.',
}

function leanOptionRows(model: any, target: any): string {
  return leanOptionDocs(model, target)
    .map((o: any) => '| `' + o.name + '` | `' + ('string' === o.type ? 'String' : 'Value') + '` | ' +
      (LEAN_OPTION_DESC[o.id] ?? o.desc) + ' |\n').join('')
}

// What a reader learns of a dotted name in the rows; '' where no row has one.
function leanDottedNote(model: any, target: any): string {
  const dotted = leanOptionDocs(model, target).find((o: any) => o.name.includes('.'))?.name
  return null == dotted ? '' : '\nA dotted name is a key inside a map, so `' + dotted + '` is the `' +
    dotted.slice(dotted.lastIndexOf('.') + 1) + '` key of `' + dotted.slice(0, dotted.lastIndexOf('.')) +
    '`.\n'
}


// An entry of a Lean map, a block as a map of its own.
function leanEntry([key, value]: [string, any]): string {
  return '(' + leanString(key) + ', ' + (Array.isArray(value) ? '← ' + leanMap(value) : value) + ')'
}

// Pairs as the action that makes a Lean map.
function leanMap(pairs: any[]): string {
  return 'newMap #[' + pairs.map(leanEntry).join(', ') + ']'
}


// Pairs as a map a call takes in place, one a line where one line runs long.
function leanOptions(pairs: any[], indent?: string): string {
  const line = 0 === pairs.length ? '(← emptyMap)' : '(← ' + leanMap(pairs) + ')'
  return null == indent || 100 >= line.length ? line :
    '(← newMap #[\n' + pairs.map((pair) => indent + '  ' + leanEntry(pair)).join(',\n') + '])'
}


// A JSON value as a Lean `Value`, inside a do block.
function leanValue(val: any): string {
  if (Array.isArray(val)) {
    return 0 === val.length ? '← emptyList' : '← newList #[' + val.map(leanValue).join(', ') + ']'
  }
  if (null != val && 'object' === typeof val) {
    const pairs = Object.entries(val).map(([key, one]) => [key, leanValue(one)])
    return 0 === pairs.length ? '← emptyMap' : '← ' + leanMap(pairs)
  }
  return 'string' === typeof val ? '.str ' + leanString(val) :
    'boolean' === typeof val ? '.bool ' + val :
      'number' === typeof val ? '.num ' + (0 > val ? '(' + val + ')' : val) : '.null'
}

// A Lean `Value` literal for a field's canonical type, inside a do block.
function leanLit(type: any, text: string = 'example'): string {
  const k = canonScalarKey(type)
  if ('NULL' === k) return '.null'
  if ('INTEGER' === k || 'NUMBER' === k) return '.num 1'
  if ('BOOLEAN' === k) return '.bool true'
  if ('ARRAY' === k) return '← emptyList'
  if ('OBJECT' === k) return '← emptyMap'
  return '.str ' + leanString(text)
}


// The lines that bind `sdk` to a test-mode example's client, seeded with the
// record its call reads, and what the call takes before its control map.
function leanTestCall(ent: any, op: string, indent: string): { client: string, args: string } {
  const { key, record, call } = mockExample(ent, op, (it) => leanLit(it.type, it.text))
  const arg = leanOptions(call ?? [])

  return {
    client: (null == record ? ['let sdk ← Sdk.testSdk0 (← emptyMap)'] : [
      '-- The offline mock starts empty: seed the record the call reads.',
      'let record ← ' + leanMap(record),
      'let seed ← ' + leanMap([['existing', [[ent.name, [[key, 'record']]]]]]),
      'let sdk ← Sdk.testSdk0 seed',
    ]).map((line) => indent + line).join('\n'),
    args: 'update' === op || 'patch' === op ? '(← emptyMap) ' + arg : arg,
  }
}


function leanEnv(name: string): string {
  return `.str ((← IO.getEnv ${leanString(name)}).getD "")`
}


// `given`, and an example of each other option the project requires.
function leanLiveOptions(model: any, target: any, given: [string, any][], indent: string): string {
  const required: [string, any][] = (Sdkgen as any).requiredOptions?.(model, target) ?? []
  return leanOptions(optionPairs(model, [...given, ...required
    .filter(([id]) => !given.some(([have]) => id === have))
    .map(([id, val]): [string, any] => [id, leanValue(val)])]), indent)
}


// The options an example constructs its client with: what the API needs
// from the caller, read from the environment, each at its path.
function leanClientOptions(model: any, target: any, indent: string): string {
  const kit = model.main[KIT]
  const auth = fact(kit, 'auth')
  const env = fact(kit, 'env')
  const [credId, secretId] = credentialIds(model)
  const svars = fact(kit, 'server').filter((v: any) => v.required)
  return leanLiveOptions(model, target, [
    ...(auth.apikey && null != credId ? [[credId, leanEnv(env.apikey)] as [string, any]] : []),
    ...(auth.secret && null != secretId ? [[secretId, leanEnv(env.secret)] as [string, any]] : []),
    ...(0 === svars.length ? [] : [[serverVariableOption(model), svars.map((v: any) =>
      [v.name, '.str ' + leanString('<' + v.name + '>')])] as [string, any]]),
  ], indent)
}


// Every path parameter an operation's points declare, as the generated
// config carries them (point.args.params[].name).
function pointParams(op: any): string[] {
  const vals = (x: any): any[] => null == x ? [] : Array.isArray(x) ? x : Object.values(x)
  const names: string[] = []
  for (const pt of vals(op?.points)) {
    if (null == pt || false === pt.a) continue
    for (const p of vals(pt.g?.params)) {
      if (null != p && false !== p.a && 'string' === typeof p.n && !names.includes(p.n)) {
        names.push(p.n)
      }
    }
  }
  return names
}


// The options a client outside test mode is refused without: what the credential
// needs, read from the environment, and each other one the project requires.
function leanCredentialOptions(model: any, target: any, indent: string): string {
  const kit = model.main[KIT]
  const env = fact(kit, 'env')
  const required: string[] = fact(kit, 'auth').credential
  const [credId, secretId] = credentialIds(model)
  return leanLiveOptions(model, target, ([[credId, env.apikey], [secretId, env.secret]] as
    [string, string][]).filter(([id]) => null != id && required.includes(optionPath(model, id) as string))
    .map(([id, name]) => [id, leanEnv(name)] as [string, any]), indent)
}


// Words of the language, which can name no namespace.
const LEAN_SORTS = ['Prop', 'Sort', 'Type']

function leanNamespace(entity: any): string {
  const own = entity.name.charAt(0).toUpperCase() + entity.name.slice(1)
  return LEAN_SORTS.includes(own) ? own + '_' : own
}


export {
  clean,
  leanClientOptions,
  leanCredentialOptions,
  leanDottedNote,
  leanLit,
  leanNamespace,
  leanOptionRows,
  leanOptions,
  leanCommands,
  leanSecrets,
  leanString,
  leanTestCall,
  leanVarName,
  pkgName,
  pointParams,
  projectPath,
}
