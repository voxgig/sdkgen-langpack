import * as Path from 'node:path'

import {
  clone,
  walk,
} from '@voxgig/struct'

import {
  each,
  fact,
  optionDocs,
  optionPairs,
  optionPath,
  targetFeatures,
} from '@voxgig/sdkgen'

import { KIT } from '@voxgig/apidef'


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


// Lean reserved words that cannot be bare identifiers.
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


// What the lean runtime reads, by option id: no `extend` or `system`, and the
// server option only as the base URL's variables, as lean has no named servers.
const LEAN_OPTIONS = ['server.name', 'apikey', 'password', 'base', 'path.prefix', 'path.suffix',
  'headers', 'params', 'feature']

const LEAN_OPTION_DESC: Record<string, string> = {
  params: 'Defaults for the path and query parameters an operation declares, keyed by ' +
    'the model\'s name or the API\'s: used where the call gives none. ' +
    'A parameter no operation declares is never sent.',
}

function leanServerDesc(svars: any[]): string {
  const named = [...svars.filter((v: any) => v.required).map((v: any) => '`' + v.name + '`'),
    ...svars.filter((v: any) => !v.required).map((v: any) => '`' + v.name + '` (default `' + v.dflt + '`)')]
  return (svars.some((v: any) => v.required) ? '**Required.** ' : '') +
    'Values for the server-URL variables: ' + named.join(', ') + '. The API base URL is a template over them.'
}

function leanOptionRows(model: any): string {
  const svars = fact(model.main[KIT], 'server')
  const desc: Record<string, string> = { ...LEAN_OPTION_DESC, 'server.name': leanServerDesc(svars) }
  return optionDocs(model)
    .filter((o: any) => LEAN_OPTIONS.includes(o.id) && ('server.name' !== o.id || 0 < svars.length))
    .map((o: any) => '| `' + o.name + '` | `' + ('string' === o.type ? 'String' : 'Value') + '` | ' +
      (desc[o.id] ?? o.desc) + ' |\n').join('')
}


// Option pairs as a Lean options map, a block as a map of its own.
function leanOptions(pairs: any[]): string {
  const items = (list: any[]): string => '#[' + list.map(([key, value]: [string, any]) =>
    '(' + leanString(key) + ', ' + (Array.isArray(value) ? '← newMap ' + items(value) : value) +
    ')').join(', ') + ']'
  return 0 === pairs.length ? '(← emptyMap)' : '(← newMap ' + items(pairs) + ')'
}

function leanEnv(name: string): string {
  return `.str ((← IO.getEnv ${leanString(name)}).getD "")`
}


// The options an example constructs its client with: what the API needs
// from the caller, read from the environment, each at its path.
function leanClientOptions(model: any): string {
  const kit = model.main[KIT]
  const auth = fact(kit, 'auth')
  const env = fact(kit, 'env')
  const svars = fact(kit, 'server').filter((v: any) => v.required)
  return leanOptions(optionPairs(model, [
    ...(auth.apikey ? [['apikey', leanEnv(env.apikey)] as [string, any]] : []),
    ...(auth.secret ? [['password', leanEnv(env.secret)] as [string, any]] : []),
    ...(0 === svars.length ? [] : [['server.name', svars.map((v: any) =>
      [v.name, '.str ' + leanString('<' + v.name + '>')])] as [string, any]]),
  ]))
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


// The options of a client outside test mode where the project refuses one
// without its credential: each option the credential needs, read from the
// environment as the quick start reads it.
function leanCredentialOptions(model: any): string {
  const kit = model.main[KIT]
  const env = fact(kit, 'env')
  const required: string[] = fact(kit, 'auth').credential
  return leanOptions(optionPairs(model, ([['apikey', env.apikey], ['password', env.secret]] as
    [string, string][]).filter(([id]) => required.includes(optionPath(model, id) as string))
    .map(([id, name]) => [id, leanEnv(name)] as [string, any])))
}


export {
  clean,
  leanClientOptions,
  leanCredentialOptions,
  leanOptionRows,
  leanCommands,
  leanSecrets,
  leanString,
  leanVarName,
  pkgName,
  pointParams,
  projectPath,
}
