
import * as Path from 'node:path'


import {
  clone,
  walk,
} from '@voxgig/struct'

import {
  canonScalarKey,
  credentialIds,
  entityIdField,
  fact,
  matchExampleItems,
  optionPairs,
  optionPath,
  requiredItems,
  serverVariableOption,
} from '@voxgig/sdkgen'
import * as Sdkgen from '@voxgig/sdkgen'

import { KIT } from '@voxgig/apidef'

import { mockExample } from './mockExample_dart'
import type { MockPairs } from './mockExample_dart'


// Escape a string for a single-quoted Dart string literal. `$` must be
// escaped or Dart interpolates it (model values like '`$COPY`' would break).
function dartString(s: string): string {
  return "'" + String(s)
    .replace(/\\/g, '\\\\')
    .replace(/'/g, "\\'")
    .replace(/\$/g, '\\$')
    .replace(/\n/g, '\\n')
    .replace(/\r/g, '\\r')
    .replace(/\t/g, '\\t') + "'"
}


// Render a JSON-like value as a deep-dynamic Dart literal. Every map is
// emitted as `<String, dynamic>{...}` and every list as `<dynamic>[...]` so
// the runtime struct utilities can freely mutate/extend the structures
// (inferred literal types would be too narrow and throw at runtime).
function dartValue(obj: any, indent: number = 0): string {
  const pad = '  '.repeat(indent)
  const cpad = '  '.repeat(indent + 1)

  if (null == obj) {
    return 'null'
  }
  if ('string' === typeof obj) {
    return dartString(obj)
  }
  if ('number' === typeof obj) {
    return isFinite(obj) ? String(obj) : 'null'
  }
  if ('boolean' === typeof obj) {
    return obj ? 'true' : 'false'
  }
  if (Array.isArray(obj)) {
    if (0 === obj.length) {
      return '<dynamic>[]'
    }
    return '<dynamic>[\n' +
      obj.map(v => cpad + dartValue(v, indent + 1) + ',').join('\n') +
      '\n' + pad + ']'
  }
  if ('object' === typeof obj) {
    const keys = Object.keys(obj)
    if (0 === keys.length) {
      return '<String, dynamic>{}'
    }
    return '<String, dynamic>{\n' +
      keys.map(k => cpad + dartString(k) + ': ' + dartValue(obj[k], indent + 1) + ',')
        .join('\n') +
      '\n' + pad + '}'
  }
  return 'null'
}


function projectPath(suffix?: string): string {
  return Path.normalize(Path.join(__dirname, '../../..', suffix ?? ''))
}


const MODEL_META = ['index$', 'key$', 'val$']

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



function dartStringLiteral(json: string): string {
  return JSON.stringify(json).replace(/\$/g, '\\$')
}


// A string is a link by path parameter, and so is a record of kind `param`.
function hasParamAncestors(ent: any): boolean {
  const chains = ent?.relations?.ancestors
  return Array.isArray(chains) && chains.some((chain: any) =>
    (Array.isArray(chain) ? chain : [chain]).some((link: any) =>
      'string' === typeof link || ('param' === link?.kind && 'string' === typeof link.entity)))
}


// A type-correct Dart literal for a field's canonical type.
function dartLit(type: any, text: string = 'example'): string {
  const k = canonScalarKey(type)
  if ('NULL' === k) return 'null'
  if ('INTEGER' === k || 'NUMBER' === k) return '1'
  if ('BOOLEAN' === k) return 'true'
  if ('ARRAY' === k) return '<dynamic>[]'
  if ('OBJECT' === k) return '<String, dynamic>{}'
  return dartString(text)
}


// An example call's argument, '' for none: a list's required parameters, else
// the operation's and the entity's id.
function dartOpArg(ent: any, op: string): string {
  const idF = entityIdField(ent)
  const items = 'list' === op ? requiredItems(ent, 'list') : matchExampleItems(ent, op, idF)
  if (0 === items.length) return ''
  return '{' + items.map((it: any) => dartString(it.name) + ': ' +
    dartLit(it.type, it.name === idF ? 'example_id' : 'example')).join(', ') + '}'
}


// A test-mode example's client, seeded with the record its call reads where it
// reads one, and the call's argument: SDK.test() starts with an empty mock.
function dartTestCall(model: any, ent: any, op: string, indent: string):
  { client: string, arg: string } {
  const { key, record, call } = mockExample(ent, op, (it) => dartLit(it.type, it.text))
  const map = (pairs: MockPairs) =>
    '{' + pairs.map(([name, value]) => dartString(name) + ': ' + value).join(', ') + '}'
  const pad = (n: number) => '\n' + indent + '  '.repeat(n)
  const test = 'final client = ' + model.const.Name + 'SDK.test('

  return {
    client: indent + (null == record ? test + ');' :
      '// The offline mock starts empty: seed the record the call reads.\n' + indent + test + '{' +
      pad(1) + "'entity': {" +
      pad(2) + dartString(ent.name) + ': {' +
      pad(3) + dartString(key) + ': ' + map(record) + ',' +
      pad(2) + '},' +
      pad(1) + '},' +
      pad(0) + '});'),
    arg: null == call ? '' : map(call),
  }
}

// Option pairs as the entries of a Dart map literal, one a line at `pad`: a
// nested map inline, or a line per entry as deep as `block` nests, true for all.
function dartEntries(pairs: any[], pad: string, block: boolean | number = false): string {
  const deep = true === block ? Infinity : Number(block)
  const inline = (items: any[]): string => items.map(([key, val]: any) =>
    dartString(key) + ': ' + ('string' === typeof val ? val : '{' + inline(val) + '}')).join(', ')
  return pairs.map(([key, val]: any) => '\n' + pad + dartString(key) + ': ' +
    ('string' === typeof val ? val : 0 < deep
      ? '{' + dartEntries(val, pad + '  ', deep - 1) + '\n' + pad + '}'
      : '{' + inline(val) + '}') + ',').join('')
}


// The credential options of a project that requires them, from the environment.
function credentialPairs(model: any): [string, any][] {
  const kit = model.main[KIT]
  const env = fact(kit, 'env')
  const credential = fact(kit, 'auth').credential
  const [credId, secretId] = credentialIds(model)
  return ([[credId, env.apikey], [secretId, env.secret]] as [string, string][])
    .filter(([id]) => null != id && credential.includes(optionPath(model, id)))
    .map(([id, name]) => [id, 'Platform.environment[' + dartString(name) + ']'])
}


// A JSON value as a Dart literal on one line.
function dartInline(val: any): string {
  if (Array.isArray(val)) {
    return '[' + val.map(dartInline).join(', ') + ']'
  }
  return null != val && 'object' === typeof val ? '{' + Object.entries(val)
    .map(([k, v]) => dartString(k) + ': ' + dartInline(v)).join(', ') + '}' : dartValue(val)
}


// `given`, and an example of each other option the project requires.
function clientPairs(model: any, target: any, given: [string, any][], on: string[] = []): any[] {
  const nested = (val: any): any =>
    null != val && 'object' === typeof val && !Array.isArray(val) && 0 < Object.keys(val).length ?
      Object.entries(val).map(([k, v]) => [k, nested(v)]) : dartInline(val)
  const required: [string, any][] = (Sdkgen as any).requiredOptions?.(model, target, on) ?? []
  return optionPairs(model, [...given, ...required
    .filter(([id]) => !given.some(([have]) => id === have))
    .map(([id, val]): [string, any] => [id, nested(val)])])
}


// A document's client: the credential where shown, each server variable with no
// default, its `own` options, and those the project or a feature in `on` requires.
function quickOptions(model: any, target: any, showKey: boolean, showSecret: boolean,
  own: [string, any][] = [], on: string[] = []): any[] {
  const env = fact(model.main[KIT], 'env')
  const svars = fact(model.main[KIT], 'server').filter((v: any) => v.required)
  const [credId, secretId] = credentialIds(model)
  return clientPairs(model, target, [
    ...(showKey && null != credId ?
      [[credId, `Platform.environment['${env.apikey}']`]] : []),
    ...(showSecret && null != secretId ?
      [[secretId, `Platform.environment['${env.secret}']`]] : []),
    ...(0 === svars.length ? [] : [[serverVariableOption(model),
      svars.map((v: any) => [v.name, dartString('<' + v.name + '>')])]]),
    ...own,
  ] as [string, any][], on)
}


// The client a quick start constructs: what the API needs from its caller.
function dartClient(model: any, target: any, pad: string): { imports: string, ctor: string } {
  const auth = fact(model.main[KIT], 'auth')
  const pairs = quickOptions(model, target, auth.apikey, auth.secret)
  const Name = model.const.Name
  return {
    imports: auth.apikey && null != credentialIds(model)[0] ? `import 'dart:io';\n` : '',
    ctor: 0 === pairs.length ? `${Name}SDK()` :
      `${Name}SDK({${dartEntries(pairs, pad + '  ')}\n${pad}})`,
  }
}


// Options this runtime does not read, left out of its tables: TLS trust, signing
// seams, and a server option with no URL variables. One the project requires
// stays, since a client is refused without it.
function unreadOptions(model: any): string[] {
  const kit = model.main[KIT]
  const unread = ['system.nonce', 'system.now', 'tls',
    ...(0 === fact(kit, 'server').length ? ['server'] : [])]
  const required: string[] = kit.fact.required ?? []
  return Object.values(fact(kit, 'optdoc')).map((row: any): string => row.id ?? row.name)
    .filter((id) => unread.some((name) => id === name || id.startsWith(name + '.')) &&
      !required.some((name) => name === id || name.startsWith(id + '.')))
}


// The README's custom fetch function, which its examples test runs as well.
const DART_FETCH_EXAMPLE = `Future<dynamic> mockFetch(dynamic url, dynamic init) async {
  return {
    'status': 200,
    'statusText': 'OK',
    'headers': <String, dynamic>{},
    'body': '{"id":"mock01"}',
    'json': () => {'id': 'mock01'},
  };
}`


export {
  DART_FETCH_EXAMPLE,
  clientPairs,
  credentialPairs,
  dartClient,
  dartEntries,
  dartStringLiteral,
  clean,
  dartLit,
  dartOpArg,
  dartString,
  dartTestCall,
  dartValue,
  hasParamAncestors,
  projectPath,
  quickOptions,
  unreadOptions,
}
