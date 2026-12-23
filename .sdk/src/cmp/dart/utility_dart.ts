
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
  opRequestShape,
  optionPairs,
  optionPath,
  requiredItems,
  serverVariableOption,
} from '@voxgig/sdkgen'

import { KIT } from '@voxgig/apidef'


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
function dartLit(type: any): string {
  const k = canonScalarKey(type)
  if ('INTEGER' === k || 'NUMBER' === k) return '1'
  if ('BOOLEAN' === k) return 'true'
  if ('ARRAY' === k) return '<dynamic>[]'
  if ('OBJECT' === k) return '<String, dynamic>{}'
  return "'example'"
}


// An example call's members as a Dart map literal, keys quoted: a list's
// required parameters, else the operation's and the entity's id. '' when
// there are none.
function dartOpArg(ent: any, op: string): string {
  const idF = entityIdField(ent)
  const items = 'list' === op ? requiredItems(ent, 'list') : matchExampleItems(ent, op, idF)
  if (0 === items.length) return ''
  return '{' + items.map((it: any) => dartString(it.name) + ': ' +
    (it.name === idF ? dartString('example_id') : dartLit(it.type))).join(', ') + '}'
}


const TEST_ID = 'test01'


// A test-mode example's call argument, and the mock seed holding the record
// that call reads: SDK.test() starts with an empty mock.
function dartTestCall(ent: any, op: string, indent: string): { arg: string, seed: string } {
  const idF = entityIdField(ent)
  const isId = (it: any) => it.name === idF || 'id' === it.name
  const idLit = dartString(TEST_ID)
  const lit = (it: any) => isId(it) ? idLit : dartLit(it.type)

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

  const pairs = (entries: [string, string][]) =>
    entries.map(([name, value]) => dartString(name) + ': ' + value).join(', ')
  const call: [string, string][] = items.map((it: any) => [it.name, lit(it)])

  const record = new Map<string, string>([['id', idLit]])
  if (null != idF) record.set(idF, idLit)
  if (!data) call.forEach(([name, value]) => record.set(name, value))

  const pad = (n: number) => indent + '  '.repeat(n)
  const seed = '{\n' +
    pad(1) + "'entity': {\n" +
    pad(2) + dartString(ent.name) + ': {\n' +
    pad(3) + idLit + ': {' + pairs([...record]) + '},\n' +
    pad(2) + '},\n' +
    pad(1) + '},\n' +
    indent + '}'

  return { arg: 0 < call.length ? '{' + pairs(call) + '}' : '', seed }
}

// Option pairs as the entries of a Dart map literal, one a line at `pad`: a
// nested map inline, or with `block` a line per entry.
function dartEntries(pairs: any[], pad: string, block = false): string {
  const inline = (items: any[]): string => items.map(([key, val]: any) =>
    dartString(key) + ': ' + ('string' === typeof val ? val : '{' + inline(val) + '}')).join(', ')
  return pairs.map(([key, val]: any) => '\n' + pad + dartString(key) + ': ' +
    ('string' === typeof val ? val : block
      ? '{' + dartEntries(val, pad + '  ', true) + '\n' + pad + '}'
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


// The client a quick start constructs: what the API needs from its caller.
function dartClient(model: any, pad: string): { imports: string, ctor: string } {
  const kit = model.main[KIT]
  const auth = fact(kit, 'auth')
  const env = fact(kit, 'env')
  const svars = fact(kit, 'server').filter((v: any) => v.required)
  const [credId, secretId] = credentialIds(model)
  const pairs = optionPairs(model, [
    ...(auth.apikey && null != credId ?
      [[credId, `Platform.environment['${env.apikey}']`]] : []),
    ...(auth.secret && null != secretId ?
      [[secretId, `Platform.environment['${env.secret}']`]] : []),
    ...(0 === svars.length ? [] : [[serverVariableOption(model),
      svars.map((v: any) => [v.name, dartString('<' + v.name + '>')])]]),
  ] as [string, any][])
  const Name = model.const.Name
  return {
    imports: auth.apikey && null != credId ? `import 'dart:io';\n` : '',
    ctor: 0 === pairs.length ? `${Name}SDK()` :
      `${Name}SDK({${dartEntries(pairs, pad + '  ')}\n${pad}})`,
  }
}


// Options this runtime does not read, left out of its tables: TLS trust, the
// buffer limit, signing seams, and a server option with no URL variables.
function unreadOptions(model: any): string[] {
  return ['limit.buffer', 'system.nonce', 'system.now', 'tls',
    ...(0 === fact(model.main[KIT], 'server').length ? ['server'] : [])]
}


// The custom fetch function the README shows, which the README examples test
// runs through resultBody.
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
  unreadOptions,
}
