
import type { Grammar, Language, LanguageCall } from '@voxgig/sdkgen'
import { camelify, entityName, names } from '@voxgig/sdkgen'


const RESERVED = new Set([
  'abstract', 'and', 'as', 'asr', 'assert', 'base', 'begin', 'break',
  'checked', 'class', 'component', 'const', 'constraint', 'continue',
  'default', 'delegate', 'do', 'done', 'downcast', 'downto', 'elif', 'else',
  'end', 'event', 'exception', 'extern', 'external', 'false', 'finally',
  'fixed', 'for', 'fun', 'function', 'global', 'if', 'in', 'include',
  'inherit', 'inline', 'interface', 'internal', 'land', 'lazy', 'let', 'lor',
  'lsl', 'lsr', 'lxor', 'match', 'member', 'mixin', 'mod', 'module',
  'mutable', 'namespace', 'new', 'not', 'null', 'of', 'open', 'or',
  'override', 'parallel', 'params', 'private', 'process', 'protected',
  'public', 'pure', 'rec', 'return', 'sealed', 'select', 'sig', 'static',
  'struct', 'tailcall', 'then', 'to', 'trait', 'true', 'try', 'type',
  'upcast', 'use', 'val', 'virtual', 'void', 'when', 'while', 'with', 'yield',
])


// A literal of JSON reads the same in F#, and in no F# string does one of these end
// a line. They are escaped as no editor shows them.
function literal(text: string): string {
  return JSON.stringify(text).replace(/[\u0085\u2028\u2029]/g,
    (c) => '\\u' + c.charCodeAt(0).toString(16).padStart(4, '0'))
}


function projectName(slug: string): string {
  const named: any = {}
  names(named, String(slug))
  return named.Name
}


const varName: LanguageCall['varName'] = (name) => {
  const pascal = camelify(name)
  const camel = pascal.charAt(0).toLowerCase() + pascal.slice(1)
  return RESERVED.has(camel) ? camel + '_' : camel
}


// The client's own members, and .NET's, which an entity's accessor must not meet.
const CLIENT_MEMBERS = new Set([
  'Binary', 'Construct', 'Credentials', 'Direct', 'Equals', 'Features', 'Finalize',
  'GetHashCode', 'GetRootCtx', 'GetType', 'GetUtility', 'Graphql',
  'MemberwiseClone', 'Mode', 'Options', 'Prepare', 'Secrets', 'Signer',
  'TestSDK', 'ToString',
])


function fsharpAccessor(Name: string): string {
  return CLIENT_MEMBERS.has(Name) ? Name + '_' : Name
}


// A name of the API as an F# name: any but a few can stand between backticks.
function fsharpField(name: string): string | null {
  return /^[A-Za-z_][A-Za-z0-9_]*$/.test(name) && !RESERVED.has(name) ? name :
    '' === name || /[`\n\r\t]/.test(name) ? null : '``' + name + '``'
}


// An operation takes pairs, and a map within them is a `props` of its own. In a list
// of one pair without parentheses, newer compilers ask whether its comma was meant as
// a semicolon.
const pairs = (items: [string, string][]): string => {
  const held = items.map(([k, v]) => `${literal(k)}, ${v}`)
  return 0 === held.length ? '[]' : 1 === held.length ? `[ (${held[0]}) ]` : `[ ${held.join('; ')} ]`
}


const grammar: Grammar = {
  str: literal, int: '1', float: '1.0', bool: 'true', nul: 'null',
  arr: 'items []', obj: 'props []', map: pairs,
  none: () => '',
}


const LANG: Language = {
  name: 'fsharp',
  fence: 'fsharp',

  type: {
    canon: {
      STRING: 'string',
      INTEGER: 'int64',
      NUMBER: 'float',
      BOOLEAN: 'bool',
      NULL: 'obj',
      ARRAY: 'Items',
      OBJECT: 'Props',
      ANY: 'obj',
      BINARY: 'byte[]',
    },
    any: 'obj',
  },

  string: {
    dollar: '\\u0024',
    literal,
  },

  value: {
    list: (values) => `items [ ${values.join('; ')} ]`,
    map: (items) => 'props ' + pairs(items),
  },

  call: {
    varName,
    factory: (x) => `client.${fsharpAccessor(entityName(x.ent))}()`,
    grammar,
  },

  package: {
    // C#'s package of the same API has the name without the suffix.
    name: (x) => projectName(x.slug) + '.Sdk.FSharp',
    install: (name) => `dotnet add package ${name}`,
    registries: { nuget: 'NuGet' },
  },

  sdk: {
    testClient: (Name) => Name + 'SDK.TestSDK()',
  },
}


export {
  LANG,
  fsharpAccessor,
  fsharpField,
  pairs,
}
