
import { LANG } from './Language_fsharp'


const fsString = LANG.string!.literal!

const LONG_MIN = -9223372036854775808n
const LONG_MAX = 9223372036854775807n


// A number of the type that readJson gives it: an int64 where one holds it.
function fsNumber(val: number): string {
  const text = String(val)
  if (!Number.isFinite(val)) return 'null'
  if (!/^-?\d+$/.test(text)) return text
  const whole = BigInt(text)
  return LONG_MIN <= whole && whole <= LONG_MAX ? text + 'L' : text + '.0'
}


function fsScalar(val: any): string {
  return null == val ? 'null' :
    'string' === typeof val ? fsString(val) :
      'number' === typeof val ? fsNumber(val) : String(val)
}


// A JSON value in the SDK's own maps and lists, which starts `indent` levels in: on
// one line where that holds it.
function fsValue(val: any, indent: number = 0): string {
  if (null == val || 'object' !== typeof val) return fsScalar(val)
  const isList = Array.isArray(val)
  const open = isList ? 'listOf' : 'mapOf'
  const pad = '    '.repeat(indent + 1)

  const entries = isList ? val.map((one: any) => fsValue(one, indent + 2)) :
    Object.entries(val).filter(([, one]) => undefined !== one)
      .map(([key, one]) => `${fsString(key)}, ${fsValue(one, indent + 2)}`)
  if (0 === entries.length) return open + ' []'

  const line = `${open} [ ${entries.join('; ')} ]`
  return !line.includes('\n') && pad.length + line.length <= 110 ? line :
    `${open}\n${pad}[ ${entries.join('\n' + pad + '  ')} ]`
}


function xmlText(text: string): string {
  return String(text).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;')
    .replace(/"/g, '&quot;')
}


export {
  fsString,
  fsValue,
  xmlText,
}
