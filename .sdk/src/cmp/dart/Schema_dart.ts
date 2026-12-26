import {
  Content,
  File,
  cmp,
  fact,
  optionSpec,
  optionTable,
} from '@voxgig/sdkgen'

import { dartString, dartValue } from './utility_dart'


// The client option spec and the option table, from the option records.
const Schema = cmp(function Schema(props: any) {
  const { target, ctx$: { model } } = props

  const optspec = optionSpec(model, target.name)

  const option = optionTable(model, target.name).map((entry: any) =>
    '  ' + dartString(entry.id) + ': ' + optionEntry(entry) + ',').join('\n')

  File({ name: 'Schema.' + target.ext }, () => {
    Content(`// ${model.const.Name} ${fact(target, 'title')} SDK: the client option spec and the option table. Generated; do not edit.
//
// From the model's option records; makeOptions validates the options against
// the spec, and builds the table each option is read from.

import 'OptionEntry.dart';

final Map<String, dynamic> OPTSPEC = ${dartValue(optspec)};

// Each option by id: its slot in the table make-options builds, the path a
// caller sets it at, the earlier paths and forms a caller is refused at, and
// its flags.
final Map<String, OptionEntry> OPTION = <String, OptionEntry>{
${option}
};
`)
  })
})


function optionEntry(entry: any): string {
  const named: string[] = [
    'slot: ' + entry.slot,
    'path: ' + dartString(entry.path),
    ...(null == entry.home ? [] : ['home: ' + dartString(entry.home)]),
    'was: <String>[' + entry.was.map((path: string) => dartString(path)).join(', ') + ']',
    'active: ' + entry.active,
    'required: ' + entry.required,
    'secret: ' + entry.secret,
    ...(null == entry.retired ? [] : ['retired: ' + dartString(entry.retired)]),
    ...(null == entry.earlier ? [] : ['earlier: ' + optionEarlier(entry.earlier)]),
    ...(null == entry.unused ? [] : ['unused: ' + dartString(entry.unused)]),
    ...(undefined === entry.default ? [] : ['dflt: ' + dartValue(entry.default, 1)]),
    ...(undefined === entry.example ? [] : ['example: ' + dartValue(entry.example, 1)]),
    ...(null == entry.feature ? [] : [
      'feature: ' + dartString(entry.feature), 'key: ' + dartString(entry.key)]),
  ]
  return 'OptionEntry(' + named.join(', ') + ')'
}


function optionEarlier(earlier: any): string {
  return 'OptionEarlier(' + ['at', 'from', 'code', 'text']
    .map((key) => key + ': ' + dartString(earlier[key])).join(', ') + ')'
}


export {
  Schema
}
