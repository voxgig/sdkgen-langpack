
import { nom } from '@voxgig/apidef'

import {
  cmp,
  each,
  File,
  Content,
  entityCollection,
} from '@voxgig/sdkgen'

import { dartString } from './utility_dart'
import { dartAccessor } from './Language_dart'


// test/calls.dart: each endpoint of the SDK with a call that reaches it. Dart
// has no reflection, so the accessors are listed at generation time.
const TestCalls = cmp(function TestCalls(props: any) {
  const { model } = props.ctx$
  const Name = nom(model.const, 'Name')
  const accessors = each(entityCollection(model))
    .filter((ent: any) => false !== ent.active)
    .map((ent: any) =>
      `  ${dartString(ent.name)}: (sdk) => sdk.${dartAccessor(nom(ent, 'Name'))}(),\n`)

  File({ name: 'calls.dart' }, () => Content(`// What the ${Name} SDK can be asked. GENERATED — do not edit.

import '../lib/${Name}SDK.dart' show config;

// A new entity of a client, by its name.
final _ENTITIES = <String, dynamic Function(dynamic sdk)>{
${accessors.join('')}};

// An operation of an entity, one of its endpoints, and what a call has to give
// that endpoint.
class Call {
  final String entity;
  final String op;
  final dynamic point;
  final Map<String, dynamic> given;
  const Call(this.entity, this.op, this.point, this.given);

  // Makes the call on a new entity of the client, with \`more\` beside what it
  // gives.
  Future<dynamic> run(dynamic sdk, Map<String, dynamic> ctrl,
      [Map<String, dynamic>? more]) {
    final asked = _ENTITIES[entity]!(sdk);
    final args = <String, dynamic>{...given, ...?more};
    switch (op) {
      case 'list':
        return asked.list(args, ctrl);
      case 'load':
        return asked.load(args, ctrl);
      case 'create':
        return asked.create(args, ctrl);
      case 'update':
        return asked.update(args, ctrl);
      case 'patch':
        return asked.patch(args, ctrl);
      default:
        return asked.remove(args, ctrl);
    }
  }

  Stream<dynamic> stream(dynamic sdk, Map<String, dynamic> callopts) =>
      _ENTITIES[entity]!(sdk).stream(
          op,
          <String, dynamic>{
            'reqmatch': <String, dynamic>{...given}
          },
          callopts);
}

dynamic _at(dynamic node, List<String> path) {
  for (final key in path) {
    node = node is Map ? node[key] : null;
  }
  return node;
}

List<dynamic> _listed(dynamic value) => value is List ? value : const [];

dynamic _sample(dynamic type) {
  switch ('$type'.replaceAll(RegExp('[^A-Z]'), '')) {
    case 'INTEGER':
    case 'NUMBER':
      return 1;
    case 'BOOLEAN':
      return true;
    default:
      return 'x01';
  }
}

// What a call has to give an endpoint: each argument it requires, by its type,
// any other name that chooses the endpoint but one the client sends, and its
// action.
Map<String, dynamic> neededArgs(dynamic point) {
  List<dynamic> args(String kind) => _listed(_at(point, ['args', kind]));
  final routed = [...args('query'), ...args('header'), ...args('cookie')];
  final sent = {for (final arg in routed) arg['name']};
  final action = _at(point, ['select', r'\$action']);
  return <String, dynamic>{
    for (final name in _listed(_at(point, ['select', 'exist'])))
      if (!sent.contains(name)) '$name': 'x01',
    for (final arg in [...args('params'), ...routed])
      if (true == arg['reqd']) '\${arg['name']}': _sample(arg['type']),
    if (null != action) r'\$action': action,
  };
}

// Every endpoint of these operations, each with the call that reaches it.
List<Call> endpoints(List<String> ops) => [
      for (final entity in _ENTITIES.keys)
        for (final op in ops)
          for (final point in _listed(_at(config.entity, [entity, 'op', op, 'points'])))
            Call(entity, op, point, neededArgs(point)),
    ];
`))
})


export {
  TestCalls
}
