import 'dart:typed_data' show TypedData;

import 'MakeUrlUtility.dart' show simpleItems;
import 'voxgig_struct.dart' as vs;

// Maps and lists are copied. Bytes and an entity stay as they are.
dynamic copied(dynamic val) {
  if (val is Map) {
    return <String, dynamic>{
      for (final entry in val.entries) '${entry.key}': copied(entry.value),
    };
  }
  return val is List && val is! TypedData
      ? <dynamic>[for (final item in val) copied(item)]
      : val;
}

// The names and values of a call's own headers, each value as the text that
// goes out. A null stays, since it drops the client's header of its name.
Map<String, dynamic>? headerMap(dynamic val) => val is! Map
    ? null
    : <String, dynamic>{
        for (final name in val.keys)
          '$name': null == val[name] ? null : headerText('$name', val[name]),
      };

String headerText(String name, dynamic val) => simpleItems(val)
    .map(wireText)
    .join('cookie' == name.toLowerCase() ? '; ' : ',');

// The text that goes out. Struct ends a whole double from 1e16 on with a .0.
String wireText(dynamic val) {
  final text = vs.stringify(val);
  return val is double && text.endsWith('.0')
      ? text.substring(0, text.length - 2)
      : text;
}
