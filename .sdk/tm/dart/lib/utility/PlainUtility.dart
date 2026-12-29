import 'dart:typed_data' show TypedData;

import 'MakeUrlUtility.dart' show partUrl, simpleItems;
import 'voxgig_struct.dart' as vs;

// What a program passes, as the values JSON has: a date as ISO 8601 text, an
// enum as its name, a set as a list, an object with a toJson as what that
// gives. The same value where nothing in it changes, and one JSON has no form
// for stays.
dynamic plain(dynamic val) => _plainIn(val, Map<Object, dynamic>.identity());

// The forms hold each value the walk has reached: itself, until its form is
// known, so that one that holds itself ends the walk.
dynamic _plainIn(dynamic val, Map<Object, dynamic> forms) {
  if (null == val ||
      val is String ||
      val is num ||
      val is bool ||
      val is TypedData) {
    return val;
  }
  if (forms.containsKey(val)) {
    return forms[val];
  }
  forms[val] = val;
  return forms[val] = val is Map
      ? _plainMap(val, forms)
      : val is List
          ? _plainList(val, forms)
          : _formOf(val, forms);
}

dynamic _formOf(dynamic val, Map<Object, dynamic> forms) {
  if (val is BigInt) {
    return val.isValidInt ? val.toInt() : val;
  }
  final text = _textOf(val);
  if (null != text) {
    return text;
  }
  final own = _toJson(val);
  if (null != own) {
    final json = own();
    return identical(json, val) ? val : _plainIn(_unmarked(json), forms);
  }
  if (val is Enum) {
    return val.name;
  }
  final items = val is Iterable ? <dynamic>[...val] : _fieldsOf(val);
  return null == items ? val : _plainList(items, forms);
}

dynamic _plainMap(Map val, Map<Object, dynamic> forms) {
  var out = val.keys.every((name) => name is String) ? null : <String, dynamic>{};
  for (final entry in val.entries) {
    final item = _plainIn(entry.value, forms);
    if (null == out && !identical(item, entry.value)) {
      out = Map<String, dynamic>.from(val);
    }
    out?[_nameOf(entry.key)] = item;
  }
  return out ?? val;
}

dynamic _plainList(List val, Map<Object, dynamic> forms) {
  List<dynamic>? out;
  for (var i = 0; i < val.length; i++) {
    final item = _plainIn(val[i], forms);
    if (!identical(item, val[i])) {
      (out ??= List<dynamic>.of(val))[i] = item;
    }
  }
  return out ?? val;
}

String _nameOf(dynamic key) => key is String ? key : '${plain(key)}';

// Null where the value has no text form of its own.
String? _textOf(dynamic val) {
  if (val is DateTime) {
    return val.toIso8601String().replaceFirst(RegExp(r'\.000(?!\d)'), '');
  }
  if (val is Duration) {
    return _durationText(val);
  }
  if (val is Symbol) {
    return RegExp(r'^Symbol\("(.*)"\)$').firstMatch('$val')?.group(1);
  }
  return val is Uri || val is StringBuffer ? '$val' : null;
}

// ISO 8601, in hours, minutes and seconds.
String _durationText(Duration val) {
  final span = val.abs();
  final micros = span.inMicroseconds % Duration.microsecondsPerMinute;
  final secs = (micros / Duration.microsecondsPerSecond)
      .toStringAsFixed(6)
      .replaceFirst(RegExp(r'\.?0+$'), '');
  final parts = [
    if (0 < span.inHours) '${span.inHours}H',
    if (0 < span.inMinutes % 60) '${span.inMinutes % 60}M',
    if (0 < micros) '${secs}S',
  ];
  return (val.isNegative ? '-PT' : 'PT') + (parts.isEmpty ? '0S' : parts.join());
}

// Dart tells whether an object has a method only when asked for it.
dynamic Function()? _toJson(dynamic val) {
  try {
    final own = val.toJson;
    return own is dynamic Function() ? own : null;
  } on NoSuchMethodError {
    return null;
  }
}

// An entity's own JSON names the entity too, which no API declares.
dynamic _unmarked(dynamic json) =>
    json is Map && json.containsKey(r'voxgig$entity')
        ? (Map.of(json)..remove(r'voxgig$entity'))
        : json;

// A record's fields where none has a name, as in a pair.
List<dynamic>? _fieldsOf(dynamic val) => switch (val) {
      (var a,) => [a],
      (var a, var b) => [a, b],
      (var a, var b, var c) => [a, b, c],
      (var a, var b, var c, var d) => [a, b, c, d],
      (var a, var b, var c, var d, var e) => [a, b, c, d, e],
      _ => null,
    };

// Names with their values, from any map or a list of pairs, where a name given
// twice holds a list. Null for anything else.
Map<String, dynamic>? nameMap(dynamic val) {
  if (val is! Iterable) {
    final map = plain(val);
    return map is Map ? Map<String, dynamic>.from(map) : null;
  }
  final found = <String, List<dynamic>>{};
  for (final pair in val) {
    final two = pair is MapEntry ? [pair.key, pair.value] : plain(pair);
    if (two is! List || 2 != two.length) {
      return null;
    }
    (found[_nameOf(two[0])] ??= []).add(plain(two[1]));
  }
  return {
    for (final MapEntry(:key, :value) in found.entries)
      key: 1 == value.length ? value[0] : value,
  };
}

// A raw request's arguments as the pipeline reads them: its headers, query and
// params as maps, and its path and method as text. The path takes a query given
// as text. A FormatException names an argument that is none of these.
Map<String, dynamic> directArgs(dynamic given) {
  if (null != given && given is! Map) {
    throw FormatException(
        'raw request: takes a map of arguments, got ${given.runtimeType}');
  }
  final out = <String, dynamic>{
    if (given is Map)
      for (final entry in given.entries)
        if (null != entry.value) _nameOf(entry.key): entry.value,
  };
  final query = plain(out['query']);
  final path = '${plain(out['path']) ?? ''}';
  out['path'] = query is String ? _withQuery(path, query) : path;
  if (query is String) {
    out.remove('query');
  }
  if (out.containsKey('method')) {
    out['method'] = '${plain(out['method'])}';
  }
  for (final name in ['headers', 'query', 'params']) {
    final held = out[name];
    final names = null == held ? null : nameMap(held);
    if (null != held && null == names) {
      throw FormatException('raw request: "$name" takes names with their values,'
          ' got ${held.runtimeType}');
    }
    if (null != names) {
      out[name] = names;
    }
  }
  return out;
}

String _withQuery(String path, String given) {
  final text = given.replaceFirst(RegExp(r'^[?&]'), '');
  if ('' == text) {
    return path;
  }
  final (:route, :query, :fragment) = partUrl(path);
  final join = '' == query
      ? '?'
      : query.endsWith('?') || query.endsWith('&')
          ? ''
          : '&';
  return route + query + join + text + fragment;
}

// Whether a plain value is of a type JSON has. Dart writes a list of bytes as
// one of numbers.
bool hasForm(dynamic val) =>
    null == val ||
    val is String ||
    val is bool ||
    val is BigInt ||
    (val is num && val.isFinite) ||
    val is Map ||
    val is List;

String formless(dynamic val, [String at = '', bool loop = false]) =>
    'request body: the value' +
    ('' == at ? '' : ' of "$at"') +
    ' has no JSON form (' +
    (loop
        ? 'a circular reference'
        : val is num
            ? '$val'
            : '${val.runtimeType}') +
    ')';

// A plain body's JSON text, with every digit of a BigInt. A FormatException
// names the first value JSON has no form for.
String jsonBody(dynamic body) {
  final out = StringBuffer();
  final at = <String>[];
  final above = <dynamic>[];

  void write(dynamic val) {
    final loop = above.any((one) => identical(one, val));
    if (loop || !hasForm(val)) {
      throw FormatException(formless(val, at.join('.'), loop));
    }
    if (val is! Map && val is! List) {
      out.write(val is BigInt ? '$val' : vs.jsonEncode(val));
      return;
    }
    above.add(val);
    out.write(val is Map ? '{' : '[');
    var next = '';
    for (final entry in (val is Map ? val : (val as List).asMap()).entries) {
      out.write(next);
      if (val is Map) {
        out.write('${vs.jsonEncode('${entry.key}')}:');
      }
      at.add('${entry.key}');
      write(entry.value);
      at.removeLast();
      next = ',';
    }
    out.write(val is Map ? '}' : ']');
    above.removeLast();
  }

  write(body);
  return out.toString();
}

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
Map<String, dynamic>? headerMap(dynamic val) => nameMap(val)?.map((name, item) =>
    MapEntry(name, null == item ? null : headerText(name, item)));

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
