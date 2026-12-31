import 'dart:typed_data' show TypedData;

import 'MakeUrlUtility.dart' show partUrl, simpleItems;
import 'voxgig_struct.dart' as vs;

// What a program passes, as the values JSON has: a date as ISO 8601 text, an
// enum as its name, a set as a list, an object with a toJson as what that
// gives. The same value where nothing in it changes, and one JSON has no form
// for stays.
dynamic plain(dynamic val) => _plainIn(val, _Walk());

// A value as the server that gets it in a URL reads it, where an object with a
// text of its own is that text.
dynamic sentForm(dynamic val) => _plainIn(val, _Walk(texts: true));

// Stands where a value holds itself, so that no later walk runs on and on.
class _Loop {
  const _Loop();

  @override
  String toString() => 'a circular reference';
}

const _loop = _Loop();

// The forms hold what one reading has reached: a loop until a form is known,
// and from then on where that form holds one, so that what a walk gives never
// outgrows what it was given.
class _Walk {
  _Walk({this.texts = false});

  final bool texts;
  late final forms = Map<Object, dynamic>.identity()..[_loop] = _loop;
  int loops = 0;

  // Whether a value stays that struct cannot write.
  bool foreign = false;

  // The types found to have no toJson, as each failed read of one is slow.
  late final bare = <Type>{};

  dynamic leave(dynamic val) {
    foreign = true;
    return val;
  }
}

dynamic _plainIn(dynamic val, _Walk walk) {
  if (_settled(val)) {
    return val;
  }
  final text = _textOf(val);
  if (null != text) {
    return text;
  }
  final forms = walk.forms;
  if (forms.containsKey(val)) {
    final met = forms[val];
    if (identical(_loop, met)) {
      walk.loops++;
      return walk.leave(met);
    }
    return met;
  }
  final before = walk.loops;
  forms[val] = _loop;
  final form = val is Map
      ? _plainMap(val, walk)
      : val is List
          ? _plainList(val, walk)
          : _formOf(val, walk);
  if (before == walk.loops) {
    forms[val] = form;
  }
  return form;
}

// Whether JSON has a value as it is: a scalar, or a few levels of maps and
// lists of them. Most of a body is that, so a walk does not remember one.
bool _settled(dynamic val, [int levels = 4]) =>
    _isScalar(val) ||
    val is List<int> ||
    (0 < levels &&
        (val is Map
            ? _isNamed(val) &&
                val.values.every((item) => _settled(item, levels - 1))
            : val is List && val.every((item) => _settled(item, levels - 1))));

bool _isNamed(Map val) =>
    val is Map<String, dynamic> || val.keys.every((name) => name is String);

bool _isScalar(dynamic val) =>
    null == val || val is String || val is bool || (val is num && val.isFinite);

dynamic _formOf(dynamic val, _Walk walk) {
  if (val is BigInt) {
    return val.isValidInt ? val.toInt() : walk.leave(val);
  }
  final own = _toJson(val, walk);
  if (null != own) {
    final json = own();
    return identical(json, val)
        ? walk.leave(val)
        : _plainIn(_unmarked(json), walk);
  }
  if (val is Enum) {
    return val.name;
  }
  final items = val is Iterable ? <dynamic>[...val] : _fieldsOf(val);
  if (null != items) {
    return _plainList(items, walk);
  }
  return walk.texts && val is! num && _hasText(val) ? '$val' : walk.leave(val);
}

dynamic _plainMap(Map val, _Walk walk) {
  var out = _isNamed(val) ? null : <String, dynamic>{};
  val.forEach((name, given) {
    final item = _plainIn(given, walk);
    if (null == out && !identical(item, given)) {
      out = Map<String, dynamic>.from(val);
    }
    out?[name is String ? name : '${_plainIn(name, walk)}'] = item;
  });
  return out ?? val;
}

dynamic _plainList(List val, _Walk walk) {
  List<dynamic>? out;
  for (var i = 0; i < val.length; i++) {
    final item = _plainIn(val[i], walk);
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
    final text = val.toIso8601String();
    return 0 == val.millisecond && 0 == val.microsecond
        ? text.replaceFirst('.000', '')
        : text;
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
dynamic Function()? _toJson(dynamic val, _Walk walk) {
  if (walk.bare.contains(val.runtimeType)) {
    return null;
  }
  try {
    final own = val.toJson;
    return own is dynamic Function() ? own : null;
  } on NoSuchMethodError {
    walk.bare.add(val.runtimeType);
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
bool _hasForm(dynamic val) =>
    _isScalar(val) || val is BigInt || val is Map || val is List;

String _kindOf(dynamic val) =>
    val is num || val is _Loop ? '$val' : '${val.runtimeType}';

// The first value that JSON has no form for, with its place.
(String, dynamic)? _firstFormless(dynamic val, String at) {
  if (!_hasForm(val)) {
    return (at, val);
  }
  for (final (name, item) in _itemsOf(val)) {
    final found = _firstFormless(item, '' == at ? name : '$at.$name');
    if (null != found) {
      return found;
    }
  }
  return null;
}

// What a map or a list holds, by the names or the positions it has there.
Iterable<(String, dynamic)> _itemsOf(dynamic val) => val is Map
    ? val.entries.map((entry) => ('${entry.key}', entry.value))
    : val is List && val is! List<int>
        ? val.indexed.map((item) => ('${item.$1}', item.$2))
        : const [];

String formless(dynamic val, [String at = '']) =>
    'request body: the value' +
    ('' == at ? '' : ' of "$at"') +
    ' has no JSON form (${_kindOf(val)})';

// A body's JSON text. Where the point declares no JSON body, a text stays as it
// is, and so does a value JSON has no form for, which is the transport's to
// send. A FormatException names the first such value within a body.
dynamic jsonBody(dynamic body, {bool declared = true}) {
  final walk = _Walk();
  final val = _plainIn(body, walk);
  if (!declared && (val is String || !_hasForm(val))) {
    return val;
  }
  if (!walk.foreign) {
    return vs.jsonEncode(val);
  }
  final found = _firstFormless(val, '');
  if (null != found) {
    throw FormatException(formless(found.$2, found.$1));
  }
  return _written(val);
}

// As struct writes it, with every digit of a BigInt.
String _written(dynamic body) {
  final out = StringBuffer();

  void write(dynamic val) {
    if (val is! Map && val is! List) {
      out.write(val is BigInt ? '$val' : vs.jsonEncode(val));
      return;
    }
    out.write(val is Map ? '{' : '[');
    var next = '';
    for (final entry in (val is Map ? val : (val as List).asMap()).entries) {
      out.write(next);
      if (val is Map) {
        out.write('${vs.jsonEncode('${entry.key}')}:');
      }
      write(entry.value);
      next = ',';
    }
    out.write(val is Map ? '}' : ']');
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
// goes out. A null stays, since it drops the client's header of its name, and
// so does a value without a text, for the call to refuse.
Map<String, dynamic>? headerMap(dynamic val) => nameMap(val)?.map((name, item) =>
    MapEntry(name, null == item || null != textless(item, name) ? item : headerText(name, item)));

String headerText(String name, dynamic val) => simpleItems(val)
    .map(wireText)
    .join('cookie' == name.toLowerCase() ? '; ' : ',');

// The text that goes out: a value's own, or the JSON text of a list or a map.
// Struct ends a whole double from 1e16 on with a .0.
String wireText(dynamic val) {
  if (val is Map || val is List) {
    try {
      return jsonBody(val);
    } on FormatException {
      return '';
    }
  }
  final text = val is num ? vs.stringify(val) : '$val';
  return val is double && text.endsWith('.0')
      ? text.substring(0, text.length - 2)
      : text;
}

// Whether a value has a text of its own. The one Dart gives any object, a
// record or a file tells its type.
bool _hasText(dynamic val) =>
    val is! _Loop &&
    val is! Function &&
    val is! Type &&
    val is! Record &&
    !RegExp(r"^(Instance of|File:|Directory:|Link:) '").hasMatch('$val');

// What of an argument a path, a query, a header or a cookie has no text for, in
// the words of the call's refusal. Null where it has one for all of it. An item
// goes out by its own text, what is deeper as JSON. In a deepObject's map, so
// does an item of a flat list.
String? textless(dynamic given, String name, [bool deep = false]) {
  final val = plain(given);
  if (val is! Map && val is! List) {
    return _textlessItem(val, name);
  }
  for (final (key, item) in _itemsOf(val)) {
    final at = '$name.$key';
    final found = deep && val is Map && isFlat(item)
        ? textless(item, at)
        : _textlessItem(item, at);
    if (null != found) {
      return found;
    }
  }
  return null;
}

String? _textlessItem(dynamic val, String at) {
  if (!_hasForm(val) && _hasText(val)) {
    return null;
  }
  final found = _firstFormless(val, at);
  return null == found
      ? null
      : 'the value of "${found.$1}" has no text (${_kindOf(found.$2)})';
}

// Whether a value is a list that holds no list or map.
bool isFlat(dynamic val) =>
    val is List && !val.any((item) => item is Map || item is List);
