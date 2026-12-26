import 'dart:async';
import 'dart:convert';
import 'dart:math';
import 'dart:typed_data';

import '../ProjectNameError.dart';
import '../Schema.dart';

import 'ErrUtility.dart' show iserr;
import 'MediaUtility.dart';
import 'OptionUtility.dart' show optionPath;
import 'ParamUtility.dart';
import 'voxgig_struct.dart' as vs;

// Everything that leaves the pipeline passes through clean; inside it data
// stays raw, so a hook can still read the header it must add to. See the
// generator's docs/explanation/secret-redaction.md.

const MAXDEPTH = 32;
const CIRCULAR = '[circular]';

// The key of what stands in for a body of bytes; its value is the kind.
const BINARY = r'binary$';

// The clean settings, each by its key after `clean.` in its option's id.
const CLEAN_SETTINGS = ['active', 'keys', 'values', 'mask', 'hint', 'min'];

// The clean settings a map holds, by key, wherever the model places them.
Map<String, dynamic> cleanSettings(dynamic map) => <String, dynamic>{
      for (final key in CLEAN_SETTINGS)
        if (null != vs.getpath(map, optionPath('clean.' + key)))
          key: vs.getpath(map, optionPath('clean.' + key)),
    };

// Each clean setting's default: the table's where the spec holds a type, else the spec's.
Map<String, dynamic> cleanDefaults() => <String, dynamic>{
      for (final key in CLEAN_SETTINGS)
        key: null != OPTION['clean.' + key]?.dflt
            ? vs.clone(OPTION['clean.' + key]!.dflt)
            : vs.clone(vs.getpath(OPTSPEC, optionPath('clean.' + key))),
    };

final Map<String, dynamic> CLEAN_DEFAULTS = cleanDefaults();

class _Drop {
  const _Drop();
}

const _drop = _Drop();

// A live body of this call that is bytes, and its type. A response read as
// text does not say how many bytes it was, so it is not sized.
class _BinaryBody {
  final List live;
  final String? type;
  final bool sized;

  _BinaryBody(this.live, this.type, this.sized);

  bool holds(dynamic val) =>
      live.any((l) => identical(l, val) || (val is String && l == val));
}

String _normkey(dynamic key) =>
    key.toString().toLowerCase().replaceAll(RegExp(r'[-_]'), '');

// The names a list of keys gives, each as a key is compared.
List<String> _cleanKeys(dynamic keys) =>
    cleanValues(keys).map(_normkey).where((k) => '' != k).toList();

List<String> cleanValues(dynamic values) =>
    values is List ? values.whereType<String>().toList() : <String>[];

int _count(dynamic val, int dflt) =>
    val is num && val.isFinite && val == val.truncate() && 0 <= val
        ? val.toInt()
        : dflt;

Map<String, dynamic> makeCleanConfig(dynamic cleanopts) {
  final opts = cleanopts is Map ? cleanopts : {};
  return {
    'active': false != opts['active'],
    'keys': _cleanKeys(opts['keys']),
    'values': <String>[],
    'mask': opts['mask'] is String ? opts['mask'] : '[redacted]',
    'hint': _count(opts['hint'], 0),
    'min': max(1, _count(opts['min'], 4)),
  };
}

dynamic _registryOf(dynamic ctx) {
  if (ctx is Map) {
    return ctx['cleancfg'];
  }
  try {
    return ctx.cleancfg;
  } catch (_e) {
    return null;
  }
}

// A context without a registry (makeError accepts a bare one) still masks by
// the defaults.
Map _cleanConfig(dynamic ctx) {
  final cfg = _registryOf(ctx);
  if (cfg is Map) {
    return cfg;
  }
  return makeCleanConfig(CLEAN_DEFAULTS);
}

// The encoded forms a value travels in.
List<String> _forms(String value) {
  final out = <String>[value];
  void add(String s) {
    if ('' != s && !out.contains(s)) {
      out.add(s);
    }
  }

  try {
    add(base64Encode(utf8.encode(value)));
  } catch (_e) {}
  try {
    add(Uri.encodeComponent(value));
  } catch (_e) {}
  try {
    final j = jsonEncode(value);
    add(j.substring(1, j.length - 1));
  } catch (_e) {}
  return out;
}

void cleanAdd(dynamic ctx, dynamic value) {
  final cfg = _cleanConfig(ctx);
  final int min = cfg['min'];
  if (value is! String || value.length < min) {
    return;
  }
  final List values = cfg['values'];
  var changed = false;
  for (final form in _forms(value)) {
    if (form.length >= min && !values.contains(form)) {
      values.add(form);
      changed = true;
    }
  }
  if (changed) {
    values.sort((a, b) => b.toString().length - a.toString().length);
  }
}

// The hint is compared as a difference: 2 * hint overflows for a large one.
String _maskValue(Map cfg, String value) {
  final int hint = cfg['hint'];
  if (0 < hint && value.length - hint > hint) {
    return cfg['mask'] + value.substring(value.length - hint);
  }
  return cfg['mask'];
}

String _cleanString(Map cfg, String text) {
  var out = text;
  for (final value in cfg['values']) {
    if (out.contains(value)) {
      out = out.split(value).join(_maskValue(cfg, value));
    }
  }
  return out;
}

bool _sensitiveKey(Map cfg, dynamic key) {
  if (null == key || key is num) {
    return false;
  }
  final nk = _normkey(key);
  for (final k in cfg['keys']) {
    if (nk.contains(k)) {
      return true;
    }
  }
  return false;
}

dynamic _field(dynamic obj, String name, dynamic Function(dynamic) read) {
  if (obj is Map) {
    return obj[name];
  }
  try {
    return null == obj ? null : read(obj);
  } catch (_e) {
    return null;
  }
}

// The text makeFetchDef hands the transport for a list or map body, kept
// with the body so that it is made once.
final _sent = Expando<String>();

String? _sentForm(dynamic raw, dynamic point) {
  if (!vs.isnode(raw) || isBytes(raw, point)) {
    return null;
  }
  return _sent[raw] ??= vs.jsonify(raw, {'indent': 0});
}

// The request body of a point the model marks binary, and a response body
// that is bytes. A string shorter than the registry accepts is not told
// from ordinary text.
List<_BinaryBody> _binaryBodies(dynamic ctx, Map cfg) {
  final int min = cfg['min'];
  bool known(dynamic v) => null != v && (v is! String || min <= v.length);
  final bodies = <_BinaryBody>[];

  // A feature that refuses the call puts its error where the point goes.
  final placed = _field(ctx, 'point', (c) => c.point);
  final point = iserr(placed) ? null : placed;
  final spec = _field(ctx, 'spec', (c) => c.spec);
  final specBody = _field(spec, 'body', (s) => s.body);
  final body = pointProp(point, 'body');
  final kind = vs.getprop(body, 'kind');
  if ('raw' == kind && true == vs.getprop(body, 'binary')) {
    final raw = rawBody(_field(ctx, 'reqdata', (c) => c.reqdata));
    final media = vs.getprop(body, 'media');
    bodies.add(_BinaryBody([specBody, raw, _sentForm(raw, point)].where(known).toList(),
        media is String ? media : null, true));
  }

  // An encoded multipart body, and a form body that carries a file.
  final fields = vs.getprop(body, 'fields');
  final files =
      fields is List && fields.any((f) => true == vs.getprop(f, 'binary'));
  if ('multipart' == kind || ('form' == kind && files)) {
    final type =
        headerValue(_field(spec, 'headers', (s) => s.headers), 'content-type');
    bodies.add(_BinaryBody(
        [specBody].where(known).toList(), '' == type ? null : type, true));
  }

  final response = _field(ctx, 'response', (c) => c.response);
  final type = headerValue(
      _field(response, 'headers', (r) => r.headers), 'content-type');
  if (null != response && isBinaryResponse(point, type)) {
    bodies.add(_BinaryBody(
        [_field(response, 'body', (r) => r.body)].where(known).toList(),
        '' == type ? null : type,
        false));
  }

  return bodies.where((bin) => bin.live.isNotEmpty).toList();
}

// Bytes are described, never copied: the kind, and the size and
// media type where they are known. A string is bytes only as a live body,
// and so is a list of byte values, which Dart also types a list of numbers.
Map<String, dynamic>? _describeBinary(dynamic val, List<_BinaryBody> bins) {
  _BinaryBody? bin;
  for (final b in bins) {
    if (b.holds(val)) {
      bin = b;
      break;
    }
  }
  Map<String, dynamic>? desc;

  if (val is String) {
    if (null != bin) {
      desc = bin.sized
          ? {BINARY: 'bytes', 'size': utf8.encode(val).length}
          : {BINARY: 'bytes'};
    }
  } else if (val is TypedData) {
    desc = {BINARY: 'bytes', 'size': val.lengthInBytes};
  } else if (val is ByteBuffer) {
    desc = {BINARY: 'bytes', 'size': val.lengthInBytes};
  } else if (val is Stream) {
    desc = {BINARY: 'stream'};
  } else if (val is List<int> && null != bin) {
    desc = {BINARY: 'bytes', 'size': val.length};
  }

  if (null != desc && null != bin?.type) {
    desc['type'] = bin!.type;
  }

  return desc;
}

// The value's own serialisation, when it has one: toJSON is the SDK's
// convention, toJson dart:convert's.
dynamic _json(dynamic val) {
  try {
    return val.toJSON();
  } on NoSuchMethodError {
    // No toJSON.
  }
  try {
    return val.toJson();
  } on NoSuchMethodError {
    return _drop;
  }
}

// A masked plain-data copy: toJSON honoured, functions dropped, cycles cut,
// and nothing shared with the live value, whose spec must stay raw.
dynamic _snapshot(Map cfg, List<_BinaryBody> bins, dynamic val, dynamic key,
    int depth, List seen) {
  if (null == val) {
    return val;
  }

  if (val is String) {
    if (_sensitiveKey(cfg, key)) {
      return _maskValue(cfg, val);
    }
    return _describeBinary(val, bins) ?? _cleanString(cfg, val);
  }

  if (val is Function) {
    return _drop;
  }

  if (val is num || val is bool) {
    return _sensitiveKey(cfg, key) ? cfg['mask'] : val;
  }

  if (MAXDEPTH <= depth || seen.any((s) => identical(s, val))) {
    return CIRCULAR;
  }

  if (_sensitiveKey(cfg, key)) {
    return cfg['mask'];
  }

  final desc = _describeBinary(val, bins);
  if (null != desc) {
    return desc;
  }

  seen.add(val);
  try {
    if (val is Iterable) {
      final out = <dynamic>[];
      var i = 0;
      for (final item in val) {
        final v = _snapshot(cfg, bins, item, i, depth + 1, seen);
        out.add(identical(v, _drop) ? null : v);
        i++;
      }
      return out;
    }

    if (val is Map) {
      return _plain(cfg, bins, val, depth, seen);
    }

    final json = _json(val);
    if (identical(json, _drop)) {
      if (val is Error || val is Exception) {
        return {'message': _cleanString(cfg, val.toString())};
      }
      return _cleanString(cfg, val.toString());
    }
    return identical(json, val)
        ? _cleanString(cfg, val.toString())
        : _snapshot(cfg, bins, json, key, depth + 1, seen);
  } finally {
    seen.removeLast();
  }
}

Map<String, dynamic> _plain(
    Map cfg, List<_BinaryBody> bins, Map val, int depth, List seen) {
  final out = <String, dynamic>{};
  for (final k in val.keys) {
    final v = _snapshot(cfg, bins, val[k], k, depth + 1, seen);
    if (!identical(v, _drop)) {
      out[_cleanName(cfg, out, k.toString())] = v;
    }
  }
  return out;
}

// A registered value used as a property name is masked like any other
// string; names that mask alike take a counter, so none is lost.
String _cleanName(Map cfg, Map out, String key) {
  final name = _cleanString(cfg, key);
  if (name == key || !out.containsKey(name)) {
    return name;
  }
  var i = 1;
  while (out.containsKey(name + '#' + i.toString())) {
    i++;
  }
  return name + '#' + i.toString();
}

// The SDK's own error is cleaned in place, since it is about to be thrown.
dynamic clean(dynamic ctx, dynamic val) {
  final cfg = _cleanConfig(ctx);

  if (false == cfg['active']) {
    return val;
  }

  if (val is String) {
    return _cleanString(cfg, val);
  }

  final bins = _binaryBodies(ctx, cfg);

  if (val is ProjectNameError) {
    val.code = _cleanString(cfg, val.code);
    val.message = _cleanString(cfg, val.message);
    if (null != val.result) {
      val.result = _snapshot(cfg, bins, val.result, 'result', 1, []);
    }
    if (null != val.spec) {
      val.spec = _snapshot(cfg, bins, val.spec, 'spec', 1, []);
    }
    return val;
  }

  final out = _snapshot(cfg, bins, val, null, 0, []);
  return identical(out, _drop) ? null : out;
}

bool cleanKey(dynamic ctx, dynamic key) => _sensitiveKey(_cleanConfig(ctx), key);

// Whether a named value is a secret: by its name, or by a registered value
// it holds. Answered with clean off too: a redirect asks, not a diagnostic.
bool cleanSecret(dynamic ctx, dynamic key, dynamic value) {
  final cfg = _cleanConfig(ctx);
  final List values = cfg['values'];
  return _sensitiveKey(cfg, key) ||
      (value is String && values.any((v) => value.contains(v)));
}

// Every scalar under a sensitive name, at any depth and of any shape: a
// credential mistyped as a map or a number is still a credential, and the
// validation error that rejects it quotes it.
void cleanAddSensitive(dynamic ctx, dynamic val,
    [bool under = false, int depth = 0, List? seen]) {
  if (null == val || MAXDEPTH <= depth) {
    return;
  }
  if (val is String) {
    if (under) {
      cleanAdd(ctx, val);
    }
    return;
  }
  if (val is num) {
    if (under) {
      cleanAdd(ctx, _numText(val));
    }
    return;
  }
  if (val is! Map && val is! List) {
    return;
  }
  final visited = seen ?? [];
  if (visited.any((s) => identical(s, val))) {
    return;
  }
  visited.add(val);
  if (val is Map) {
    for (final k in val.keys) {
      cleanAddSensitive(ctx, val[k], under || cleanKey(ctx, k), depth + 1, visited);
    }
  } else {
    for (final item in val as List) {
      cleanAddSensitive(ctx, item, under, depth + 1, visited);
    }
  }
}

// The decimal text JSON and ts give a number: 12345678.0 is "12345678".
String _numText(num n) =>
    (n is double && n.isFinite && n == n.truncateToDouble())
        ? n.toInt().toString()
        : n.toString();
