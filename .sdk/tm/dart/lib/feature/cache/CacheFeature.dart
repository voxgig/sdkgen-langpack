// ignore_for_file: non_constant_identifier_names

import 'dart:async';
import 'dart:convert';
import 'dart:math';

import '../../utility/ErrUtility.dart';
import '../../utility/FetcherUtility.dart' show showsText;
import '../../utility/MediaUtility.dart' show headerValue, isJsonMedia;
import '../../utility/voxgig_struct.dart' as vs;

import '../base/BaseFeature.dart';

// Response caching for safe (read) requests, per client: see the features
// reference for the key, the write invalidation and the Cache-Control rules.
// A response is read once on capture, so its caller and later hits replay
// the same body. An entry keeps the text only for a request that shows it,
// as the transport does, and a body that is not JSON passes on unstored. A
// body that declares a type other than JSON passes on unread.
//
// Dart's core libraries have no HMAC: SipHash-2-4 under a random per-client
// key separates header sets within one store without holding a header value.
// It is not a cryptographic commitment.
class CacheFeature extends BaseFeature {
  dynamic _client;
  final Map<String, dynamic> _store = {};
  List<int> _secret = const [];

  CacheFeature() {
    version = '0.0.1';
    name = 'cache';
    active = true;
  }

  @override
  dynamic init(dynamic ctx, dynamic opts) {
    _client = ctx.client;
    options = opts is Map ? Map<String, dynamic>.from(opts) : {};
    active = true == options['active'];

    if (!active) {
      return null;
    }

    _store.clear();
    final random = Random.secure();
    _secret = List<int>.generate(16, (_i) => random.nextInt(256));

    final self = this;
    final utility = ctx.utility;
    final inner = utility.fetcher;

    utility.fetcher = (dynamic ctx2, dynamic url, dynamic fetchdef) async {
      return self._through(ctx2, url, fetchdef, inner);
    };
    return null;
  }

  Future<dynamic> _through(
      dynamic ctx, dynamic url, dynamic fetchdef, dynamic inner) async {
    final method =
        (vs.getprop(fetchdef, 'method', 'GET') ?? 'GET').toString().toUpperCase();
    final methods = options['methods'] ?? ['GET'];

    if (!(methods as List).contains(method)) {
      if (SAFE_METHODS.contains(method)) {
        return inner(ctx, url, fetchdef);
      }
      try {
        return await Future.value(inner(ctx, url, fetchdef));
      } finally {
        _invalidate(url.toString());
      }
    }

    final key = method +
        ' ' +
        url.toString() +
        ' ' +
        _digest(vs.getprop(fetchdef, 'headers'));
    final now = _now();
    final hit = _store[key];
    final shows = showsText(ctx, _client.options());

    if (null != hit && hit['expiry'] > now && _answers(hit['snapshot'], shows)) {
      _track('hit');
      return _replay(hit['snapshot'], shows);
    }

    final res = await Future.value(inner(ctx, url, fetchdef));

    if (_cacheable(res) && !_json(res)) {
      _track('bypass');
      return res;
    }

    if (_cacheable(res) && true != vs.getprop(res, 'unreadable')) {
      final snapshot = await _snapshot(res, shows);
      final ttl = cacheLifetime(
          snapshot['headers'], null == options['ttl'] ? 5000 : options['ttl']);
      if (null != snapshot['failed'] || ttl <= 0) {
        _track('bypass');
        return _replay(snapshot, shows);
      }
      _store.remove(key);
      _evict();
      _store[key] = <String, dynamic>{
        'expiry': now + ttl,
        'scope': urlScope(url.toString()),
        'snapshot': snapshot,
      };
      _track('miss');
      return _replay(snapshot, shows);
    }

    _track('bypass');
    return res;
  }

  // The keyed hash itself, for its reference vectors.
  int siphash(List<int> key, List<int> data) => siphash24(key, data);

  String _digest(dynamic headers) {
    final pairs = <List<String>>[];
    if (headers is Map) {
      headers.forEach((k, v) {
        if (null != v) {
          pairs.add([k.toString().toLowerCase(), v.toString()]);
        }
      });
    }
    pairs.sort((a, b) {
      final byName = a[0].compareTo(b[0]);
      return 0 != byName ? byName : a[1].compareTo(b[1]);
    });
    final text = pairs.map((p) => p[0] + ':' + p[1] + '\n').join();
    return hex64(siphash24(_secret, utf8.encode(text)));
  }

  void _invalidate(String url) {
    final path = urlScope(url);
    final collection = urlParent(path);
    _store.removeWhere((_k, entry) {
      final scope = entry['scope'].toString();
      return scopeUnder(scope, path) || scope == collection;
    });
  }

  // An entry kept without its text cannot answer a request that shows it.
  bool _answers(dynamic snapshot, bool shows) =>
      !shows || true != snapshot['read'] || null != snapshot['body'];

  bool _cacheable(dynamic res) {
    if (null == res || iserr(res)) {
      return false;
    }
    final status = vs.getprop(res, 'status');
    return status is num && status >= 200 && status < 300;
  }

  bool _json(dynamic res) {
    final type = headerValue(vs.getprop(res, 'headers'), 'content-type');
    return '' == type || isJsonMedia(type);
  }

  // `read` says the result step reads the body: it had text, or the
  // transport parsed it. A body whose json() fails is replayed whole, with
  // its failure, and is not stored.
  Future<Map<String, dynamic>> _snapshot(dynamic res, bool shows) async {
    final body = vs.getprop(res, 'body');
    final headers = <String, dynamic>{};
    final rh = vs.getprop(res, 'headers');
    if (rh is Map) {
      rh.forEach((k, v) => headers[k.toString()] = v);
    }
    final snapshot = <String, dynamic>{
      'status': vs.getprop(res, 'status'),
      'statusText': vs.getprop(res, 'statusText'),
      'headers': headers,
      'read': null != body || true == vs.getprop(res, 'parsed'),
      'body': shows ? body : null,
    };
    final jsonFn = vs.getprop(res, 'json');
    if (jsonFn is Function) {
      try {
        snapshot['data'] = await Future.value(jsonFn());
      } catch (err) {
        snapshot['failed'] = err;
        snapshot['body'] = body;
      }
    }
    return snapshot;
  }

  dynamic _replay(Map<String, dynamic> snapshot, bool shows) {
    final data = snapshot['data'];
    final failed = snapshot['failed'];
    return <String, dynamic>{
      'status': snapshot['status'],
      'statusText': snapshot['statusText'],
      'headers': Map<String, dynamic>.from(snapshot['headers']),
      'body': shows || null != failed ? snapshot['body'] : null,
      'json': null == failed ? () => data : () => throw failed,
      'unreadable': false,
      'parsed': snapshot['read'],
    };
  }

  void _evict() {
    final max = null == options['max'] ? 256 : (options['max'] as num).toInt();
    while (_store.length >= max) {
      if (_store.isEmpty) {
        break;
      }
      _store.remove(_store.keys.first);
    }
  }

  num _now() {
    final now = options['now'];
    if (now is Function) {
      return now();
    }
    return DateTime.now().millisecondsSinceEpoch;
  }

  void _track(String kind) {
    final track = _client.track;
    if (null == track['cache']) {
      track['cache'] = <String, dynamic>{'hit': 0, 'miss': 0, 'bypass': 0};
    }
    track['cache'][kind]++;
  }
}

const SAFE_METHODS = ['GET', 'HEAD'];

const UNSTORED = ['no-store', 'private', 'no-cache'];

// The configured ttl, capped by the response's Cache-Control; zero when the
// response may not be stored.
num cacheLifetime(dynamic headers, num ttl) {
  var control = '';
  if (headers is Map) {
    headers.forEach((k, v) {
      if ('cache-control' == k.toString().toLowerCase()) {
        control = v.toString();
      }
    });
  }
  var life = ttl;
  for (final part in control.toLowerCase().split(',')) {
    final directive = part.trim();
    if (UNSTORED.contains(directive)) {
      return 0;
    }
    final age = RegExp(r'^max-age\s*=\s*"?(\d+)"?$').firstMatch(directive);
    if (null != age) {
      final ms = double.parse(age.group(1)!) * 1000;
      if (ms < life) {
        life = ms;
      }
    }
  }
  return life;
}

String urlScope(String url) {
  var scope = url.split(RegExp(r'[?#]'))[0];
  while (scope.endsWith('/')) {
    scope = scope.substring(0, scope.length - 1);
  }
  return scope;
}

String urlParent(String scope) {
  final scheme = scope.indexOf('://');
  final root = scheme < 0 ? 0 : scope.indexOf('/', scheme + 3);
  if (root < 0) {
    return scope;
  }
  final cut = scope.lastIndexOf('/');
  return scope.substring(0, cut < root ? root : cut);
}

bool scopeUnder(String scope, String prefix) {
  return scope == prefix || scope.startsWith(prefix + '/');
}

int _rotl(int x, int b) => (x << b) | (x >>> (64 - b));

int _le64(List<int> bytes, int at) {
  var out = 0;
  for (var i = 7; i >= 0; i--) {
    out = (out << 8) | (bytes[at + i] & 0xff);
  }
  return out;
}

// SipHash-2-4 of `data` under a 16-byte key, as the SipHash paper defines it.
int siphash24(List<int> key, List<int> data) {
  final k0 = _le64(key, 0);
  final k1 = _le64(key, 8);
  var v0 = 0x736f6d6570736575 ^ k0;
  var v1 = 0x646f72616e646f6d ^ k1;
  var v2 = 0x6c7967656e657261 ^ k0;
  var v3 = 0x7465646279746573 ^ k1;

  void round() {
    v0 += v1;
    v1 = _rotl(v1, 13);
    v1 ^= v0;
    v0 = _rotl(v0, 32);
    v2 += v3;
    v3 = _rotl(v3, 16);
    v3 ^= v2;
    v0 += v3;
    v3 = _rotl(v3, 21);
    v3 ^= v0;
    v2 += v1;
    v1 = _rotl(v1, 17);
    v1 ^= v2;
    v2 = _rotl(v2, 32);
  }

  final len = data.length;
  final full = len - (len % 8);
  for (var i = 0; i < full; i += 8) {
    final m = _le64(data, i);
    v3 ^= m;
    round();
    round();
    v0 ^= m;
  }

  var b = (len & 0xff) << 56;
  for (var i = 0; i < len % 8; i++) {
    b |= (data[full + i] & 0xff) << (8 * i);
  }
  v3 ^= b;
  round();
  round();
  v0 ^= b;

  v2 ^= 0xff;
  for (var i = 0; i < 4; i++) {
    round();
  }
  return v0 ^ v1 ^ v2 ^ v3;
}

String hex64(int x) =>
    ((x >>> 32) & 0xffffffff).toRadixString(16).padLeft(8, '0') +
    (x & 0xffffffff).toRadixString(16).padLeft(8, '0');
