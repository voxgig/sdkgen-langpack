// ignore_for_file: non_constant_identifier_names

import 'dart:async';
import 'dart:math';

import '../../utility/voxgig_struct.dart' as vs;

import '../base/BaseFeature.dart';

const S_NOT_FOUND = 'Not found';

// The key a list's response transform
// ["`$EACH`", "body", {"`$MERGE`": "`.<key>`"}] reads each item's record
// under; null for any other transform.
String? itemEnvelopeKey(dynamic spec) {
  if (spec is! List || 3 != spec.length || r'`$EACH`' != spec[0] || 'body' != spec[1]) {
    return null;
  }
  final merge = vs.getprop(spec[2], r'`$MERGE`');
  if (merge is! String) {
    return null;
  }
  return RegExp(r'^`\.([^.`$]+)`$').firstMatch(merge)?.group(1);
}

// The answer the response transform `spec` reads `data` back out of.
dynamic mockEnvelope(dynamic spec, dynamic data) {
  final itemkey = itemEnvelopeKey(spec);
  if (null != itemkey && data is List) {
    return data.map((item) => <String, dynamic>{itemkey: item}).toList();
  }
  if (spec is! String) {
    return data;
  }
  final m = RegExp(r'^`body\.(.+)`$').firstMatch(spec);
  if (null == m) {
    return data;
  }
  dynamic out = data;
  for (final seg in m.group(1)!.split('.').reversed) {
    out = <String, dynamic>{seg: out};
  }
  return out;
}

// The entity's declared identity field (`entity.id.field`), where it names
// one other than the `id` every record already carries.
String? declaredIdField(dynamic config, String entname) {
  final field = vs.getpath(config, ['entity', entname, 'id', 'field']);
  return field is String && '' != field && 'id' != field ? field : null;
}

String ownIdField(dynamic config, String entname) =>
    declaredIdField(config, entname) ?? routeIdField(config, entname);

// Whether a route takes this parameter beside `{id}`. The key then stands for
// `id` alone, and the seed says what the parameter holds.
bool _besideId(dynamic config, String entname, String field) =>
    field != declaredIdField(config, entname) &&
    ['load', 'remove', 'update', 'patch'].any((opname) {
      final points = vs.getpath(config, ['entity', entname, 'op', opname, 'points']);
      return points is List &&
          points.map((pt) => vs.getprop(pt, 'parts')).any((parts) =>
              parts is List && parts.contains('{id}') && parts.contains('{$field}'));
    });

// The keys besides `id` a record is found by: declared field, then route param.
List<String> ownIdFields(dynamic config, String entname) {
  final out = <String>[];
  for (final field in [ownIdField(config, entname), routeIdField(config, entname)]) {
    if ('id' != field && !out.contains(field)) {
      out.add(field);
    }
  }
  return out;
}

bool _terminalParam(List parts) =>
    parts.isNotEmpty && '${parts[parts.length - 1]}'.startsWith('{');

String routeIdField(dynamic config, String entname) {
  var fallback = '';

  for (final opname in ['load', 'remove', 'update', 'patch']) {
    final listed = vs.getpath(config, ['entity', entname, 'op', opname, 'points']);
    final points = listed is List ? listed : const [];
    final canonical = points
        .where((pt) => null == vs.getprop(vs.getprop(pt, 'select'), r'$action'))
        .toList();
    final use = canonical.isNotEmpty ? canonical : points;
    dynamic best = use.isEmpty ? null : use[0];
    for (final pt in use) {
      final ptparts = vs.getprop(pt, 'parts');
      final bestparts = vs.getprop(best, 'parts');
      if (ptparts is! List || bestparts is! List) {
        continue;
      }
      final ptterm = _terminalParam(ptparts);
      if (ptterm != _terminalParam(bestparts)
          ? ptterm
          : ptparts.length < bestparts.length) {
        best = pt;
      }
    }
    final bestparts = vs.getprop(best, 'parts');
    final parts = bestparts is List ? bestparts : const [];
    final last = parts.isNotEmpty ? '${parts[parts.length - 1]}' : '';
    if (last.startsWith('{')) {
      return last.substring(1, last.length - 1);
    }

    // A route with no path parameter of its own may still be keyed by its one
    // required query parameter. The config omits `reqd` where it is false.
    final query = vs.getpath(best, ['args', 'query']);
    final reqd = (query is List ? query : const [])
        .where((q) => true == vs.getprop(q, 'reqd'))
        .toList();
    if (1 == reqd.length) {
      return '${vs.getprop(reqd[0], 'name')}';
    }

    // The last path parameter of a literal-terminal route is a last resort.
    if ('' == fallback) {
      for (var i = parts.length - 1; 0 <= i; i--) {
        final part = '${parts[i]}';
        if (part.startsWith('{')) {
          fallback = part.substring(1, part.length - 1);
          break;
        }
      }
    }
  }

  return '' != fallback ? fallback : 'id';
}

class TestFeature extends BaseFeature {
  dynamic _client;
  int _netcalls = 0;

  TestFeature() {
    version = '0.0.1';
    name = 'test';
    active = true;
  }

  @override
  dynamic init(dynamic ctx, dynamic opts) {
    _client = ctx.client;
    options = opts is Map ? Map<String, dynamic>.from(opts) : {};

    final entity = options['entity'];

    _client.mode = 'test';

    // Ensure entity ids are correct.
    vs.walk(entity, before: (k, v, parent, path) {
      if (2 == vs.size(path)) {
        vs.setprop(v, 'id', k);
        for (final field in ownIdFields(ctx.config, '${path[0]}')) {
          if (null == vs.getprop(v, field) || !_besideId(ctx.config, '${path[0]}', field)) {
            vs.setprop(v, field, k);
          }
        }
      }
      return v;
    });

    final self = this;

    // THE MOCK HAS TO AGREE WITH THE MODEL. A point carrying
    // `transform.res: `body.item`` describes an API that answers
    // {"item": {...}}, and the response transform unwraps that key on the way
    // back. Returning the bare payload means the transform unwraps a property
    // that is not there and the caller gets nothing. Mirrors the go/ts/lua/php
    // mocks.
    dynamic envelope(dynamic fctx, dynamic data) {
      if (null == data || null == fctx || null == fctx.point) {
        return data;
      }
      // dart wraps the point in a Point OBJECT (Context._aspoint), so its
      // fields are typed properties, not map keys — vs.getprop on it returns
      // null and the envelope silently never applies.
      final tm = fctx.point.transform;
      return mockEnvelope(vs.getprop(tm, 'res'), data);
    }

    dynamic respond(dynamic fctx, int status, [dynamic data, dynamic res]) {
      final payload = envelope(fctx, data);
      final out = vs.merge([
        <String, dynamic>{
          'status': status,
          'statusText': 'OK',
          'json': () => payload,
          'body': 'not-used',
        },
        vs.getdef(res, {}),
      ]);

      final headers = vs.getprop(out, 'headers', {});
      out['headers'] = headers;

      return out;
    }

    dynamic testFetcher(dynamic fctx, dynamic _fullurl, dynamic _fetchdef) {
      final param = fctx.utility.param;

      final op = fctx.op;
      final entmap = vs.getprop(entity, op.entity, {});

      if ('load' == op.name) {
        final args = self.buildArgs(fctx, op, fctx.reqmatch);
        final found = vs.select(entmap, args);
        final ent = vs.getelem(found, 0);
        if (null == ent) {
          return respond(fctx, 404, null, {'statusText': S_NOT_FOUND});
        } else {
          vs.delprop(ent, r'$KEY');
          final out = vs.clone(ent);
          return respond(fctx, 200, out);
        }
      } else if ('list' == op.name) {
        final args = self.buildArgs(fctx, op, fctx.reqmatch);
        final found = vs.select(entmap, args);
        if (null == found) {
          return respond(fctx, 404, null, {'statusText': S_NOT_FOUND});
        } else {
          for (final ent in found) {
            vs.delprop(ent, r'$KEY');
          }
          final out = vs.clone(found);
          return respond(fctx, 200, out);
        }
      } else if ('update' == op.name || 'patch' == op.name) {
        final args = self.buildArgs(fctx, op, fctx.reqdata);
        final found = vs.select(entmap, args);
        final ent = vs.getelem(found, 0);
        if (null == ent) {
          return respond(fctx, 404, null, {'statusText': S_NOT_FOUND});
        } else {
          // Dart's single null stands in for the donor's undefined: merge
          // must not overwrite stored values with absent ones.
          final upddata = <String, dynamic>{};
          if (fctx.reqdata is Map) {
            (fctx.reqdata as Map).forEach((k, v) {
              if (null != v) {
                upddata[k.toString()] = v;
              }
            });
          }
          vs.merge([ent, upddata]);
          vs.delprop(ent, r'$KEY');
          final out = vs.clone(ent);
          return respond(fctx, 200, out);
        }
      } else if ('remove' == op.name) {
        final args = self.buildArgs(fctx, op, fctx.reqmatch);
        final found = vs.select(entmap, args);
        final ent = vs.getelem(found, 0);
        // Remove only the first matched entity. If nothing matches,
        // succeed as a no-op rather than erroring.
        if (null != ent) {
          vs.delprop(entmap, vs.getprop(ent, 'id'));
        }
        return respond(fctx, 200);
      } else if ('create' == op.name) {
        self.buildArgs(fctx, op, fctx.reqdata);
        dynamic id = param(fctx, 'id');
        if (null == id) {
          final rng = Random();
          final h = () => rng.nextInt(0x10000).toRadixString(16);
          id = (h() + h() + h() + h()).padRight(16, '0');
        }

        final ent = vs.clone(fctx.reqdata);
        vs.setprop(ent, 'id', id);

        // A record created during the run is found by the same keys as seed
        // data.
        for (final field in ownIdFields(fctx.config, '${op.entity}')) {
          if (null == vs.getprop(ent, field)) {
            vs.setprop(ent, field, id);
          }
        }
        vs.setprop(entmap, id, ent);
        vs.delprop(ent, r'$KEY');
        final out = vs.clone(ent);
        return respond(fctx, 200, out);
      }

      return null;
    }

    // Optional network behaviour simulation over the mock transport. Enable
    // per test via `SDK.test({ net: { latency, failTimes, ... } })`. When
    // `net` is absent the mock behaves exactly as before (no wrapping), so
    // existing generated tests are unaffected.
    final net = options['net'];
    ctx.utility.fetcher =
        (null == net) ? testFetcher : makeNetsim(net, testFetcher);
    return null;
  }

  // Wrap a transport with simulated network conditions: latency (fixed or
  // {min,max}), a budget of first-N failures (`failTimes` -> `failStatus`),
  // first-N connection errors (`errorTimes`), or a hard `offline` outage.
  // Counter-driven, so simulations are deterministic across a test.
  dynamic makeNetsim(dynamic net, dynamic inner) {
    final self = this;
    self._netcalls = 0;

    int pickLatency() {
      final l = net['latency'];
      if (null == l) {
        return 0;
      }
      if (l is num) {
        return l < 0 ? 0 : l.toInt();
      }
      final min = (l['min'] is num) ? (l['min'] as num).toInt() : 0;
      final max = null == l['max'] ? min : (l['max'] as num).toInt();
      return max <= min ? min : min + ((max - min) >> 1);
    }

    Future<void> sleep(int ms) {
      if (0 >= ms) {
        return Future.value();
      }
      final sleeper = net['sleep'];
      if (sleeper is Function) {
        return Future.value(sleeper(ms)).then((_x) {});
      }
      return Future.delayed(Duration(milliseconds: ms));
    }

    return (dynamic fctx, dynamic url, dynamic fetchdef) async {
      self._netcalls++;
      final call = self._netcalls;

      if (true == net['offline']) {
        await sleep(pickLatency());
        return fctx.error('netsim_offline',
            'Simulated network offline (URL was: "' + url.toString() + '")');
      }
      final errorTimes = net['errorTimes'] is num ? net['errorTimes'] : 0;
      if (call <= errorTimes) {
        await sleep(pickLatency());
        return fctx.error('netsim_conn',
            'Simulated connection error (call ' + call.toString() + ')');
      }
      final failTimes = net['failTimes'] is num ? net['failTimes'] : 0;
      if (call <= failTimes) {
        await sleep(pickLatency());
        final status = null == net['failStatus'] ? 503 : net['failStatus'];
        return <String, dynamic>{
          'status': status,
          'statusText': 'Simulated Failure',
          'body': 'not-used',
          'json': () => null,
          'headers': {},
        };
      }
      await sleep(pickLatency());
      return inner(fctx, url, fetchdef);
    };
  }

  dynamic buildArgs(dynamic ctx, dynamic op, dynamic args) {
    final param = ctx.utility.param;

    final opname = op.name;

    // Pick the entity's own endpoint from config, not a cross-reference from
    // another resource that also returns it — the same rule makePoint falls
    // back to, so the seed-data query is built from the endpoint the request
    // will actually be sent to: a terminal `{id}` marks a record route, and
    // failing that the shallower path wins.
    final points = vs.getpath(
        ctx.config, ['entity', _entname(ctx.entity), 'op', opname, 'points']);
    var point = vs.getelem(points, 0);
    if (points is List) {
      int pointPartsLen(dynamic p) {
        final parts = vs.getprop(p, 'parts');
        return parts is List ? parts.length : 0;
      }

      bool pointTerminalParam(dynamic p) {
        final parts = vs.getprop(p, 'parts');
        if (parts is! List || parts.isEmpty) {
          return false;
        }
        final last = parts[parts.length - 1];
        return last is String && last.startsWith('{');
      }

      for (final cand in points) {
        if (pointTerminalParam(cand) != pointTerminalParam(point)) {
          if (pointTerminalParam(cand)) {
            point = cand;
          }
        } else if (pointPartsLen(cand) < pointPartsLen(point)) {
          point = cand;
        }
      }
    }

    // Path AND query: a path-only read misses a query-addressed record.
    // select marks what it walks, and the point is the shared config's.
    final reqd = <dynamic>[];
    for (final kind in ['params', 'query']) {
      final names = vs.transform(
        vs.select(vs.clone(vs.getpath(point, ['args', kind])), {'reqd': true}),
        ['`\$EACH`', '', '`\$KEY.name`'],
      );
      if (names is List) {
        reqd.addAll(names);
      }
    }

    final qand = <dynamic>[];
    final q = {'`\$AND`': qand};

    final entname = _entname(ctx.entity);
    final idfrom = vs.getpath(ctx.config, ['entity', entname, 'id', 'from']);

    dynamic nest(String path, dynamic value) {
      dynamic out = value;
      for (final key in path.split('.').reversed) {
        out = <String, dynamic>{key: out};
      }
      return out;
    }

    final names = <dynamic>[...vs.keysof(args)];

    // With no id in the call, the entity's held id (or composite parts)
    // stands in.
    if (null == vs.getprop(args, 'id')) {
      final parts = vs.getpath(ctx.config, ['entity', entname, 'id', 'parts']) ??
          ('list' == opname ? [] : ['id']);
      for (final part in (parts is List ? parts : [])) {
        final pname = part.toString();
        if (!names.contains(pname) &&
            (null != vs.getprop(ctx.match, pname) ||
                null != vs.getprop(ctx.data, pname))) {
          names.add(pname);
        }
      }
    }

    for (final k in names) {
      if ('id' == k || reqd.contains(k)) {
        final v = param(ctx, k);
        // Dart's single null stands in for the donor's undefined: an
        // absent match value constrains nothing.
        if (null == v) {
          continue;
        }
        // NOTE: mirrors the donor: op.alias is not present on Operation,
        // so no alias alternates are generated here.
        final kf = vs.getprop(idfrom, k);
        final qor = <dynamic>[];
        // A record's id is its map key, so a number is also tried as its text.
        for (final form in v is num ? [v, vs.numToString(v)] : [v]) {
          qor.add({k: form});
          // An ALTERNATIVE, never a replacement: a seed may keep the part flat
          // or where `id.from` locates it.
          if (kf is String && k != kf) {
            qor.add(nest(kf, form));
          }
        }

        qand.add({'`\$OR`': qor});
      }
    }

    if (null != ctx.ctrl['explain']) {
      ctx.ctrl['explain']['test'] = {'query': q};
    }

    return q;
  }

  String _entname(dynamic ent) {
    if (null == ent) {
      return '';
    }
    if (ent is Map) {
      return (vs.getprop(ent, 'name', '') ?? '').toString();
    }
    try {
      return (ent.name ?? '').toString();
    } catch (_e) {
      return '';
    }
  }
}
