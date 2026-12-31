// ignore_for_file: non_constant_identifier_names

import 'dart:async';
import 'dart:math';

import '../../utility/MediaUtility.dart' show RAW_BODY;
import '../../utility/ParamUtility.dart' show argList, paramValue, pointProp;
import '../../utility/PlainUtility.dart' show sentForm, wireText;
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

dynamic _actionOf(dynamic point) =>
    vs.getprop(pointProp(point, 'select'), r'$action');

// An operation's own endpoints: those no action names, or all where each has one.
List<dynamic> _ownPoints(dynamic points) {
  final all = points is List ? points : const [];
  final plain = all.where((pt) => null == _actionOf(pt)).toList();
  return plain.isNotEmpty ? plain : all;
}

bool _terminalParam(List parts) =>
    parts.isNotEmpty && '${parts[parts.length - 1]}'.startsWith('{');

String routeIdField(dynamic config, String entname) {
  var fallback = '';

  for (final opname in ['load', 'remove', 'update', 'patch']) {
    final use =
        _ownPoints(vs.getpath(config, ['entity', entname, 'op', opname, 'points']));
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

// An id is compared as text: the call or the record may hold it as a number.
List<dynamic> _idForms(dynamic given) {
  final val = sentForm(given);
  final text = vs.stringify(val);
  if (RegExp(r'^[0-9]+$').hasMatch(text)) {
    return [
      <String, dynamic>{r'`$LIKE`': '^' + text + r'$'}
    ];
  }
  return val is num ? [val, text] : [val];
}

// The record the mock keeps: what the call sends less its raw body, which only
// the wire carries, and its `$action`.
Map<String, dynamic> _recordOf(dynamic reqdata) => <String, dynamic>{
      if (reqdata is Map)
        for (final entry in reqdata.entries)
          if (RAW_BODY != entry.key && r'$action' != entry.key)
            '${entry.key}': sentForm(entry.value)
    };

// Merges what a call gives into a stored record. A list takes the stored one's
// place, where struct's merge joins the two item by item.
dynamic _takeOver(dynamic held, dynamic given) {
  void clear(dynamic had, dynamic sent) {
    for (final item in vs.items(sent)) {
      final old = vs.getprop(had, item[0]);
      if (vs.islist(item[1]) && vs.islist(old)) {
        vs.setprop(had, item[0], []);
      } else if (vs.ismap(item[1]) && vs.ismap(old)) {
        clear(old, item[1]);
      }
    }
  }

  clear(held, given);
  return vs.merge([held, given]);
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

    final entity = options['entity'] ?? <String, dynamic>{};

    _client.mode = 'test';

    // Ensure entity ids are correct.
    vs.walk(entity, before: (k, v, parent, path) {
      if (2 == vs.size(path)) {
        vs.setprop(v, 'id', k);
        final entname = '${path[0]}';
        final declared = declaredIdField(ctx.config, entname);
        for (final field in ownIdFields(ctx.config, entname)) {
          // A seed that says what its route's parameter holds keeps it.
          if (declared == field || null == vs.getprop(v, field)) {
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
      // A record created for an entity nothing seeded is kept for the next call.
      if (null == vs.getprop(entity, op.entity)) {
        vs.setprop(entity, op.entity, <String, dynamic>{});
      }
      final entmap = vs.getprop(entity, op.entity);

      if ('load' == op.name) {
        final found = self.matching(fctx, op, entmap, fctx.reqmatch);
        final ent = vs.getelem(found, 0);
        if (null == ent) {
          return respond(fctx, 404, null, {'statusText': S_NOT_FOUND});
        } else {
          vs.delprop(ent, r'$KEY');
          final out = vs.clone(ent);
          return respond(fctx, 200, out);
        }
      } else if ('list' == op.name) {
        final found = self.matching(fctx, op, entmap, fctx.reqmatch);
        for (final ent in found) {
          vs.delprop(ent, r'$KEY');
        }
        return respond(fctx, 200, vs.clone(found));
      } else if ('update' == op.name || 'patch' == op.name) {
        final record = _recordOf(fctx.reqdata);
        final found = self.matching(fctx, op, entmap, record);
        final ent = vs.getelem(found, 0);
        if (null == ent) {
          return respond(fctx, 404, null, {'statusText': S_NOT_FOUND});
        } else {
          _takeOver(ent, record);
          vs.delprop(ent, r'$KEY');
          final out = vs.clone(ent);
          return respond(fctx, 200, out);
        }
      } else if ('remove' == op.name) {
        final found = self.matching(fctx, op, entmap, fctx.reqmatch);
        final ent = vs.getelem(found, 0);
        // Remove only the first matched entity. If nothing matches,
        // succeed as a no-op rather than erroring. An action has an endpoint
        // of its own, which leaves the record.
        if (null != ent && null == _actionOf(fctx.point)) {
          vs.delprop(entmap, vs.getprop(ent, 'id'));
        }
        return respond(fctx, 200);
      } else if ('create' == op.name) {
        final record = _recordOf(fctx.reqdata);
        self.buildArgs(fctx, op, record);
        dynamic id = sentForm(param(fctx, 'id'));
        if (null == id) {
          final rng = Random();
          final h = () => rng.nextInt(0x10000).toRadixString(16);
          id = (h() + h() + h() + h()).padRight(16, '0');
        }

        final held =
            null == _actionOf(fctx.point) ? null : vs.getprop(entmap, id);
        final ent = held is Map ? _takeOver(held, record) : vs.clone(record);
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

    Future<void> sleep(dynamic fetchdef) =>
        pause(pickLatency(), net['sleep'], fetchdef);

    return (dynamic fctx, dynamic url, dynamic fetchdef) async {
      self._netcalls++;
      final call = self._netcalls;

      if (true == net['offline']) {
        await sleep(fetchdef);
        return fctx.error('netsim_offline',
            'Simulated network offline (URL was: "' + url.toString() + '")');
      }
      final errorTimes = net['errorTimes'] is num ? net['errorTimes'] : 0;
      if (call <= errorTimes) {
        await sleep(fetchdef);
        return fctx.error('netsim_conn',
            'Simulated connection error (call ' + call.toString() + ')');
      }
      final failTimes = net['failTimes'] is num ? net['failTimes'] : 0;
      if (call <= failTimes) {
        await sleep(fetchdef);
        final status = null == net['failStatus'] ? 503 : net['failStatus'];
        return <String, dynamic>{
          'status': status,
          'statusText': 'Simulated Failure',
          'body': 'not-used',
          'json': () => null,
          'headers': {},
        };
      }
      await sleep(fetchdef);
      return inner(fctx, url, fetchdef);
    };
  }

  // The stored records a call means. The route it took may ask for more than
  // the one buildArgs reads, or take it from the entity. Most seeds name no
  // parent, so that rules out only a record that holds another value.
  List<dynamic> matching(
      dynamic ctx, dynamic op, dynamic entmap, dynamic args) {
    final point = ctx.point;
    final List<dynamic> found = vs.select(entmap, buildArgs(ctx, op, args));
    if (null == point || null != _actionOf(point)) {
      return found;
    }

    final needs = <dynamic, String>{};
    for (final kind in ['params', 'query']) {
      for (final arg in argList(point, kind)) {
        final name = vs.getprop(arg, 'name');
        final val = 'query' == kind
            ? vs.getprop(args, name)
            : paramValue(ctx, point, name);
        if (true == vs.getprop(arg, 'reqd') && 'id' != name && null != val) {
          needs[name] = wireText(val);
        }
      }
    }

    final idfrom = vs.getpath(ctx.config, ['entity', op.entity, 'id', 'from']);
    return found
        .where((ent) => needs.entries.every((need) {
              final held = [
                vs.getprop(ent, need.key),
                vs.getpath(ent, vs.getprop(idfrom, need.key)),
              ]
                  .where((one) => null != one && !vs.isnode(one))
                  .map(wireText);
              return held.isEmpty || held.contains(need.value);
            }))
        .toList();
  }

  dynamic buildArgs(dynamic ctx, dynamic op, dynamic args) {
    final param = ctx.utility.param;

    final opname = op.name;

    // Pick the entity's own endpoint from config, not a cross-reference from
    // another resource that also returns it, nor one that an action names: a
    // terminal `{id}` marks a record route, and failing that the shallower
    // path wins.
    final points = _ownPoints(vs.getpath(
        ctx.config, ['entity', _entname(ctx.entity), 'op', opname, 'points']));
    var point = vs.getelem(points, 0);
    if (points.isNotEmpty) {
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
        for (final form in _idForms(v)) {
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
