// ignore_for_file: non_constant_identifier_names

import 'dart:math';

import '../base/BaseFeature.dart';

const SPAN_KEY = 'telemetry_span';

// Distributed-tracing telemetry. Opens a span per operation (PrePoint),
// propagates trace context to the server as W3C `traceparent` plus
// `X-Trace-Id` / `X-Span-Id` headers (PreRequest), and closes the span on
// completion (PreDone) or failure (PreUnexpected). Finished spans are kept
// on the client track (`telemetry.spans`); an `exporter` callback, when
// provided, is invoked with each finished span. Trace/span id generation
// and the clock are injectable for deterministic tests. The open span is
// kept on the call's own context.
class TelemetryFeature extends BaseFeature {
  dynamic _client;

  TelemetryFeature() {
    version = '0.0.1';
    name = 'telemetry';
    active = true;
  }

  @override
  dynamic init(dynamic ctx, dynamic opts) {
    _client = ctx.client;
    options = opts is Map ? Map<String, dynamic>.from(opts) : {};
    active = true == options['active'];

    final track = _client.track;
    if (null == track['telemetry']) {
      track['telemetry'] = <String, dynamic>{'spans': <dynamic>[], 'active': 0};
    }
    return null;
  }

  @override
  dynamic PrePoint(dynamic ctx) {
    final span = <String, dynamic>{
      'traceId': _id('trace'),
      'spanId': _id('span'),
      'name': (null == ctx.op ? '_' : (ctx.op.entity ?? '_')).toString() +
          '.' +
          (null == ctx.op ? '_' : (ctx.op.name ?? '_')).toString(),
      'start': _now(),
      'end': null,
      'durationMs': null,
      'ok': null,
    };
    ctx.out[SPAN_KEY] = span;
    _client.track['telemetry']['active']++;
    return null;
  }

  @override
  dynamic PreRequest(dynamic ctx) {
    final span = ctx.out[SPAN_KEY];
    final spec = ctx.spec;
    if (null == span || null == spec) {
      return null;
    }
    spec.headers ??= {};
    final h = options['headers'] ?? {};
    final names = [
      (h['trace'] ?? 'X-Trace-Id').toString(),
      (h['span'] ?? 'X-Span-Id').toString(),
      (h['parent'] ?? 'traceparent').toString(),
    ];
    spec.headers[names[0]] = span['traceId'];
    spec.headers[names[1]] = span['spanId'];
    spec.headers[names[2]] = '00-' +
        span['traceId'].toString() +
        '-' +
        span['spanId'].toString() +
        '-01';
    ctx.out['percall'] = [...?ctx.out['percall'], ...names];
    return null;
  }

  @override
  dynamic PreDone(dynamic ctx) {
    _close(
        ctx,
        null != ctx.result &&
            false != ctx.result.ok &&
            null == ctx.result.err);
    return null;
  }

  @override
  dynamic PreUnexpected(dynamic ctx) {
    _close(ctx, false);
    return null;
  }

  void _close(dynamic ctx, bool ok) {
    // Close once per operation; a PreDone followed by a pipeline throw
    // (non-2xx) fires PreUnexpected too, which then finds no open span.
    final span = ctx.out.remove(SPAN_KEY);
    if (null == span) {
      return;
    }
    span['end'] = _now();
    final dur = span['end'] - span['start'];
    span['durationMs'] = dur < 0 ? 0 : dur;
    span['ok'] = ok;

    final out = ctx.utility.clean(ctx, span);

    final telemetry = _client.track['telemetry'];
    telemetry['active']--;
    keepLast(telemetry['spans'], out, options['max'] ?? 1000);

    callQuietly(options['exporter'], out);
  }

  String _id(String kind) {
    final idgen = options['idgen'];
    if (idgen is Function) {
      return idgen(kind).toString();
    }
    return randomHex('trace' == kind ? 32 : 16);
  }

  num _now() {
    final now = options['now'];
    if (now is Function) {
      return now();
    }
    return DateTime.now().millisecondsSinceEpoch;
  }
}

// W3C trace context: lowercase hex from the platform's secure source, never
// all zeros.
String randomHex(int digits) {
  final random = Random.secure();
  for (;;) {
    final out = StringBuffer();
    for (var i = 0; i < digits; i++) {
      out.write(random.nextInt(16).toRadixString(16));
    }
    final id = out.toString();
    if (id.contains(RegExp('[^0]'))) {
      return id;
    }
  }
}
