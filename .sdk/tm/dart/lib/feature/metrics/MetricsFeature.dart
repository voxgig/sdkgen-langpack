// ignore_for_file: non_constant_identifier_names

import '../base/BaseFeature.dart';
import '../../utility/OpKeyUtility.dart' show opFileKey;

const START_KEY = 'metrics_start';

// Statistics capture. Records per-operation counters and latency for every
// call: totals plus a breakdown keyed by the operation's key. Timing starts at
// endpoint resolution (PrePoint) and stops when the call returns (PreDone)
// or throws (PreUnexpected). Aggregates live on the client track
// (`metrics`), and a `sink` receives a cleaned copy after each operation.
// The clock is injectable (`now`) for deterministic tests. The start time is
// kept on the call's own context.
class MetricsFeature extends BaseFeature {
  dynamic _client;

  MetricsFeature() {
    version = '0.0.1';
    name = 'metrics';
    active = true;
  }

  @override
  dynamic init(dynamic ctx, dynamic opts) {
    _client = ctx.client;
    options = opts is Map ? Map<String, dynamic>.from(opts) : {};
    active = true == options['active'];

    final track = _client.track;
    if (null == track['metrics']) {
      track['metrics'] = <String, dynamic>{
        'total': <String, dynamic>{'count': 0, 'ok': 0, 'err': 0, 'totalMs': 0, 'maxMs': 0},
        'ops': <String, dynamic>{},
      };
    }
    return null;
  }

  @override
  dynamic PrePoint(dynamic ctx) {
    ctx.out[START_KEY] = _now();
    return null;
  }

  @override
  dynamic PreDone(dynamic ctx) {
    // Classify by the actual result: a 4xx/5xx that flows through still
    // reaches PreDone before the pipeline throws.
    _record(
        ctx,
        null != ctx.result &&
            false != ctx.result.ok &&
            null == ctx.result.err);
    return null;
  }

  @override
  dynamic PreUnexpected(dynamic ctx) {
    _record(ctx, false);
    return null;
  }

  void _record(dynamic ctx, bool ok) {
    // Record once per operation. When a non-2xx result reaches PreDone the
    // pipeline then throws, firing PreUnexpected too; the missing start
    // marker makes the second call a no-op.
    if (!ctx.out.containsKey(START_KEY)) {
      return;
    }
    final start = ctx.out.remove(START_KEY);
    var dur = null == start ? 0 : _now() - start;
    dur = dur < 0 ? 0 : dur;

    final m = _client.track['metrics'];
    final key = opFileKey(ctx);

    var op = m['ops'][key];
    if (null == op) {
      op = m['ops'][key] = <String, dynamic>{'count': 0, 'ok': 0, 'err': 0, 'totalMs': 0, 'maxMs': 0};
    }

    _bump(m['total'], ok, dur);
    _bump(op, ok, dur);

    final sink = options['sink'];
    if (sink is Function) {
      callQuietly(sink, _counters(ctx, m));
    }
  }

  // An operation name is a name, not a field: each bucket is cleaned on its
  // own, so a sensitive word in the name cannot mask the counters under it.
  Map<String, dynamic> _counters(dynamic ctx, dynamic m) {
    final clean = ctx.utility.clean;
    final ops = <String, dynamic>{};
    (m['ops'] as Map).forEach((name, bucket) {
      ops['$name'] = clean(ctx, bucket);
    });
    return <String, dynamic>{'total': clean(ctx, m['total']), 'ops': ops};
  }

  void _bump(dynamic bucket, bool ok, num dur) {
    bucket['count']++;
    bucket[ok ? 'ok' : 'err']++;
    bucket['totalMs'] += dur;
    if (dur > bucket['maxMs']) {
      bucket['maxMs'] = dur;
    }
  }

  num _now() {
    final now = options['now'];
    if (now is Function) {
      return now();
    }
    return DateTime.now().millisecondsSinceEpoch;
  }
}
