// ignore_for_file: non_constant_identifier_names

import 'dart:async';
import 'dart:math';

import '../../utility/ErrUtility.dart';
import '../../utility/FetcherUtility.dart' show FetchSignal;
import '../../utility/voxgig_struct.dart' as vs;

import '../base/BaseFeature.dart';

// The SDK's own refusals: another attempt would be refused the same way.
const REFUSED = [
  'binary_redirect_refused', 'binary_source_refused', 'binary_source_spent',
  'fetch_getonly_block', 'fetch_invalid', 'fetch_mode_block',
  'fetch_no_client', 'fetch_no_transport', 'fetch_test_block', 'fetch_tls',
  'hmac_body', 'hmac_credential', 'hmac_digest', 'hmac_secret',
  'request_aborted', 'request_body_encode'
];

// Automatic retry of transient failures with exponential backoff and
// jitter. Wraps the active transport so a single operation call may make
// several HTTP attempts. A failure is retryable when the transport throws
// or returns an error, or responds with a status in `statuses`; an empty
// list retries no status. A `Retry-After` header overrides the computed
// backoff.
class RetryFeature extends BaseFeature {
  dynamic _client;

  RetryFeature() {
    version = '0.0.1';
    name = 'retry';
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

    final self = this;
    final utility = ctx.utility;
    final inner = utility.fetcher;

    utility.fetcher = (dynamic ctx2, dynamic url, dynamic fetchdef) async {
      return self._withRetry(ctx2, url, fetchdef, inner);
    };
    return null;
  }

  Future<dynamic> _withRetry(
      dynamic ctx, dynamic url, dynamic fetchdef, dynamic inner) async {
    final opts = options;
    final max = null == opts['retries'] ? 2 : (opts['retries'] as num).toInt();
    final minDelay =
        null == opts['minDelay'] ? 50 : (opts['minDelay'] as num).toInt();
    final maxDelay =
        null == opts['maxDelay'] ? 2000 : (opts['maxDelay'] as num).toInt();
    final factor = null == opts['factor'] ? 2 : opts['factor'];

    final signal = vs.getprop(fetchdef, 'signal');
    var attempt = 0;

    for (;;) {
      dynamic res;
      var threw = false;
      try {
        res = await Future.value(inner(ctx, url, fetchdef));
      } catch (err) {
        threw = true;
        res = err;
      }

      // An abort is never retried.
      if (signal is FetchSignal && signal.aborted) {
        if (threw) {
          throw res;
        }
        return res;
      }

      final retryable = _retryable(res);
      if (!retryable || attempt >= max) {
        // Rethrow a thrown error to preserve pipeline semantics, otherwise
        // return the last response/error.
        if (threw) {
          throw res;
        }
        return res;
      }

      final wait = _backoff(res, attempt, minDelay, maxDelay, factor);
      _track(ctx, attempt + 1, res, wait);
      await pause(wait, opts['sleep'], fetchdef);
      attempt++;
    }
  }

  bool _retryable(dynamic res) {
    if (null == res) {
      return true;
    }
    if (iserr(res)) {
      return !REFUSED.contains(errcode(res));
    }
    final status = vs.getprop(res, 'status');
    if (status is! num) {
      return false;
    }
    final statuses =
        options['statuses'] ?? [408, 425, 429, 500, 502, 503, 504];
    return (statuses as List).contains(status);
  }

  int _backoff(
      dynamic res, int attempt, int minDelay, int maxDelay, dynamic factor) {
    final ra = _retryAfter(res);
    if (null != ra) {
      return ra < maxDelay ? ra.toInt() : maxDelay;
    }
    final base = minDelay * pow(factor is num ? factor : 2, attempt);
    final jitter = false == options['jitter']
        ? 0
        : Random().nextInt(minDelay < 1 ? 1 : minDelay);
    return min(maxDelay, base.toInt() + jitter);
  }

  num? _retryAfter(dynamic res) {
    if (null == res) {
      return null;
    }
    final headers = vs.getprop(res, 'headers');
    if (headers is! Map) {
      return null;
    }
    final v = headers['retry-after'] ?? headers['Retry-After'];
    if (null == v) {
      return null;
    }
    return retryAfterMs(v.toString(), DateTime.now().millisecondsSinceEpoch);
  }

  void _track(dynamic ctx, int attempt, dynamic res, int wait) {
    final track = _client.track;
    if (null == track['retry']) {
      track['retry'] = <String, dynamic>{'attempts': 0, 'retries': <dynamic>[]};
    }
    track['retry']['attempts']++;
    keepLast(
        track['retry']['retries'],
        {
          'attempt': attempt,
          'status': vs.getprop(res, 'status'),
          'error': iserr(res) ? ctx.utility.clean(ctx, errmsg(res)) : null,
          'wait': wait,
        },
        options['max'] ?? 1000);
  }
}

const _MONTHS = [
  'Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun',
  'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'
];

final _IMF_FIXDATE = RegExp(r'^(?:Mon|Tue|Wed|Thu|Fri|Sat|Sun), (\d{2}) '
    r'([A-Z][a-z]{2}) (\d{4}) (\d{2}):(\d{2}):(\d{2}) GMT$');

// RFC 9110: a whole number of seconds, or an IMF-fixdate; anything else is
// null, and the computed backoff applies.
num? retryAfterMs(String value, int now) {
  final s = value.replaceAll(RegExp(r'^[ \t]+|[ \t]+$'), '');
  if (RegExp(r'^[0-9]+$').hasMatch(s)) {
    return double.parse(s) * 1000;
  }
  final m = _IMF_FIXDATE.firstMatch(s);
  final month = null == m ? -1 : _MONTHS.indexOf(m.group(2)!);
  if (null == m || month < 0) {
    return null;
  }
  final f = [1, 3, 4, 5, 6].map((g) => int.parse(m.group(g)!)).toList();
  if (f[0] < 1 || 31 < f[0] || 23 < f[2] || 59 < f[3] || 60 < f[4]) {
    return null;
  }
  final at = DateTime.utc(f[1], month + 1, f[0], f[2], f[3], f[4])
      .millisecondsSinceEpoch;
  return at < now ? 0 : at - now;
}
