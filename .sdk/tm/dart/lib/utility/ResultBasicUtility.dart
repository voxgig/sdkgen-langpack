import 'voxgig_struct.dart' as vs;

import 'ErrUtility.dart';

dynamic resultBasic(dynamic ctx) {
  final response = ctx.response;
  final result = ctx.result;

  if (null != result && null != response) {
    result.status = response.status ?? -1;
    result.statusText = response.statusText ?? 'no-status';

    // TODO: use spec!
    if (result.status is num && 400 <= result.status) {
      final msg = 'request: ' +
          result.status.toString() +
          ': ' +
          result.statusText.toString() +
          _credentialHint(ctx, result.status);
      if (null != result.err) {
        final prevmsg = errmsg(result.err);
        result.err = ctx.error('request_status', prevmsg + ': ' + msg);
      } else {
        result.err = ctx.error('request_status', msg);
      }
    } else if (null != response.err) {
      result.err = response.err;
    }
  }

  return result;
}

// A 401 or 403 to a request the auth step marked as sent without a
// credential names the options the set takes that the client has not set,
// and the feature it needed and lacked, or says auth is switched off. No
// mark, no hint.
String _credentialHint(dynamic ctx, dynamic status) {
  final mark = vs.getprop(ctx.out, 'credential');
  if ((401 != status && 403 != status) || mark is! Map || false != mark['sent']) {
    return '';
  }
  final needs = mark['needs'];
  final unset = (mark['unset'] is List ? mark['unset'] as List : const [])
      .map((name) => name.toString())
      .toList();
  if (needs is! List || needs.isEmpty) {
    return '';
  }
  if (true == mark['off']) {
    return ': auth is switched off for this client';
  }
  final last = unset.length - 1;
  final named = 1 < last
      ? unset.sublist(0, last).join(', ') + ' and ' + unset[last]
      : unset.join(' and ');
  final feature = mark['feature'];
  final missing = [
    if (unset.isNotEmpty)
      'the ' +
          named +
          (1 < unset.length ? ' options are' : ' option is') +
          ' not set',
    if (feature is String) 'the ' + feature + ' feature is not active',
  ];
  return missing.isEmpty
      ? ''
      : ': ' + missing.join(1 < unset.length ? ', and ' : ' and ');
}
