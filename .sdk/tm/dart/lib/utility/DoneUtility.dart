import '../Result.dart';

import 'voxgig_struct.dart' as vs;

import 'CleanUtility.dart';

dynamic done(dynamic ctx) {
  final error = ctx.utility.makeError;

  cleanExplain(ctx);

  if (null != ctx.result && true == ctx.result.ok) {
    return ctx.result.resdata;
  }

  return error(ctx);
}

// In place: the caller may hold the record, and a stream copies only its ctrl.
void cleanExplain(dynamic ctx) {
  final explain = ctx.ctrl['explain'];
  if (explain is! Map) {
    return;
  }
  dynamic record = explain;
  final cleaned = clean(ctx, explain);
  if (!identical(cleaned, explain) && cleaned is Map) {
    explain.removeWhere((k, _) => !cleaned.containsKey(k));
    cleaned.forEach((k, v) {
      try {
        explain[k] = v;
      } on TypeError {
        // The record is typed too narrowly for the masked value: it loses the
        // raw one, and the call goes on with the masked copy.
        explain.remove(k);
        ctx.ctrl['explain'] = record = cleaned;
      }
    });
  }
  // With clean off it is the live result, whose data the entity holds.
  final result = record['result'];
  if (result is Result) {
    record['result'] = result.detached();
  } else {
    vs.delprop(result, 'err');
  }
}
