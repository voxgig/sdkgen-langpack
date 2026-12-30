import 'dart:typed_data' show TypedData;

import 'PlainUtility.dart' show copied;
import 'ResultBodyUtility.dart' show eventRecord;
import 'voxgig_struct.dart' as vs;

final _formPath = RegExp(r'^`([^`$.]+(?:\.[^`$.]+)*)`$');

// The path of a transform that is one plain path: it reads a value and shapes
// none, so its reader takes the value as it stands.
String? formPath(dynamic form) =>
    form is String ? _formPath.firstMatch(form)?.group(1) : null;

final _mapType = <String, dynamic>{}.runtimeType;
final _listType = <dynamic>[].runtimeType;

// Whether a hook may write any value into a record. A map or a list of a fixed
// type, as a supplied transport may give, takes none but its own.
bool _isOpen(dynamic val) => val is Map
    ? _mapType == val.runtimeType && val.values.every(_isOpen)
    : val is! List ||
        val is TypedData ||
        _listType == val.runtimeType && val.every(_isOpen);

dynamic _opened(dynamic val) => _isOpen(val) ? val : copied(val);

/* Convert data from response into a structure suitable for use as entity
 * data.
 *
 * The operation (op) property `resform` is used to perform the data
 * extraction.
 */
dynamic transformResponse(dynamic ctx) {
  final spec = ctx.spec;
  final result = ctx.result;
  final utility = ctx.utility;
  final point = ctx.point;

  if (null != spec) {
    spec.step = 'resform';
  }

  if (null == result || true != result.ok) {
    return null;
  }

  try {
    final resform = vs.getprop(point.transform, 'res');

    // The transform store is the result viewed as a node.
    final store = {
      'ok': result.ok,
      'status': result.status,
      'statusText': result.statusText,
      'headers': result.headers,
      'body': result.body,
      'resdata': result.resdata,
      'resmatch': result.resmatch,
    };

    final path = formPath(resform);
    final resdata = eventRecord(ctx)
        ? result.body
        : vs.isfunc(resform)
            ? resform(ctx)
            : null == path
                ? vs.transform(store, resform)
                : _opened(vs.getpath(store, path));
    result.resdata = resdata;
    return resdata;
  } catch (err) {
    return utility.makeError(ctx, err);
  }
}
