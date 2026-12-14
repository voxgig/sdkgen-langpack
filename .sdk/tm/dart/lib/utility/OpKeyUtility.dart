import 'voxgig_struct.dart' as vs;

// The custom action a call names: `$action` in its own request argument,
// never in a response.
String? opAction(dynamic ctx) {
  final op = ctx.op;
  final req = null != op && 'data' == op.input ? ctx.reqdata : ctx.reqmatch;
  final action = vs.getprop(req, r'$action');
  return action is String && '' != action ? action : null;
}

// The keys an operation is looked up and filed by, most specific first:
// `<entity>.<op>:<action>`, `<entity>.<op>`, `<op>`, `*`.
List<String> opKeys(dynamic ctx) {
  final op = ctx.op;
  final name = _given(null == op ? null : op.name) ?? '_';
  final entity = _given(null == op ? null : op.entity) ??
      _given(_entityName(ctx.entity)) ??
      '_';
  final base = entity + '.' + name;
  final action = opAction(ctx);
  return null == action
      ? [base, name, '*']
      : [base + ':' + action, base, name, '*'];
}

String? _given(dynamic val) {
  final str = null == val ? '' : val.toString();
  return '' == str ? null : str;
}

dynamic _entityName(dynamic entity) {
  if (null == entity || entity is Map) {
    return vs.getprop(entity, 'name');
  }
  try {
    return entity.name;
  } catch (_e) {
    return null;
  }
}
