import 'voxgig_struct.dart' as vs;

import 'OpKeyUtility.dart' show opAction, opKeys;
import 'OptionUtility.dart'
    show DERIVED, OPTION, allowText, allows, option, optionPath;
import 'ParamUtility.dart' show argList, paramValue, pointProp;

bool _isParam(dynamic point, dynamic key) => argList(point, 'params')
    .any((pd) => key == (pd is String ? pd : vs.getprop(pd, 'name')));

final _placeholder = RegExp(r'^\{([^{}/]+)\}$');

// A terminal parameter marks a record route (/boards/{id}); a cross-reference
// ends in the relationship's name (/posts/{id}/author). Failing that, the
// shallower path wins.
bool _terminalParam(dynamic point) {
  final parts = point.parts;
  if (parts is! List || parts.isEmpty) {
    return false;
  }
  final last = parts[parts.length - 1];
  return last is String && last.startsWith('{');
}

int _partsLen(dynamic point) {
  final parts = point.parts;
  return parts is List ? parts.length : 0;
}

dynamic _ownPoint(List<dynamic> points) {
  var best = points[0];
  for (final cand in points) {
    final candterm = _terminalParam(cand);
    if (candterm != _terminalParam(best)
        ? candterm
        : _partsLen(cand) < _partsLen(best)) {
      best = cand;
    }
  }
  return best;
}

// The path parameters of a point that neither the call nor the entity gives a
// value for, looked up as prepareParams looks them up.
List<String> _unfilled(dynamic ctx, dynamic point) {
  final missing = <String>[];
  final parts = point.parts;
  for (final part in (parts is List ? parts : const [])) {
    final name = _placeholder.firstMatch(part.toString())?.group(1);
    if (null != name && null == paramValue(ctx, point, name)) {
      missing.add(name);
    }
  }
  return missing;
}

// The fields the points' select.exist lists that neither the call nor the
// entity holds, each named once.
List<String> _absent(dynamic ctx, dynamic reqselector, dynamic selector,
    List<dynamic> points) {
  final missing = <String>[];
  for (final cand in points) {
    final exist = vs.getprop(cand.select, 'exist');
    for (final key in (exist is List ? exist : const [])) {
      if (!_present(ctx, reqselector, selector, cand, key) &&
          !missing.contains(key.toString())) {
        missing.add(key.toString());
      }
    }
  }
  return missing;
}

// Whether the call or its entity holds a select.exist key of a point: one of
// the point's path parameters wherever param() would find it, any other key
// in the call's argument or the entity's selector.
bool _present(
    dynamic ctx, dynamic reqselector, dynamic selector, dynamic point, dynamic key) {
  if (_isParam(point, key)) {
    return null != paramValue(ctx, point, key);
  }
  return null != vs.getprop(reqselector, key) ||
      null != vs.getprop(selector, key);
}

// Whether the call gives what another point asks for beyond all this one does.
bool _outdone(dynamic ctx, dynamic reqselector, dynamic point) {
  final unless = vs.getprop(point.select, 'unless');
  return unless is List &&
      unless.any((names) =>
          names is List &&
          names.every((key) => _present(ctx, reqselector, null, point, key)));
}

// How many of a point's path parameters the call's own argument names, under
// the parameter's name or the point's alias for it.
int _named(dynamic reqselector, dynamic point) {
  final alias = pointProp(point, 'alias');
  var count = 0;
  for (final pd in argList(point, 'params')) {
    final name = pd is String ? pd : vs.getprop(pd, 'name');
    if (name is! String) continue;
    final akey = vs.getprop(alias, name);
    if (null != vs.getprop(reqselector, name) ||
        (null != akey && null != vs.getprop(reqselector, akey))) {
      count++;
    }
  }
  return count;
}

dynamic makePoint(dynamic ctx) {
  if (null != ctx.out['point']) {
    return ctx.point = ctx.out['point'];
  }

  final op = ctx.op;

  final allowop = option(ctx, DERIVED['allowop']);
  if (!opKeys(ctx).any((key) => allows(allowop, key))) {
    final action = opAction(ctx);
    return ctx.error(
        'point_op_allow',
        'Operation "' +
            op.name.toString() +
            (null == action ? '' : ':' + action) +
            '" not allowed by SDK option ' +
            optionPath('allow.op') +
            ' value: "' +
            allowText(option(ctx, OPTION['allow.op'])) +
            '"');
  }

  if (0 == op.points.length) {
    return ctx.error(
        'point_no_points',
        'Operation "' + op.name.toString() + '" has no endpoint definitions.');
  }

  // Operation argument has priority, but also look in current data or match.
  final reqselector = 'data' == op.input ? ctx.reqdata : ctx.reqmatch;
  final selector = 'data' == op.input ? ctx.data : ctx.match;

  // A lone point still needs the call's action to agree with its own; the
  // selection below refuses a mismatch either way.
  if (1 == op.points.length &&
      vs.getprop(reqselector, r'$action') ==
          vs.getprop(op.points[0].select, r'$action')) {
    ctx.point = op.points[0];
  } else {
    // Of the points the call satisfies, the one whose path it names most
    // closely; the first of equals.
    dynamic point;
    var best = -1;
    for (var i = 0; i < op.points.length; i++) {
      final cand = op.points[i];
      final select = cand.select;
      var found = true;

      final exist = vs.getprop(select, 'exist');
      if (null != selector && exist is List) {
        for (var j = 0; j < exist.length; j++) {
          if (!_present(ctx, reqselector, selector, cand, exist[j])) {
            found = false;
            break;
          }
        }
      }

      // Action is only in operation argument.
      if (found &&
          vs.getprop(reqselector, r'$action') !=
              vs.getprop(select, r'$action')) {
        found = false;
      }

      if (found && !_outdone(ctx, reqselector, cand)) {
        final score = _named(reqselector, cand);
        if (best < score) {
          point = cand;
          best = score;
        }
      }
    }
    final matched = -1 < best;

    if (!matched) {
      final action = vs.getprop(reqselector, r'$action');
      if (null != action) {
        final acting = op.points
            .where((cand) => action == vs.getprop(cand.select, r'$action'))
            .toList();
        if (acting.isEmpty) {
          return ctx.error(
              'point_action_invalid',
              'Operation "' +
                  op.name.toString() +
                  '" action "' +
                  action.toString() +
                  '" is not valid.');
        }
        return ctx.error(
            'point_no_match',
            'Operation "' +
                op.name.toString() +
                '" action "' +
                action.toString() +
                '" has no endpoint whose required fields are all given (missing: ' +
                _absent(ctx, reqselector, selector, acting).join(', ') +
                ').');
      }

      // A call without an action falls back to a point without one, as
      // generation does, and only to a route the call can fill.
      final plain = op.points
          .where((cand) => null == vs.getprop(cand.select, r'$action'))
          .toList();
      if (plain.isEmpty) {
        return ctx.error(
            'point_action_required',
            'Operation "' +
                op.name.toString() +
                '" has only action endpoints; pass \$action to choose one.');
      }

      final fillable =
          plain.where((cand) => _unfilled(ctx, cand).isEmpty).toList();
      if (fillable.isEmpty) {
        return ctx.error(
            'point_no_match',
            'Operation "' +
                op.name.toString() +
                '" has no endpoint whose path parameters are all given (missing: ' +
                _unfilled(ctx, _ownPoint(plain)).join(', ') +
                ').');
      }

      point = _ownPoint(fillable);
    }

    if (null != vs.getprop(reqselector, r'$action') &&
        null != point &&
        vs.getprop(reqselector, r'$action') !=
            vs.getprop(point.select, r'$action')) {
      return ctx.error(
          'point_action_invalid',
          'Operation "' +
              op.name.toString() +
              '" action "' +
              vs.getprop(reqselector, r'$action').toString() +
              '" is not valid.');
    }

    ctx.point = point;
  }

  return ctx.point;
}
