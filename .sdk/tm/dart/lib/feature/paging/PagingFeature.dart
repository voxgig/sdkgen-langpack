// ignore_for_file: non_constant_identifier_names

import '../../utility/OptionUtility.dart' show OPTION, option;
import '../../utility/ParamUtility.dart' show argList, pointProp;
import '../../utility/PlainUtility.dart' show wireText;
import '../../utility/voxgig_struct.dart' as vs;

import '../base/BaseFeature.dart';

// What the next page can be asked for with, best first.
const _parts = ['cursor', 'next', 'nextPage'];

// The places of a next page in a body. A body with one of them, even an empty
// one, says there whether a page follows, and its counts are not read.
const _places = [
  'next', 'cursor', 'nextCursor', 'next_cursor', 'nextPage', 'next_page',
  'hasMore', 'has_more',
];

const _pages = [
  'totalPages', 'total_pages', 'pageCount', 'page_count', 'lastPage',
  'last_page', 'numPages', 'num_pages', 'pages',
];

const _sizes = [
  'pageSize', 'page_size', 'perPage', 'per_page', 'itemsPerPage',
  'items_per_page', 'limit',
];

// Pagination support for list operations. On the way out (PreRequest) it
// stamps page/limit or a cursor into the request, or follows a next link on
// the SDK's own origin; on the way back (PreResult) it reads the server's
// pagination signals and records them on `ctx.result.paging` and
// `ctrl.paging`, so passing the same ctrl again continues the walk. The
// features reference states the signals and their precedence.
class PagingFeature extends BaseFeature {
  dynamic _client;

  PagingFeature() {
    version = '0.0.1';
    name = 'paging';
    active = true;
  }

  @override
  dynamic init(dynamic ctx, dynamic opts) {
    _client = ctx.client;
    options = opts is Map ? Map<String, dynamic>.from(opts) : {};
    active = true == options['active'];
    return null;
  }

  @override
  dynamic PreRequest(dynamic ctx) {
    if (!_isList(ctx)) {
      return null;
    }
    final spec = ctx.spec;
    if (null == spec) {
      return null;
    }
    spec.query ??= <String, dynamic>{};

    // A per-call cursor/page from ctrl takes priority (used by auto-iteration).
    final given = ctx.ctrl is Map ? ctx.ctrl['paging'] : null;
    final paging = given is Map ? given : const {};

    // GraphQL paginates through operation VARIABLES, not the query string.
    // This hook runs after makeSpec, so spec.body already holds the
    // { query, variables } envelope, and before makeFetchDef serialises it.
    final point = ctx.point;
    if (_graphql(point)) {
      _graphqlPreRequest(ctx, paging);
      return null;
    }

    final next = paging['next'];
    final linked = next is String && !_foreign(next, spec.base);
    final part = _firstOf(_order(point),
        (part) => 'next' == part ? linked : null != paging[part]);

    if ('cursor' == part) {
      final name = _nameOf(point, 'cursor');
      _place(ctx, name)[name] = paging['cursor'];
    } else if ('next' == part) {
      _follow(spec, next);
    } else {
      // A record written back by PreResult holds the page just fetched as
      // `page` and the one to fetch as `nextPage`, so nextPage wins.
      _fill(ctx, _nameOf(point, 'nextPage'),
          paging['nextPage'] ?? paging['page'] ?? _first(point));
    }

    _fill(ctx, _nameOf(point, 'limit'), options['limit']);
    return null;
  }

  // Relay pagination: the cursor is the `after` variable (or whatever the
  // model named it), and the page size is `first`.
  void _graphqlPreRequest(dynamic ctx, Map paging) {
    final body = ctx.spec.body;
    if (body is! Map) {
      return;
    }

    var variables = body['variables'];
    if (variables is! Map) {
      variables = <String, dynamic>{};
      body['variables'] = variables;
    }

    final afterVar = _named('afterVar', 'after');
    final firstVar = _named('firstVar', 'first');

    // Only bind variables the operation actually declares, or the server
    // rejects the document.
    if (null != paging['cursor'] && _declares(ctx.point, afterVar)) {
      variables[afterVar] = paging['cursor'];
    }

    if (null != options['limit'] &&
        null == variables[firstVar] &&
        _declares(ctx.point, firstVar)) {
      variables[firstVar] = options['limit'];
    }
  }

  @override
  dynamic PreResult(dynamic ctx) {
    _read(ctx, false);
    return null;
  }

  // Only now are the records of a page unwrapped. One without any ends a scroll.
  @override
  dynamic PreDone(dynamic ctx) {
    final result = ctx.result;
    if (null != result?.paging) {
      final records = result.resdata;
      if (records is List && records.isEmpty) {
        _read(ctx, true);
      }
    }
    return null;
  }

  void _read(dynamic ctx, bool empty) {
    if (!_isList(ctx)) {
      return;
    }
    final result = ctx.result;
    if (null == result) {
      return;
    }

    final headers = result.headers ?? {};
    final body = result.body;
    final point = ctx.point;
    final spec = ctx.spec;

    // A part of a page the model finds in the answer is read at its path alone.
    final form = _form(point);

    // Whether another page follows, where the answer states it.
    bool? stated;
    void flag(dynamic val) {
      if (val is bool) {
        stated = val;
      }
    }

    final paging = <String, dynamic>{
      'page': _num(_header(headers, 'x-page')),
      'totalCount': _num(_header(headers, 'x-total-count')) ??
          _num(_mark(_at(ctx, form['total']))),
      'nextPage': _next(_num(_header(headers, 'x-next-page'))),
      'next': null,
      'cursor': null,
      'foreign': null,
      'hasMore': false,
    };

    // Link: <...>; rel="next"
    final link = _header(headers, 'link');
    if (null != link) {
      final m = RegExp(r'<([^>]+)>\s*;\s*rel="?next"?', caseSensitive: false)
          .firstMatch(link.toString());
      if (null != m) {
        paging['next'] = _mark(m.group(1));
      }
    }

    // Relay connections carry the cursor in pageInfo, at the path the model
    // recorded for this op.
    final page = vs.getprop(pointProp(point, 'graphql'), 'page');
    if (page is Map && body is Map) {
      // `connpath` locates the connection object inside the response
      // envelope (data.<field>); the cursor/more paths are relative to it.
      final connpath = page['connpath'];
      final conn = connpath is String && '' != connpath
          ? vs.getpath(body, connpath) ?? body
          : body;
      paging['cursor'] = _mark(vs.getpath(conn, page['cursor']));
      flag(vs.getpath(conn, page['more']));
    }

    // A `next` is a link, the number of a page, a cursor, or whether one
    // follows.
    final held = null != form['next']
        ? _at(ctx, form['next'])
        : body is Map
            ? body['next']
            : null;
    final next = _cursor(point, held);
    final href = _link(held);
    if (null != href) {
      paging['next'] = null == form['next'] ? paging['next'] ?? href : href;
    } else if (_byNumber(point, next)) {
      paging['nextPage'] = paging['nextPage'] ?? _num(next);
    } else {
      paging['cursor'] = next ?? paging['cursor'];
    }
    if (null != form['cursor']) {
      paging['cursor'] = _cursor(point, _at(ctx, form['cursor']));
    }
    flag(null == form['more'] ? held : _at(ctx, form['more']));

    if (body is Map) {
      if (null == form['cursor']) {
        // Beside a next cursor, even an empty one, `cursor` names the page at
        // hand.
        final names =
            body.containsKey('nextCursor') || body.containsKey('next_cursor')
                ? const ['nextCursor', 'next_cursor']
                : const ['cursor'];
        paging['cursor'] =
            _firstVal(names.map((name) => _cursor(point, body[name]))) ??
                paging['cursor'];
      }
      final onward = [body['nextPage'], body['next_page']];
      final page = _firstVal(onward.map(_next));
      final href = _whole(page) ? null : _firstVal(onward.map(_link));
      if (null == href) {
        paging['nextPage'] = paging['nextPage'] ?? page;
      } else if (null == form['next']) {
        paging['next'] = paging['next'] ?? href;
      }
      if (null == form['more']) {
        [body['has_more'], body['hasMore']].forEach(flag);
      }
    }

    // A link to another origin is recorded, never followed.
    if (null != paging['next']) {
      paging['next'] = _resolve(paging['next'].toString(), spec?.url);
      if (_foreign(paging['next'],
          null == spec ? option(ctx, OPTION['base']) : spec.base)) {
        paging['foreign'] = paging['next'];
        paging['next'] = null;
      }
    }

    // An unchanged cursor is no next one where no record came with it, or
    // where the link that was followed held it.
    if ((empty || true == spec?.followed) &&
        _same(ctx, 'cursor', paging['cursor'])) {
      paging['cursor'] = null;
    }

    // What the server states wins over what a cursor implies: a last page
    // normally carries both an end cursor and `hasNextPage: false`.
    final given =
        [..._parts, 'foreign'].any((part) => null != paging[part]);
    if (stated ?? (given || (!empty && _counts(ctx, paging)))) {
      if (!given) {
        paging['nextPage'] = _pageAfter(ctx);
      }
      _advance(ctx, paging);
    }

    result.paging = paging;

    // A control typed too narrowly to take the record keeps what it holds.
    if (ctx.ctrl is Map) {
      try {
        ctx.ctrl['paging'] = paging;
      } on TypeError {
        // The record is still on the result and the client's track.
      }
    }

    final track = _client.track;
    track['paging'] = <String, dynamic>{'last': paging};
  }

  // An empty name reads as the default.
  String _named(String key, String dflt) {
    final name = options[key];
    return null == name || '' == name ? dflt : name.toString();
  }

  bool _graphql(dynamic point) => 'graphql' == pointProp(point, 'kind');

  // Where the model says a list on this point puts the parts of a page.
  Map _form(dynamic point) {
    final form = vs.getprop(pointProp(point, 'transform'), 'page');
    return form is Map ? form : const {};
  }

  // What the answer holds at a path the model writes between backticks. The
  // last name can hold dots, as `@odata.nextLink` does.
  dynamic _at(dynamic ctx, dynamic path) {
    if (path is! String) {
      return null;
    }
    final result = ctx.result;
    dynamic held = {
      'status': result.status,
      'headers': result.headers,
      'body': result.body,
      'resdata': result.resdata,
    };
    var rest = path.replaceAll('`', '');
    for (var at = rest.indexOf('.');
        null == vs.getprop(held, rest) && 0 <= at;
        at = rest.indexOf('.')) {
      held = vs.getprop(held, rest.substring(0, at));
      rest = rest.substring(at + 1);
    }
    return vs.getprop(held, rest);
  }

  // A last page often holds blank text where the others hold a cursor.
  bool _none(dynamic val) => null == val || (val is String && '' == val.trim());

  // A link, a page number or a count is text or a number.
  dynamic _mark(dynamic val) =>
      (val is num || val is String) && !_none(val) ? val : null;

  // What stands for a next page. A scan that is over holds 0 there.
  dynamic _next(dynamic val) {
    final mark = _mark(val);
    return 0 == mark || '0' == mark ? null : mark;
  }

  bool _whole(dynamic val) =>
      RegExp(r'^[0-9]+$').hasMatch(vs.jsString(_mark(val)));

  // Whether a `next` is the number of a page: the route takes one, and no
  // cursor.
  bool _byNumber(dynamic point, dynamic next) =>
      _whole(next) &&
      'cursor' != options['next'] &&
      _declares(point, _nameOf(point, 'nextPage')) &&
      !_declares(point, _nameOf(point, 'cursor'));

  // The link a value holds. HAL writes one as an object.
  String? _link(dynamic val) {
    if (vs.isnode(val)) {
      for (final key in const ['href', 'url', 'uri']) {
        final text = vs.getprop(val, key);
        if (text is String && !_none(text)) {
          return text;
        }
      }
      return null;
    }
    final next = _next(val);
    return _isLink(next) ? next : null;
  }

  // Text or a number, and a map or a list too where the body carries it.
  dynamic _cursor(dynamic point, dynamic val) => vs.isnode(val) &&
          !vs.isempty(val) &&
          _inBody(point, _nameOf(point, 'cursor'))
      ? val
      : _next(val);

  // The walk goes on with the first part that asks for something new, else
  // with the cursor of a scroll. A part that comes before it leaves the record.
  void _advance(dynamic ctx, Map<String, dynamic> paging) {
    final point = ctx.point;
    final order = _order(point);
    final given = order.where((part) => null != paging[part]).toList();
    final part =
        _firstOf(given, (part) => !_same(ctx, part, paging[part])) ??
            _firstOf(
                given,
                (part) =>
                    'cursor' == part &&
                    _declares(point, _nameOf(point, part)));
    paging['hasMore'] = null != part;
    if (null == part) {
      paging['unreachable'] = true;
      return;
    }
    for (final before in order.take(order.indexOf(part))) {
      paging[before] = null;
    }
  }

  // The parts a route can be asked with, best first. A link holds its own
  // request, and a server may ignore a name that its route does not declare.
  List<String> _order(dynamic point) {
    bool loose(String part) =>
        'next' != part && !_declares(point, _nameOf(point, part));
    if (_graphql(point)) {
      return loose('cursor') ? const [] : const ['cursor'];
    }
    return [..._parts.where((part) => !loose(part)), ..._parts.where(loose)];
  }

  // What a route calls a part: an option's name for it, else the model's.
  String _nameOf(dynamic point, String part) {
    if ('cursor' == part && _graphql(point)) {
      return _named('afterVar', 'after');
    }
    final kind = 'nextPage' == part ? 'page' : part;
    final name = vs.getprop(_form(point)['param'], kind);
    return _named('${kind}Param', name is String && '' != name ? name : kind);
  }

  num _start(dynamic point) =>
      options['startPage'] ?? _form(point)['start'] ?? 1;

  // Whether a part holds what the request just answered was asked for with.
  bool _same(dynamic ctx, String part, dynamic val) {
    if (null == val) {
      return false;
    }
    if ('next' == part) {
      return _repeats(ctx, val.toString());
    }
    // A cursor that is a map is the same one in any order of its names.
    String text(dynamic one) => vs.isnode(one) ? vs.stringify(one) : wireText(one);
    final asked = _asked(ctx, part);
    return null != asked && text(asked) == text(val);
  }

  dynamic _asked(dynamic ctx, String part) {
    final spec = ctx.spec;
    final point = ctx.point;
    final name = _nameOf(point, part);
    if (_graphql(point)) {
      return vs.getprop(vs.getprop(spec?.body, 'variables'), name);
    }
    return vs.getprop(
        _inBody(point, name) && vs.isnode(spec?.body) ? spec.body : spec?.query,
        name);
  }

  num? _pageAfter(dynamic ctx) {
    final point = ctx.point;
    if (_graphql(point) || !_declares(point, _nameOf(point, 'nextPage'))) {
      return null;
    }
    final page = _num(_asked(ctx, 'nextPage'));
    return null == page ? null : page + 1;
  }

  // Whether the counts in an answer leave a page after this one: the number of
  // pages, else a page's size and the total.
  bool _counts(dynamic ctx, Map<String, dynamic> paging) {
    final result = ctx.result;
    final form = _form(ctx.point);
    final Map held = result.body is Map ? result.body : const {};
    final after = _pageAfter(ctx);
    if (null == after ||
        ['cursor', 'next', 'more'].any((part) => null != form[part]) ||
        _places.any(held.containsKey) ||
        ['link', 'x-next-page']
            .any((name) => null != _header(result.headers, name))) {
      return false;
    }

    num? count(String part, List<String> names) {
      final vals = null == form[part]
          ? names.map((name) => held[name])
          : [_at(ctx, form[part])];
      return _num(_firstVal(vals.where(_whole)));
    }

    final asked = after - _start(ctx.point);
    final pages = count('pages', _pages);
    final size = count('size', _sizes) ?? 0;
    return null == pages
        ? 0 < size && asked * size < (paging['totalCount'] ?? 0)
        : asked < pages;
  }

  // Whether following a link would send the request just answered once more. One
  // that names no origin is on the base's own.
  bool _repeats(dynamic ctx, String link) {
    final spec = ctx.spec;
    final url = spec?.url;
    if (url is! String || '' == url) {
      return false;
    }
    final limit = options['limit'];
    final limitParam = _nameOf(ctx.point, 'limit');
    final authquery =
        spec.authquery is List ? spec.authquery as List : const [];
    String asked(String text) {
      final (:path, :query) = _split(text);
      if (null != limit && !query.any((pair) => limitParam == pair[0])) {
        query.add([limitParam, vs.jsString(limit)]);
      }
      final own = [
        for (final pair in query)
          if (!authquery.contains(pair[0])) pair.join('=')
      ]..sort();
      final origin = _origin(text);
      return vs.jsonify([
        '' == origin ? _origin(url) : origin,
        path.replaceFirst(RegExp(r'^/+'), ''),
        ...own,
      ]);
    }

    return asked(url) == asked(link);
  }

  // A name travels in the body where the route's body declares it.
  dynamic _place(dynamic ctx, String name) {
    final spec = ctx.spec;
    if (!_inBody(ctx.point, name)) {
      return spec.query;
    }
    spec.body ??= <String, dynamic>{};
    return spec.body is Map ? spec.body : spec.query;
  }

  void _fill(dynamic ctx, String name, dynamic val) {
    final place = _place(ctx, name);
    if (null != val && null == place[name]) {
      place[name] = val;
    }
  }

  bool _inBody(dynamic point, String name) {
    final fields = pointProp(point, 'fields');
    return fields is List && fields.contains(name);
  }

  bool _declares(dynamic point, String name) {
    final vars = vs.getprop(pointProp(point, 'graphql'), 'vars');
    return _inBody(point, name) ||
        (vars is List && vars.any((v) => name == vs.getprop(v, 'name'))) ||
        argList(point, 'query').any((arg) =>
            name == vs.getprop(arg, 'name') || name == vs.getprop(arg, 'orig'));
  }

  // The number that asks for the first page, where the route declares one or an
  // option does. Else none, as a server may refuse what it does not declare.
  num? _first(dynamic point) {
    bool declares(String part) => _declares(point, _nameOf(point, part));
    final cursor = null != _form(point)['cursor'] || declares('cursor');
    final set = null != options['pageParam'] || null != options['startPage'];
    return declares('nextPage') || (set && !cursor) ? _start(point) : null;
  }

  // Under the `next` option's default, a URL or an absolute path is a link
  // and anything else a cursor; `cursor` and `url` pin the reading.
  bool _isLink(dynamic next) {
    if (next is! String) {
      return false;
    }
    final mode = options['next'] ?? 'auto';
    return 'url' == mode ||
        ('cursor' != mode && ('' != _origin(next) || next.startsWith('/')));
  }

  String _origin(dynamic text) {
    final m = RegExp(r'^[a-z][a-z0-9+.-]*://[^/?#]*', caseSensitive: false)
        .firstMatch(text is String ? text : '');
    return null == m ? '' : m.group(0)!.toLowerCase();
  }

  bool _foreign(dynamic link, dynamic base) {
    final origin = _origin(link);
    return '' != origin && origin != _origin(base);
  }

  // RFC 3986 reference resolution against the URL of the request that
  // returned the link. A link on that URL's origin comes back as its path and
  // query; an absolute link is left as the server wrote it.
  String _resolve(String link, dynamic url) {
    if (url is! String ||
        '' == url ||
        RegExp(r'^[a-z][a-z0-9+.-]*:', caseSensitive: false).hasMatch(link)) {
      return link;
    }
    final bare = '' == _origin(url);
    const holder = 'http://placeholder.invalid';
    try {
      final from = Uri.parse(
          bare ? holder + (url.startsWith('/') ? '' : '/') + url : url);
      final out = from.resolve(link);
      if (out.origin == from.origin) {
        return (out.path.isEmpty ? '/' : out.path) +
            (out.hasQuery ? '?' + out.query : '');
      }
      return out.toString();
    } catch (_e) {
      return link;
    }
  }

  // The request goes to the link's path and query, on the SDK's own origin. A
  // name that the link repeats holds a list.
  void _follow(dynamic spec, String next) {
    final link = _split(next);
    final origin = RegExp(r'^[a-z][a-z0-9+.-]*://[^/?#]*', caseSensitive: false)
        .firstMatch((spec.base ?? '').toString());

    final query = <String, dynamic>{};
    for (final [name, text] in link.query) {
      final held = query[name];
      query[name] = held is List
          ? [...held, text]
          : null == held
              ? text
              : [held, text];
    }
    final authquery = spec.authquery;
    if (authquery is List) {
      for (final key in authquery) {
        query[key.toString()] = spec.query[key];
      }
    }

    spec.base = null == origin ? '' : origin.group(0);
    spec.prefix = '';
    spec.path = link.path;
    spec.suffix = '';
    spec.followed = true;
    spec.query = query;
  }

  // A URL's path as it is written, and the pairs of its query decoded.
  ({String path, List<List<String>> query}) _split(String url) {
    final m = RegExp(
            r'^(?:[a-z][a-z0-9+.-]*://[^/?#]*)?([^?#]*)(?:\?([^#]*))?',
            caseSensitive: false)
        .firstMatch(url)!;
    return (
      path: m.group(1)!,
      query: [
        for (final pair in (m.group(2) ?? '').split('&'))
          if ('' != pair)
            [
              _unescape(pair.split('=').first),
              _unescape(
                  pair.contains('=') ? pair.substring(pair.indexOf('=') + 1) : ''),
            ],
      ],
    );
  }

  String _unescape(String text) {
    try {
      return Uri.decodeQueryComponent(text);
    } catch (_e) {
      return text;
    }
  }

  String? _firstOf(Iterable<String> parts, bool Function(String part) wanted) {
    for (final part in parts) {
      if (wanted(part)) {
        return part;
      }
    }
    return null;
  }

  dynamic _firstVal(Iterable vals) =>
      vals.firstWhere((val) => null != val, orElse: () => null);

  bool _isList(dynamic ctx) {
    final ops = options['ops'] ?? ['list'];
    return (ops as List).contains(null == ctx.op ? null : ctx.op.name);
  }

  dynamic _header(dynamic headers, String name) {
    if (headers is! Map) {
      return null;
    }
    for (final k in headers.keys) {
      if (k.toString().toLowerCase() == name) {
        return headers[k];
      }
    }
    return null;
  }

  num? _num(dynamic v) =>
      v is num ? v : _none(v) ? null : num.tryParse(v.toString());
}
