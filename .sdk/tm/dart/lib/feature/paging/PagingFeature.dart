// ignore_for_file: non_constant_identifier_names

import '../../utility/OptionUtility.dart' show OPTION, option;
import '../../utility/voxgig_struct.dart' as vs;

import '../base/BaseFeature.dart';

// Pagination support for list operations. On the way out (PreRequest) it
// stamps page/limit or a cursor into the request query, or follows a next
// link on the SDK's own origin; on the way back (PreResult) it reads the
// server's pagination signals and records them on `ctx.result.paging` and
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
    spec.query ??= {};

    final pageParam = options['pageParam'] ?? 'page';
    final limitParam = options['limitParam'] ?? 'limit';
    final cursorParam = options['cursorParam'] ?? 'cursor';

    // A per-call cursor/page from ctrl takes priority (used by auto-iteration).
    final paging = (ctx.ctrl is Map ? ctx.ctrl['paging'] : null) ?? {};

    // GraphQL paginates through operation VARIABLES, not the query string.
    // This hook runs after makeSpec, so spec.body already holds the
    // { query, variables } envelope, and before makeFetchDef serialises it.
    if ('graphql' == ctx.point?.kind) {
      _graphqlPreRequest(ctx, paging);
      return null;
    }

    if (null != paging['cursor']) {
      spec.query[cursorParam] = paging['cursor'];
    } else if (paging['next'] is String &&
        !_foreign(paging['next'], spec.base)) {
      _follow(spec, paging['next']);
    } else if (null == spec.query[pageParam]) {
      // A record written back by PreResult holds the page just fetched as
      // `page` and the one to fetch as `nextPage`, so nextPage wins.
      spec.query[pageParam] = null != paging['nextPage']
          ? paging['nextPage']
          : null != paging['page']
              ? paging['page']
              : (options['startPage'] ?? 1);
    }

    if (null != options['limit'] && null == spec.query[limitParam]) {
      spec.query[limitParam] = options['limit'];
    }
    return null;
  }

  // Relay pagination: the cursor is the `after` variable (or whatever the
  // model named it), and the page size is `first`.
  void _graphqlPreRequest(dynamic ctx, dynamic paging) {
    final body = ctx.spec.body;
    if (body is! Map) {
      return;
    }

    var variables = body['variables'];
    if (variables is! Map) {
      variables = <String, dynamic>{};
      body['variables'] = variables;
    }

    final afterVar = options['afterVar'] ?? 'after';
    final firstVar = options['firstVar'] ?? 'first';

    // Only bind variables the operation actually declares, or the server
    // rejects the document.
    final declared = <String>{};
    final varlist = vs.getprop(ctx.point?.graphql, 'vars');
    if (varlist is List) {
      for (final v in varlist) {
        final name = vs.getprop(v, 'name');
        if (null != name) {
          declared.add(name.toString());
        }
      }
    }

    if (null != paging['cursor'] && declared.contains(afterVar)) {
      variables[afterVar] = paging['cursor'];
    }

    if (null != options['limit'] && null == variables[firstVar] &&
        declared.contains(firstVar)) {
      variables[firstVar] = options['limit'];
    }
  }

  @override
  dynamic PreResult(dynamic ctx) {
    if (!_isList(ctx)) {
      return null;
    }
    final result = ctx.result;
    if (null == result) {
      return null;
    }

    final headers = result.headers ?? {};
    final body = result.body;

    final paging = <String, dynamic>{
      'page': _num(_header(headers, 'x-page')),
      'totalCount': _num(_header(headers, 'x-total-count')),
      'nextPage': _num(_header(headers, 'x-next-page')),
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
        paging['next'] = m.group(1);
      }
    }

    // Set when the response states hasMore outright, rather than leaving it
    // to be inferred from the presence of a cursor.
    var explicitMore = false;

    // Relay connections carry the cursor in pageInfo, at the path the model
    // recorded for this op.
    final page = vs.getprop(ctx.point?.graphql, 'page');
    if (page is Map && body is Map) {
      // `connpath` locates the connection object inside the response
      // envelope (data.<field>); the cursor/more paths are relative to it.
      var conn = body;
      final connpath = page['connpath'];
      if (connpath is String && '' != connpath) {
        final sub = vs.getpath(body, connpath);
        if (sub is Map) {
          conn = sub;
        }
      }

      final cursorpath = page['cursor'];
      if (cursorpath is String && '' != cursorpath) {
        final cursor = vs.getpath(conn, cursorpath);
        if (null != cursor) {
          paging['cursor'] = cursor;
        }
      }

      final morepath = page['more'];
      if (morepath is String && '' != morepath) {
        final more = vs.getpath(conn, morepath);
        if (more is bool) {
          paging['hasMore'] = more;
          explicitMore = true;
        }
      }
    }

    if (body is Map) {
      if (null != body['next']) {
        if (_isLink(body['next'])) {
          paging['next'] = paging['next'] ?? body['next'];
        } else {
          paging['cursor'] = body['next'];
        }
      }
      if (null != body['next_cursor']) {
        paging['cursor'] = body['next_cursor'];
      }
      if (null != body['cursor']) {
        paging['cursor'] = body['cursor'];
      }
      if (null != body['nextCursor']) {
        paging['cursor'] = body['nextCursor'];
      }
      if (null == paging['nextPage']) {
        final np = body['nextPage'] ?? body['next_page'];
        if (np is num || np is String) {
          paging['nextPage'] = np;
        }
      }
      if (body['has_more'] is bool) {
        paging['hasMore'] = body['has_more'];
        explicitMore = true;
      }
      if (body['hasMore'] is bool) {
        paging['hasMore'] = body['hasMore'];
        explicitMore = true;
      }
    }

    // A link to another origin is recorded, never followed, and ends the walk.
    final base = null == ctx.spec
        ? option(ctx, OPTION['base'])
        : ctx.spec.base;
    if (null != paging['next']) {
      paging['next'] = _resolve(
          paging['next'].toString(), null == ctx.spec ? null : ctx.spec.url);
    }
    if (null != paging['next'] && _foreign(paging['next'], base)) {
      paging['foreign'] = paging['next'];
      paging['next'] = null;
    }

    // Cursor presence only INFERS another page. When the server stated the
    // answer outright — relay's `hasNextPage: false`, or a body `hasMore` —
    // that wins: a final page normally carries both an end cursor and
    // hasNextPage false, and inferring from the cursor there would send the
    // caller back for a page that does not exist, forever.
    if (!explicitMore) {
      paging['hasMore'] = true == paging['hasMore'] ||
          null != paging['next'] ||
          null != paging['cursor'] ||
          null != paging['nextPage'];
    }

    if (null != paging['foreign'] &&
        null == paging['cursor'] &&
        null == paging['nextPage']) {
      paging['hasMore'] = false;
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
    return null;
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

  // The request goes to the link's path and query, on the SDK's own origin.
  void _follow(dynamic spec, String next) {
    final link = RegExp(r'^(?:[a-z][a-z0-9+.-]*://[^/?#]*)?([^?#]*)(?:\?([^#]*))?',
            caseSensitive: false)
        .firstMatch(next)!;
    final origin = RegExp(r'^[a-z][a-z0-9+.-]*://[^/?#]*', caseSensitive: false)
        .firstMatch((spec.base ?? '').toString());

    final query = <String, dynamic>{};
    for (final pair in (link.group(2) ?? '').split('&')) {
      if ('' == pair) {
        continue;
      }
      final at = pair.indexOf('=');
      final key = at < 0 ? pair : pair.substring(0, at);
      final val = at < 0 ? '' : pair.substring(at + 1);
      query[_unescape(key)] = _unescape(val);
    }
    final authquery = spec.authquery;
    if (authquery is List) {
      for (final key in authquery) {
        query[key.toString()] = spec.query[key];
      }
    }

    spec.base = null == origin ? '' : origin.group(0);
    spec.prefix = '';
    spec.path = link.group(1);
    spec.suffix = '';
    spec.followed = true;
    spec.query = query;
  }

  String _unescape(String text) {
    try {
      return Uri.decodeQueryComponent(text);
    } catch (_e) {
      return text;
    }
  }

  bool _isList(dynamic ctx) {
    final ops = options['ops'] ?? ['list'];
    return (ops as List).contains(null == ctx.op ? null : ctx.op.name);
  }

  dynamic _header(dynamic headers, String name) {
    final lower = name.toLowerCase();
    if (headers is! Map) {
      return null;
    }
    for (final k in headers.keys) {
      if (k.toString().toLowerCase() == lower) {
        return headers[k];
      }
    }
    return null;
  }

  num? _num(dynamic v) {
    if (null == v) {
      return null;
    }
    return v is num ? v : num.tryParse(v.toString());
  }
}
