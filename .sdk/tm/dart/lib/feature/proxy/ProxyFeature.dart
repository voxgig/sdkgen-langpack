// ignore_for_file: non_constant_identifier_names

import 'dart:io';

import '../base/BaseFeature.dart';

// Outbound HTTP(S) proxy routing: each request's fetch definition gets
// `proxy`, which the live transport honours, from `url` or, with `fromEnv`
// and no `url`, from HTTPS_PROXY or HTTP_PROXY; a host `noProxy` (or
// NO_PROXY) names is not routed. An `agent` factory's product rides on the
// fetch definition for a caller's own transport.
class ProxyFeature extends BaseFeature {
  dynamic _client;
  dynamic _url;
  List<String> _noProxy = [];
  dynamic _ctx;

  ProxyFeature() {
    version = '0.0.1';
    name = 'proxy';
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

    _url = _given(options['url']);
    dynamic noProxy = _given(options['noProxy']);

    if (true == options['fromEnv']) {
      final env = Platform.environment;
      _url = _url ??
          _given(env['HTTPS_PROXY']) ??
          _given(env['https_proxy']) ??
          _given(env['HTTP_PROXY']) ??
          _given(env['http_proxy']);
      noProxy = noProxy ?? _given(env['NO_PROXY']) ?? _given(env['no_proxy']);
    }

    _noProxy = (noProxy is String
            ? noProxy.split(RegExp(r'\s*,\s*'))
            : (noProxy is List ? noProxy.map((s) => s.toString()).toList() : <String>[]))
        .where((s) => '' != s)
        .map((s) => s.toString())
        .toList();

    // A proxy URL may carry credentials as userinfo, from the option or the
    // environment, and neither is under a sensitive key name.
    _ctx = ctx;
    if (_url is String) {
      try {
        final info = Uri.parse(_url).userInfo;
        final at = info.indexOf(':');
        final parts =
            at < 0 ? [info] : [info.substring(0, at), info.substring(at + 1)];
        for (final part in parts) {
          if ('' != part) {
            ctx.utility.cleanAdd(ctx, part);
            try {
              ctx.utility.cleanAdd(ctx, Uri.decodeComponent(part));
            } catch (_e) {}
          }
        }
      } catch (_e) {}
    }

    final self = this;
    final utility = ctx.utility;
    final inner = utility.fetcher;

    utility.fetcher = (dynamic ctx2, dynamic url, dynamic fetchdef) async {
      fetchdef = self._route(url, fetchdef);
      return inner(ctx2, url, fetchdef);
    };
    return null;
  }

  // Empty, as the model's defaults are, is not given.
  dynamic _given(dynamic value) =>
      '' == value || (value is List && value.isEmpty) ? null : value;

  dynamic _route(dynamic url, dynamic fetchdef) {
    if (null == _url || _bypass(url.toString())) {
      return fetchdef;
    }

    final out = <String, dynamic>{};
    if (fetchdef is Map) {
      fetchdef.forEach((k, v) => out[k.toString()] = v);
    }
    out['proxy'] = _url;

    final agent = options['agent'];
    if (agent is Function) {
      // Factory returns a transport-specific agent/dispatcher.
      final made = agent(_url, url);
      out['dispatcher'] = made;
      out['agent'] = made;
    }

    _track(url);
    return out;
  }

  bool _bypass(String url) {
    if (0 == _noProxy.length) {
      return false;
    }
    var host = url;
    final m = RegExp(r'^[a-z]+://([^/:]+)', caseSensitive: false).firstMatch(url);
    if (null != m) {
      host = m.group(1)!;
    }
    for (final np in _noProxy) {
      if ('*' == np) {
        return true;
      }
      if (host == np ||
          host.endsWith('.' + np.replaceFirst(RegExp(r'^\.'), ''))) {
        return true;
      }
    }
    return false;
  }

  void _track(dynamic url) {
    final track = _client.track;
    if (null == track['proxy']) {
      track['proxy'] = {
        'routed': 0,
        'url': null == _ctx ? _url : _ctx.utility.clean(_ctx, _url),
      };
    }
    track['proxy']['routed']++;
  }
}
