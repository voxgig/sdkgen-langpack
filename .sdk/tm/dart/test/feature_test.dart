// Behavioural + coverage tests for the enterprise features shipped with
// this SDK. Each block runs only when its feature is present (see
// hasFeature), driving the real generated feature class through the offline
// harness pipeline against a simulated network. Port of ts test/feature.test.ts.

import 'dart:async';
import 'dart:convert' show jsonDecode;
import 'dart:math' show min;

import 'harness.dart';
import 'utility.dart' show live;
import 'feature/harness.dart';

import '../lib/ProjectNameSDK.dart' show ProjectNameSDK, config;
import '../lib/utility/ErrUtility.dart';
import '../lib/utility/voxgig_struct.dart' as vs;

class Recording {
  final List calls = [];
  late ServerFn server;
}

Recording recordingServer([dynamic Function(int n, dynamic fetchdef)? reply]) {
  final rec = Recording();
  rec.server = (dynamic _ctx, dynamic url, dynamic fetchdef) {
    rec.calls.add({'url': url, 'fetchdef': fetchdef});
    if (null != reply) {
      return reply(rec.calls.length, fetchdef);
    }
    return makeResponse(200, {'ok': true, 'n': rec.calls.length});
  };
  return rec;
}

dynamic _hdr(Recording rec, int i, String name) =>
    rec.calls[i]['fetchdef']['headers'][name];

// What a feature that lists its records on the client keeps of them. The
// default keeps a thousand.
const _maxCases = <(int, int, Map<String, dynamic>)>[
  (3, 2, {'max': 2}),
  (3, 0, {'max': 0}),
  (3, 0, {'max': -1}),
  (1001, 1000, {}),
];

// What the config says of a list's paging, the answer the list gets, the
// requests it sends and the record it leaves. One with "answers" gets them in
// turn, and its record is that of the last one.
final List _pagingCases = jsonDecode(r'''
[
  {"name": "a cursor at another path", "page": {"cursor": "body.meta.after"},
    "res": {"cursor": "c1", "meta": {"after": "c2"}},
    "urls": ["/w", "/w?cursor=c2"], "paging": {"cursor": "c2", "hasMore": true}},
  {"name": "no cursor at its path", "page": {"cursor": "body.meta.after"},
    "res": {"cursor": "c1", "meta": {"after": ""}},
    "urls": ["/w"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "a cursor in the body", "fields": ["about", "cursor", "limit"],
    "options": {"limit": 5}, "body": {"about": "x"}, "res": {"next_cursor": "c2"},
    "urls": ["/w", "/w"], "paging": {"cursor": "c2", "hasMore": true},
    "bodies": [{"about": "x", "limit": 5}, {"about": "x", "cursor": "c2", "limit": 5}]},
  {"name": "a page number in the body", "fields": ["page"], "res": {"next_page": 2},
    "urls": ["/w", "/w"], "paging": {"nextPage": 2, "hasMore": true},
    "bodies": [{"page": 1}, {"page": 2}]},
  {"name": "a more flag that wins over a cursor",
    "page": {"cursor": "body.page.end", "more": "body.page.more"},
    "res": {"has_more": true, "page": {"end": "c9", "more": false}},
    "urls": ["/w"], "paging": {"cursor": "c9", "hasMore": false}},
  {"name": "a total", "page": {"total": "body.meta.count"},
    "res": {"meta": {"count": 240}},
    "urls": ["/w"], "paging": {"totalCount": 240, "hasMore": false}},
  {"name": "a total the header states", "page": {"total": "body.meta.count"},
    "headers": {"x-total-count": "5"}, "res": {"meta": {"count": 240}},
    "urls": ["/w"], "paging": {"totalCount": 5, "hasMore": false}},
  {"name": "a relative next link at another path", "page": {"next": "body.links.next"},
    "options": {"next": "url"}, "res": {"links": {"next": "?after=2"}},
    "urls": ["/w", "/w?after=2"], "paging": {"next": "/w?after=2", "hasMore": true}},
  {"name": "a route that takes a cursor", "query": ["cursor"],
    "res": {}, "urls": ["/w"], "paging": {"hasMore": false}},
  {"name": "a route that takes a cursor and a page number", "query": ["cursor", "page"],
    "res": {}, "urls": ["/w?page=1"], "paging": {"hasMore": false}},
  {"name": "a blank cursor",
    "answers": [{"res": {"next_cursor": "c2"}}, {"res": {"next_cursor": " "}}],
    "urls": ["/w", "/w?cursor=c2"],
    "paging": {"cursor": null, "hasMore": false, "unreachable": null}},
  {"name": "a blank header",
    "answers": [{"res": {}, "headers": {"x-next-page": "2"}},
      {"res": {}, "headers": {"x-next-page": "", "x-total-count": ""}}],
    "urls": ["/w", "/w?page=2"],
    "paging": {"nextPage": null, "totalCount": null, "hasMore": false}},
  {"name": "a cursor of 0", "query": ["cursor"],
    "answers": [{"res": {"next_cursor": 7}}, {"res": {"next_cursor": 0}}],
    "urls": ["/w", "/w?cursor=7"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "a next page of 0",
    "answers": [{"res": {}, "headers": {"x-next-page": "2"}},
      {"res": {}, "headers": {"x-next-page": "0"}}],
    "urls": ["/w", "/w?page=2"], "paging": {"nextPage": null, "hasMore": false}},
  {"name": "a next page of false",
    "answers": [{"res": {"next_page": 2}}, {"res": {"next_page": false}}],
    "urls": ["/w", "/w?page=2"], "paging": {"nextPage": null, "hasMore": false}},
  {"name": "more pages by their number", "query": ["page"],
    "answers": [{"res": {"has_more": true}}, {"res": {"has_more": true}},
      {"res": {"has_more": false}}],
    "urls": ["/w?page=1", "/w?page=2", "/w?page=3"],
    "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "more pages by their number in the body", "fields": ["page"],
    "answers": [{"res": {"has_more": true}}, {"res": {"has_more": false}}],
    "urls": ["/w", "/w"], "paging": {"nextPage": null, "hasMore": false},
    "bodies": [{"page": 1}, {"page": 2}]},
  {"name": "more pages and nothing to ask with",
    "answers": [{"res": {"has_more": true}}],
    "urls": ["/w"],
    "paging": {"nextPage": null, "hasMore": false, "unreachable": true}},
  {"name": "a link to the page just asked for", "query": ["page"], "options": {"limit": 5},
    "answers": [{"res": {"next": "/w?page=1"}}],
    "urls": ["/w?limit=5&page=1"],
    "paging": {"next": "/w?page=1", "hasMore": false, "unreachable": true}},
  {"name": "the page number just asked for", "query": ["page"],
    "answers": [{"res": {"next_page": 2}}, {"res": {"next_page": 2}}],
    "urls": ["/w?page=1", "/w?page=2"],
    "paging": {"nextPage": 2, "hasMore": false, "unreachable": true}},
  {"name": "a cursor that comes back",
    "answers": [{"res": {"next_cursor": "c2"}}, {"res": {"next_cursor": "c2"}}],
    "urls": ["/w", "/w?cursor=c2"],
    "paging": {"cursor": "c2", "hasMore": false, "unreachable": true}},
  {"name": "a scroll until a page is empty", "query": ["cursor"],
    "page": {"cursor": "headers.x-cursor"},
    "answers": [{"res": [1], "headers": {"x-cursor": "s1"}},
      {"res": [2], "headers": {"x-cursor": "s1"}},
      {"res": [], "headers": {"x-cursor": "s1"}}],
    "urls": ["/w", "/w?cursor=s1", "/w?cursor=s1"],
    "paging": {"cursor": null, "hasMore": false, "unreachable": null}},
  {"name": "an empty page with a new cursor", "query": ["cursor"],
    "page": {"cursor": "headers.x-cursor"},
    "answers": [{"res": [], "headers": {"x-cursor": "c2"}}, {"res": [1], "headers": {}}],
    "urls": ["/w", "/w?cursor=c2"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "a link beside the cursor just asked for", "query": ["cursor"],
    "answers": [{"res": {"next_cursor": "c2"}},
      {"res": {"cursor": "c2", "next": "/w?cursor=c3"}}, {"res": {"cursor": "c3"}}],
    "urls": ["/w", "/w?cursor=c2", "/w?cursor=c3"],
    "paging": {"cursor": null, "hasMore": false}},
  {"name": "a page number beside a cursor the route does not declare", "query": ["page"],
    "answers": [{"res": {"next_cursor": "c2", "next_page": 2}}, {"res": {}}],
    "urls": ["/w?page=1", "/w?page=2"], "paging": {"hasMore": false}},
  {"name": "a cursor beside an empty next cursor",
    "answers": [{"res": {"cursor": "c1", "next_cursor": null}}],
    "urls": ["/w"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "a link to another origin",
    "answers": [{"res": {"next": "https://other.test/w?page=2"}}],
    "urls": ["/w"],
    "paging": {"next": null, "foreign": "https://other.test/w?page=2",
      "hasMore": false, "unreachable": true}},
  {"name": "a URL for the next page",
    "answers": [{"res": {"next_page": "http://api.test/w?page=2"}}, {"res": {"next_page": null}}],
    "urls": ["/w", "/w?page=2"], "paging": {"next": null, "nextPage": null, "hasMore": false}},
  {"name": "a path for the next page",
    "answers": [{"res": {"nextPage": "/w?after=2"}}, {"res": {"nextPage": ""}}],
    "urls": ["/w", "/w?after=2"], "paging": {"next": null, "nextPage": null, "hasMore": false}},
  {"name": "a page number where a next is a link", "options": {"next": "url"},
    "answers": [{"res": {"next_page": "2"}}, {"res": {}}],
    "urls": ["/w", "/w?page=2"], "paging": {"next": null, "hasMore": false}},
  {"name": "a next that is a page number", "query": ["page"],
    "answers": [{"res": {"next": 2}}, {"res": {"next": "3"}}, {"res": {"next": null}}],
    "urls": ["/w?page=1", "/w?page=2", "/w?page=3"],
    "paging": {"cursor": null, "nextPage": null, "hasMore": false}},
  {"name": "a page number at another path", "page": {"next": "body.meta.next"}, "query": ["page"],
    "answers": [{"res": {"meta": {"next": 2}}}, {"res": {"meta": {"next": null}}}],
    "urls": ["/w?page=1", "/w?page=2"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "a number on a route that takes a cursor", "query": ["cursor", "page"],
    "answers": [{"res": {"next": 2}}, {"res": {"next": null}}],
    "urls": ["/w?page=1", "/w?cursor=2"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "a number the option reads as a cursor", "options": {"next": "cursor"}, "query": ["page"],
    "answers": [{"res": {"next": 2}}, {"res": {"next": null}}],
    "urls": ["/w?page=1", "/w?cursor=2"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "a link inside a next",
    "answers": [{"res": {"next": {"href": "?after=2"}}}, {"res": {"next": {"url": "/w?after=3"}}},
      {"res": {"next": {"page": 4}}}],
    "urls": ["/w", "/w?after=2", "/w?after=3"],
    "paging": {"next": null, "cursor": null, "hasMore": false}},
  {"name": "a link inside an object at another path", "page": {"next": "body._links.next"},
    "answers": [{"res": {"_links": {"next": {"href": "?page=2"}}}}, {"res": {"_links": {}}}],
    "urls": ["/w", "/w?page=2"], "paging": {"next": null, "cursor": null, "hasMore": false}},
  {"name": "a next that is a flag", "query": ["page"],
    "answers": [{"res": {"next": true}}, {"res": {"next": false}}],
    "urls": ["/w?page=1", "/w?page=2"], "paging": {"cursor": null, "nextPage": null, "hasMore": false}},
  {"name": "a flag where the cursor belongs", "page": {"cursor": "body.meta.after"},
    "answers": [{"res": {"meta": {"after": true}}}],
    "urls": ["/w"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "an object where a cursor goes in the query", "query": ["cursor"],
    "answers": [{"res": {"next_cursor": {"id": 5}}}],
    "urls": ["/w"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "an object where a cursor goes in the body", "fields": ["about", "cursor"],
    "body": {"about": "x"},
    "answers": [{"res": {"next_cursor": {"id": 5}}}, {"res": {"next_cursor": [6]}},
      {"res": {"next_cursor": {}}}],
    "urls": ["/w", "/w", "/w"], "paging": {"cursor": null, "hasMore": false},
    "bodies": [{"about": "x"}, {"about": "x", "cursor": {"id": 5}}, {"about": "x", "cursor": [6]}]},
  {"name": "a page count", "query": ["page"],
    "answers": [{"res": {"totalPages": 3}}, {"res": {"totalPages": 3}}, {"res": {"totalPages": 3}}],
    "urls": ["/w?page=1", "/w?page=2", "/w?page=3"],
    "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a page count at another path", "page": {"pages": "body.meta.of"}, "fields": ["page"],
    "answers": [{"res": {"total_pages": 1, "meta": {"of": "3"}}}, {"res": {"total_pages": 9, "meta": {}}}],
    "urls": ["/w", "/w"], "paging": {"nextPage": null, "hasMore": false},
    "bodies": [{"page": 1}, {"page": 2}]},
  {"name": "a page size and a total", "page": {"total": "body.total"}, "query": ["page"],
    "options": {"startPage": 5}, "answers": [{"res": {"pages": [3], "limit": 2, "total": 4}},
      {"res": {"pages": [3], "limit": 2, "total": 4}}],
    "urls": ["/w?page=5", "/w?page=6"], "paging": {"totalCount": 4, "nextPage": null, "hasMore": false}},
  {"name": "a page size at another path", "page": {"size": "body.meta.size"}, "query": ["page"],
    "answers": [{"res": {"meta": {"size": 2}}, "headers": {"x-total-count": "3"}},
      {"res": {"meta": {"size": 2}}, "headers": {"x-total-count": "3"}}],
    "urls": ["/w?page=1", "/w?page=2"], "paging": {"totalCount": 3, "nextPage": null, "hasMore": false}},
  {"name": "a page size that only the request states", "options": {"limit": 2}, "query": ["page"],
    "answers": [{"res": {"size": 2}, "headers": {"x-total-count": "3"}}],
    "urls": ["/w?limit=2&page=1"], "paging": {"totalCount": 3, "nextPage": null, "hasMore": false}},
  {"name": "a page size of 0", "query": ["page"],
    "answers": [{"res": {"pageSize": 0}, "headers": {"x-total-count": "3"}}],
    "urls": ["/w?page=1"], "paging": {"totalCount": 3, "nextPage": null, "hasMore": false}},
  {"name": "an empty page before the last", "page": {"pages": "headers.x-pages"}, "query": ["page"],
    "answers": [{"res": [1], "headers": {"x-pages": "3"}}, {"res": [], "headers": {"x-pages": "3"}}],
    "urls": ["/w?page=1", "/w?page=2"],
    "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a next link whose URL holds a comma", "query": ["page"],
    "answers": [{"res": {"id": 3}, "headers": {"link": "</w,x?page=2>; rel=next"}}, {"res": {"id": 3}}],
    "urls": ["/w?page=1", "/w,x?page=2"], "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a next page given as an object", "query": ["page"],
    "answers": [{"res": {"next_page": {"offset": "b", "path": "/w?offset=b", "uri": "http://api.test/w?offset=b"}}},
      {"res": {"nextPage": {"href": "/w?offset=c"}}}, {"res": {"next_page": null}}],
    "urls": ["/w?page=1", "/w?offset=b", "/w?offset=c"],
    "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a next object that holds a uri, and one without a link", "query": ["page"],
    "answers": [{"res": {"next": {"uri": "/w?after=2"}}}, {"res": {"next_page": {"offset": "c"}}}],
    "urls": ["/w?page=1", "/w?after=2"], "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a page count beside a link that is not next", "query": ["page"],
    "answers": [{"res": {"last_page": 3}, "headers": {"link": "</w?page=1>; rel=prev"}}],
    "urls": ["/w?page=1"], "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a page count beside an empty header", "query": ["page"],
    "answers": [{"res": {"pageCount": 3}, "headers": {"x-next-page": ""}}],
    "urls": ["/w?page=1"], "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a page count beside a next of null", "query": ["page"],
    "answers": [{"res": {"totalPages": 3, "next": null}}],
    "urls": ["/w?page=1"], "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a page count beside a flag the model names", "page": {"more": "body.meta.more"},
    "query": ["page"], "answers": [{"res": {"totalPages": 3}}],
    "urls": ["/w?page=1"], "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a page count on a route that takes no page",
    "answers": [{"res": {"totalPages": 3}}],
    "urls": ["/w"], "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a page count from page 0", "page": {"pages": "headers.x-pages"}, "query": ["page"],
    "options": {"startPage": 0}, "answers": [{"res": [1, 2], "headers": {"x-pages": "3"}},
      {"res": [3, 4], "headers": {"x-pages": "3"}}, {"res": [5], "headers": {"x-pages": "3"}}],
    "urls": ["/w?page=0", "/w?page=1", "/w?page=2"],
    "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "the next page by its header from page 0", "query": ["page"], "options": {"startPage": 0},
    "answers": [{"res": [1, 2], "headers": {"x-next-page": "1"}},
      {"res": [3, 4], "headers": {"x-next-page": "2"}}, {"res": [5], "headers": {"x-next-page": ""}}],
    "urls": ["/w?page=0", "/w?page=1", "/w?page=2"], "paging": {"nextPage": null, "hasMore": false}},
  {"name": "a cursor under the name the model records", "query": ["marker"],
    "page": {"cursor": "body.next_marker", "param": {"cursor": "marker"}},
    "answers": [{"res": {"next_marker": "m2"}}, {"res": {"next_marker": ""}}],
    "urls": ["/w", "/w?marker=m2"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "a page number and a size under the names the model records", "options": {"limit": 2},
    "query": ["pageNumber", "perPage"],
    "page": {"param": {"page": "pageNumber", "limit": "perPage"}, "start": 0},
    "answers": [{"res": {"totalPages": 2}}, {"res": {"totalPages": 2}}],
    "urls": ["/w?pageNumber=0&perPage=2", "/w?pageNumber=1&perPage=2"],
    "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a name an option sets over the one the model records", "query": ["after", "marker"],
    "options": {"cursorParam": "after"},
    "page": {"cursor": "body.next_marker", "param": {"cursor": "marker"}},
    "answers": [{"res": {"next_marker": "m2"}}, {"res": {"next_marker": null}}],
    "urls": ["/w", "/w?after=m2"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "a first page an option sets over the one the model records", "query": ["page"],
    "options": {"startPage": 1}, "page": {"start": 0}, "answers": [{"res": {"totalPages": 1}}],
    "urls": ["/w?page=1"], "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
  {"name": "a place whose name holds a dot", "page": {"next": "body.@odata.nextLink"},
    "answers": [{"res": {"@odata.nextLink": "http://api.test/w?skip=2"}}, {"res": {}}],
    "urls": ["/w", "/w?skip=2"], "paging": {"next": null, "hasMore": false}},
  {"name": "a place inside another whose name holds a dot", "page": {"cursor": "body.meta.next.id"},
    "query": ["cursor"], "answers": [{"res": {"meta": {"next.id": "c2"}}}, {"res": {"meta": {}}}],
    "urls": ["/w", "/w?cursor=c2"], "paging": {"cursor": null, "hasMore": false}},
  {"name": "a first page an option sets on a route that declares no page", "options": {"startPage": 1},
    "answers": [{"res": {"next_page": 2}}, {"res": {}}],
    "urls": ["/w?page=1", "/w?page=2"], "paging": {"nextPage": null, "hasMore": false}},
  {"name": "a first page an option sets on a route that takes a cursor", "options": {"startPage": 1},
    "query": ["cursor"], "answers": [{"res": {}}], "urls": ["/w"],
    "paging": {"cursor": null, "hasMore": false}},
  {"name": "GraphQL cursors", "vars": ["after"], "body": {"query": "q"},
    "answers": [{"res": {"data": {"w": {"pageInfo": {"endCursor": "c2", "hasNextPage": true}}}}},
      {"res": {"data": {"w": {"pageInfo": {"endCursor": "c3", "hasNextPage": false}}}}}],
    "urls": ["/w", "/w"], "paging": {"cursor": "c3", "hasMore": false, "unreachable": null},
    "bodies": [{"query": "q", "variables": {}}, {"query": "q", "variables": {"after": "c2"}}]},
  {"name": "a null GraphQL cursor", "vars": ["after"], "body": {"query": "q"},
    "answers": [{"res": {"data": {"w": {"pageInfo": {"endCursor": null}}}}}],
    "urls": ["/w"], "paging": {"cursor": null, "hasMore": false, "unreachable": null}},
  {"name": "a GraphQL cursor without its variable", "vars": [], "body": {"query": "q"},
    "answers": [{"res": {"data": {"w": {"pageInfo": {"endCursor": "c2", "hasNextPage": true}}}}}],
    "urls": ["/w"], "paging": {"cursor": "c2", "hasMore": false, "unreachable": true}}
]
''');

// A point as the generated config writes it.
Map<String, dynamic> _pagingPoint(Map c) => null != c['vars']
    ? {
        'kind': 'graphql',
        'method': 'POST',
        'graphql': {
          'vars': [
            for (final name in c['vars']) {'name': name}
          ],
          'page': {
            'connpath': 'data.w',
            'cursor': 'pageInfo.endCursor',
            'more': 'pageInfo.hasNextPage',
          },
        },
      }
    : {
        'kind': 'http',
        'method': null == c['fields'] ? 'GET' : 'POST',
        'args': {
          'query': [
            for (final name in c['query'] ?? const [])
              {'name': name, 'orig': name, 'kind': 'query'}
          ],
        },
        'fields': c['fields'],
        'transform': {
          'res': '`body.items`',
          'page': {
            for (final entry in ((c['page'] ?? const {}) as Map).entries)
              entry.key: entry.value is String ? '`${entry.value}`' : entry.value
          },
        },
      };

void tests() {
  describe('feature', () {
    test('at least the test feature is present', (t) {
      equal(true, hasFeature('test'));
    });

    // --- netsim -------------------------------------------------------------
    if (hasFeature('netsim')) {
      describe('netsim', () {
        test('fixed latency then delegate', (t) async {
          final clock = makeClock();
          final h = makeClient(features: [
            {'name': 'netsim', 'options': {'latency': 250, 'sleep': clock.sleep}}
          ]);
          final res = await h.op({'op': 'load', 'ctrl': {'explain': {}}});
          equal(true, res['ok']);
          equal(250, clock.time);
          equal(1, h.client.track['netsim']['calls']);
        });

        test('ranged latency samples within [min,max)', (t) async {
          final clock = makeClock();
          final h = makeClient(features: [
            {
              'name': 'netsim',
              'options': {
                'latency': {'min': 100, 'max': 300},
                'seed': 7,
                'sleep': clock.sleep
              }
            }
          ]);
          await h.op({'op': 'load'});
          ok(clock.time >= 100 && clock.time < 300,
              'latency in range, got ' + clock.time.toString());
        });

        test('equal min/max latency is exact', (t) async {
          final clock = makeClock();
          final h = makeClient(features: [
            {
              'name': 'netsim',
              'options': {
                'latency': {'min': 50, 'max': 50},
                'sleep': clock.sleep
              }
            }
          ]);
          await h.op({'op': 'load'});
          equal(50, clock.time);
        });

        test('failTimes returns a retryable status', (t) async {
          final h = makeClient(features: [
            {'name': 'netsim', 'options': {'failTimes': 2, 'failStatus': 503}}
          ]);
          equal(503, (await h.op({'op': 'load'}))['result'].status);
          equal(503, (await h.op({'op': 'load'}))['result'].status);
          equal(true, (await h.op({'op': 'load'}))['ok']);
        });

        test('failEvery fails every Nth call', (t) async {
          final h = makeClient(features: [
            {'name': 'netsim', 'options': {'failEvery': 2}}
          ]);
          equal(true, (await h.op({'op': 'load'}))['ok']);
          equal(false, (await h.op({'op': 'load'}))['ok']);
          equal(true, (await h.op({'op': 'load'}))['ok']);
        });

        test('failRate with a seed is deterministic', (t) async {
          final h = makeClient(features: [
            {'name': 'netsim', 'options': {'failRate': 1, 'seed': 5}}
          ]);
          equal(false, (await h.op({'op': 'load'}))['ok']);
        });

        test('errorTimes throws a connection error', (t) async {
          final h = makeClient(features: [
            {'name': 'netsim', 'options': {'errorTimes': 1}}
          ]);
          equal('netsim_conn', errcode((await h.op({'op': 'load'}))['error']));
        });

        test('offline fails every call', (t) async {
          final h = makeClient(features: [
            {'name': 'netsim', 'options': {'offline': true}}
          ]);
          equal('netsim_offline', errcode((await h.op({'op': 'load'}))['error']));
        });

        test('keeps the last max records', (t) async {
          for (final (records, kept, options) in _maxCases) {
            final h = makeClient(features: [
              {
                'name': 'netsim',
                'options': {'errorTimes': 1, 'failTimes': 2, ...options}
              }
            ]);
            for (var i = 0; i < records; i++) {
              await h.op({'op': 'load'});
            }
            final track = h.client.track['netsim'];
            final List applied = track['applied'];
            deepEqual([records, kept], [track['calls'], applied.length]);
            equal(0 < kept ? 503 : null,
                applied.isEmpty ? null : applied[0]['failStatus'],
                'the oldest record went first');
          }
        });

        test('rateLimitTimes returns 429 + Retry-After', (t) async {
          final h = makeClient(features: [
            {'name': 'netsim', 'options': {'rateLimitTimes': 1, 'retryAfter': 3}}
          ]);
          final res = await h.op({'op': 'load'});
          equal(429, res['result'].status);
          equal('3', res['result'].headers['retry-after']);
        });
      });
    }

    // --- retry --------------------------------------------------------------
    if (hasFeature('retry')) {
      describe('retry', () {
        test('retries transient failures then succeeds', (t) async {
          // Drives netsim as the simulated network: runnable only when this
          // SDK was generated with it (the harness skips absent features).
          if (!hasFeature('netsim')) {
            t.skip('this SDK was generated without the netsim feature');
            return;
          }
          final clock = makeClock();
          final h = makeClient(features: [
            {'name': 'netsim', 'options': {'failTimes': 2, 'failStatus': 503}},
            {
              'name': 'retry',
              'options': {
                'retries': 3,
                'minDelay': 10,
                'jitter': false,
                'sleep': clock.sleep
              }
            },
          ]);
          equal(true, (await h.op({'op': 'load'}))['ok']);
          equal(2, h.client.track['retry']['attempts']);
        });

        test('gives up after the budget', (t) async {
          // Drives netsim as the simulated network: runnable only when this
          // SDK was generated with it (the harness skips absent features).
          if (!hasFeature('netsim')) {
            t.skip('this SDK was generated without the netsim feature');
            return;
          }
          final clock = makeClock();
          final h = makeClient(features: [
            {'name': 'netsim', 'options': {'failTimes': 9, 'failStatus': 500}},
            {
              'name': 'retry',
              'options': {
                'retries': 2,
                'minDelay': 1,
                'jitter': false,
                'sleep': clock.sleep
              }
            },
          ]);
          equal(500, (await h.op({'op': 'load'}))['result'].status);
        });

        test('does not retry a non-retryable status', (t) async {
          final rec = recordingServer((n, f) => makeResponse(404));
          final h = makeClient(features: [
            {'name': 'retry', 'options': {'retries': 3, 'minDelay': 0}}
          ], server: rec.server);
          await h.op({'op': 'load'});
          equal(1, rec.calls.length);
        });

        test('retries a thrown transport error then rethrows when exhausted',
            (t) async {
          final clock = makeClock();
          var n = 0;
          server(dynamic c, dynamic u, dynamic f) {
            n++;
            throw StateError('boom');
          }

          final h = makeClient(features: [
            {
              'name': 'retry',
              'options': {
                'retries': 2,
                'minDelay': 1,
                'jitter': false,
                'sleep': clock.sleep
              }
            }
          ], server: server);
          final res = await h.op({'op': 'load'});
          equal(false, res['ok']);
          equal(3, n);
        });

        test('honours a server Retry-After', (t) async {
          // Drives netsim as the simulated network: runnable only when this
          // SDK was generated with it (the harness skips absent features).
          if (!hasFeature('netsim')) {
            t.skip('this SDK was generated without the netsim feature');
            return;
          }
          final clock = makeClock();
          final h = makeClient(features: [
            {'name': 'netsim', 'options': {'rateLimitTimes': 1, 'retryAfter': 2}},
            {
              'name': 'retry',
              'options': {
                'retries': 2,
                'minDelay': 10,
                'maxDelay': 60000,
                'jitter': false,
                'sleep': clock.sleep
              }
            },
          ]);
          equal(true, (await h.op({'op': 'load'}))['ok']);
          equal(2000, clock.time);
        });

        test('keeps the last max records', (t) async {
          for (final (records, kept, options) in _maxCases) {
            final clock = makeClock();
            final rec = recordingServer(
                (n, f) => makeResponse(n <= records ? 503 : 200, {}));
            final h = makeClient(features: [
              {
                'name': 'retry',
                'options': {
                  'retries': records,
                  'minDelay': 1,
                  'factor': 1,
                  'jitter': false,
                  'sleep': clock.sleep,
                  ...options
                }
              }
            ], server: rec.server);
            equal(true, (await h.op({'op': 'load'}))['ok']);
            final track = h.client.track['retry'];
            final List retries = track['retries'];
            deepEqual([records, kept], [track['attempts'], retries.length]);
            equal(0 < kept ? 2 : null,
                retries.isEmpty ? null : retries[0]['attempt'],
                'the oldest record went first');
          }
        });

        test('a refusal of the SDK\'s own is not repeated, a failure is', (t) async {
          Future<List<dynamic>> sent(String code, bool threw) async {
            final clock = makeClock();
            var calls = 0;
            final h = makeClient(features: [
              {
                'name': 'retry',
                'options': {
                  'retries': 2,
                  'minDelay': 1,
                  'jitter': false,
                  'sleep': clock.sleep
                }
              }
            ], server: (ctx, _url, _fetchdef) {
              calls++;
              final err = ctx.error(code, 'no answer');
              if (threw) {
                throw err;
              }
              return err;
            });
            equal(code, errcode((await h.op({'op': 'load'}))['error']));
            return [calls, h.client.track['retry']?['attempts'], clock.time];
          }

          for (final threw in [true, false]) {
            for (final code in [
              'fetch_getonly_block',
              'fetch_mode_block',
              'fetch_test_block',
              'request_aborted',
              'request_body_encode'
            ]) {
              deepEqual([1, null, 0], await sent(code, threw), '$code $threw');
            }
            for (final code in ['timeout', 'netsim_conn', '']) {
              deepEqual([3, 2, 3], await sent(code, threw), '$code $threw');
            }
          }
        });

        test('default jitter path still succeeds', (t) async {
          // Drives netsim as the simulated network: runnable only when this
          // SDK was generated with it (the harness skips absent features).
          if (!hasFeature('netsim')) {
            t.skip('this SDK was generated without the netsim feature');
            return;
          }
          final h = makeClient(features: [
            {'name': 'netsim', 'options': {'failTimes': 1}},
            {'name': 'retry', 'options': {'retries': 2, 'minDelay': 0}},
          ]);
          equal(true, (await h.op({'op': 'load'}))['ok']);
        });
      });
    }

    // --- timeout ------------------------------------------------------------
    if (hasFeature('timeout')) {
      describe('timeout', () {
        test('a slow request times out', (t) async {
          // Drives netsim as the simulated network: runnable only when this
          // SDK was generated with it (the harness skips absent features).
          if (!hasFeature('netsim')) {
            t.skip('this SDK was generated without the netsim feature');
            return;
          }
          final h = makeClient(features: [
            {'name': 'netsim', 'options': {'latency': 80}},
            {'name': 'timeout', 'options': {'ms': 10}},
          ]);
          final res = await h.op({'op': 'load'});
          equal('timeout', errcode(res['error']));
          equal(1, h.client.track['timeout']['count']);
        });

        test('a fast request passes through', (t) async {
          final h = makeClient(features: [
            {'name': 'timeout', 'options': {'ms': 1000}}
          ]);
          equal(true, (await h.op({'op': 'load'}))['ok']);
        });

        // The answer comes at once and its body never, or in time.
        test('a body that is late is held to the deadline', (t) async {
          final slow = recordingServer((n, f) {
            final res = makeResponse(200, {'id': 'w1'});
            return 1 < n
                ? res
                : {...res, 'json': () => Completer<dynamic>().future};
          });
          final h = makeClient(features: [
            {'name': 'timeout', 'options': {'ms': 30}}
          ], server: slow.server);
          equal('timeout', errcode((await h.op({'op': 'load'}))['error']));
          equal(1, h.client.track['timeout']['count']);
          final res = await h.op({'op': 'load'});
          deepEqual([true, {'id': 'w1'}], [res['ok'], res['data']]);

          if (!hasFeature('retry')) {
            return;
          }
          slow.calls.clear();
          final again = makeClient(features: [
            {'name': 'timeout', 'options': {'ms': 30}},
            {'name': 'retry', 'options': {'retries': 1, 'minDelay': 0}},
          ], server: slow.server);
          deepEqual({'id': 'w1'}, (await again.op({'op': 'load'}))['data']);
          equal(2, slow.calls.length);
        });

        test('a body that breaks off keeps its failure, and is read once',
            (t) async {
          var reads = 0;
          final h = makeClient(features: [
            {'name': 'timeout', 'options': {'ms': 5000}}
          ], server: (_ctx, _url, _fetchdef) => {
                ...makeResponse(200),
                'json': () {
                  reads++;
                  throw StateError('cut');
                },
              });
          final res = await h.utility.fetcher(
              h.rootctx, 'http://api.test/w', <String, dynamic>{});
          for (var i = 0; i < 2; i++) {
            dynamic failed;
            try {
              await res['json']();
            } catch (err) {
              failed = err;
            }
            ok(failed is StateError, '$failed');
          }
          equal(1, reads);
        });

        test('ms<=0 disables the timeout', (t) async {
          final h = makeClient(features: [
            {'name': 'timeout', 'options': {'ms': 0}}
          ]);
          equal(true, (await h.op({'op': 'load'}))['ok']);
        });
      });
    }

    // --- ratelimit ----------------------------------------------------------
    if (hasFeature('ratelimit')) {
      describe('ratelimit', () {
        test('throttles once the burst is spent', (t) async {
          final clock = makeClock();
          final h = makeClient(features: [
            {
              'name': 'ratelimit',
              'options': {
                'rate': 1,
                'burst': 2,
                'now': clock.now,
                'sleep': clock.sleep
              }
            }
          ]);
          await h.op({'op': 'load'});
          await h.op({'op': 'load'});
          await h.op({'op': 'load'});
          equal(1, h.client.track['ratelimit']['throttled']);
          ok(clock.time > 0);
        });

        test('burst defaults to rate and refills over time', (t) async {
          final clock = makeClock();
          final h = makeClient(features: [
            {
              'name': 'ratelimit',
              'options': {'rate': 2, 'now': clock.now, 'sleep': clock.sleep}
            }
          ]);
          await h.op({'op': 'load'});
          await h.op({'op': 'load'});
          clock.advance(1000); // refill
          await h.op({'op': 'load'});
          final rl = h.client.track['ratelimit'];
          equal(0, null == rl ? 0 : rl['throttled']);
        });
      });
    }

    // --- cache --------------------------------------------------------------
    if (hasFeature('cache')) {
      describe('cache', () {
        test('serves a repeated read from cache', (t) async {
          final rec = recordingServer();
          final h = makeClient(features: [
            {'name': 'cache', 'options': {'ttl': 10000}}
          ], server: rec.server);
          final a = await h.op({'op': 'load', 'path': '/w/1'});
          final b = await h.op({'op': 'load', 'path': '/w/1'});
          equal(1, rec.calls.length);
          deepEqual(a['data'], b['data']);
          equal(1, h.client.track['cache']['hit']);
        });

        test('does not cache non-GET', (t) async {
          final rec = recordingServer();
          final h = makeClient(features: [
            {'name': 'cache'}
          ], server: rec.server);
          await h.op({'op': 'create', 'path': '/w'});
          await h.op({'op': 'create', 'path': '/w'});
          equal(2, rec.calls.length);
        });

        test('does not cache a non-2xx (bypass)', (t) async {
          final rec = recordingServer((n, f) => makeResponse(500));
          final h = makeClient(features: [
            {'name': 'cache'}
          ], server: rec.server);
          await h.op({'op': 'load', 'path': '/w'});
          await h.op({'op': 'load', 'path': '/w'});
          equal(2, rec.calls.length);
          equal(2, h.client.track['cache']['bypass']);
        });

        test('re-fetches after the ttl', (t) async {
          final clock = makeClock();
          final rec = recordingServer();
          final h = makeClient(features: [
            {'name': 'cache', 'options': {'ttl': 1000, 'now': clock.now}}
          ], server: rec.server);
          await h.op({'op': 'load', 'path': '/w'});
          clock.advance(1500);
          await h.op({'op': 'load', 'path': '/w'});
          equal(2, rec.calls.length);
        });

        test('evicts the oldest entry past max', (t) async {
          final rec = recordingServer();
          final h = makeClient(features: [
            {'name': 'cache', 'options': {'ttl': 10000, 'max': 1}}
          ], server: rec.server);
          await h.op({'op': 'load', 'path': '/a'});
          await h.op({'op': 'load', 'path': '/b'}); // evicts /a
          await h.op({'op': 'load', 'path': '/a'}); // miss again
          equal(3, rec.calls.length);
        });

        test('each answer has a body of its own, and an entry holds one form of it',
            (t) async {
          const text =
              '{"id":"w1","list":[1,{"deep":true}],"part":1.5,"none":null}';
          final answers = <(dynamic, int)>[
            (makeTexted(text), text.length),
            (makeTexted('\uFEFF' + text), 1 + text.length),
            (
              makeResponse(200, {
                'id': 'w1',
                'list': [1, <String, dynamic>{'deep': true}],
                'part': 1.5,
                'none': null
              }),
              'not-used'.length + text.length
            ),
          ];
          for (final (answer, size) in answers) {
            final want = {
              'id': 'w1',
              'list': [1, {'deep': true}],
              'part': 1.5,
              'none': null
            };
            final rec = recordingServer((n, f) => answer);
            final h = makeClient(features: [
              {'name': 'cache', 'options': {'ttl': 10000}}
            ], server: rec.server);
            for (final which in ['the miss', 'a hit', 'a later hit']) {
              final res = await h.op({'op': 'load', 'path': '/w/1'});
              final data = res['data'];
              deepEqual(want, data, which + ' has a change made to an answer before it');
              ok(identical(data, await res['ctx'].response.json()),
                  which + ' gives another body at each read');
              data['list'][1]['deep'] = 'changed';
              data['id'] = 'changed';
            }
            deepEqual([1, size],
                [rec.calls.length, (h.feature('cache') as dynamic).held]);
          }
        });

        test('a max of zero or below stores nothing', (t) async {
          for (final max in [0, -1]) {
            final rec = recordingServer((n, f) => makeTexted('"$n"'));
            final h = makeClient(features: [
              {'name': 'cache', 'options': {'max': max}}
            ], server: rec.server);
            for (final read in ['1', '2']) {
              equal(read, (await h.op({'op': 'load'}))['data']);
            }
            deepEqual({'hit': 0, 'miss': 0, 'bypass': 2}, h.client.track['cache'],
                'max $max');
            equal(0, (h.feature('cache') as dynamic).held);
          }
        });

        test('size.max bounds the text of the whole store', (t) async {
          const sizes = {'/a': 40, '/b': 40, '/c': 40, '/large': 90, '/over': 101};
          var calls = 0;
          final h = makeClient(features: [
            {
              'name': 'cache',
              'options': {
                'ttl': 10000,
                'size': {'max': 100}
              }
            }
          ], server: (_ctx, url, _fetchdef) {
            calls++;
            final path = url.toString().substring(url.toString().lastIndexOf('/'));
            return makeTexted('"' + 'x' * (sizes[path]! - 2) + '"');
          });
          const steps = [
            ('/a', 1, 40), ('/b', 2, 80),
            // The oldest goes, and the two newest stay.
            ('/c', 3, 80), ('/b', 3, 80), ('/c', 3, 80),
            // Longer than the bound by itself: handed on whole, and nothing goes.
            ('/over', 4, 80), ('/b', 4, 80),
            ('/large', 5, 90), ('/large', 5, 90), ('/b', 6, 40),
          ];
          for (final (path, count, total) in steps) {
            final res = await h.op({'op': 'load', 'path': path});
            equal(sizes[path]! - 2, res['data'].length);
            deepEqual([path, count, total],
                [path, calls, (h.feature('cache') as dynamic).held]);
          }
          equal(1, h.client.track['cache']['bypass']);
        });

        test('an entry gives its text back', (t) async {
          final clock = makeClock();
          final rec = recordingServer(
              (n, f) => 9 == n ? makeResponse(500) : makeTexted('"$n"'));
          final h = makeClient(features: [
            {
              'name': 'cache',
              'options': {'ttl': 10000, 'max': 2, 'now': clock.now}
            }
          ], server: rec.server);
          const steps = [
            ('load', '/a', 0, 3),
            ('load', '/a', 20000, 3), // replaces the expired one
            ('load', '/b', 0, 6),
            ('load', '/c', 0, 6), // evicts /a
            ('update', '/b', 0, 3),
            ('update', '/c', 0, 0),
            ('load', '/d', 0, 3),
            ('load', '/e', 20000, 6),
            ('load', '/d', 0, 3), // expired, and the read then failed
          ];
          for (final (op, path, wait, total) in steps) {
            clock.advance(wait);
            await h.op({'op': op, 'path': path});
            deepEqual([op, path, total],
                [op, path, (h.feature('cache') as dynamic).held]);
          }
        });

        test('a header written anew for each call stays out of the key', (t) async {
          // A feature, the names it gives its headers, and a header of the caller's.
          final cases = <(String, Map<String, dynamic>, String)>[
            ('clienttrack', {}, 'X-Client-Id'),
            ('clienttrack', {'request': 'X-Call'}, 'X-Request-Id'),
            ('telemetry', {}, 'X-Mine'),
            ('telemetry', {'trace': 'X-A', 'span': 'X-B', 'parent': 'X-C'}, 'traceparent'),
          ].where((c) => hasFeature(c.$1)).toList();
          if (cases.isEmpty) {
            t.skip('this SDK was generated without clienttrack and telemetry');
            return;
          }
          for (final (name, headers, own) in cases) {
            final rec = recordingServer();
            final h = makeClient(features: [
              {'name': 'cache', 'options': {'ttl': 10000}},
              {'name': name, 'options': {'headers': headers}},
            ], server: rec.server);
            await h.ready();
            final sent = <int>[];
            for (final mine in [null, null, 'a', 'b', 'b']) {
              await h.op({
                'op': 'load',
                'path': '/w/1',
                'headers': {if (null != mine) own: mine}
              });
              sent.add(rec.calls.length);
            }
            deepEqual([1, 1, 2, 3, 3], sent, '$name $own');
          }
        });

        test('idempotency keys keep two equal writes apart', (t) async {
          if (!hasFeature('idempotency')) {
            t.skip('this SDK was generated without the idempotency feature');
            return;
          }
          final rec = recordingServer();
          final h = makeClient(features: [
            {
              'name': 'cache',
              'options': {
                'methods': ['GET', 'POST']
              }
            },
            {'name': 'idempotency'},
          ], server: rec.server);
          await h.op({'op': 'create', 'path': '/w'});
          await h.op({'op': 'create', 'path': '/w'});
          equal(2, rec.calls.length);
        });

        test('a body that declares another type than JSON passes by, unread',
            (t) async {
          final sent = <Map<String, dynamic>>[];
          final rec = recordingServer((n, f) {
            final res = makeResponse(200, null, {'content-type': 'audio/wav'});
            res['body'] = 'RIFF';
            sent.add(res);
            return res;
          });
          final h = makeClient(features: [
            {'name': 'cache'}
          ], server: rec.server);
          final a = await h.op({'op': 'load', 'path': '/w/1/audio'});
          final b = await h.op({'op': 'load', 'path': '/w/1/audio'});
          equal(2, rec.calls.length, 'the body was stored');
          ok(identical(sent[0]['json'], a['ctx'].response.jsonFn),
              'the cache handed on a copy it had read');
          ok(identical(sent[1]['json'], b['ctx'].response.jsonFn));
          equal(2, h.client.track['cache']['bypass']);
        });
      });
    }

    // --- idempotency ----------------------------------------------------------
    if (hasFeature('idempotency')) {
      describe('idempotency', () {
        test('adds a key to mutating ops', (t) async {
          final rec = recordingServer();
          final h = makeClient(features: [
            {'name': 'idempotency'}
          ], server: rec.server);
          await h.op({'op': 'create', 'path': '/w'});
          ok(null != _hdr(rec, 0, 'Idempotency-Key'));
        });

        test('adds a key based on HTTP method', (t) async {
          final rec = recordingServer();
          final h = makeClient(features: [
            {'name': 'idempotency'}
          ], server: rec.server);
          await h.op({'op': 'act', 'method': 'PUT', 'path': '/w'});
          ok(null != _hdr(rec, 0, 'Idempotency-Key'));
        });

        test('leaves reads untouched', (t) async {
          final rec = recordingServer();
          final h = makeClient(features: [
            {'name': 'idempotency'}
          ], server: rec.server);
          await h.op({'op': 'load', 'path': '/w/1'});
          equal(null, _hdr(rec, 0, 'Idempotency-Key'));
        });

        test('preserves a caller key and honours a custom header', (t) async {
          final rec = recordingServer();
          final h = makeClient(features: [
            {'name': 'idempotency', 'options': {'header': 'X-Idem'}}
          ], server: rec.server);
          await h.op({
            'op': 'create',
            'path': '/w',
            'headers': {'X-Idem': 'caller-1'}
          });
          equal('caller-1', _hdr(rec, 0, 'X-Idem'));
        });
      });
    }

    // --- rbac ---------------------------------------------------------------
    if (hasFeature('rbac')) {
      describe('rbac', () {
        test('denies before any call', (t) async {
          final rec = recordingServer();
          final h = makeClient(features: [
            {
              'name': 'rbac',
              'options': {
                'rules': {'widget.remove': 'admin'},
                'permissions': []
              }
            }
          ], server: rec.server);
          final res = await h.op({'op': 'remove', 'path': '/w/1'});
          equal('rbac_denied', errcode(res['error']));
          equal(0, rec.calls.length);
          equal(1, h.client.track['rbac']['denied']);
        });

        test('allows a held permission', (t) async {
          final h = makeClient(features: [
            {
              'name': 'rbac',
              'options': {
                'rules': {'widget.remove': 'admin'},
                'permissions': ['admin']
              }
            }
          ]);
          equal(true, (await h.op({'op': 'remove', 'path': '/w/1'}))['ok']);
        });

        test('rule by op name and wildcard grant', (t) async {
          final h = makeClient(features: [
            {
              'name': 'rbac',
              'options': {
                'rules': {'load': 'read'},
                'permissions': ['*']
              }
            }
          ]);
          equal(true, (await h.op({'op': 'load'}))['ok']);
        });

        test('no rule allows by default; deny:true blocks', (t) async {
          final allow = makeClient(features: [
            {'name': 'rbac', 'options': {'permissions': []}}
          ]);
          equal(true, (await allow.op({'op': 'load'}))['ok']);
          final deny = makeClient(features: [
            {'name': 'rbac', 'options': {'deny': true, 'permissions': []}}
          ]);
          equal('rbac_denied', errcode((await deny.op({'op': 'load'}))['error']));
        });
      });
    }

    // --- metrics ------------------------------------------------------------
    if (hasFeature('metrics')) {
      describe('metrics', () {
        test('counts ok and err per op', (t) async {
          // Drives netsim as the simulated network: runnable only when this
          // SDK was generated with it (the harness skips absent features).
          if (!hasFeature('netsim')) {
            t.skip('this SDK was generated without the netsim feature');
            return;
          }
          final h = makeClient(features: [
            {'name': 'netsim', 'options': {'failTimes': 1, 'failStatus': 500}},
            {'name': 'metrics', 'options': {}},
          ]);
          await h.op({'op': 'load'});
          await h.op({'op': 'load'});
          await h.op({'op': 'list'});
          final m = h.client.track['metrics'];
          equal(3, m['total']['count']);
          equal(2, m['total']['ok']);
          equal(1, m['total']['err']);
          equal(2, m['ops']['widget.load']['count']);
        });
      });
    }

    // --- telemetry ----------------------------------------------------------
    if (hasFeature('telemetry')) {
      describe('telemetry', () {
        test('opens spans and propagates trace headers', (t) async {
          final rec = recordingServer();
          final spans = [];
          final h = makeClient(features: [
            {
              'name': 'telemetry',
              'options': {'exporter': (s) => spans.add(s)}
            }
          ], server: rec.server);
          final res = await h.op({'op': 'load'});
          equal(true, res['ok']);
          equal(1, h.client.track['telemetry']['spans'].length);
          equal(1, spans.length);
          equal(_hdr(rec, 0, 'X-Trace-Id'),
              h.client.track['telemetry']['spans'][0]['traceId']);
          ok(RegExp(r'^00-.+-.+-01$')
              .hasMatch(_hdr(rec, 0, 'traceparent').toString()));
        });

        test('keeps the last max spans', (t) async {
          for (final (records, kept, options) in _maxCases) {
            var exported = 0;
            final h = makeClient(features: [
              {
                'name': 'telemetry',
                'options': {'exporter': (_span) => exported++, ...options}
              }
            ]);
            for (var i = 1; i <= records; i++) {
              await h.op({'op': 'load', 'entity': 'w$i'});
            }
            final track = h.client.track['telemetry'];
            final List spans = track['spans'];
            deepEqual([records, kept, 0], [exported, spans.length, track['active']]);
            equal(0 < kept ? 'w2.load' : null, spans.isEmpty ? null : spans[0]['name'],
                'the oldest span went first');
          }
        });

        test('records a failed span on error', (t) async {
          // Drives netsim as the simulated network: runnable only when this
          // SDK was generated with it (the harness skips absent features).
          if (!hasFeature('netsim')) {
            t.skip('this SDK was generated without the netsim feature');
            return;
          }
          final h = makeClient(features: [
            {'name': 'netsim', 'options': {'failTimes': 1, 'failStatus': 500}},
            {'name': 'telemetry', 'options': {}},
          ]);
          await h.op({'op': 'load'});
          equal(false, h.client.track['telemetry']['spans'][0]['ok']);
        });
      });
    }

    // --- debug --------------------------------------------------------------
    if (hasFeature('debug')) {
      describe('debug', () {
        test('captures a redacted trace and honours onEntry + max', (t) async {
          final seen = [];
          final h = makeClient(features: [
            {
              'name': 'debug',
              'options': {'max': 1, 'onEntry': (e) => seen.add(e)}
            }
          ]);
          await h.op({
            'op': 'load',
            'headers': {'authorization': 'Bearer secret'}
          });
          await h.op({'op': 'list'});
          final entries = h.client.track['debug']['entries'];
          equal(1, entries.length); // ring buffer capped at max
          equal(2, seen.length);
          equal('[redacted]', seen[0]['headers']['authorization']);
        });

        test('a max of zero or below keeps nothing', (t) async {
          for (final max in [0, -1]) {
            var seen = 0;
            final h = makeClient(features: [
              {
                'name': 'debug',
                'options': {'max': max, 'onEntry': (_e) => seen++}
              }
            ]);
            await h.op({'op': 'load'});
            await h.op({'op': 'list'});
            deepEqual([0, 2], [h.client.track['debug']['entries'].length, seen],
                'max $max');
          }
        });

        test('captures failures', (t) async {
          // Drives netsim as the simulated network: runnable only when this
          // SDK was generated with it (the harness skips absent features).
          if (!hasFeature('netsim')) {
            t.skip('this SDK was generated without the netsim feature');
            return;
          }
          final h = makeClient(features: [
            {'name': 'netsim', 'options': {'failTimes': 1, 'failStatus': 500}},
            {'name': 'debug', 'options': {}},
          ]);
          await h.op({'op': 'load'});
          equal(false, h.client.track['debug']['entries'][0]['ok']);
        });
      });
    }

    // --- audit --------------------------------------------------------------
    if (hasFeature('audit')) {
      describe('audit', () {
        test('a max of zero or below keeps nothing', (t) async {
          for (final max in [0, -1]) {
            var seen = 0;
            final h = makeClient(features: [
              {
                'name': 'audit',
                'options': {'max': max, 'sink': (_r) => seen++}
              }
            ]);
            await h.op({'op': 'load'});
            await h.op({'op': 'list'});
            deepEqual([0, 2], [h.client.track['audit']['records'].length, seen],
                'max $max');
          }
        });

        test('one record per op with sink + actor', (t) async {
          // Drives netsim as the simulated network: runnable only when this
          // SDK was generated with it (the harness skips absent features).
          if (!hasFeature('netsim')) {
            t.skip('this SDK was generated without the netsim feature');
            return;
          }
          final sink = [];
          final h = makeClient(features: [
            {'name': 'netsim', 'options': {'failTimes': 1, 'failStatus': 500}},
            {
              'name': 'audit',
              'options': {'actor': 'svc', 'sink': (r) => sink.add(r), 'max': 5}
            },
          ]);
          await h.op({'op': 'remove', 'path': '/w/1'});
          await h.op({
            'op': 'load',
            'ctrl': {'actor': 'per-call'}
          });
          final recs = h.client.track['audit']['records'];
          equal(2, recs.length);
          equal('error', recs[0]['outcome']);
          equal('svc', recs[0]['actor']);
          equal('per-call', recs[1]['actor']);
          equal(2, sink.length);
        });
      });
    }

    // --- clienttrack ----------------------------------------------------------
    if (hasFeature('clienttrack')) {
      describe('clienttrack', () {
        test('stable client id, unique request ids, UA', (t) async {
          final rec = recordingServer();
          final h = makeClient(features: [
            {
              'name': 'clienttrack',
              'options': {'clientName': 'Acme', 'clientVersion': '2.0.0'}
            }
          ], server: rec.server);
          await h.ready();
          await h.op({'op': 'load'});
          await h.op({'op': 'load'});
          equal('Acme/2.0.0', _hdr(rec, 0, 'User-Agent'));
          equal(_hdr(rec, 0, 'X-Client-Id'), _hdr(rec, 1, 'X-Client-Id'));
          ok(_hdr(rec, 0, 'X-Request-Id') != _hdr(rec, 1, 'X-Request-Id'));
          equal(2, h.client.track['clienttrack']['requests']);
        });

        test('does not clobber a caller User-Agent', (t) async {
          final rec = recordingServer();
          final h = makeClient(features: [
            {'name': 'clienttrack'}
          ], server: rec.server);
          await h.ready();
          await h.op({
            'op': 'load',
            'headers': {'User-Agent': 'mine'}
          });
          equal('mine', _hdr(rec, 0, 'User-Agent'));
        });
      });
    }

    // --- paging ---------------------------------------------------------------
    if (hasFeature('paging')) {
      describe('paging', () {
        test('stamps page/limit and reads header signals', (t) async {
          final rec = recordingServer((n, f) => makeResponse(200, {
                'items': [1, 2]
              }, {
                'x-next-page': '2',
                'x-total-count': '5',
                'link': '</w?page=2>; rel="next"'
              }));
          final h = makeClient(features: [
            {'name': 'paging', 'options': {'limit': 2}}
          ], server: rec.server);
          final res = await h.op({
            'op': 'list',
            'path': '/w',
            'point': _pagingPoint({
              'query': ['page']
            })
          });
          ok(RegExp(r'[?&]page=1(&|$)').hasMatch(rec.calls[0]['url'].toString()));
          ok(RegExp(r'[?&]limit=2(&|$)').hasMatch(rec.calls[0]['url'].toString()));
          equal(2, res['result'].paging['nextPage']);
          equal(5, res['result'].paging['totalCount']);
          equal('/w?page=2', res['result'].paging['next']);
        });

        test('body cursor + explicit cursor request', (t) async {
          final rec = recordingServer(
              (n, f) => makeResponse(200, {'nextCursor': 'abc', 'hasMore': true}));
          final h = makeClient(features: [
            {'name': 'paging'}
          ], server: rec.server);
          final res = await h.op({
            'op': 'list',
            'path': '/w',
            'ctrl': <String, dynamic>{
              'paging': <String, dynamic>{'cursor': 'xyz'}
            }
          });
          ok(RegExp(r'[?&]cursor=xyz(&|$)')
              .hasMatch(rec.calls[0]['url'].toString()));
          equal('abc', res['result'].paging['cursor']);
          equal(true, res['result'].paging['hasMore']);
        });
      });
    }

    if (hasFeature('paging')) {
      describe('paging-cases', () {
        var walked = 0;
        for (final c in _pagingCases) {
          test(c['name'], (t) async {
            final List answers = c['answers'] ?? [c];
            final sent = [];
            final h = makeClient(features: [
              {'name': 'paging', 'options': c['options']}
            ], server: (_ctx, url, fetchdef) {
              sent.add([url, vs.clone(fetchdef['body'])]);
              final answer = answers[min(sent.length, answers.length) - 1];
              return makeResponse(200, answer['res'], answer['headers']);
            });
            final ctrl = <String, dynamic>{'paging': <String, dynamic>{}};
            for (var n = 1; n <= c['urls'].length; n++) {
              final point = _pagingPoint(c);
              final body = c['body'];
              await h.op({
                'op': 'list',
                'path': '/w',
                'method': point['method'],
                'point': point,
                'body': null == body ? null : Map<String, dynamic>.of(body),
                'ctrl': ctrl,
              });
              if (n < answers.length) {
                equal(true, ctrl['paging']['hasMore'], 'more after request $n');
              }
              if (n == answers.length) {
                for (final part in c['paging'].keys) {
                  deepEqual(c['paging'][part], ctrl['paging'][part], part);
                }
              }
            }
            deepEqual([for (final url in c['urls']) 'http://api.test$url'],
                [for (final call in sent) call[0]]);
            if (null != c['bodies']) {
              deepEqual(c['bodies'], [for (final call in sent) call[1]]);
            }
            walked++;
          });
        }

        test('every case is walked', (t) {
          print('paging: $walked case(s) walked');
          equal(_pagingCases.length, walked);
        });
      });
    }

    // --- streaming ------------------------------------------------------------
    if (hasFeature('streaming')) {
      describe('streaming', () {
        test('streams list items', (t) async {
          final clock = makeClock();
          final rec = recordingServer((n, f) => makeResponse(200, ['a', 'b', 'c']));
          final h = makeClient(features: [
            {
              'name': 'streaming',
              'options': {'chunkDelay': 5, 'sleep': clock.sleep}
            }
          ], server: rec.server);
          final res = await h.op({'op': 'list', 'path': '/w'});
          equal(true, res['result'].streaming);
          final seen = [];
          await for (final item in res['result'].stream()) {
            seen.add(item);
          }
          deepEqual(seen, ['a', 'b', 'c']);
          equal(15, clock.time);
        });

        test('batches with chunkSize', (t) async {
          final rec = recordingServer((n, f) => makeResponse(200, [1, 2, 3, 4, 5]));
          final h = makeClient(features: [
            {'name': 'streaming', 'options': {'chunkSize': 2}}
          ], server: rec.server);
          final res = await h.op({'op': 'list', 'path': '/w'});
          final batches = [];
          await for (final b in res['result'].stream()) {
            batches.add(b);
          }
          deepEqual(batches, [
            [1, 2],
            [3, 4],
            [5]
          ]);
        });
      });
    }

    // --- proxy ----------------------------------------------------------------
    if (hasFeature('proxy')) {
      describe('proxy', () {
        test('routes through the proxy and invokes an agent factory', (t) async {
          final rec = recordingServer();
          var agentUrl = '';
          final h = makeClient(features: [
            {
              'name': 'proxy',
              'options': {
                'url': 'http://proxy:8080',
                'agent': (u, target) {
                  agentUrl = u.toString();
                  return {'a': 1};
                }
              }
            }
          ], server: rec.server);
          await h.op({'op': 'load'});
          equal('http://proxy:8080', rec.calls[0]['fetchdef']['proxy']);
          equal(1, rec.calls[0]['fetchdef']['dispatcher']['a']);
          equal('http://proxy:8080', agentUrl);
          equal(1, h.client.track['proxy']['routed']);
        });

        test('bypasses noProxy hosts', (t) async {
          final rec = recordingServer();
          final h = makeClient(
              features: [
                {
                  'name': 'proxy',
                  'options': {
                    'url': 'http://proxy:8080',
                    'noProxy': ['api.test']
                  }
                }
              ],
              server: rec.server,
              base: 'http://api.test');
          await h.op({'op': 'load'});
          equal(null, rec.calls[0]['fetchdef']['proxy']);
        });

        test('registers its userinfo, a password holding a colon whole',
            (t) async {
          final sdk = ProjectNameSDK(live({
            'auth': {'active': false},
            'feature': {
              'proxy': {
                'active': true,
                'url': 'http://user:abc:def@proxy.local:8080'
              }
            }
          }));
          equal('pw [redacted]', sdk.utility().clean(sdk.rootctx, 'pw abc:def'));
        });

        test('registers a percent-encoded password decoded as UTF-8',
            (t) async {
          final sdk = ProjectNameSDK(live({
            'auth': {'active': false},
            'feature': {
              'proxy': {
                'active': true,
                'url': 'http://user:p%C3%A4ss@proxy.local:8080'
              }
            }
          }));
          equal('pw [redacted]', sdk.utility().clean(sdk.rootctx, 'pw päss'));
        });
      });
    }

    // --- edge branches (coverage) ---------------------------------------------
    // Inactive features must no-op; transport features must handle odd
    // responses; the default (non-injected) clocks/timers must run.

    if (hasFeature('netsim')) {
      describe('netsim-edge', () {
        test('inactive netsim does not wrap', (t) async {
          final h = makeClient(features: [
            {'name': 'netsim', 'options': {'active': false}}
          ]);
          equal(true, (await h.op({'op': 'load'}))['ok']);
          equal(null, h.client.track['netsim']);
        });
        test('no latency option delays nothing (real timer path)', (t) async {
          final h = makeClient(features: [
            {'name': 'netsim', 'options': {}}
          ]);
          equal(true, (await h.op({'op': 'load'}))['ok']);
        });
        test('real-timer latency actually waits', (t) async {
          final h = makeClient(features: [
            {'name': 'netsim', 'options': {'latency': 15}}
          ]);
          final t0 = DateTime.now().millisecondsSinceEpoch;
          await h.op({'op': 'load'});
          ok(DateTime.now().millisecondsSinceEpoch - t0 >= 8);
        });
      });
    }

    if (hasFeature('retry')) {
      describe('retry-edge', () {
        test('inactive retry does not wrap', (t) async {
          final rec = recordingServer((n, f) => makeResponse(503));
          final h = makeClient(features: [
            {'name': 'retry', 'options': {'active': false}}
          ], server: rec.server);
          await h.op({'op': 'load'});
          equal(1, rec.calls.length);
        });
        test('retries a null transport result', (t) async {
          var n = 0;
          server(dynamic c, dynamic u, dynamic f) {
            n++;
            return n < 2 ? null : makeResponse(200, {'ok': true});
          }

          final h = makeClient(features: [
            {'name': 'retry', 'options': {'retries': 3, 'minDelay': 0}}
          ], server: server);
          equal(true, (await h.op({'op': 'load'}))['ok']);
          equal(2, n);
        });
        test('non-numeric status is not retryable', (t) async {
          final rec = recordingServer((n, f) => {
                'status': 'weird',
                'json': () => {},
                'headers': {},
              });
          final h = makeClient(features: [
            {'name': 'retry', 'options': {'retries': 3, 'minDelay': 0}}
          ], server: rec.server);
          await h.op({'op': 'load'});
          equal(1, rec.calls.length);
        });
        test('Retry-After via plain headers', (t) async {
          final clock = makeClock();
          var n = 0;
          server(dynamic c, dynamic u, dynamic f) {
            n++;
            return n < 2
                ? {
                    'status': 429,
                    'json': () => null,
                    'headers': {'retry-after': '1'},
                  }
                : makeResponse(200, {'ok': true});
          }

          final h = makeClient(features: [
            {
              'name': 'retry',
              'options': {
                'retries': 2,
                'minDelay': 0,
                'jitter': false,
                'sleep': clock.sleep
              }
            }
          ], server: server);
          equal(true, (await h.op({'op': 'load'}))['ok']);
          equal(1000, clock.time);
        });
        test('default timer backoff path runs', (t) async {
          var n = 0;
          server(dynamic c, dynamic u, dynamic f) {
            n++;
            return n < 2 ? makeResponse(503) : makeResponse(200, {'ok': true});
          }

          final h = makeClient(features: [
            {
              'name': 'retry',
              'options': {'retries': 2, 'minDelay': 1, 'jitter': false}
            }
          ], server: server);
          equal(true, (await h.op({'op': 'load'}))['ok']);
        });
      });
    }

    if (hasFeature('timeout')) {
      describe('timeout-edge', () {
        test('inactive timeout does not wrap', (t) async {
          final h = makeClient(features: [
            {'name': 'timeout', 'options': {'active': false}}
          ]);
          equal(true, (await h.op({'op': 'load'}))['ok']);
        });
      });
    }

    if (hasFeature('cache')) {
      describe('cache-edge', () {
        test('inactive cache does not wrap', (t) async {
          final rec = recordingServer();
          final h = makeClient(features: [
            {'name': 'cache', 'options': {'active': false}}
          ], server: rec.server);
          await h.op({'op': 'load', 'path': '/x'});
          await h.op({'op': 'load', 'path': '/x'});
          equal(2, rec.calls.length);
        });
        test('real clock ttl path', (t) async {
          final rec = recordingServer();
          final h = makeClient(features: [
            {'name': 'cache', 'options': {'ttl': 10000}}
          ], server: rec.server);
          await h.op({'op': 'load', 'path': '/y'});
          await h.op({'op': 'load', 'path': '/y'});
          equal(1, rec.calls.length);
        });
      });
    }

    if (hasFeature('ratelimit')) {
      describe('ratelimit-edge', () {
        test('inactive ratelimit does not wrap', (t) async {
          final h = makeClient(features: [
            {'name': 'ratelimit', 'options': {'active': false}}
          ]);
          equal(true, (await h.op({'op': 'load'}))['ok']);
        });
        test('real clock throttle path', (t) async {
          final h = makeClient(features: [
            {'name': 'ratelimit', 'options': {'rate': 1000, 'burst': 1}}
          ]);
          await h.op({'op': 'load'});
          await h.op({'op': 'load'});
          final rl = h.client.track['ratelimit'];
          ok((null == rl ? 0 : rl['throttled']) >= 0);
        });
      });
    }

    if (hasFeature('proxy')) {
      describe('proxy-edge', () {
        test('inactive proxy does not wrap', (t) async {
          final rec = recordingServer();
          final h = makeClient(features: [
            {'name': 'proxy', 'options': {'active': false}}
          ], server: rec.server);
          await h.op({'op': 'load'});
          equal(null, rec.calls[0]['fetchdef']['proxy']);
        });
        test('no url set is a no-op', (t) async {
          final rec = recordingServer();
          final h = makeClient(features: [
            {'name': 'proxy', 'options': {}}
          ], server: rec.server);
          await h.op({'op': 'load'});
          equal(null, rec.calls[0]['fetchdef']['proxy']);
        });
      });
    }

    if (hasFeature('clienttrack')) {
      describe('clienttrack-edge', () {
        test('real id generation without PostConstruct', (t) async {
          final rec = recordingServer();
          final h = makeClient(features: [
            {'name': 'clienttrack'}
          ], server: rec.server);
          // no ready() -> PreRequest lazily creates the session id
          await h.op({'op': 'load'});
          ok(null != _hdr(rec, 0, 'X-Client-Id'));
        });
        test('each client draws ids of its own', (t) async {
          final ids = <String>{};
          for (var i = 0; i < 2; i++) {
            final rec = recordingServer();
            final h = makeClient(features: [
              {'name': 'clienttrack'}
            ], server: rec.server);
            await h.op({'op': 'load'});
            for (final header in ['X-Client-Id', 'X-Request-Id']) {
              ids.add(_hdr(rec, 0, header).toString());
            }
          }
          equal(4, ids.length);
          ok(ids.every((id) => RegExp(r'^[sr]-[0-9a-f]{18}$').hasMatch(id)));
        });
      });
    }

    if (hasFeature('idempotency')) {
      describe('idempotency-edge', () {
        test('each client draws keys of its own', (t) async {
          final keys = <String>{};
          for (var i = 0; i < 2; i++) {
            final rec = recordingServer();
            final h = makeClient(features: [
              {'name': 'idempotency'}
            ], server: rec.server);
            for (var n = 0; n < 2; n++) {
              await h.op({'op': 'create', 'path': '/w'});
              keys.add(_hdr(rec, n, 'Idempotency-Key').toString());
            }
          }
          equal(4, keys.length);
          ok(keys.every((key) => RegExp(r'^[0-9a-f]{24}$').hasMatch(key)));
        });
      });
    }

    if (hasFeature('telemetry')) {
      describe('telemetry-edge', () {
        test('default id generation and no exporter', (t) async {
          final h = makeClient(features: [
            {'name': 'telemetry'}
          ]);
          await h.op({'op': 'load'});
          final span = h.client.track['telemetry']['spans'][0];
          ok(RegExp(r'^[0-9a-f]{32}$').hasMatch(span['traceId'].toString()));
          ok(RegExp(r'^[0-9a-f]{16}$').hasMatch(span['spanId'].toString()));
        });
      });
    }

    if (hasFeature('streaming')) {
      describe('streaming-edge', () {
        test('non-list op is not streamed', (t) async {
          final h = makeClient(features: [
            {'name': 'streaming'}
          ]);
          final res = await h.op({'op': 'load'});
          equal(null, res['result'].streaming);
        });
        test('real chunk delay path', (t) async {
          final rec = recordingServer((n, f) => makeResponse(200, ['a', 'b']));
          final h = makeClient(features: [
            {'name': 'streaming', 'options': {'chunkDelay': 1}}
          ], server: rec.server);
          final res = await h.op({'op': 'list', 'path': '/w'});
          final seen = [];
          await for (final x in res['result'].stream()) {
            seen.add(x);
          }
          equal(2, seen.length);
        });
      });
    }

    if (hasFeature('paging')) {
      describe('paging-edge', () {
        test('non-list op is not paged', (t) async {
          final rec = recordingServer();
          final h = makeClient(features: [
            {'name': 'paging'}
          ], server: rec.server);
          await h.op({
            'op': 'load',
            'path': '/w/1',
            'point': _pagingPoint({
              'query': ['page']
            })
          });
          ok(!RegExp(r'[?&]page=').hasMatch(rec.calls[0]['url'].toString()));
        });
      });
    }

    if (hasFeature('metrics')) {
      describe('metrics-edge', () {
        test('real clock timing path', (t) async {
          final h = makeClient(features: [
            {'name': 'metrics'}
          ]);
          await h.op({'op': 'load'});
          equal(1, h.client.track['metrics']['total']['count']);
        });
      });
    }

    if (hasFeature('audit')) {
      describe('audit-edge', () {
        test('default actor + real clock', (t) async {
          final h = makeClient(features: [
            {'name': 'audit'}
          ]);
          await h.op({'op': 'load'});
          equal('anonymous', h.client.track['audit']['records'][0]['actor']);
        });
      });
    }

    if (hasFeature('debug')) {
      describe('debug-edge', () {
        test('default max ring + real clock', (t) async {
          final h = makeClient(features: [
            {'name': 'debug'}
          ]);
          await h.op({'op': 'load'});
          ok(h.client.track['debug']['entries'][0]['durationMs'] >= 0);
        });
      });
    }

    // --- injectable option branches (coverage) --------------------------------
    // Exercise the injected id/clock callbacks (the default paths are covered
    // elsewhere).

    if (hasFeature('telemetry')) {
      test('telemetry: injected idgen + clock', (t) async {
        final h = makeClient(features: [
          {
            'name': 'telemetry',
            'options': {'idgen': (k) => k.toString() + '-X', 'now': () => 5}
          }
        ]);
        await h.op({'op': 'load'});
        final span = h.client.track['telemetry']['spans'][0];
        equal('trace-X', span['traceId']);
        equal(0, span['durationMs']);
      });
    }

    if (hasFeature('clienttrack')) {
      test('clienttrack: injected idgen + fixed session', (t) async {
        final rec = recordingServer();
        final h = makeClient(features: [
          {
            'name': 'clienttrack',
            'options': {'sessionId': 'S1', 'idgen': (k) => k.toString() + '-1'}
          }
        ], server: rec.server);
        await h.ready();
        await h.op({'op': 'load'});
        equal('S1', _hdr(rec, 0, 'X-Client-Id'));
        equal('request-1', _hdr(rec, 0, 'X-Request-Id'));
      });
    }

    if (hasFeature('audit')) {
      test('audit: injected clock', (t) async {
        final h = makeClient(features: [
          {'name': 'audit', 'options': {'now': () => 42}}
        ]);
        await h.op({'op': 'load'});
        equal(42, h.client.track['audit']['records'][0]['ts']);
      });
    }

    if (hasFeature('metrics')) {
      test('metrics: injected clock', (t) async {
        var tt = 0;
        final h = makeClient(features: [
          {'name': 'metrics', 'options': {'now': () => (tt += 10)}}
        ]);
        await h.op({'op': 'load'});
        ok(h.client.track['metrics']['total']['totalMs'] >= 0);
      });
    }

    if (hasFeature('debug')) {
      test('debug: injected clock + custom redact', (t) async {
        final h = makeClient(features: [
          {
            'name': 'debug',
            'options': {
              'now': () => 7,
              'redact': ['x-secret']
            }
          }
        ]);
        await h.op({
          'op': 'load',
          'headers': {'x-secret': 'hide', 'x-ok': 'show'}
        });
        final e = h.client.track['debug']['entries'][0];
        equal('[redacted]', e['headers']['x-secret']);
        equal('show', e['headers']['x-ok']);
      });
    }

    // --- composition ----------------------------------------------------------
    if (hasFeature('cache') && hasFeature('netsim')) {
      test('cache + netsim: a hit skips the simulated failure', (t) async {
        final h = makeClient(features: [
          {'name': 'netsim', 'options': {'failEvery': 2}},
          {'name': 'cache', 'options': {'ttl': 10000}},
        ]);
        equal(true, (await h.op({'op': 'load', 'path': '/w'}))['ok']);
        equal(true, (await h.op({'op': 'load', 'path': '/w'}))['ok']);
        equal(1, h.client.track['netsim']['calls']);
      });
    }

    // --- the cache key, writes and Cache-Control -----------------------------
    if (hasFeature('cache')) {
      describe('cache-key', () {
        // The SipHash paper's vectors: key 00..0f, message 00..len-1.
        test('the keyed hash matches the SipHash reference vectors', (t) async {
          final h = makeClient(features: [
            {'name': 'cache'}
          ]);
          final cache = h.feature('cache') as dynamic;
          final bytes = List<int>.generate(64, (i) => i);
          final key = bytes.sublist(0, 16);
          final vectors = {
            0: '726fdb47dd0e0e31',
            1: '74f839c593dc67fd',
            2: '0d6c8009d9a94f5a',
            3: '85676696d7fb7e2d',
            4: 'cf2794e0277187b7',
            5: '18765564cd99a68d',
            6: 'cbc9466e58fee3ce',
            7: 'ab0200f58b01d137',
            8: '93f5f5799a932462',
            15: 'a129ca6149be45e5',
            16: '3f2acc7f57c29bdb',
            63: '958a324ceb064572',
          };
          vectors.forEach((len, want) {
            final got = cache.siphash(key, bytes.sublist(0, len)) as int;
            final hex = ((got >>> 32) & 0xffffffff).toRadixString(16).padLeft(8, '0') +
                (got & 0xffffffff).toRadixString(16).padLeft(8, '0');
            equal(want, hex, 'length ' + len.toString());
          });
        });

        test('keys on the request headers, whatever their case', (t) async {
          final rec = recordingServer();
          final h = makeClient(features: [
            {'name': 'cache', 'options': {'ttl': 10000}}
          ], server: rec.server);
          await h.op({'op': 'load', 'path': '/w/1', 'headers': {'x-tenant': 'tenant-a'}});
          await h.op({'op': 'load', 'path': '/w/1', 'headers': {'X-Tenant': 'tenant-b'}});
          equal(2, rec.calls.length);
          await h.op({'op': 'load', 'path': '/w/1', 'headers': {'x-tenant': 'tenant-b'}});
          equal(2, rec.calls.length);

          for (final tenant in [['a', 'b'], ['a', 'c'], 'a,b']) {
            await h.op({'op': 'load', 'path': '/w/1', 'headers': {'x-tenant': tenant}});
          }
          equal(4, rec.calls.length, 'a list counts as the text that goes out');
        });

        test('a write drops its own path, what lies under it and its parent listing',
            (t) async {
          final rec = recordingServer();
          final h = makeClient(features: [
            {'name': 'cache', 'options': {'ttl': 10000}}
          ], server: rec.server);
          final paths = ['/w/1', '/w', '/w/1/part', '/other/1', '/w/2'];
          for (final p in paths) {
            await h.op({'op': 'load', 'path': p});
          }
          await h.op({'op': 'update', 'method': 'PUT', 'path': '/w/1'});
          for (final p in paths) {
            await h.op({'op': 'load', 'path': p});
          }
          equal(9, rec.calls.length);
          equal(2, h.client.track['cache']['hit']);
        });

        test('a failed write still drops its entries', (t) async {
          var n = 0;
          final rec = recordingServer((count, f) {
            n++;
            return 'GET' == f['method'] ? makeResponse(200, {'n': n}) : makeResponse(500);
          });
          final h = makeClient(features: [
            {'name': 'cache', 'options': {'ttl': 10000}}
          ], server: rec.server);
          await h.op({'op': 'load', 'path': '/w/1'});
          await h.op({'op': 'remove', 'path': '/w/1'});
          await h.op({'op': 'load', 'path': '/w/1'});
          equal(3, rec.calls.length);
        });

        test('does not store what Cache-Control forbids', (t) async {
          for (final control in ['no-store', 'private', 'No-Cache', 'max-age=60, private']) {
            final rec = recordingServer(
                (n, f) => makeResponse(200, {'ok': true}, {'Cache-Control': control}));
            final h = makeClient(features: [
              {'name': 'cache', 'options': {'ttl': 10000}}
            ], server: rec.server);
            await h.op({'op': 'load', 'path': '/w'});
            await h.op({'op': 'load', 'path': '/w'});
            equal(2, rec.calls.length, control);
            equal(2, h.client.track['cache']['bypass'], control);
          }
        });

        test('caps the ttl by max-age, and never extends it', (t) async {
          final clock = makeClock();
          final rec = recordingServer(
              (n, f) => makeResponse(200, {'ok': true}, {'cache-control': 'max-age=1'}));
          final h = makeClient(features: [
            {'name': 'cache', 'options': {'ttl': 10000, 'now': clock.now}}
          ], server: rec.server);
          await h.op({'op': 'load', 'path': '/w'});
          clock.advance(500);
          await h.op({'op': 'load', 'path': '/w'});
          equal(1, rec.calls.length);
          clock.advance(600);
          await h.op({'op': 'load', 'path': '/w'});
          equal(2, rec.calls.length);

          final long = recordingServer(
              (n, f) => makeResponse(200, {'ok': true}, {'cache-control': 'max-age=60'}));
          final h2 = makeClient(features: [
            {'name': 'cache', 'options': {'ttl': 1000, 'now': clock.now}}
          ], server: long.server);
          await h2.op({'op': 'load', 'path': '/w'});
          clock.advance(1500);
          await h2.op({'op': 'load', 'path': '/w'});
          equal(2, long.calls.length);
        });
      });
    }

    // --- ratelimit: overlapping calls ------------------------------------------
    if (hasFeature('ratelimit')) {
      test('ratelimit: overlapping calls take their tokens in turn', (t) async {
        final waits = <dynamic>[];
        final h = makeClient(features: [
          {
            'name': 'ratelimit',
            'options': {
              'rate': 4,
              'burst': 1,
              'now': () => 0,
              'sleep': (dynamic ms) {
                waits.add(ms);
              },
            }
          }
        ]);
        await Future.wait([for (var i = 0; i < 6; i++) h.op({'op': 'load'})]);
        deepEqual([250, 500, 750, 1000, 1250], waits);
        equal(5, h.client.track['ratelimit']['throttled']);
      });
    }

    // --- retry: statuses and Retry-After ----------------------------------------
    if (hasFeature('retry')) {
      describe('retry-rules', () {
        test('an empty statuses list retries no status', (t) async {
          final rec = recordingServer((n, f) => makeResponse(503));
          final h = makeClient(features: [
            {
              'name': 'retry',
              'options': {'retries': 3, 'statuses': [], 'sleep': (dynamic _ms) {}}
            }
          ], server: rec.server);
          await h.op({'op': 'load'});
          equal(1, rec.calls.length);
        });

        test('a null statuses takes the default', (t) async {
          final rec = recordingServer((n, f) => n < 2 ? makeResponse(503) : makeResponse(200, {}));
          final h = makeClient(features: [
            {
              'name': 'retry',
              'options': {'retries': 3, 'statuses': null, 'sleep': (dynamic _ms) {}}
            }
          ], server: rec.server);
          equal(true, (await h.op({'op': 'load'}))['ok']);
          equal(2, rec.calls.length);
        });

        test('Retry-After is whole seconds or an IMF-fixdate, else the backoff',
            (t) async {
          Future<dynamic> waitFor(String header) async {
            final waits = <dynamic>[];
            var n = 0;
            final h = makeClient(features: [
              {
                'name': 'retry',
                'options': {
                  'retries': 1,
                  'minDelay': 7,
                  'maxDelay': 10000000,
                  'jitter': false,
                  'sleep': (dynamic ms) {
                    waits.add(ms);
                  },
                }
              }
            ], server: (c, u, f) {
              n++;
              return 1 == n
                  ? makeResponse(503, null, {'retry-after': header})
                  : makeResponse(200, {});
            });
            await h.op({'op': 'load'});
            // A wait of nothing is not slept.
            return waits.isEmpty ? 0 : waits.single;
          }

          equal(3000, await waitFor('3'));
          equal(3000, await waitFor(' 3 '));
          for (final bad in ['', '-5', '0x10', '1e3', '1.5', 'nan', '+5']) {
            equal(7, await waitFor(bad), 'Retry-After: "' + bad + '"');
          }
          equal(0, await waitFor('Sun, 06 Nov 1994 08:49:37 GMT'));
          final later = DateTime.now().toUtc().add(Duration(hours: 1));
          const days = ['Mon', 'Tue', 'Wed', 'Thu', 'Fri', 'Sat', 'Sun'];
          const months = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug',
            'Sep', 'Oct', 'Nov', 'Dec'];
          String two(int v) => v.toString().padLeft(2, '0');
          final date = days[later.weekday - 1] + ', ' + two(later.day) + ' ' +
              months[later.month - 1] + ' ' + later.year.toString() + ' ' +
              two(later.hour) + ':' + two(later.minute) + ':' + two(later.second) + ' GMT';
          final wait = await waitFor(date);
          ok(wait > 3500000 && wait <= 3600000, 'a date an hour ahead waits about an hour: ' + wait.toString());
        });
      });
    }

    // --- paging: the walk continues from the record ------------------------------
    if (hasFeature('paging')) {
      describe('paging-walk', () {
        Future<List<String>> walk(dynamic Function(int n, dynamic url) page,
            [Map<String, dynamic>? options]) async {
          final sent = <String>[];
          final h = makeClient(features: [
            {'name': 'paging', 'options': options ?? <String, dynamic>{}}
          ], base: 'http://api.test/v1', server: (c, url, f) {
            sent.add(url.toString());
            return page(sent.length, url);
          });
          final ctrl = <String, dynamic>{'paging': <String, dynamic>{}};
          for (var i = 0; i < 3; i++) {
            await h.op({'op': 'list', 'path': '/items', 'ctrl': ctrl});
            if (true != ctrl['paging']['hasMore']) {
              break;
            }
          }
          return sent;
        }

        test('a body next that is not a link goes out as the cursor', (t) async {
          final sent = await walk((n, u) => makeResponse(200, {
                'items': [n],
                if (n < 3) 'next': 'c' + (n + 1).toString(),
              }));
          deepEqual([
            'http://api.test/v1/items',
            'http://api.test/v1/items?cursor=c2',
            'http://api.test/v1/items?cursor=c3',
          ], sent);
        });

        test('a body next URL is followed on the SDK origin', (t) async {
          final sent = await walk((n, u) => makeResponse(200, {
                'items': [n],
                if (n < 3) 'next': 'http://api.test/v1/items?page=' + (n + 1).toString(),
              }));
          deepEqual([
            'http://api.test/v1/items',
            'http://api.test/v1/items?page=2',
            'http://api.test/v1/items?page=3',
          ], sent);
        });

        test('a Link header next is followed', (t) async {
          final sent = await walk((n, u) => makeResponse(200, {'items': [n]}, {
                if (n < 3) 'link': '</v1/items?page=' + (n + 1).toString() + '>; rel="next"',
              }));
          deepEqual([
            'http://api.test/v1/items',
            'http://api.test/v1/items?page=2',
            'http://api.test/v1/items?page=3',
          ], sent);
        });

        test('a link to another origin ends the walk, recorded as foreign', (t) async {
          final h = makeClient(features: [
            {'name': 'paging'}
          ], base: 'http://api.test/v1', server: (c, url, f) =>
              makeResponse(200, {'items': [1]}, {'link': '<http://elsewhere.test/v1/items?page=2>; rel="next"'}));
          final ctrl = <String, dynamic>{'paging': <String, dynamic>{}};
          await h.op({'op': 'list', 'path': '/items', 'ctrl': ctrl});
          equal(false, ctrl['paging']['hasMore']);
          equal(null, ctrl['paging']['next']);
          equal('http://elsewhere.test/v1/items?page=2', ctrl['paging']['foreign']);
        });

        test('next: cursor reads a body next that starts with a slash as a cursor',
            (t) async {
          final sent = await walk((n, u) => makeResponse(200, {
                'items': [n],
                if (n < 2) 'next': '/c3',
              }), <String, dynamic>{'next': 'cursor'});
          deepEqual([
            'http://api.test/v1/items',
            'http://api.test/v1/items?cursor=%2Fc3',
          ], sent);
        });

        test('a relative link resolves against the request that returned it',
            (t) async {
          final query = await walk((n, u) => makeResponse(200, {'items': [n]}, {
                if (n < 2) 'link': '<?page=2>; rel="next"',
              }));
          equal('http://api.test/v1/items?page=2', query[1]);
          final path = await walk((n, u) => makeResponse(200, {'items': [n]}, {
                if (n < 2) 'link': '<things?page=2>; rel="next"',
              }));
          equal('http://api.test/v1/things?page=2', path[1]);
        });
      });
    }

    // --- streaming: a failed result keeps no stream ------------------------------
    if (hasFeature('streaming')) {
      test('streaming: a failed result keeps no stream', (t) async {
        final h = makeClient(features: [
          {'name': 'streaming'}
        ], server: (c, u, f) => makeResponse(500, []));
        final res = await h.op({'op': 'list'});
        equal(false, res['ok']);
        equal(null, res['result'].stream);
      });
    }

    // --- observability callbacks ------------------------------------------------
    if (hasFeature('metrics')) {
      describe('metrics-sink', () {
        test('the sink gets a cleaned copy once per operation', (t) async {
          final seen = <dynamic>[];
          final h = makeClient(features: [
            {
              'name': 'metrics',
              'options': {
                'sink': (dynamic m) {
                  seen.add(m);
                }
              }
            }
          ], server: (c, u, f) => makeResponse(404));
          await h.op({'op': 'load'});
          await h.op({'op': 'load'});
          equal(2, seen.length);
          equal(2, seen[1]['total']['count']);
          seen[1]['total']['count'] = 99;
          equal(2, h.client.track['metrics']['total']['count']);
        });

        test('a failing sink never changes the outcome', (t) async {
          for (final sink in [
            (dynamic _m) => throw StateError('sink down'),
            (dynamic _m) => Future<void>.error(StateError('sink down')),
          ]) {
            final h = makeClient(features: [
              {'name': 'metrics', 'options': {'sink': sink}}
            ]);
            equal(true, (await h.op({'op': 'load'}))['ok']);
          }
        });
      });
    }

    if (hasFeature('audit')) {
      test('audit: a failing sink never changes the outcome', (t) async {
        for (final sink in [
          (dynamic _r) => throw StateError('sink down'),
          (dynamic _r) => Future<void>.error(StateError('sink down')),
        ]) {
          final h = makeClient(features: [
            {'name': 'audit', 'options': {'sink': sink}}
          ]);
          equal(true, (await h.op({'op': 'load'}))['ok']);
          equal(1, h.client.track['audit']['records'].length);
        }
      });
    }

    // --- per-call feature state ends with the call --------------------------------
    test('per-call feature state is kept on the call, not the feature', (t) async {
      final present = ['audit', 'cost', 'debug', 'metrics', 'telemetry']
          .where(hasFeature)
          .map((n) => <String, dynamic>{'name': n})
          .toList();
      if (present.isEmpty) {
        t.skip('this SDK was generated with none of the observing features');
        return;
      }
      var n = 0;
      final h = makeClient(features: present, server: (c, u, f) {
        n++;
        return n.isEven ? makeResponse(503) : makeResponse(200, {'ok': true});
      });
      final ctxs = [];
      for (var i = 0; i < 20; i++) {
        final res = await h.op({'op': 'load'});
        ctxs.add(res['ctx']);
      }
      for (final ctx in ctxs) {
        for (final key in ['debug_entry', 'metrics_start', 'telemetry_span']) {
          ok(!ctx.out.containsKey(key), key + ' outlived its call');
        }
        // An attempt that outlives the call reads the record, so it stays.
        final cost = ctx.out['cost_pending'];
        ok(null == cost || true == cost['closed'], 'cost left its record open');
      }
      if (hasFeature('audit')) {
        equal(20, h.client.track['audit']['records'].length);
      }
    });

    // --- cost: an actor is any string -----------------------------------------
    if (hasFeature('cost')) {
      test('cost: __proto__ and constructor are actors of their own', (t) async {
        final h = makeClient(features: [
          {'name': 'cost', 'options': {'unit': 1}}
        ]);
        for (final actor in ['__proto__', 'constructor', 'user:42']) {
          await h.op({'op': 'load', 'ctrl': <String, dynamic>{'actor': actor}});
        }
        final actors = h.client.track['cost']['actors'];
        for (final actor in ['__proto__', 'constructor', 'user:42']) {
          equal(1, actors[actor]['calls'], actor);
        }
        equal(3, actors.length);
      });

      test('cost: a price is read from an answer of the API\'s own origin',
          (t) async {
        for (final (url, source, amount) in const [
          (null, 'header', 5),
          ('', 'header', 5),
          ('/w', 'header', 5),
          ('http://api.test/moved', 'header', 5),
          ('http://other.test/w', 'unit', 2),
          ('https://api.test/w', 'unit', 2),
        ]) {
          final h = makeClient(features: [
            {
              'name': 'cost',
              'options': {'header': 'x-cost', 'perUnit': 1, 'unit': 2}
            }
          ], server: (_ctx, _url, _fetchdef) => {
                ...makeResponse(200, {}, {'x-cost': '5'}),
                if (null != url) 'url': url,
              });
          await h.op({'op': 'load'});
          final last = h.client.track['cost']['last'];
          deepEqual([source, amount], [last['source'], last['amount']], '$url');
        }
      });
    }

    // --- timeout: what outlives the deadline -----------------------------------
    // What follows a wait would report to a call that has ended, or send a
    // request nobody reads.
    if (hasFeature('timeout')) {
      test('timeout: a wait the deadline ends reports and sends nothing',
          (t) async {
        final waits = <(String, Map<String, dynamic>, int)>[
          ('netsim', {'latency': 10}, 0),
          ('netsim', {'latency': 10, 'offline': true}, 0),
          ('netsim', {'latency': 10, 'errorTimes': 1}, 0),
          ('netsim', {'latency': 10, 'rateLimitTimes': 1}, 0),
          ('netsim', {'latency': 10, 'failTimes': 1}, 0),
          ('ratelimit', {'burst': 0}, 0),
          ('retry', {'retries': 1, 'minDelay': 10}, 1),
          ('test', {'latency': 10}, 0),
        ].where((wait) => hasFeature(wait.$1)).toList();
        var late = 0;
        for (final (name, options, sent) in waits) {
          final released = Completer<void>();
          final given = <String, dynamic>{
            ...options,
            'sleep': (dynamic _ms) => released.future,
          };
          final rec = recordingServer((_n, _f) => makeResponse(503));
          final h = makeClient(features: [
            {
              'name': name,
              'options': 'test' == name ? {'net': given} : given,
            },
            {'name': 'timeout', 'options': {'ms': 5}},
          ], server: rec.server);
          final explain = <String, dynamic>{};
          final res = await h.op({
            'op': 'load',
            'ctrl': <String, dynamic>{'explain': explain},
          });
          equal('timeout', errcode(res['error']), '$name $options');

          final told = explain.keys.toList();
          released.complete();
          await Future.delayed(Duration.zero);
          final more = explain.length - told.length + rec.calls.length - sent;
          equal(0, more,
              '$name $options: $told then $explain, ${rec.calls.length} sent');
          late += more;
        }
        print('timeout: ${waits.length} wait(s) ended at the deadline, $late '
            'late report(s) or request(s)');
      });
    }

    if (hasFeature('cost') && hasFeature('timeout')) {
      // Every other attempt comes to cost only after its deadline.
      test('cost: an attempt the deadline gave up on is charged to its operation',
          (t) async {
        final filed = <String, num>{'own': 0, 'direct': 0};
        for (var round = 0; round < 10; round++) {
          final early = 1 == round % 2;
          final released = Completer<void>();
          final h = makeClient(
              features: [
                {'name': 'cost', 'options': {'unit': 1}}
              ],
              server: (_ctx, _url, _fetchdef) => released.future
                  .then((_v) => makeResponse(200, {'ok': true})));
          final charge = h.utility.fetcher;
          if (early) {
            h.utility.fetcher = (dynamic ctx, dynamic url, dynamic fetchdef) =>
                released.future.then((_v) => charge(ctx, url, fetchdef));
          }
          config
              .makeFeature('timeout')
              .init(h.rootctx, <String, dynamic>{'active': true, 'ms': 5});

          final res = await h.op({'op': 'list'});
          equal('timeout', errcode(res['error']));
          final total = h.client.track['cost']['total'];
          equal(early ? 0 : 1, total['attempts'], 'charged at the deadline');
          released.complete();
          await Future.delayed(Duration.zero);

          equal(1, total['attempts'], 'attempts for one request');
          equal(1, total['calls'], 'calls for one request');
          (h.client.track['cost']['ops'] as Map).forEach((key, bucket) {
            final to = '_.direct' == key ? 'direct' : 'own';
            filed[to] = filed[to]! + (bucket['amount'] as num);
          });
        }
        print('cost: 10 timed out request(s) charged ${filed['own']} '
            'attempt(s) to their operation, ${filed['direct']} to _.direct');
        deepEqual({'own': 10, 'direct': 0}, filed);
      });

      test('cost: an answered attempt names the source, not one the deadline gave up on',
          (t) async {
        if (!hasFeature('retry')) {
          t.skip('this SDK was generated without the retry feature');
          return;
        }
        final rec = recordingServer((n, _f) => 1 == n
            ? Completer<dynamic>().future
            : makeResponse(200, {'ok': true}, {'x-cost': 2}));
        final h = makeClient(features: [
          {
            'name': 'cost',
            'options': {'header': 'x-cost', 'perUnit': 1, 'unit': 5}
          },
          {'name': 'timeout', 'options': {'ms': 50}},
          {'name': 'retry', 'options': {'retries': 1, 'minDelay': 0}},
        ], server: rec.server);
        equal(true, (await h.op({'op': 'list'}))['ok']);
        final cost = h.client.track['cost'];
        final last = cost['last'];
        deepEqual(
            ['header', 7, 2], [last['source'], last['amount'], last['attempts']]);
        deepEqual([2, 5], [cost['total']['reported'], cost['total']['estimated']]);
      });
    }

    // --- action keys --------------------------------------------------------
    // A custom action is `$action` in the request argument, and its keys name
    // it: `<entity>.<op>:<action>`, most specific first.
    describe('action-keys', () {
      final audio = <String, dynamic>{r'$action': 'audio', 'id': 'e1'};
      final record = <String, dynamic>{'id': 'e1'};

      dynamic episode(Harness h, Map<String, dynamic> reqmatch) =>
          h.op({'entity': 'episode', 'op': 'load', 'reqmatch': reqmatch});

      if (hasFeature('rbac')) {
        test('rbac: the record is granted and the action refused', (t) async {
          final rec = recordingServer();
          final h = makeClient(features: [
            {
              'name': 'rbac',
              'options': {
                'rules': {'episode.load': 'read', 'episode.load:audio': 'audio'},
                'permissions': ['read'],
              }
            }
          ], server: rec.server);
          equal(true, (await episode(h, record))['ok']);
          final res = await episode(h, audio);
          equal('rbac_denied', errcode(res['error']));
          equal(1, rec.calls.length);
          equal('audio', h.client.track['rbac']['last']['action']);
        });

        test('rbac: the action is granted and the record refused', (t) async {
          final h = makeClient(features: [
            {
              'name': 'rbac',
              'options': {
                'rules': {'episode.load': 'read', 'episode.load:audio': 'audio'},
                'permissions': ['audio'],
              }
            }
          ]);
          equal('rbac_denied', errcode((await episode(h, record))['error']));
          equal(true, (await episode(h, audio))['ok']);
        });

        test('rbac: with no action rule an action falls back to its operation',
            (t) async {
          final h = makeClient(features: [
            {
              'name': 'rbac',
              'options': {
                'rules': {'episode.load': 'read'},
                'permissions': [],
              }
            }
          ]);
          equal('rbac_denied', errcode((await episode(h, audio))['error']));
        });
      }

      if (hasFeature('metrics')) {
        test('metrics: an action is counted apart from its operation', (t) async {
          final h = makeClient(features: [
            {'name': 'metrics'}
          ]);
          await episode(h, record);
          await episode(h, audio);
          await episode(h, audio);
          final m = h.client.track['metrics'];
          equal(3, m['total']['count']);
          equal(1, m['ops']['episode.load']['count']);
          equal(2, m['ops']['episode.load:audio']['count']);
        });
      }

      if (hasFeature('audit')) {
        test('audit: a record names its action, and a plain one has none',
            (t) async {
          final h = makeClient(features: [
            {'name': 'audit'}
          ]);
          await episode(h, record);
          await episode(h, audio);
          final recs = h.client.track['audit']['records'];
          ok(!(recs[0] as Map).containsKey('action'));
          equal('load', recs[0]['op']);
          equal('audio', recs[1]['action']);
          equal('load', recs[1]['op']);
        });
      }

      if (hasFeature('cost')) {
        test('cost: an action is priced and attributed apart from its operation',
            (t) async {
          final sink = [];
          final h = makeClient(features: [
            {
              'name': 'cost',
              'options': {
                'rates': {'episode.load': 1, 'episode.load:audio': 5},
                'sink': (r) => sink.add(r),
              }
            }
          ]);
          await episode(h, record);
          await episode(h, audio);
          final cost = h.client.track['cost'];
          equal(6, cost['total']['amount']);
          deepEqual({'calls': 1, 'amount': 1}, cost['ops']['episode.load']);
          deepEqual({'calls': 1, 'amount': 5}, cost['ops']['episode.load:audio']);
          equal('audio', cost['last']['action']);
          equal(2, sink.length);
          ok(!(sink[0] as Map).containsKey('action'));
          equal('audio', sink[1]['action']);
        });
      }
    });

    // A registered secret as the action: what a consumer reads carries it
    // cleaned, and a rule naming the raw action still decides.
    describe('action-keys-clean', () {
      const secret = 'act10n-s3cret-canary';
      final secretCall = <String, dynamic>{r'$action': secret, 'id': 'e1'};

      Harness withSecret(Harness h) {
        h.utility.cleanAdd(h.rootctx, secret);
        return h;
      }

      List leaks(Map bucket) =>
          bucket.keys.where((k) => '$k'.contains(secret)).toList();

      dynamic episode(Harness h, Map<String, dynamic> reqmatch) =>
          h.op({'entity': 'episode', 'op': 'load', 'reqmatch': reqmatch});

      if (hasFeature('rbac')) {
        test('rbac: the record carries the action cleaned', (t) async {
          final h = withSecret(makeClient(features: [
            {
              'name': 'rbac',
              'options': {
                'rules': {'episode.load:' + secret: 'never'},
                'permissions': [],
              }
            }
          ]));
          equal('rbac_denied', errcode((await episode(h, secretCall))['error']));
          equal('[redacted]', h.client.track['rbac']['last']['action']);
          ok(!'${h.client.track['rbac']['last']}'.contains(secret));
        });
      }

      if (hasFeature('metrics')) {
        test('metrics: a bucket name carries the action cleaned', (t) async {
          final h = withSecret(makeClient(features: [
            {'name': 'metrics'}
          ]));
          await episode(h, secretCall);
          final ops = h.client.track['metrics']['ops'];
          deepEqual([], leaks(ops));
          equal(1, ops['episode.load:[redacted]']['count']);
        });

        test('with clean off the action is kept as given', (t) async {
          final h = withSecret(makeClient(features: [
            {'name': 'metrics'}
          ]));
          h.rootctx.cleancfg['active'] = false;
          await episode(h, secretCall);
          equal(1, h.client.track['metrics']['ops']['episode.load:' + secret]['count']);
        });
      }

      if (hasFeature('cost')) {
        test('cost: a bucket name carries the action cleaned, priced by the raw action',
            (t) async {
          final h = withSecret(makeClient(features: [
            {
              'name': 'cost',
              'options': {
                'rates': {'episode.load:' + secret: 7, 'episode.load': 1},
              }
            }
          ]));
          await episode(h, secretCall);
          final ops = h.client.track['cost']['ops'];
          deepEqual([], leaks(ops));
          deepEqual({'calls': 1, 'amount': 7}, ops['episode.load:[redacted]']);
        });
      }

      if (hasFeature('metrics') && hasFeature('cost') && hasFeature('rbac')) {
        test('an action under a sensitive key name is filed and recorded under the mask',
            (t) async {
          final h = makeClient(options: {
            'clean': {
              'keys': ['action']
            }
          }, features: [
            {'name': 'metrics'},
            {
              'name': 'cost',
              'options': {
                'rates': {'episode.load:audio': 5, 'episode.load': 1},
              }
            },
            {
              'name': 'rbac',
              'options': {
                'rules': {'episode.load:audio': 'audio'},
                'permissions': ['audio'],
              }
            },
          ]);
          equal(true, (await episode(h, <String, dynamic>{r'$action': 'audio', 'id': 'e1'}))['ok']);
          equal('audio', h.client.track['rbac']['last']['required']);
          equal('[redacted]', h.client.track['rbac']['last']['action']);
          deepEqual(['episode.load:[redacted]'],
              (h.client.track['metrics']['ops'] as Map).keys.toList());
          deepEqual({'calls': 1, 'amount': 5},
              h.client.track['cost']['ops']['episode.load:[redacted]']);
          equal(null, h.client.track['cost']['ops']['episode.load:audio']);
        });
      }
    });
  });
}
