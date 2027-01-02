// ProjectName SDK test: the paging feature.

module ProjectNameSdk.Test.PagingFeatureTest

open System.Collections.Generic
open ProjectNameSdk
open ProjectNameSdk.Feature
open ProjectNameSdk.Util

/// What the config says of a list's paging, the answers that the list gets in turn, the
/// requests that it sends and the record that the last answer leaves.
let private cases =
    readJson
        """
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
        "query": ["pageNumber", "perPage"], "page": {"param": {"page": "pageNumber", "limit": "perPage"}, "start": 0},
        "answers": [{"res": {"totalPages": 2}}, {"res": {"totalPages": 2}}],
        "urls": ["/w?pageNumber=0&perPage=2", "/w?pageNumber=1&perPage=2"],
        "paging": {"nextPage": null, "hasMore": false, "unreachable": null}},
      {"name": "a name an option sets over the one the model records", "query": ["after", "marker"],
        "options": {"cursorParam": "after"}, "page": {"cursor": "body.next_marker", "param": {"cursor": "marker"}},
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
        "query": ["cursor"], "answers": [{"res": {}}], "urls": ["/w"], "paging": {"cursor": null, "hasMore": false}},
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
    """
    |> asItems
    |> Seq.map asProps
    |> List.ofSeq

/// A query argument as the config declares it.
let private queryArgs (names: obj list) : Items =
    items [ for name in names -> box (mapOf [ "name", name; "orig", name; "kind", "query" ]) ]

let private answersOf (case: Props) : Props list =
    match mapsIn (held "answers" case) with
    | [] -> [ case ]
    | answers -> answers

/// Whether the answers of a case are the records themselves.
let private isListed (case: Props) : bool =
    answersOf case |> List.exists (fun reply -> held "res" reply :? Items)

/// What the list gets for an answer of a case. One that is an object holds a record
/// too, since a page without any ends a walk.
let private bodyOf (reply: Props) : obj =
    match held "res" reply with
    | :? Props as body -> over (mapOf [ "items", items [ mapOf [ "id", "w1" ] ] ]) body
    | body -> body

/// The point of a case as the generated config writes it.
let private pointOf (case: Props) : (string * obj) list =
    let quoted (path: obj) : obj =
        match path with
        | :? string as path -> $"`{path}`"
        | other -> other

    match held "vars" case with
    | :? Items as vars ->
        let page =
            mapOf [ "connpath", "data.w"; "cursor", "pageInfo.endCursor"; "more", "pageInfo.hasNextPage" ]

        let vars = Items(vars |> Seq.map (fun name -> box (mapOf [ "name", name; "from", name ])))
        [ "kind", "graphql"; "method", "POST"; "graphql", mapOf [ "doc", "q"; "vars", vars; "page", page ] ]
    | _ ->
        let page = [ for part, path in pairs (asProps (held "page" case)) -> part, quoted path ]

        [ "kind", "http"
          "method", (if isNull (held "fields" case) then "GET" else "POST")
          "args", mapOf [ "query", queryArgs (itemsIn (held "query" case)) ]
          "fields", held "fields" case
          "transform", mapOf [ "res", (if isListed case then "`body`" else "`body.items`"); "page", mapOf page ] ]

let private paged (options: (string * obj) list) (server: Server) : Harness =
    Harness([ "paging", options ], server)

/// Lists once for each URL that the case states, by one record, and checks what went out
/// and what the record says.
let private walked (case: Props) : unit =
    let name = string (held "name" case)
    let answers = answersOf case

    let server =
        numbered (fun n ->
            let reply = answers[min n answers.Length - 1]
            answer 200 (pairs (asProps (held "headers" reply))) (bodyOf reply))

    let harness = paged (pairs (asProps (held "options" case))) server
    let record = Props()
    let urls = textsIn (held "urls" case)

    // A GraphQL operation has the document of its point for a body, and no route.
    let isGraphql = not (isNull (held "vars" case))
    let args = if isGraphql then [] else pairs (asProps (held "body" case))

    for n in 1 .. urls.Length do
        harness.Run("list", entity = "w", point = pointOf case, args = args, ctrl = [ "paging", record ])
        |> ignore

        if n < answers.Length then
            equal (name, n, true) (name, n, held "hasMore" record)
        elif n = answers.Length then
            for part, want in pairs (asProps (held "paging" case)) do
                equal (name, part, want) (name, part, held part record)

    equal
        (name, [ for url in urls -> "http://api.test" + (if isGraphql then "/" else url) ])
        (name, harness.Urls)

    match held "bodies" case with
    | null -> ()
    | bodies ->
        let sent = [ for _, fetchdef in harness.Sent -> readJson (string (held "body" fetchdef)) ]
        equal (name, bodies) (name, sent)

let walks =
    suite
        "feature: paging"
        [ test "the pages of a list, wherever its answer and its request have them" (fun () ->
              for case in cases do
                  walked case

              printfn $"paging: {cases.Length} case(s) walked"
              equal 68 cases.Length)

          test "a result holds the record of its own page" (fun () ->
              let headers = [ "x-next-page", box "2"; "x-total-count", "5"; "link", "</w?page=2>; rel=\"next\"" ]
              let harness = paged [ "limit", 2 ] (always 200 headers (mapOf [ "items", items [ 1; 2 ] ]))
              let point = [ "args", box (mapOf [ "query", queryArgs [ "page" ] ]) ]
              let ran = harness.Run("list", entity = "w", point = point)
              equal [ "http://api.test/w?limit=2&page=1" ] harness.Urls

              let record =
                  mapOf [ "nextPage", 2; "totalCount", 5; "next", "/w?page=2"; "hasMore", true ]

              equal record ran.Result.Paging
              equal record (harness.Feature<PagingFeature>()).Last)

          test "a cursor of the caller's own starts where it says" (fun () ->
              let harness = paged [] (always 200 [] (mapOf [ "nextCursor", "abc"; "hasMore", true ]))
              let given = mapOf [ "cursor", "xyz" ]
              harness.Run("list", ctrl = [ "paging", given ]) |> ignore
              equal [ "http://api.test/widget?cursor=xyz" ] harness.Urls
              equal (mapOf [ "cursor", "abc"; "hasMore", true ]) given)

          test "only a list is paged, or what the options name" (fun () ->
              let point = [ "args", box (mapOf [ "query", queryArgs [ "page" ] ]) ]

              for options, op, query in
                  [ [], "load", ""
                    [], "list", "?page=1"
                    [ "ops", box (items [ "load" ]) ], "load", "?page=1"
                    [ "ops", items [ "load" ] ], "list", "" ] do
                  let harness = paged options fine
                  harness.Run(op, point = point) |> ignore
                  equal [ "http://api.test/widget" + query ] harness.Urls) ]

/// The requests of a walk after its first, one for each page while the record says that
/// more follow, and that record.
let private walk
    (options: (string * obj) list)
    (given: (string * obj) list)
    (point: (string * obj) list)
    (pages: ((string * obj) list * obj) list)
    : string list * Props =
    let server =
        numbered (fun n ->
            let headers, data = List.tryItem (n - 1) pages |> Option.defaultValue ([], null)
            answer 200 headers data)

    let harness = Harness([ "paging", options ], server, given)
    let record = Props()

    let list () =
        harness.Run("list", entity = "w", point = point, ctrl = [ "paging", record ]) |> ignore

    list ()

    while isTrue (held "hasMore" record) && harness.Sent.Length < 5 do
        list ()

    List.tail harness.Urls, record

let links =
    let link (url: string) : (string * obj) list * obj = [ "link", $"<{url}>; rel=\"next\"" ], null
    let next (value: obj) : (string * obj) list * obj = [], mapOf [ "next", value ]
    let byPage = [ "args", box (mapOf [ "query", queryArgs [ "page" ] ]) ]

    suite
        "feature: paging: a next page"
        [ test "is asked for by the cursor or the link that the answer holds" (fun () ->
              for what, options, pages, urls in
                  [ "a cursor", [], [ next "c3"; next "c6" ], [ "/w?cursor=c3"; "/w?cursor=c6" ]
                    "a URL",
                    [],
                    [ next "http://api.test/v2/w?cursor=c%2F3&limit=3"; next "/v2/w?cursor=c6" ],
                    [ "/v2/w?cursor=c%2F3&limit=3"; "/v2/w?cursor=c6" ]
                    "a header",
                    [],
                    [ link "http://api.test/w?after=b3"; link "/w?after=b6" ],
                    [ "/w?after=b3"; "/w?after=b6" ]
                    "a query alone",
                    [],
                    [ link "/v1/items?page=2"; link "?page=3" ],
                    [ "/v1/items?page=2"; "/v1/items?page=3" ]
                    "a relative path",
                    [],
                    [ link "/v1/items?page=2"; link "more?page=3" ],
                    [ "/v1/items?page=2"; "/v1/more?page=3" ]
                    "a cursor with a slash", [ "next", box "cursor" ], [ next "/c3" ], [ "/w?cursor=%2Fc3" ] ] do
                  let sent, record = walk options [] byPage pages
                  equal (what, [ for url in urls -> "http://api.test" + url ], false) (what, sent, record["hasMore"]))

          test "is asked for as the server wrote it" (fun () ->
              for root, pages, urls in
                  [ "http://api.test",
                    [ "/v1//items?page=2"; "more/?page=3" ],
                    [ "http://api.test/v1//items?page=2"; "http://api.test/v1//more/?page=3" ]
                    "http://api.test",
                    [ "/.//other.test/items?page=2" ],
                    [ "http://api.test//other.test/items?page=2" ]
                    "/api", [ "/.//other.test/items?page=2" ], [ "/other.test/items?page=2" ]
                    "http://api.test", [ "/v1/items/?page=2" ], [ "http://api.test/v1/items/?page=2" ] ] do
                  equal (root, urls) (root, fst (walk [] [ "base", root ] [] (List.map link pages))))

          test "at a server that the operation declares is asked for there" (fun () ->
              let files = [ "servers", box (items [ mapOf [ "url", "https://files.api.test/v1" ] ]) ]
              let pages = [ link "https://files.api.test/v1/w?after=b3"; link "/v1/w?after=c4" ]
              let sent, record = walk [] [] files pages

              equal
                  [ "https://files.api.test/v1/w?after=b3"; "https://files.api.test/v1/w?after=c4" ]
                  sent

              equal null (held "foreign" record))

          test "anywhere else is not asked for" (fun () ->
              let sent, record = walk [] [] [] [ link "https://files.api.test/v1/w?after=b3" ]
              equal ([], false) (sent, record["hasMore"])
              equal (null, "https://files.api.test/v1/w?after=b3") (held "next" record, record["foreign"])) ]
