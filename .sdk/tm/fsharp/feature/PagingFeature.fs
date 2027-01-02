// ProjectName SDK feature: paging - the pages of a list. What an answer says of the
// next page, wherever the server puts it, stands in the result's `paging` and in the
// map that the call's control holds as `paging`; a call with that map again asks for
// the next page.

namespace ProjectNameSdk.Feature

open System
open System.Collections.Generic
open System.Globalization
open System.Text.RegularExpressions
open ProjectNameSdk
open ProjectNameSdk.Util
open Voxgig.Struct

/// How a URL and the parts of a page are read.
module private Page =

    /// What the next page can be asked for with, best first.
    let parts = [ "cursor"; "next"; "nextPage" ]

    /// The places of a next page in a body. A body with one of them, even an empty
    /// one, says there whether a page follows, and its counts are not read.
    let places =
        [ "next"
          "cursor"
          "nextCursor"
          "next_cursor"
          "nextPage"
          "next_page"
          "hasMore"
          "has_more" ]

    let counts =
        [ "totalPages"
          "total_pages"
          "pageCount"
          "page_count"
          "lastPage"
          "last_page"
          "numPages"
          "num_pages"
          "pages" ]

    let sizes =
        [ "pageSize"
          "page_size"
          "perPage"
          "per_page"
          "itemsPerPage"
          "items_per_page"
          "limit" ]

    let private regex (pattern: string) : Regex =
        Regex(pattern, RegexOptions.IgnoreCase ||| RegexOptions.CultureInvariant)

    let private origin = regex "^[a-z][a-z0-9+.-]*://[^/?#]*"
    let private scheme = regex "^[a-z][a-z0-9+.-]*:"
    let private nextLink = regex "<([^>]+)>\\s*;\\s*rel=\"?next\"?"

    /// The part of a URL that names its host, as it is written.
    let hostOf (url: string) : string = (origin.Match url).Value

    /// The link of a Link header to the next page.
    let linkIn (header: string) : string = (nextLink.Match header).Groups[1].Value

    /// Text or a number. A last page often holds blank text where the others hold a
    /// cursor.
    let mark (value: obj) : obj =
        match value with
        | :? string as text when String.IsNullOrWhiteSpace text -> null
        | :? string -> value
        | _ when "number" = SdkOption.kindOf value -> value
        | _ -> null

    /// What stands for a next page. A scan that is over holds 0 there.
    let next (value: obj) : obj =
        match mark value with
        | null -> null
        | held when "0" = wireText held -> null
        | held -> held

    /// A whole number, or a text of digits alone.
    let whole (value: obj) : int64 option =
        match mark value with
        | null -> None
        | held ->
            let text = wireText held

            if text.Length <= 18 && Seq.forall Char.IsAsciiDigit text then
                Some(Int64.Parse(text, CultureInfo.InvariantCulture))
            else
                None

    /// A number as a record holds it.
    let number (value: float) : obj =
        if Double.IsInteger value && abs value < 1e15 then
            box (int64 value)
        else
            box value

    /// What an answer holds at a path that the model writes between backticks. The last
    /// name can hold dots, as `@odata.nextLink` does.
    let at (result: Result) (path: obj) : obj =
        let rec read (node: obj) (rest: string) : obj =
            match prop rest node, rest.IndexOf '.' with
            | null, dot when 0 <= dot -> read (prop (rest.Substring(0, dot)) node) (rest.Substring(dot + 1))
            | found, _ -> found

        match path with
        | :? string as path -> read (mapOf [ "headers", result.Headers; "body", result.Body ]) (path.Replace("`", ""))
        | _ -> null

    /// A link against the URL of the request that returned it. One on the operation's
    /// own origin, which a request that followed a link passes as `own`, comes back as
    /// its path and query, and any other whole. An absolute link stays as it is written.
    let resolve (link: string) (url: string) (own: string) : string =
        if String.IsNullOrEmpty url || scheme.IsMatch link then
            link
        else
            let isBare = "" = hostOf url

            let from =
                if isBare then
                    "http://placeholder.invalid" + (if url.StartsWith '/' then "" else "/") + url
                else
                    url

            match absolute from |> Option.bind (fun from -> relativeTo from link) with
            | None -> link
            | Some target ->
                let home = if isBare || "" = own then originOf from else own

                let form =
                    if home = originOf target.AbsoluteUri then
                        UriComponents.PathAndQuery
                    else
                        UriComponents.HttpRequestUrl

                target.GetComponents(form, UriFormat.UriEscaped)

    /// A URL's path as it is written, and the pairs of its query decoded.
    let split (url: string) : string * (string * string) list =
        let parted (text: string) (by: char) : string * string =
            match text.IndexOf by with
            | -1 -> text, ""
            | at -> text.Substring(0, at), text.Substring(at + 1)

        let path, query = parted (fst (parted (url.Substring(hostOf(url).Length)) '#')) '?'
        let decoded (text: string) = Uri.UnescapeDataString(text.Replace('+', ' '))

        path,
        [ for pair in query.Split('&', StringSplitOptions.RemoveEmptyEntries) do
              let name, value = parted pair '='
              decoded name, decoded value ]

type PagingFeature() =
    inherit BaseFeature(Name = "paging")

    let mutable options = Props()
    let mutable ops: string list = []
    let mutable limit: obj = null
    let mutable last: Props = null

    let isGraphql (point: Props) : bool = isText "graphql" (prop "kind" point)

    /// Where the model says that a list of this endpoint puts the parts of a page.
    let formOf (point: Props) : Props =
        asProps (propAt [ "transform"; "page" ] point) |> orElse Props

    /// What a route calls a part: an option's name for it, else the model's.
    let nameOf (point: Props) (part: string) : string =
        if "cursor" = part && isGraphql point then
            foptStr options "afterVar" "after"
        else
            let kind = if "nextPage" = part then "page" else part
            let own = foptStr (asProps (held "param" (formOf point))) kind kind
            foptStr options (kind + "Param") own

    let isInBody (point: Props) (name: string) : bool =
        itemsIn (prop "fields" point) |> List.exists (isText name)

    /// Whether a route declares what it calls a part.
    let declares (point: Props) (part: string) : bool =
        let name = nameOf point part

        isInBody point name
        || itemsIn (propAt [ "args"; "query" ] point) @ itemsIn (propAt [ "graphql"; "vars" ] point)
           |> List.exists (fun arg -> isText name (prop "name" arg) || isText name (prop "orig" arg))

    /// The parts that a route can be asked with, best first. A link holds its own
    /// request, and a server may ignore a name that its route does not declare.
    let orderOf (point: Props) : string list =
        let declared, loose =
            Page.parts |> List.partition (fun part -> "next" = part || declares point part)

        if isGraphql point then
            List.filter ((=) "cursor") declared
        else
            declared @ loose

    let startOf (point: Props) : int =
        foptInt options "startPage" (foptInt (formOf point) "start" 1)

    /// The number that asks for the first page, where the route declares one or an
    /// option does. Else none, as a server may refuse what it does not declare.
    let firstOf (point: Props) : obj =
        let takesCursor =
            not (isNull (held "cursor" (formOf point))) || declares point "cursor"

        let isSet =
            [ "pageParam"; "startPage" ]
            |> List.exists (fun key -> not (isNull (held key options)))

        if declares point "nextPage" || (isSet && not takesCursor) then
            startOf point
        else
            null

    /// A name travels in the body where the route's body declares it, else in the
    /// query.
    let placeOf (ctx: Context) (name: string) : Props =
        let spec = ctx.Spec

        if not (isInBody ctx.Point name) then
            spec.Query
        else
            if isNull spec.Body then
                spec.Body <- Props()

            asProps spec.Body |> orElse (fun () -> spec.Query)

    let fill (ctx: Context) (part: string) (value: obj) : unit =
        let name = nameOf ctx.Point part
        let place = placeOf ctx name

        if not (isNull value) && isNull (held name place) then
            place[name] <- value

    let isForeign (ctx: Context) (link: string) : bool =
        "" <> Page.hostOf link && not (isApiOrigin ctx link null)

    /// The request goes to the link's path and query, on its base's origin unless the
    /// link names another of the API's. A name that the link repeats holds a list.
    let follow (spec: Spec) (next: string) : unit =
        let path, query = Page.split next
        let start = textOr "" spec.Base

        let asked =
            query
            |> List.groupBy fst
            |> List.map (fun (name, all) ->
                match List.map (snd >> box) all with
                | [ value ] -> name, value
                | values -> name, Items values)
            |> mapOf

        for name in spec.AuthQuery do
            asked[name] <- held name spec.Query

        spec.Base <-
            match originOf next with
            | other when "" <> other && originOf start <> other -> other
            | _ -> Page.hostOf start

        spec.Prefix <- ""
        spec.Path <- path
        spec.Suffix <- ""
        spec.Followed <- true
        spec.Query <- asked

    /// Relay's pages go by the operation's variables: the cursor is `after` and the
    /// page's size `first`. A server refuses a variable that the operation does not
    /// declare.
    let askGraphql (ctx: Context) (paging: Props) : unit =
        match ctx.Spec.Body with
        | :? Props as body ->
            let variables = asProps (held "variables" body) |> orElse Props
            body["variables"] <- variables

            let bind (name: string) (value: obj) =
                let isDeclared =
                    itemsIn (propAt [ "graphql"; "vars" ] ctx.Point) |> List.exists (prop "name" >> isText name)

                if isDeclared && not (isNull value) then
                    variables[name] <- value

            bind (nameOf ctx.Point "cursor") (held "cursor" paging)
            let size = foptStr options "firstVar" "first"

            if isNull (held size variables) then
                bind size limit
        | _ -> ()

    /// What the request just answered asked for a part with.
    let askedFor (ctx: Context) (part: string) : obj =
        let name = nameOf ctx.Point part

        match ctx.Spec with
        | null -> null
        | spec when isGraphql ctx.Point -> prop "variables" spec.Body |> prop name
        | spec when isInBody ctx.Point name && not (isNull (asProps spec.Body)) -> prop name spec.Body
        | spec -> held name spec.Query

    /// The page after the one asked for, on a route that takes a page's number.
    let pageAfter (ctx: Context) : float option =
        if isGraphql ctx.Point || not (declares ctx.Point "nextPage") then
            None
        else
            askedFor ctx "nextPage" |> fnumber |> Option.map ((+) 1.0)

    let homeOf (ctx: Context) : string =
        textOr "" (held "origin" (asProps (held "paging" ctx.Out)))

    /// Whether following a link would send the request just answered once more, with
    /// the page's size and the credential that a followed link is given.
    let repeats (ctx: Context) (link: string) : bool =
        let spec = ctx.Spec

        let sentTo (url: string) =
            let path, query = Page.split url
            let size = nameOf ctx.Point "limit"

            let pairs =
                [ yield! query
                  if not (isNull limit || List.exists (fst >> (=) size) query) then
                      size, wireText limit ]
                |> List.filter (fun (name, _) -> not (List.contains name spec.AuthQuery))

            // A link that names no origin is on the base's own.
            let origin =
                [ originOf url; homeOf ctx; originOf spec.Url ] |> List.tryFind ((<>) "")

            origin, path.TrimStart '/', List.sort pairs

        not (isNull spec || String.IsNullOrEmpty spec.Url) && sentTo spec.Url = sentTo link

    /// Whether a part holds what the request just answered was asked with.
    let isSame (ctx: Context) (part: string) (value: obj) : bool =
        let text (value: obj) =
            if StructUtils.isnode value then
                StructUtils.stringify (sentForm value)
            else
                wireText value

        match part, value, askedFor ctx part with
        | _, null, _ -> false
        | "next", (:? string as link), _ -> repeats ctx link
        | _, _, null -> false
        | _, _, asked -> text asked = text value

    /// Whether the counts in an answer, its pages before its size and total, leave one
    /// more.
    let isCounted (ctx: Context) (paging: Props) : bool =
        let result = ctx.Result
        let form = formOf ctx.Point

        let count (part: string) (names: string list) : float option =
            match held part form with
            | null -> names |> List.tryPick (fun name -> Page.whole (prop name result.Body))
            | path -> Page.whole (Page.at result path)
            |> Option.map float

        let statesNext =
            [ "cursor"; "next"; "more" ] |> List.exists (fun part -> not (isNull (held part form)))
            || (match result.Body with
                | :? Props as body -> List.exists body.ContainsKey Page.places
                | _ -> false)
            || [ "link"; "x-next-page" ]
               |> List.exists (fun name -> not (isNull (fheaderGet result.Headers name |> Option.toObj)))

        match pageAfter ctx with
        | Some after when not statesNext ->
            let gone = after - float (startOf ctx.Point)

            match count "pages" Page.counts, count "size" Page.sizes, fnumber (held "totalCount" paging) with
            | Some pages, _, _ -> gone < pages
            | None, Some size, Some total -> 0.0 < size && gone * size < total
            | _ -> false
        | _ -> false

    /// The walk goes on with the first part that asks for something new, else with the
    /// cursor of a scroll. A part that comes before it leaves the record.
    let advance (ctx: Context) (paging: Props) : unit =
        let order = orderOf ctx.Point
        let given = order |> List.filter (fun part -> not (isNull (held part paging)))

        let onward =
            given
            |> List.tryFind (fun part -> not (isSame ctx part (held part paging)))
            |> Option.orElseWith (fun () ->
                given |> List.tryFind (fun part -> "cursor" = part && declares ctx.Point part))

        paging["hasMore"] <- onward.IsSome

        match onward with
        | None -> paging["unreachable"] <- true
        | Some part ->
            for before in List.takeWhile ((<>) part) order do
                paging.Remove before |> ignore

    /// Under the `next` option's default a URL or an absolute path is a link, and
    /// anything else a cursor; `cursor` and `url` say which it is.
    let isLink (text: string) : bool =
        match foptStr options "next" "auto" with
        | "url" -> true
        | "cursor" -> false
        | _ -> "" <> Page.hostOf text || text.StartsWith '/'

    /// The link that a value holds. HAL writes one as an object.
    let linkOf (value: obj) : obj =
        match value with
        | :? Props as holder ->
            [ "href"; "url"; "uri" ]
            |> List.tryPick (fun name -> held name holder |> textOr null |> Page.mark |> Option.ofObj)
            |> Option.toObj
        | _ ->
            match Page.next value with
            | :? string as text when isLink text -> text
            | _ -> null

    /// Text or a number, and an object or a list too where the body carries it.
    let cursorOf (point: Props) (value: obj) : obj =
        if StructUtils.isnode value && not (StructUtils.isempty value) && isInBody point (nameOf point "cursor") then
            value
        else
            Page.next value

    let read (ctx: Context) (isEmpty: bool) : unit =
        let result = ctx.Result
        let point = ctx.Point
        let form = formOf point
        let body = asProps result.Body

        // The first of several readings that gives something.
        let firstIn (readings: (unit -> obj) list) : obj =
            readings |> List.tryPick (fun reading -> Option.ofObj (reading ())) |> Option.toObj

        let header (name: string) : obj =
            fheaderGet result.Headers name |> Option.toObj

        let numberIn (value: obj) : obj =
            match fnumber value with
            | Some number -> Page.number number
            | None -> null

        // A part that the model finds in the answer is read at its path alone.
        let part (name: string) (usual: obj) : obj =
            match held name form with
            | null -> usual
            | path -> Page.at result path

        let isPlaced (name: string) = not (isNull (held name form))

        let paging =
            mapOf
                [ "page", numberIn (header "x-page")
                  "totalCount",
                  firstIn
                      [ fun () -> numberIn (header "x-total-count")
                        fun () -> numberIn (Page.mark (part "total" null)) ]
                  "nextPage", Page.next (numberIn (header "x-next-page"))
                  "next", Page.mark (Page.linkIn (textOr "" (header "link")))
                  "hasMore", false ]

        let set (name: string) (value: obj) : unit = paging[name] <- value

        let keep (name: string) (value: obj) : unit =
            set name (firstIn [ (fun () -> held name paging); (fun () -> value) ])

        // Whether another page follows, where the answer states it: the last word of it.
        let stated = List<bool>()

        let state (value: obj) : unit =
            match value with
            | :? bool as more -> stated.Add more
            | _ -> ()

        // A connection's cursor stands beside its nodes, at the paths that the model has.
        match asProps (propAt [ "graphql"; "page" ] point), body with
        | null, _
        | _, null -> ()
        | page, body ->
            let heldAt (node: obj) (name: string) : obj =
                match held name page with
                | Filled path -> StructUtils.getpath (node, path)
                | _ -> null

            let connection = heldAt body "connpath" |> orElse (fun () -> body)
            set "cursor" (Page.mark (heldAt connection "cursor"))
            state (heldAt connection "more")

        // A `next` is a link, the number of a page, a cursor, or whether one follows.
        let onward = part "next" (held "next" body)
        let next = cursorOf point onward

        match linkOf onward, Page.whole next with
        | null, Some number when
            "cursor" <> foptStr options "next" "auto" && declares point "nextPage" && not (declares point "cursor")
            ->
            keep "nextPage" number
        | null, _ -> set "cursor" (firstIn [ (fun () -> next); (fun () -> held "cursor" paging) ])
        | link, _ when isPlaced "next" -> set "next" link
        | link, _ -> keep "next" link

        state (part "more" onward)

        if isPlaced "cursor" then
            set "cursor" (cursorOf point (part "cursor" null))

        if not (isNull body) then
            if not (isPlaced "cursor") then
                // Beside a next cursor, even an empty one, `cursor` names the page at hand.
                let names =
                    match [ "nextCursor"; "next_cursor" ] with
                    | names when List.exists body.ContainsKey names -> names
                    | _ -> [ "cursor" ]

                let found = names |> List.tryPick (fun name -> Option.ofObj (cursorOf point (held name body)))
                set "cursor" (firstIn [ (fun () -> Option.toObj found); (fun () -> held "cursor" paging) ])

            let pages = [ held "nextPage" body; held "next_page" body ]
            let page = pages |> List.tryPick (Page.next >> Option.ofObj) |> Option.toObj

            let link =
                if (Page.whole page).IsSome then
                    null
                else
                    pages |> List.tryPick (linkOf >> Option.ofObj) |> Option.toObj

            if isNull link then keep "nextPage" page
            elif not (isPlaced "next") then keep "next" link

            if not (isPlaced "more") then
                state (held "has_more" body)
                state (held "hasMore" body)

        // A link to an origin that is not the API's is recorded, never followed.
        match held "next" paging with
        | :? string as link ->
            let link = Page.resolve link (if isNull ctx.Spec then null else ctx.Spec.Url) (homeOf ctx)

            if isForeign ctx link then
                set "foreign" link
                set "next" null
            else
                set "next" link
        | _ -> ()

        // An unchanged cursor is no next one where no record came with it, or where the
        // link that was followed held it.
        let isFollowed = not (isNull ctx.Spec) && ctx.Spec.Followed

        if (isEmpty || isFollowed) && isSame ctx "cursor" (held "cursor" paging) then
            set "cursor" null

        // What the server states wins over what a cursor implies: a last page often
        // carries both a cursor and the word that no page follows.
        let isGiven =
            "foreign" :: Page.parts |> List.exists (fun part -> not (isNull (held part paging)))

        let isMore =
            Seq.tryLast stated
            |> Option.defaultWith (fun () -> isGiven || (not isEmpty && isCounted ctx paging))

        if isMore then
            if not isGiven then
                set "nextPage" (pageAfter ctx |> Option.map Page.number |> Option.toObj)

            advance ctx paging

        // What there is none of is not in the record.
        let record = mapOf (pairs paging |> List.filter (snd >> isNull >> not))
        result.Paging <- record
        last <- record

        if not (isNull ctx.Ctrl) then
            match ctx.Ctrl.Paging with
            | null -> ctx.Ctrl.Paging <- record
            | given ->
                // The caller's own map.
                given.Clear()

                for name, value in pairs record do
                    given[name] <- value

    let isList (ctx: Context) : bool = List.contains (snd (fcalled ctx)) ops

    /// The record of the last list, whichever entity it was of.
    member _.Last = last

    override _.Init(_, given) =
        options <- given
        ops <- foptStrList given "ops" |> Option.defaultValue [ "list" ]
        limit <- held "limit" given

    override _.PreRequest(ctx) =
        if isList ctx && not (isNull ctx.Spec) then
            let paging =
                (if isNull ctx.Ctrl then null else ctx.Ctrl.Paging) |> orElse Props

            if isGraphql ctx.Point then
                askGraphql ctx paging
            else
                let isAsked (part: string) =
                    match part, held part paging with
                    | "next", (:? string as link) -> not (isForeign ctx link)
                    | "next", _ -> false
                    | _, value -> not (isNull value)

                match orderOf ctx.Point |> List.tryFind isAsked with
                | Some "cursor" ->
                    let name = nameOf ctx.Point "cursor"
                    (placeOf ctx name)[name] <- held "cursor" paging
                | Some "next" ->
                    ctx.Out["paging"] <- mapOf [ "origin", originOf (textOr "" ctx.Spec.Base) ]
                    follow ctx.Spec (textOr "" (held "next" paging))
                | _ ->
                    // A record has the page just fetched as `page` and the one to ask for
                    // as `nextPage`.
                    [ held "nextPage" paging; held "page" paging; firstOf ctx.Point ]
                    |> List.tryFind (isNull >> not)
                    |> Option.iter (fill ctx "nextPage")

                fill ctx "limit" limit

    override _.PreResult(ctx) =
        if isList ctx && not (isNull ctx.Result) then
            read ctx false

    // Only now are the records of a page unwrapped. One without any ends a scroll.
    override _.PreDone(ctx) =
        if isList ctx && not (isNull ctx.Result || isNull ctx.Result.Paging) then
            match ctx.Result.Resdata with
            | :? Items as records when 0 = records.Count -> read ctx true
            | _ -> ()
