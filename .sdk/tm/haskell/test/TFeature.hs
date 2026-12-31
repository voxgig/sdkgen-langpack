-- Feature behaviour tests. Each feature is driven through the mini operation
-- pipeline (Harness) against a mock transport, with injected clocks / idgen /
-- keygen so timing and id features are deterministic. Feature tracking is
-- inspected on client._<name> (trackGet); where a feature exposes no track
-- field the sent request (recordingServer) or the op result is asserted.
-- Mirrors the rust donor tests/feature_test.rs at the same depth.

{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE PatternSynonyms #-}

module TFeature (tests) where

import Control.Concurrent (yield)
import Control.Exception (IOException, throwIO, try)
import Control.Monad (forM, forM_, replicateM, replicateM_, when)
import Data.IORef
import Data.List (sort)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import System.Environment (lookupEnv, setEnv, unsetEnv)

import VoxgigStruct (Value (..), pattern Str, clone, deepEqual, emptyMap, emptyList, isNoval, keysof, listItems, mapEntries, vint)
import SdkJson (jsonRead)
import SdkTypes
import SdkHelpers
import SdkRuntime (cleanUtil, randomBytesFrom)
import SdkFeatures (CacheHeld (..), appendList, cacheFeatureOver, direct, siphash24, hex64, trimList)
import Harness
import Testutil

-- What clean makes of `text` on a real client whose proxy URL is `url`.
proxyClean :: String -> String -> IO String
proxyClean url text = do
  popts <- jo [("active", VBool True), ("url", Str url)]
  fm <- jo [("proxy", popts)]
  off <- jo [("active", VBool False)]
  sdk <- newSdkAt =<< jo [("auth", off), ("feature", fm)]
  mroot <- readIORef (clRootctx sdk)
  case mroot of
    Nothing -> pure ""
    Just root -> vstring <$> cleanUtil root (Str text)

-- number field of a tracking bucket (absent -> -999)
bnum :: Value -> String -> IO Double
bnum m k = do v <- getp m k; pure (case v of VNum n -> n; _ -> -999)

-- length of a list-valued bucket field (absent -> 0)
blen :: Value -> String -> IO Int
blen m k = do v <- getp m k; case v of VList r -> length <$> readIORef r; _ -> pure 0

-- header on the op's final spec (features stamp spec.headers during PreRequest)
specHeader :: OpResult -> String -> IO Value
specHeader r name = do
  sp <- readIORef (cSpec (orCtx r))
  case sp of { VMap _ -> do { h <- getp sp "headers"; headerCI h name }; _ -> pure VNoval }

-- recorded (call n) fetchdef / header / url off a recordingServer
recAt :: IORef [Value] -> Int -> IO Value
recAt calls i = do cs <- readIORef calls; pure (if i >= 0 && i < length cs then cs !! i else VNoval)

recFetchdef :: IORef [Value] -> Int -> IO Value
recFetchdef calls i = do r <- recAt calls i; getp r "fetchdef"

recHeader :: IORef [Value] -> Int -> String -> IO Value
recHeader calls i name = do fd <- recFetchdef calls i; h <- getp fd "headers"; headerCI h name

recUrl :: IORef [Value] -> Int -> IO String
recUrl calls i = do r <- recAt calls i; getStrD r "url" ""

-- resmap status (feature failure surfaces status onto the result map)
resStatus :: OpResult -> IO Int
resStatus r = do st <- getp (orResult r) "status"; pure (toInt st)

resHeader :: OpResult -> String -> IO Value
resHeader r name = do h <- getp (orResult r) "headers"; case h of { VMap _ -> headerCI h name; _ -> pure VNoval }

hexDigits :: Int -> String -> Bool
hexDigits n text = length text == n && all (`elem` "0123456789abcdef") text

allOfTheirOwn :: Eq a => [a] -> Bool
allOfTheirOwn [] = True
allOfTheirOwn (x : rest) = x `notElem` rest && allOfTheirOwn rest

startsWith :: String -> String -> Bool
startsWith pfx s = take (length pfx) s == pfx

endsW :: String -> String -> Bool
endsW suf s = length s >= length suf && drop (length s - length suf) s == suf

vfnStr :: (String -> String) -> Value
vfnStr f = VFunc (\_ v _ _ -> pure (Str (f (vstring v))))

listVals :: Value -> IO [Value]
listVals v = case v of VList r -> readIORef r; _ -> pure []

-- Whether a feature counts each record and holds the last of them: `made`
-- gives the count and the list after so many records, and `second` knows the
-- second one, the oldest left. A thousand stay by default.
keepsLast :: (Int -> [(String, Value)] -> IO (Int, Value)) -> (Value -> IO Bool) -> IO Bool
keepsLast made second = and <$> forM cases (\(records, kept, more) -> do
  (count, list) <- made records more
  held <- listVals list
  oldest <- case held of r : _ -> second r; [] -> pure True
  pure (count == records && length held == kept && oldest))
  where cases = [(3, 2, [("max", VNum 2)]), (3, 0, [("max", VNum 0)]), (3, 0, [("max", VNum (-1))]), (1001, 1000, [])]

-- Whether a feature whose max is zero or below keeps nothing, and still tells
-- its callback of each record.
keepsNothing :: String -> String -> String -> IO Bool
keepsNothing name callback list = and <$> forM [0, -1] (\most -> do
  told <- newIORef (0 :: Int)
  opts <- jo [("max", VNum most), (callback, vfunc0 (VNoval <$ modifyIORef' told (+ 1)))]
  h <- makeClientH [(name, opts)] Nothing []
  _ <- runOpH h defaultOpArgs
  _ <- runOpH h (defaultOpArgs { oaOp = "list" })
  held <- flip blen list =<< trackGet (hClient h) name
  (== (2, 0)) . flip (,) held <$> readIORef told)

-- An answer whose json reads its text.
texted :: String -> IO Value
texted text = do
  headers <- emptyMap
  jo [ ("status", VNum 200), ("statusText", Str "OK"), ("headers", headers), ("body", Str text)
     , ("json", vfunc0 (jsonRead (T.pack text))) ]

-- A client with the cache, and what the cache holds.
cached :: [(String, Value)] -> Server -> IO (Harness, IORef CacheHeld)
cached opts srv = do
  h <- makeClientH [] (Just srv) []
  held <- newIORef (CacheHeld [] 0)
  ftr <- cacheFeatureOver held
  fInit ftr (hRootctx h) =<< jo (("active", VBool True) : opts)
  pure (h, held)

-- What the config says of a list's paging, the answer the list gets, the
-- requests it sends and the record it leaves. One with 'answers' gets them in
-- turn, and its record is that of the last one. JSON, quoted with '.
pagingCases :: String
pagingCases =
  "[\
  \  {'name': 'a cursor at another path', 'page': {'cursor': 'body.meta.after'},\
  \    'res': {'cursor': 'c1', 'meta': {'after': 'c2'}},\
  \    'urls': ['/w', '/w?cursor=c2'], 'paging': {'cursor': 'c2', 'hasMore': true}},\
  \  {'name': 'no cursor at its path', 'page': {'cursor': 'body.meta.after'},\
  \    'res': {'cursor': 'c1', 'meta': {'after': ''}},\
  \    'urls': ['/w'], 'paging': {'cursor': null, 'hasMore': false}},\
  \  {'name': 'a cursor in the body', 'fields': ['about', 'cursor', 'limit'],\
  \    'options': {'limit': 5}, 'body': {'about': 'x'}, 'res': {'next_cursor': 'c2'},\
  \    'urls': ['/w', '/w'], 'paging': {'cursor': 'c2', 'hasMore': true},\
  \    'bodies': [{'about': 'x', 'limit': 5}, {'about': 'x', 'cursor': 'c2', 'limit': 5}]},\
  \  {'name': 'a page number in the body', 'fields': ['page'], 'res': {'next_page': 2},\
  \    'urls': ['/w', '/w'], 'paging': {'nextPage': 2, 'hasMore': true},\
  \    'bodies': [{'page': 1}, {'page': 2}]},\
  \  {'name': 'a more flag that wins over a cursor',\
  \    'page': {'cursor': 'body.page.end', 'more': 'body.page.more'},\
  \    'res': {'has_more': true, 'page': {'end': 'c9', 'more': false}},\
  \    'urls': ['/w'], 'paging': {'cursor': 'c9', 'hasMore': false}},\
  \  {'name': 'a total', 'page': {'total': 'body.meta.count'},\
  \    'res': {'meta': {'count': 240}},\
  \    'urls': ['/w'], 'paging': {'totalCount': 240, 'hasMore': false}},\
  \  {'name': 'a total the header states', 'page': {'total': 'body.meta.count'},\
  \    'headers': {'x-total-count': '5'}, 'res': {'meta': {'count': 240}},\
  \    'urls': ['/w'], 'paging': {'totalCount': 5, 'hasMore': false}},\
  \  {'name': 'a relative next link at another path', 'page': {'next': 'body.links.next'},\
  \    'options': {'next': 'url'}, 'res': {'links': {'next': '?after=2'}},\
  \    'urls': ['/w', '/w?after=2'], 'paging': {'next': '/w?after=2', 'hasMore': true}},\
  \  {'name': 'a route that takes a cursor', 'query': ['cursor'],\
  \    'res': {}, 'urls': ['/w'], 'paging': {'hasMore': false}},\
  \  {'name': 'a route that takes a cursor and a page number', 'query': ['cursor', 'page'],\
  \    'res': {}, 'urls': ['/w?page=1'], 'paging': {'hasMore': false}},\
  \  {'name': 'a blank cursor',\
  \    'answers': [{'res': {'next_cursor': 'c2'}}, {'res': {'next_cursor': ' '}}],\
  \    'urls': ['/w', '/w?cursor=c2'],\
  \    'paging': {'cursor': null, 'hasMore': false, 'unreachable': null}},\
  \  {'name': 'a blank header',\
  \    'answers': [{'res': {}, 'headers': {'x-next-page': '2'}},\
  \      {'res': {}, 'headers': {'x-next-page': '', 'x-total-count': ''}}],\
  \    'urls': ['/w', '/w?page=2'],\
  \    'paging': {'nextPage': null, 'totalCount': null, 'hasMore': false}},\
  \  {'name': 'a cursor of 0', 'query': ['cursor'],\
  \    'answers': [{'res': {'next_cursor': 7}}, {'res': {'next_cursor': 0}}],\
  \    'urls': ['/w', '/w?cursor=7'], 'paging': {'cursor': null, 'hasMore': false}},\
  \  {'name': 'a next page of 0',\
  \    'answers': [{'res': {}, 'headers': {'x-next-page': '2'}},\
  \      {'res': {}, 'headers': {'x-next-page': '0'}}],\
  \    'urls': ['/w', '/w?page=2'], 'paging': {'nextPage': null, 'hasMore': false}},\
  \  {'name': 'a next page of false',\
  \    'answers': [{'res': {'next_page': 2}}, {'res': {'next_page': false}}],\
  \    'urls': ['/w', '/w?page=2'], 'paging': {'nextPage': null, 'hasMore': false}},\
  \  {'name': 'more pages by their number', 'query': ['page'],\
  \    'answers': [{'res': {'has_more': true}}, {'res': {'has_more': true}},\
  \      {'res': {'has_more': false}}],\
  \    'urls': ['/w?page=1', '/w?page=2', '/w?page=3'],\
  \    'paging': {'nextPage': null, 'hasMore': false, 'unreachable': null}},\
  \  {'name': 'more pages by their number in the body', 'fields': ['page'],\
  \    'answers': [{'res': {'has_more': true}}, {'res': {'has_more': false}}],\
  \    'urls': ['/w', '/w'], 'paging': {'nextPage': null, 'hasMore': false},\
  \    'bodies': [{'page': 1}, {'page': 2}]},\
  \  {'name': 'more pages and nothing to ask with',\
  \    'answers': [{'res': {'has_more': true}}],\
  \    'urls': ['/w'],\
  \    'paging': {'nextPage': null, 'hasMore': false, 'unreachable': true}},\
  \  {'name': 'a link to the page just asked for', 'query': ['page'], 'options': {'limit': 5},\
  \    'answers': [{'res': {'next': '/w?page=1'}}],\
  \    'urls': ['/w?limit=5&page=1'],\
  \    'paging': {'next': '/w?page=1', 'hasMore': false, 'unreachable': true}},\
  \  {'name': 'the page number just asked for', 'query': ['page'],\
  \    'answers': [{'res': {'next_page': 2}}, {'res': {'next_page': 2}}],\
  \    'urls': ['/w?page=1', '/w?page=2'],\
  \    'paging': {'nextPage': 2, 'hasMore': false, 'unreachable': true}},\
  \  {'name': 'a cursor that comes back',\
  \    'answers': [{'res': {'next_cursor': 'c2'}}, {'res': {'next_cursor': 'c2'}}],\
  \    'urls': ['/w', '/w?cursor=c2'],\
  \    'paging': {'cursor': 'c2', 'hasMore': false, 'unreachable': true}},\
  \  {'name': 'a scroll until a page is empty', 'query': ['cursor'],\
  \    'page': {'cursor': 'headers.x-cursor'},\
  \    'answers': [{'res': [1], 'headers': {'x-cursor': 's1'}},\
  \      {'res': [2], 'headers': {'x-cursor': 's1'}},\
  \      {'res': [], 'headers': {'x-cursor': 's1'}}],\
  \    'urls': ['/w', '/w?cursor=s1', '/w?cursor=s1'],\
  \    'paging': {'cursor': null, 'hasMore': false, 'unreachable': null}},\
  \  {'name': 'an empty page with a new cursor', 'query': ['cursor'],\
  \    'page': {'cursor': 'headers.x-cursor'},\
  \    'answers': [{'res': [], 'headers': {'x-cursor': 'c2'}}, {'res': [1], 'headers': {}}],\
  \    'urls': ['/w', '/w?cursor=c2'], 'paging': {'cursor': null, 'hasMore': false}},\
  \  {'name': 'a link beside the cursor just asked for', 'query': ['cursor'],\
  \    'answers': [{'res': {'next_cursor': 'c2'}},\
  \      {'res': {'cursor': 'c2', 'next': '/w?cursor=c3'}}, {'res': {'cursor': 'c3'}}],\
  \    'urls': ['/w', '/w?cursor=c2', '/w?cursor=c3'],\
  \    'paging': {'cursor': null, 'hasMore': false}},\
  \  {'name': 'a page number beside a cursor the route does not declare', 'query': ['page'],\
  \    'answers': [{'res': {'next_cursor': 'c2', 'next_page': 2}}, {'res': {}}],\
  \    'urls': ['/w?page=1', '/w?page=2'], 'paging': {'hasMore': false}},\
  \  {'name': 'a cursor beside an empty next cursor',\
  \    'answers': [{'res': {'cursor': 'c1', 'next_cursor': null}}],\
  \    'urls': ['/w'], 'paging': {'cursor': null, 'hasMore': false}},\
  \  {'name': 'a link to another origin',\
  \    'answers': [{'res': {'next': 'https://other.test/w?page=2'}}],\
  \    'urls': ['/w'],\
  \    'paging': {'next': null, 'foreign': 'https://other.test/w?page=2',\
  \      'hasMore': false, 'unreachable': true}},\
  \  {'name': 'a URL for the next page',\
  \    'answers': [{'res': {'next_page': 'http://api.test/w?page=2'}}, {'res': {'next_page': null}}],\
  \    'urls': ['/w', '/w?page=2'], 'paging': {'next': null, 'nextPage': null, 'hasMore': false}},\
  \  {'name': 'a path for the next page',\
  \    'answers': [{'res': {'nextPage': '/w?after=2'}}, {'res': {'nextPage': ''}}],\
  \    'urls': ['/w', '/w?after=2'], 'paging': {'next': null, 'nextPage': null, 'hasMore': false}},\
  \  {'name': 'a page number where a next is a link', 'options': {'next': 'url'},\
  \    'answers': [{'res': {'next_page': '2'}}, {'res': {}}],\
  \    'urls': ['/w', '/w?page=2'], 'paging': {'next': null, 'hasMore': false}},\
  \  {'name': 'a next that is a page number', 'query': ['page'],\
  \    'answers': [{'res': {'next': 2}}, {'res': {'next': '3'}}, {'res': {'next': null}}],\
  \    'urls': ['/w?page=1', '/w?page=2', '/w?page=3'],\
  \    'paging': {'cursor': null, 'nextPage': null, 'hasMore': false}},\
  \  {'name': 'a page number at another path', 'page': {'next': 'body.meta.next'}, 'query': ['page'],\
  \    'answers': [{'res': {'meta': {'next': 2}}}, {'res': {'meta': {'next': null}}}],\
  \    'urls': ['/w?page=1', '/w?page=2'], 'paging': {'cursor': null, 'hasMore': false}},\
  \  {'name': 'a number on a route that takes a cursor', 'query': ['cursor', 'page'],\
  \    'answers': [{'res': {'next': 2}}, {'res': {'next': null}}],\
  \    'urls': ['/w?page=1', '/w?cursor=2'], 'paging': {'cursor': null, 'hasMore': false}},\
  \  {'name': 'a number the option reads as a cursor', 'options': {'next': 'cursor'}, 'query': ['page'],\
  \    'answers': [{'res': {'next': 2}}, {'res': {'next': null}}],\
  \    'urls': ['/w?page=1', '/w?cursor=2'], 'paging': {'cursor': null, 'hasMore': false}},\
  \  {'name': 'a link inside a next',\
  \    'answers': [{'res': {'next': {'href': '?after=2'}}}, {'res': {'next': {'url': '/w?after=3'}}},\
  \      {'res': {'next': {'page': 4}}}],\
  \    'urls': ['/w', '/w?after=2', '/w?after=3'],\
  \    'paging': {'next': null, 'cursor': null, 'hasMore': false}},\
  \  {'name': 'a link inside an object at another path', 'page': {'next': 'body._links.next'},\
  \    'answers': [{'res': {'_links': {'next': {'href': '?page=2'}}}}, {'res': {'_links': {}}}],\
  \    'urls': ['/w', '/w?page=2'], 'paging': {'next': null, 'cursor': null, 'hasMore': false}},\
  \  {'name': 'a next that is a flag', 'query': ['page'],\
  \    'answers': [{'res': {'next': true}}, {'res': {'next': false}}],\
  \    'urls': ['/w?page=1', '/w?page=2'], 'paging': {'cursor': null, 'nextPage': null, 'hasMore': false}},\
  \  {'name': 'a flag where the cursor belongs', 'page': {'cursor': 'body.meta.after'},\
  \    'answers': [{'res': {'meta': {'after': true}}}],\
  \    'urls': ['/w'], 'paging': {'cursor': null, 'hasMore': false}},\
  \  {'name': 'an object where a cursor goes in the query', 'query': ['cursor'],\
  \    'answers': [{'res': {'next_cursor': {'id': 5}}}],\
  \    'urls': ['/w'], 'paging': {'cursor': null, 'hasMore': false}},\
  \  {'name': 'an object where a cursor goes in the body', 'fields': ['about', 'cursor'],\
  \    'body': {'about': 'x'},\
  \    'answers': [{'res': {'next_cursor': {'id': 5}}}, {'res': {'next_cursor': [6]}},\
  \      {'res': {'next_cursor': {}}}],\
  \    'urls': ['/w', '/w', '/w'], 'paging': {'cursor': null, 'hasMore': false},\
  \    'bodies': [{'about': 'x'}, {'about': 'x', 'cursor': {'id': 5}}, {'about': 'x', 'cursor': [6]}]},\
  \  {'name': 'a page count', 'query': ['page'],\
  \    'answers': [{'res': {'totalPages': 3}}, {'res': {'totalPages': 3}}, {'res': {'totalPages': 3}}],\
  \    'urls': ['/w?page=1', '/w?page=2', '/w?page=3'],\
  \    'paging': {'nextPage': null, 'hasMore': false, 'unreachable': null}},\
  \  {'name': 'a page count at another path', 'page': {'pages': 'body.meta.of'}, 'fields': ['page'],\
  \    'answers': [{'res': {'total_pages': 1, 'meta': {'of': '3'}}}, {'res': {'total_pages': 9, 'meta': {}}}],\
  \    'urls': ['/w', '/w'], 'paging': {'nextPage': null, 'hasMore': false},\
  \    'bodies': [{'page': 1}, {'page': 2}]},\
  \  {'name': 'a page size and a total', 'page': {'total': 'body.total'}, 'query': ['page'],\
  \    'options': {'startPage': 5}, 'answers': [{'res': {'pages': [3], 'limit': 2, 'total': 4}},\
  \      {'res': {'pages': [3], 'limit': 2, 'total': 4}}],\
  \    'urls': ['/w?page=5', '/w?page=6'], 'paging': {'totalCount': 4, 'nextPage': null, 'hasMore': false}},\
  \  {'name': 'a page size at another path', 'page': {'size': 'body.meta.size'}, 'query': ['page'],\
  \    'answers': [{'res': {'meta': {'size': 2}}, 'headers': {'x-total-count': '3'}},\
  \      {'res': {'meta': {'size': 2}}, 'headers': {'x-total-count': '3'}}],\
  \    'urls': ['/w?page=1', '/w?page=2'], 'paging': {'totalCount': 3, 'nextPage': null, 'hasMore': false}},\
  \  {'name': 'a page size that only the request states', 'options': {'limit': 2}, 'query': ['page'],\
  \    'answers': [{'res': {'size': 2}, 'headers': {'x-total-count': '3'}}],\
  \    'urls': ['/w?limit=2&page=1'], 'paging': {'totalCount': 3, 'nextPage': null, 'hasMore': false}},\
  \  {'name': 'a page size of 0', 'query': ['page'],\
  \    'answers': [{'res': {'pageSize': 0}, 'headers': {'x-total-count': '3'}}],\
  \    'urls': ['/w?page=1'], 'paging': {'totalCount': 3, 'nextPage': null, 'hasMore': false}},\
  \  {'name': 'an empty page before the last', 'page': {'pages': 'headers.x-pages'}, 'query': ['page'],\
  \    'answers': [{'res': [1], 'headers': {'x-pages': '3'}}, {'res': [], 'headers': {'x-pages': '3'}}],\
  \    'urls': ['/w?page=1', '/w?page=2'],\
  \    'paging': {'nextPage': null, 'hasMore': false, 'unreachable': null}},\
  \  {'name': 'a next link whose URL holds a comma', 'query': ['page'],\
  \    'answers': [{'res': {'id': 3}, 'headers': {'link': '</w,x?page=2>; rel=next'}}, {'res': {'id': 3}}],\
  \    'urls': ['/w?page=1', '/w,x?page=2'], 'paging': {'nextPage': null, 'hasMore': false, 'unreachable': null}},\
  \  {'name': 'a next page given as an object', 'query': ['page'],\
  \    'answers': [{'res': {'next_page': {'offset': 'b', 'path': '/w?offset=b', 'uri': 'http://api.test/w?offset=b'}}},\
  \      {'res': {'nextPage': {'href': '/w?offset=c'}}}, {'res': {'next_page': null}}],\
  \    'urls': ['/w?page=1', '/w?offset=b', '/w?offset=c'],\
  \    'paging': {'nextPage': null, 'hasMore': false, 'unreachable': null}},\
  \  {'name': 'a next object that holds a uri, and one without a link', 'query': ['page'],\
  \    'answers': [{'res': {'next': {'uri': '/w?after=2'}}}, {'res': {'next_page': {'offset': 'c'}}}],\
  \    'urls': ['/w?page=1', '/w?after=2'], 'paging': {'nextPage': null, 'hasMore': false, 'unreachable': null}},\
  \  {'name': 'a page count beside a link that is not next', 'query': ['page'],\
  \    'answers': [{'res': {'last_page': 3}, 'headers': {'link': '</w?page=1>; rel=prev'}}],\
  \    'urls': ['/w?page=1'], 'paging': {'nextPage': null, 'hasMore': false, 'unreachable': null}},\
  \  {'name': 'a page count beside an empty header', 'query': ['page'],\
  \    'answers': [{'res': {'pageCount': 3}, 'headers': {'x-next-page': ''}}],\
  \    'urls': ['/w?page=1'], 'paging': {'nextPage': null, 'hasMore': false, 'unreachable': null}},\
  \  {'name': 'a page count beside a next of null', 'query': ['page'],\
  \    'answers': [{'res': {'totalPages': 3, 'next': null}}],\
  \    'urls': ['/w?page=1'], 'paging': {'nextPage': null, 'hasMore': false, 'unreachable': null}},\
  \  {'name': 'a page count beside a flag the model names', 'page': {'more': 'body.meta.more'},\
  \    'query': ['page'], 'answers': [{'res': {'totalPages': 3}}],\
  \    'urls': ['/w?page=1'], 'paging': {'nextPage': null, 'hasMore': false, 'unreachable': null}},\
  \  {'name': 'a page count on a route that takes no page',\
  \    'answers': [{'res': {'totalPages': 3}}],\
  \    'urls': ['/w'], 'paging': {'nextPage': null, 'hasMore': false, 'unreachable': null}},\
  \  {'name': 'a page count from page 0', 'page': {'pages': 'headers.x-pages'}, 'query': ['page'],\
  \    'options': {'startPage': 0}, 'answers': [{'res': [1, 2], 'headers': {'x-pages': '3'}},\
  \      {'res': [3, 4], 'headers': {'x-pages': '3'}}, {'res': [5], 'headers': {'x-pages': '3'}}],\
  \    'urls': ['/w?page=0', '/w?page=1', '/w?page=2'],\
  \    'paging': {'nextPage': null, 'hasMore': false, 'unreachable': null}},\
  \  {'name': 'the next page by its header from page 0', 'query': ['page'], 'options': {'startPage': 0},\
  \    'answers': [{'res': [1, 2], 'headers': {'x-next-page': '1'}},\
  \      {'res': [3, 4], 'headers': {'x-next-page': '2'}}, {'res': [5], 'headers': {'x-next-page': ''}}],\
  \    'urls': ['/w?page=0', '/w?page=1', '/w?page=2'], 'paging': {'nextPage': null, 'hasMore': false}},\
  \  {'name': 'a cursor under the name the model records', 'query': ['marker'],\
  \    'page': {'cursor': 'body.next_marker', 'param': {'cursor': 'marker'}},\
  \    'answers': [{'res': {'next_marker': 'm2'}}, {'res': {'next_marker': ''}}],\
  \    'urls': ['/w', '/w?marker=m2'], 'paging': {'cursor': null, 'hasMore': false}},\
  \  {'name': 'a page number and a size under the names the model records', 'options': {'limit': 2},\
  \    'query': ['pageNumber', 'perPage'],\
  \    'page': {'param': {'page': 'pageNumber', 'limit': 'perPage'}, 'start': 0},\
  \    'answers': [{'res': {'totalPages': 2}}, {'res': {'totalPages': 2}}],\
  \    'urls': ['/w?pageNumber=0&perPage=2', '/w?pageNumber=1&perPage=2'],\
  \    'paging': {'nextPage': null, 'hasMore': false, 'unreachable': null}},\
  \  {'name': 'a name an option sets over the one the model records', 'query': ['after', 'marker'],\
  \    'options': {'cursorParam': 'after'},\
  \    'page': {'cursor': 'body.next_marker', 'param': {'cursor': 'marker'}},\
  \    'answers': [{'res': {'next_marker': 'm2'}}, {'res': {'next_marker': null}}],\
  \    'urls': ['/w', '/w?after=m2'], 'paging': {'cursor': null, 'hasMore': false}},\
  \  {'name': 'a first page an option sets over the one the model records', 'query': ['page'],\
  \    'options': {'startPage': 1}, 'page': {'start': 0}, 'answers': [{'res': {'totalPages': 1}}],\
  \    'urls': ['/w?page=1'], 'paging': {'nextPage': null, 'hasMore': false, 'unreachable': null}},\
  \  {'name': 'a place whose name holds a dot', 'page': {'next': 'body.@odata.nextLink'},\
  \    'answers': [{'res': {'@odata.nextLink': 'http://api.test/w?skip=2'}}, {'res': {}}],\
  \    'urls': ['/w', '/w?skip=2'], 'paging': {'next': null, 'hasMore': false}},\
  \  {'name': 'a place inside another whose name holds a dot', 'page': {'cursor': 'body.meta.next.id'},\
  \    'query': ['cursor'], 'answers': [{'res': {'meta': {'next.id': 'c2'}}}, {'res': {'meta': {}}}],\
  \    'urls': ['/w', '/w?cursor=c2'], 'paging': {'cursor': null, 'hasMore': false}},\
  \  {'name': 'a first page an option sets on a route that declares no page', 'options': {'startPage': 1},\
  \    'answers': [{'res': {'next_page': 2}}, {'res': {}}],\
  \    'urls': ['/w?page=1', '/w?page=2'], 'paging': {'nextPage': null, 'hasMore': false}},\
  \  {'name': 'a first page an option sets on a route that takes a cursor', 'options': {'startPage': 1},\
  \    'query': ['cursor'], 'answers': [{'res': {}}], 'urls': ['/w'],\
  \    'paging': {'cursor': null, 'hasMore': false}},\
  \  {'name': 'GraphQL cursors', 'vars': ['after'], 'body': {'query': 'q'},\
  \    'answers': [{'res': {'data': {'w': {'pageInfo': {'endCursor': 'c2', 'hasNextPage': true}}}}},\
  \      {'res': {'data': {'w': {'pageInfo': {'endCursor': 'c3', 'hasNextPage': false}}}}}],\
  \    'urls': ['/w', '/w'], 'paging': {'cursor': 'c3', 'hasMore': false, 'unreachable': null},\
  \    'bodies': [{'query': 'q', 'variables': {}}, {'query': 'q', 'variables': {'after': 'c2'}}]},\
  \  {'name': 'a null GraphQL cursor', 'vars': ['after'], 'body': {'query': 'q'},\
  \    'answers': [{'res': {'data': {'w': {'pageInfo': {'endCursor': null}}}}}],\
  \    'urls': ['/w'], 'paging': {'cursor': null, 'hasMore': false, 'unreachable': null}},\
  \  {'name': 'a GraphQL cursor without its variable', 'vars': [], 'body': {'query': 'q'},\
  \    'answers': [{'res': {'data': {'w': {'pageInfo': {'endCursor': 'c2', 'hasNextPage': true}}}}}],\
  \    'urls': ['/w'], 'paging': {'cursor': 'c2', 'hasMore': false, 'unreachable': true}}\
  \]"

-- A point as the generated config writes it.
pagingPoint :: Value -> IO Value
pagingPoint cs = getp cs "vars" >>= \vars -> case vars of
  VList _ -> do
    declared <- ja =<< mapM (\name -> jo [("name", name)]) =<< listVals vars
    page <- jo [ ("connpath", Str "data.w"), ("cursor", Str "pageInfo.endCursor")
               , ("more", Str "pageInfo.hasNextPage") ]
    graphql <- jo [("vars", declared), ("page", page)]
    jo [("kind", Str "graphql"), ("method", Str "POST"), ("graphql", graphql)]
  _ -> do
    names <- getp cs "query" >>= listVals
    query <- ja =<< mapM (\name -> jo [("name", name), ("orig", name), ("kind", Str "query")]) names
    args <- jo [("query", query)]
    fields <- getp cs "fields"
    parts <- getp cs "page" >>= mapEntries
    page <- jo [ (part, case at of Str path -> Str ("`" ++ path ++ "`"); _ -> at)
               | (part, at) <- parts ]
    transform <- jo [("res", Str "`body.items`"), ("page", page)]
    jo [ ("kind", Str "http"), ("method", Str (if isNoval fields then "GET" else "POST"))
       , ("args", args), ("fields", fields), ("transform", transform) ]

-- A list whose route declares a page number.
pagedPoint :: IO Value
pagedPoint = do names <- ja [Str "page"]; row <- jo [("query", names)]; pagingPoint row

tests :: Counters -> IO ()
tests c = do

  ---------------------------------------------------------------- netsim
  runWith c ["netsim"] "feature.netsim_fixed_latency_then_delegate" $ do
    clk <- makeClock
    ex <- emptyMap; ctrl <- jo [("explain", ex)]
    nopts <- jo [("latency", VNum 250), ("sleep", clockSleepFn clk)]
    h <- makeClientH [("netsim", nopts)] Nothing []
    res <- runOpH h (defaultOpArgs { oaCtrl = ctrl })
    t <- clockNow clk
    bucket <- trackGet (hClient h) "netsim"
    calls <- bnum bucket "calls"
    pure (orOk res && t == 250 && calls == 1)

  runWith c ["netsim"] "feature.netsim_ranged_latency_in_min_max" $ do
    clk <- makeClock
    latm <- jo [("min", VNum 100), ("max", VNum 300)]
    nopts <- jo [("latency", latm), ("seed", VNum 7), ("sleep", clockSleepFn clk)]
    h <- makeClientH [("netsim", nopts)] Nothing []
    _ <- runOpH h defaultOpArgs
    t <- clockNow clk
    pure (t >= 100 && t < 300)

  runWith c ["netsim"] "feature.netsim_equal_min_max_latency_exact" $ do
    clk <- makeClock
    latm <- jo [("min", VNum 50), ("max", VNum 50)]
    nopts <- jo [("latency", latm), ("sleep", clockSleepFn clk)]
    h <- makeClientH [("netsim", nopts)] Nothing []
    _ <- runOpH h defaultOpArgs
    t <- clockNow clk
    pure (t == 50)

  runWith c ["netsim"] "feature.netsim_fail_times_returns_retryable_status" $ do
    nopts <- jo [("failTimes", VNum 2), ("failStatus", VNum 503)]
    h <- makeClientH [("netsim", nopts)] Nothing []
    r1 <- runOpH h defaultOpArgs; s1 <- resStatus r1
    r2 <- runOpH h defaultOpArgs; s2 <- resStatus r2
    r3 <- runOpH h defaultOpArgs
    pure (s1 == 503 && s2 == 503 && orOk r3)

  runWith c ["netsim"] "feature.netsim_fail_every_fails_every_nth" $ do
    nopts <- jo [("failEvery", VNum 2)]
    h <- makeClientH [("netsim", nopts)] Nothing []
    r1 <- runOpH h defaultOpArgs
    r2 <- runOpH h defaultOpArgs
    r3 <- runOpH h defaultOpArgs
    pure (orOk r1 && not (orOk r2) && orOk r3)

  runWith c ["netsim"] "feature.netsim_fail_rate_with_seed_deterministic" $ do
    nopts <- jo [("failRate", VNum 1), ("seed", VNum 5)]
    h <- makeClientH [("netsim", nopts)] Nothing []
    res <- runOpH h defaultOpArgs
    pure (not (orOk res))

  runWith c ["netsim"] "feature.netsim_error_times_connection_error" $ do
    nopts <- jo [("errorTimes", VNum 1)]
    h <- makeClientH [("netsim", nopts)] Nothing []
    res <- runOpH h defaultOpArgs
    ecode <- case orErr res of Just e -> errCode e; Nothing -> pure ""
    pure (not (orOk res) && ecode == "netsim_conn")

  runWith c ["netsim"] "feature.netsim_offline_fails_every_call" $ do
    nopts <- jo [("offline", VBool True)]
    h <- makeClientH [("netsim", nopts)] Nothing []
    res <- runOpH h defaultOpArgs
    ecode <- case orErr res of Just e -> errCode e; Nothing -> pure ""
    pure (not (orOk res) && ecode == "netsim_offline")

  runWith c ["netsim"] "feature.netsim_rate_limit_times_429_retry_after" $ do
    nopts <- jo [("rateLimitTimes", VNum 1), ("retryAfter", VNum 3)]
    h <- makeClientH [("netsim", nopts)] Nothing []
    res <- runOpH h defaultOpArgs
    st <- resStatus res
    ra <- resHeader res "retry-after"
    pure (st == 429 && vstring ra == "3")

  runWith c ["netsim"] "feature.netsim_inactive_does_not_wrap" $ do
    nopts <- jo [("active", VBool False), ("offline", VBool True)]
    h <- makeClientH [("netsim", nopts)] Nothing []
    res <- runOpH h defaultOpArgs
    bucket <- trackGet (hClient h) "netsim"
    pure (orOk res && isNoval bucket)

  runWith c ["netsim"] "feature.netsim_keeps_the_last_max_records" $ keepsLast
    (\records more -> do
      nopts <- jo (("errorTimes", VNum 1) : ("failTimes", VNum 2) : more)
      h <- makeClientH [("netsim", nopts)] Nothing []
      replicateM_ records (runOpH h defaultOpArgs)
      bucket <- trackGet (hClient h) "netsim"
      (,) . truncate <$> bnum bucket "calls" <*> getp bucket "applied")
    (\r -> (== 503) <$> bnum r "failStatus")

  ---------------------------------------------------------------- retry
  runWith c ["retry"] "feature.retry_keeps_the_last_max_records" $ keepsLast
    (\records more -> do
      clk <- makeClock
      (srv, _) <- recordingServer (Just (\n _ -> do
        r <- makeResponse (if n <= records then 503 else 200) VNoval []
        pure (r, Nothing)))
      ropts <- jo ([ ("retries", vint records), ("minDelay", VNum 1), ("factor", VNum 1)
                   , ("jitter", VBool False), ("sleep", clockSleepFn clk) ] ++ more)
      h <- makeClientH [("retry", ropts)] (Just srv) []
      res <- runOpH h defaultOpArgs
      bucket <- trackGet (hClient h) "retry"
      attempts <- truncate <$> bnum bucket "attempts"
      (,) (if orOk res then attempts else -1) <$> getp bucket "retries")
    (\r -> (== 2) <$> bnum r "attempt")

  runWith c ["retry"] "feature.retry_repeats_a_failure_and_no_refusal_of_the_sdks_own" $ do
    -- The code that came out, the requests, the attempts told, and the wait.
    let sent thrown code = do
          clk <- makeClock
          n <- newIORef (0 :: Int)
          ropts <- jo [("retries", VNum 2), ("minDelay", VNum 1), ("jitter", VBool False), ("sleep", clockSleepFn clk)]
          let srv _ _ _ = do
                modifyIORef' n (+ 1)
                e <- mkErr code "no answer"
                if thrown then throwIO (SdkException e) else pure (VNoval, Just e)
          h <- makeClientH [("retry", ropts)] (Just srv) []
          out <- try (runOpH h defaultOpArgs)
          came <- case out of
            Left (SdkException e) -> errCode e
            Right res -> maybe (pure "") errCode (orErr res)
          bucket <- trackGet (hClient h) "retry"
          (,,,) came <$> readIORef n <*> bnum bucket "attempts" <*> clockNow clk
        refused = [ "fetch_getonly_block", "fetch_invalid", "fetch_mode_block"
                  , "fetch_no_transport", "fetch_test_block", "request_aborted" ]
        cases = [(code, (code, 1, -999, 0)) | code <- refused]
          ++ [(code, (code, 3, 2, 3)) | code <- ["timeout", "netsim_conn", ""]]
    and <$> sequence [(== want) <$> sent thrown code | thrown <- [True, False], (code, want) <- cases]

  runWith c ["retry", "netsim"] "feature.retry_retries_transient_then_succeeds" $ do
    clk <- makeClock
    nopts <- jo [("failTimes", VNum 2), ("failStatus", VNum 503)]
    ropts <- jo [("retries", VNum 3), ("minDelay", VNum 10), ("jitter", VBool False), ("sleep", clockSleepFn clk)]
    h <- makeClientH [("netsim", nopts), ("retry", ropts)] Nothing []
    res <- runOpH h defaultOpArgs
    bucket <- trackGet (hClient h) "retry"
    attempts <- bnum bucket "attempts"
    pure (orOk res && attempts == 2)

  runWith c ["retry", "netsim"] "feature.retry_gives_up_after_budget" $ do
    clk <- makeClock
    nopts <- jo [("failTimes", VNum 9), ("failStatus", VNum 500)]
    ropts <- jo [("retries", VNum 2), ("minDelay", VNum 1), ("jitter", VBool False), ("sleep", clockSleepFn clk)]
    h <- makeClientH [("netsim", nopts), ("retry", ropts)] Nothing []
    res <- runOpH h defaultOpArgs
    st <- resStatus res
    pure (st == 500)

  runWith c ["retry"] "feature.retry_does_not_retry_non_retryable_status" $ do
    let reply _ _ = do r <- makeResponse 404 VNoval []; pure (r, Nothing)
    (srv, calls) <- recordingServer (Just reply)
    ropts <- jo [("retries", VNum 3), ("minDelay", VNum 0)]
    h <- makeClientH [("retry", ropts)] (Just srv) []
    _ <- runOpH h defaultOpArgs
    cs <- readIORef calls
    pure (length cs == 1)

  runWith c ["retry"] "feature.retry_retries_transport_error_then_returns_it" $ do
    clk <- makeClock
    n <- newIORef (0 :: Int)
    let srv _ _ _ = do modifyIORef n (+ 1); e <- mkErr "boom" "boom"; pure (VNoval, Just e)
    ropts <- jo [("retries", VNum 2), ("minDelay", VNum 1), ("jitter", VBool False), ("sleep", clockSleepFn clk)]
    h <- makeClientH [("retry", ropts)] (Just srv) []
    res <- runOpH h defaultOpArgs
    cnt <- readIORef n
    pure (not (orOk res) && cnt == 3)

  runWith c ["retry"] "feature.retry_retries_nil_transport_result" $ do
    n <- newIORef (0 :: Int)
    let srv _ _ _ = do
          modifyIORef n (+ 1); c0 <- readIORef n
          if c0 < 2 then pure (VNoval, Nothing)
          else do d <- jo [("ok", VBool True)]; r <- makeResponse 200 d []; pure (r, Nothing)
    ropts <- jo [("retries", VNum 3), ("minDelay", VNum 0)]
    h <- makeClientH [("retry", ropts)] (Just srv) []
    res <- runOpH h defaultOpArgs
    cnt <- readIORef n
    pure (orOk res && cnt == 2)

  runWith c ["retry", "netsim"] "feature.retry_honours_server_retry_after" $ do
    clk <- makeClock
    nopts <- jo [("rateLimitTimes", VNum 1), ("retryAfter", VNum 2)]
    ropts <- jo [("retries", VNum 2), ("minDelay", VNum 10), ("maxDelay", VNum 60000), ("jitter", VBool False), ("sleep", clockSleepFn clk)]
    h <- makeClientH [("netsim", nopts), ("retry", ropts)] Nothing []
    res <- runOpH h defaultOpArgs
    t <- clockNow clk
    pure (orOk res && t == 2000)

  runWith c ["retry"] "feature.retry_inactive_does_not_wrap" $ do
    let reply _ _ = do r <- makeResponse 503 VNoval []; pure (r, Nothing)
    (srv, calls) <- recordingServer (Just reply)
    ropts <- jo [("active", VBool False)]
    h <- makeClientH [("retry", ropts)] (Just srv) []
    _ <- runOpH h defaultOpArgs
    cs <- readIORef calls
    pure (length cs == 1)

  ---------------------------------------------------------------- timeout
  runWith c ["timeout"] "feature.timeout_slow_request_times_out" $ do
    clk <- makeClock
    let srv _ _ _ = do clockAdvance clk 100; d <- jo [("ok", VBool True)]; r <- makeResponse 200 d []; pure (r, Nothing)
    topts <- jo [("ms", VNum 10), ("now", clockNowFn clk)]
    h <- makeClientH [("timeout", topts)] (Just srv) []
    res <- runOpH h defaultOpArgs
    ecode <- case orErr res of Just e -> errCode e; Nothing -> pure ""
    bucket <- trackGet (hClient h) "timeout"
    count <- bnum bucket "count"
    pure (not (orOk res) && ecode == "timeout" && count == 1)

  runWith c ["timeout"] "feature.timeout_fast_request_passes" $ do
    clk <- makeClock
    topts <- jo [("ms", VNum 1000), ("now", clockNowFn clk)]
    h <- makeClientH [("timeout", topts)] Nothing []
    res <- runOpH h defaultOpArgs
    pure (orOk res)

  runWith c ["timeout"] "feature.timeout_tells_the_transport_its_milliseconds" $ do
    (srv, calls) <- recordingServer Nothing
    topts <- jo [("ms", VNum 1500)]
    h <- makeClientH [("timeout", topts)] (Just srv) []
    _ <- runOpH h defaultOpArgs
    (== 1500) <$> (flip bnum "timeout" =<< recFetchdef calls 0)

  runWith c ["timeout"] "feature.timeout_covers_the_body_of_an_answer" $ do
    clk <- makeClock
    topts <- jo [("ms", VNum 10), ("now", clockNowFn clk)]
    -- The first body comes late, and the others in time.
    let slow status = do
          n <- newIORef (0 :: Int)
          pure $ \_ _ _ -> do
            modifyIORef' n (+ 1)
            sent <- readIORef n
            dat <- jo [("id", Str "w1")]
            r <- makeResponse status dat []
            setp r "json" (vfunc0 (dat <$ when (sent == 1) (clockAdvance clk 100)))
            pure (r, Nothing)
        codeOf res = maybe (pure "") errCode (orErr res)
    oks <- forM [(200, ""), (500, "request_status")] $ \(status, code) -> do
      srv <- slow status
      h <- makeClientH [("timeout", topts)] (Just srv) []
      late <- codeOf =<< runOpH h defaultOpArgs
      count <- flip bnum "count" =<< trackGet (hClient h) "timeout"
      again <- codeOf =<< runOpH h defaultOpArgs
      pure (late == "timeout" && count == 1 && again == code)
    pure (and oks)

  runWith c ["timeout"] "feature.timeout_covers_the_body_of_a_raw_request" $ do
    clk <- makeClock
    topts <- jo [("active", VBool True), ("ms", VNum 10), ("now", clockNowFn clk)]
    fm <- jo [("timeout", topts)]
    off <- jo [("active", VBool False)]
    oks <- forM [100, 1] $ \wait -> do
      sys <- jo [("fetch", vfunc0 (jo [("status", VNum 200), ("json", vfunc0 (VBool True <$ clockAdvance clk wait))]))]
      sdk <- newSdkAt =<< jo [("base", Str "http://h"), ("auth", off), ("feature", fm), ("system", sys)]
      res <- direct sdk =<< jo [("path", Str "/a")]
      code <- errCode =<< getp res "err"
      served <- isTrueV <$> getp res "ok"
      pure (if wait > 10 then code == "timeout" && not served else served)
    pure (and oks)

  runWith c ["timeout"] "feature.timeout_a_body_that_breaks_off_keeps_its_failure_and_is_read_once" $ do
    n <- newIORef (0 :: Int)
    topts <- jo [("ms", VNum 5000)]
    let cut = vfunc0 (modifyIORef' n (+ 1) >> ioError (userError "cut"))
    h <- makeClientH [("timeout", topts)] (Just (\_ _ _ -> do
      r <- makeResponse 200 VNoval []
      setp r "json" cut
      pure (r, Nothing))) []
    fetcher <- readIORef (uFetcher (hUtility h))
    (res, _) <- fetcher (hRootctx h) "http://api.test/w" =<< emptyMap
    again <- getp res "json"
    failed <- replicateM 2 (try (callJson again)) :: IO [Either IOException Value]
    called <- readIORef n
    pure (called == 1 && [show e | Left e <- failed] == replicate 2 "user error (cut)")

  runWith c ["timeout", "retry"] "feature.timeout_inside_retry_sends_a_late_one_again" $ do
    clk <- makeClock
    n <- newIORef (0 :: Int)
    topts <- jo [("ms", VNum 10), ("now", clockNowFn clk)]
    ropts <- jo [("retries", VNum 1), ("minDelay", VNum 0)]
    h <- makeClientH [("timeout", topts), ("retry", ropts)] (Just (\_ _ _ -> do
      modifyIORef' n (+ 1)
      sent <- readIORef n
      r <- makeResponse 200 VNoval []
      setp r "json" (vfunc0 (Str "w1" <$ when (sent == 1) (clockAdvance clk 100)))
      pure (r, Nothing))) []
    res <- runOpH h defaultOpArgs
    sent <- readIORef n
    pure (orOk res && vstring (orData res) == "w1" && sent == 2)

  runWith c ["timeout"] "feature.timeout_ms_zero_disables" $ do
    clk <- makeClock
    let srv _ _ _ = do clockAdvance clk 100; d <- jo [("ok", VBool True)]; r <- makeResponse 200 d []; pure (r, Nothing)
    topts <- jo [("ms", VNum 0), ("now", clockNowFn clk)]
    h <- makeClientH [("timeout", topts)] (Just srv) []
    res <- runOpH h defaultOpArgs
    pure (orOk res)

  runWith c ["timeout"] "feature.timeout_inactive_does_not_wrap" $ do
    topts <- jo [("active", VBool False)]
    h <- makeClientH [("timeout", topts)] Nothing []
    res <- runOpH h defaultOpArgs
    pure (orOk res)

  ---------------------------------------------------------------- ratelimit
  runWith c ["ratelimit"] "feature.ratelimit_throttles_once_burst_spent" $ do
    clk <- makeClock
    ropts <- jo [("rate", VNum 1), ("burst", VNum 2), ("now", clockNowFn clk), ("sleep", clockSleepFn clk)]
    h <- makeClientH [("ratelimit", ropts)] Nothing []
    _ <- runOpH h defaultOpArgs
    _ <- runOpH h defaultOpArgs
    _ <- runOpH h defaultOpArgs
    bucket <- trackGet (hClient h) "ratelimit"
    throttled <- bnum bucket "throttled"
    t <- clockNow clk
    pure (throttled == 1 && t > 0)

  runWith c ["ratelimit"] "feature.ratelimit_burst_defaults_to_rate_and_refills" $ do
    clk <- makeClock
    ropts <- jo [("rate", VNum 2), ("now", clockNowFn clk), ("sleep", clockSleepFn clk)]
    h <- makeClientH [("ratelimit", ropts)] Nothing []
    _ <- runOpH h defaultOpArgs
    _ <- runOpH h defaultOpArgs
    clockAdvance clk 1000
    _ <- runOpH h defaultOpArgs
    bucket <- trackGet (hClient h) "ratelimit"
    throttled <- bnum bucket "throttled"
    pure (isNoval bucket || throttled == 0)

  runWith c ["ratelimit"] "feature.ratelimit_inactive_does_not_wrap" $ do
    ropts <- jo [("active", VBool False)]
    h <- makeClientH [("ratelimit", ropts)] Nothing []
    res <- runOpH h defaultOpArgs
    bucket <- trackGet (hClient h) "ratelimit"
    pure (orOk res && isNoval bucket)

  ---------------------------------------------------------------- cache
  runWith c ["cache"] "feature.cache_serves_repeated_read_from_cache" $ do
    (srv, calls) <- recordingServer Nothing
    copts <- jo [("ttl", VNum 10000)]
    h <- makeClientH [("cache", copts)] (Just srv) []
    _ <- runOpH h (defaultOpArgs { oaPath = Just "/w/1" })
    _ <- runOpH h (defaultOpArgs { oaPath = Just "/w/1" })
    bucket <- trackGet (hClient h) "cache"
    hit <- bnum bucket "hit"
    cs <- readIORef calls
    pure (length cs == 1 && hit == 1)

  runWith c ["cache"] "feature.cache_does_not_cache_non_get" $ do
    (srv, calls) <- recordingServer Nothing
    h <- makeClientH [("cache", VNoval)] (Just srv) []
    _ <- runOpH h (defaultOpArgs { oaOp = "create", oaMethod = Just "POST", oaPath = Just "/w" })
    _ <- runOpH h (defaultOpArgs { oaOp = "create", oaMethod = Just "POST", oaPath = Just "/w" })
    cs <- readIORef calls
    pure (length cs == 2)

  runWith c ["cache"] "feature.cache_does_not_cache_non_2xx" $ do
    let reply _ _ = do r <- makeResponse 500 VNoval []; pure (r, Nothing)
    (srv, calls) <- recordingServer (Just reply)
    h <- makeClientH [("cache", VNoval)] (Just srv) []
    _ <- runOpH h (defaultOpArgs { oaPath = Just "/w" })
    _ <- runOpH h (defaultOpArgs { oaPath = Just "/w" })
    cs <- readIORef calls
    bucket <- trackGet (hClient h) "cache"
    bypass <- bnum bucket "bypass"
    pure (length cs == 2 && bypass == 2)

  runWith c ["cache"] "feature.cache_refetches_after_ttl" $ do
    clk <- makeClock
    (srv, calls) <- recordingServer Nothing
    copts <- jo [("ttl", VNum 1000), ("now", clockNowFn clk)]
    h <- makeClientH [("cache", copts)] (Just srv) []
    _ <- runOpH h (defaultOpArgs { oaPath = Just "/w" })
    clockAdvance clk 1500
    _ <- runOpH h (defaultOpArgs { oaPath = Just "/w" })
    cs <- readIORef calls
    pure (length cs == 2)

  runWith c ["cache"] "feature.cache_evicts_oldest_past_max" $ do
    (srv, calls) <- recordingServer Nothing
    copts <- jo [("ttl", VNum 10000), ("max", VNum 1)]
    h <- makeClientH [("cache", copts)] (Just srv) []
    _ <- runOpH h (defaultOpArgs { oaPath = Just "/a" })
    _ <- runOpH h (defaultOpArgs { oaPath = Just "/b" })
    _ <- runOpH h (defaultOpArgs { oaPath = Just "/a" })
    cs <- readIORef calls
    pure (length cs == 3)

  runWith c ["cache"] "feature.cache_each_answer_has_a_body_of_its_own" $ do
    let text = "{\"id\":\"w1\",\"list\":[1,{\"deep\":true}],\"part\":1.5,\"none\":null}"
        item = jsonRead (T.pack text)
        change v = do
          setp v "id" (Str "changed")
          parts <- listVals =<< getp v "list"
          forM_ (drop 1 parts) $ \part -> setp part "deep" (Str "changed")
    long <- length <$> (jsonifyCompact =<< item)
    -- Each answer, and the size of its entry.
    oks <- forM [ (texted text, length text), (texted ('\xFEFF' : text), length text + 1)
                , (flip (makeResponse 200) [] =<< item, length "not-used" + long) ] $ \(answer, size) -> do
      given <- answer
      (srv, calls) <- recordingServer (Just (\_ _ -> pure (given, Nothing)))
      (h, held) <- cached [("ttl", VNum 10000)] srv
      right <- replicateM 3 $ do
        res <- runOpH h (defaultOpArgs { oaPath = Just "/w/1" })
        same <- (`deepEqual` orData res) =<< item
        change (orData res)
        change =<< callJson =<< getp given "json"
        response <- readIORef (cResponse (orCtx res))
        again <- callJson =<< getp response "json"
        one <- deepEqual again (orData res)
        pure (same && one)
      sent <- length <$> readIORef calls
      total <- chSize <$> readIORef held
      pure (and right && sent == 1 && total == size)
    pure (and oks)

  runWith c ["cache"] "feature.cache_a_max_of_zero_or_below_stores_nothing" $ do
    oks <- forM [0, -1] $ \most -> do
      (srv, _) <- recordingServer (Just (\n _ -> do r <- texted (show (show n)); pure (r, Nothing)))
      (h, held) <- cached [("max", VNum most)] srv
      answers <- replicateM 2 (vstring . orData <$> runOpH h defaultOpArgs)
      counts <- trackGet (hClient h) "cache"
      told <- mapM (bnum counts) ["hit", "miss", "bypass"]
      total <- chSize <$> readIORef held
      pure (answers == ["1", "2"] && told == [0, 0, 2] && total == 0)
    pure (and oks)

  runWith c ["cache"] "feature.cache_size_max_bounds_the_text_of_the_store" $ do
    n <- newIORef (0 :: Int)
    let sizes = [("/a", 40), ("/b", 40), ("/c", 40), ("/large", 90), ("/over", 101)]
        lengthOf path = fromMaybe 0 (lookup path sizes) - 2
        srv _ url _ = do
          modifyIORef' n (+ 1)
          let path = '/' : reverse (takeWhile (/= '/') (reverse url))
          r <- texted (show (replicate (lengthOf path) 'x'))
          pure (r, Nothing)
        -- The path, the requests so far, and the total held. The oldest goes;
        -- a text longer than the bound by itself is handed on, and nothing goes.
        steps = [ ("/a", 1, 40), ("/b", 2, 80), ("/c", 3, 80), ("/b", 3, 80), ("/c", 3, 80)
                , ("/over", 4, 80), ("/b", 4, 80), ("/large", 5, 90), ("/large", 5, 90), ("/b", 6, 40) ]
    most <- jo [("max", VNum 100)]
    (h, held) <- cached [("ttl", VNum 10000), ("size", most)] srv
    seen <- forM steps $ \(path, _, _) -> do
      res <- runOpH h (defaultOpArgs { oaPath = Just path })
      let whole = length (vstring (orData res)) == lengthOf path
      (,,) (if whole then path else "cut short") <$> readIORef n <*> (chSize <$> readIORef held)
    bypass <- flip bnum "bypass" =<< trackGet (hClient h) "cache"
    pure (seen == steps && bypass == 1)

  runWith c ["cache"] "feature.cache_an_entry_gives_its_text_back" $ do
    clk <- makeClock
    (srv, _) <- recordingServer (Just (\n _ -> do
      r <- if n == 9 then makeResponse 500 VNoval [] else texted (show (show n))
      pure (r, Nothing)))
    (h, held) <- cached [("ttl", VNum 10000), ("max", VNum 2), ("now", clockNowFn clk)] srv
    -- Expired and read again, evicted, written to, and expired where the read
    -- then fails.
    let steps = [ ("load", "/a", 0, 3), ("load", "/a", 20000, 3), ("load", "/b", 0, 6), ("load", "/c", 0, 6)
                , ("update", "/b", 0, 3), ("update", "/c", 0, 0), ("load", "/d", 0, 3)
                , ("load", "/e", 20000, 6), ("load", "/d", 0, 3) ]
    totals <- forM steps $ \(op, path, wait, _) -> do
      clockAdvance clk wait
      _ <- runOpH h (defaultOpArgs { oaOp = op, oaPath = Just path })
      chSize <$> readIORef held
    pure (totals == [total | (_, _, _, total) <- steps])

  -- What a feature names its headers, a header of the caller's own, and the
  -- requests that five loads send: two without it, one with a, two with b.
  let ownHeader name named own = do
        headers <- jo [(k, Str v) | (k, v) <- named]
        copts <- jo [("ttl", VNum 10000)]
        fopts <- jo [("headers", headers)]
        (srv, calls) <- recordingServer Nothing
        h <- makeClientH [("cache", copts), (name, fopts)] (Just srv) []
        sent <- forM ["", "", "a", "b", "b"] $ \mine -> do
          _ <- runOpH h (defaultOpArgs { oaPath = Just "/w/1", oaHeaders = [(own, Str mine) | not (null mine)] })
          length <$> readIORef calls
        pure (sent == [1, 1, 2, 3, 3])

  runWith c ["cache", "clienttrack"] "feature.cache_a_request_id_stays_out_of_the_key" $
    (&&) <$> ownHeader "clienttrack" [] "X-Client-Id"
         <*> ownHeader "clienttrack" [("request", "X-Call")] "X-Request-Id"

  runWith c ["cache", "telemetry"] "feature.cache_a_trace_stays_out_of_the_key" $
    (&&) <$> ownHeader "telemetry" [] "X-Mine"
         <*> ownHeader "telemetry" [("trace", "X-A"), ("span", "X-B"), ("parent", "X-C")] "traceparent"

  runWith c ["cache", "idempotency"] "feature.cache_idempotency_keys_keep_two_equal_writes_apart" $ do
    (srv, calls) <- recordingServer Nothing
    methods <- ja [Str "GET", Str "POST"]
    copts <- jo [("methods", methods)]
    h <- makeClientH [("cache", copts), ("idempotency", VNoval)] (Just srv) []
    replicateM_ 2 (runOpH h (defaultOpArgs { oaOp = "create", oaPath = Just "/w" }))
    (== 2) . length <$> readIORef calls

  runWith c ["cache"] "feature.cache_inactive_does_not_wrap" $ do
    (srv, calls) <- recordingServer Nothing
    copts <- jo [("active", VBool False)]
    h <- makeClientH [("cache", copts)] (Just srv) []
    _ <- runOpH h (defaultOpArgs { oaPath = Just "/x" })
    _ <- runOpH h (defaultOpArgs { oaPath = Just "/x" })
    cs <- readIORef calls
    pure (length cs == 2)

  ---------------------------------------------------------------- idempotency
  runWith c ["idempotency"] "feature.idempotency_adds_key_to_mutating_ops" $ do
    h <- makeClientH [("idempotency", VNoval)] Nothing []
    res <- runOpH h (defaultOpArgs { oaOp = "create", oaMethod = Just "POST" })
    k <- specHeader res "Idempotency-Key"
    bucket <- trackGet (hClient h) "idempotency"
    issued <- bnum bucket "issued"
    pure (not (isNoval k) && issued == 1)

  runWith c ["idempotency"] "feature.idempotency_adds_key_by_http_method" $ do
    h <- makeClientH [("idempotency", VNoval)] Nothing []
    res <- runOpH h (defaultOpArgs { oaOp = "act", oaMethod = Just "PUT" })
    k <- specHeader res "Idempotency-Key"
    pure (not (isNoval k))

  runWith c ["idempotency"] "feature.idempotency_leaves_reads_untouched" $ do
    h <- makeClientH [("idempotency", VNoval)] Nothing []
    res <- runOpH h defaultOpArgs
    k <- specHeader res "Idempotency-Key"
    pure (isNoval k)

  runWith c ["idempotency"] "feature.idempotency_preserves_caller_key_custom_header" $ do
    iopts <- jo [("header", Str "X-Idem")]
    h <- makeClientH [("idempotency", iopts)] Nothing [("X-Idem", Str "caller-1")]
    res <- runOpH h (defaultOpArgs { oaOp = "create", oaMethod = Just "POST" })
    k <- specHeader res "X-Idem"
    pure (vstring k == "caller-1")

  runWith c ["idempotency"] "feature.idempotency_injected_keygen" $ do
    iopts <- jo [("keygen", vfunc0 (pure (Str "K1")))]
    h <- makeClientH [("idempotency", iopts)] Nothing []
    res <- runOpH h (defaultOpArgs { oaOp = "create", oaMethod = Just "POST" })
    k <- specHeader res "Idempotency-Key"
    bucket <- trackGet (hClient h) "idempotency"
    issued <- bnum bucket "issued"; lastK <- getp bucket "last"
    pure (vstring k == "K1" && issued == 1 && vstring lastK == "K1")

  runWith c ["idempotency"] "feature.idempotency_each_client_draws_keys_of_its_own" $ do
    keys <- replicateM 2 $ do
      h <- makeClientH [("idempotency", VNoval)] Nothing []
      replicateM 2 $ do
        res <- runOpH h (defaultOpArgs { oaOp = "create", oaMethod = Just "POST" })
        vstring <$> specHeader res "Idempotency-Key"
    pure (allOfTheirOwn (concat keys) && all (hexDigits 24) (concat keys))

  runWith c ["idempotency"] "feature.idempotency_keys_differ_without_a_random_device" $ do
    draws <- replicateM 50 (randomBytesFrom "/no/such/device" 12)
    pure (allOfTheirOwn draws && all ((== 12) . length) draws
          && all (all (\b -> 0 <= b && b < 256)) draws)

  runWith c ["idempotency"] "feature.idempotency_inactive_is_noop" $ do
    iopts <- jo [("active", VBool False)]
    h <- makeClientH [("idempotency", iopts)] Nothing []
    res <- runOpH h (defaultOpArgs { oaOp = "create", oaMethod = Just "POST" })
    k <- specHeader res "Idempotency-Key"
    pure (isNoval k)

  ---------------------------------------------------------------- rbac
  runWith c ["rbac"] "feature.rbac_denies_before_any_call" $ do
    rules <- jo [("widget.remove", Str "admin")]
    perms <- emptyList
    ropts <- jo [("rules", rules), ("permissions", perms)]
    (srv, calls) <- recordingServer Nothing
    h <- makeClientH [("rbac", ropts)] (Just srv) []
    res <- runOpH h (defaultOpArgs { oaOp = "remove", oaMethod = Just "DELETE" })
    ecode <- case orErr res of Just e -> errCode e; Nothing -> pure ""
    cs <- readIORef calls
    bucket <- trackGet (hClient h) "rbac"
    denied <- bnum bucket "denied"
    pure (not (orOk res) && ecode == "rbac_denied" && length cs == 0 && denied == 1)

  runWith c ["rbac"] "feature.rbac_allows_held_permission" $ do
    rules <- jo [("widget.remove", Str "admin")]
    perms <- ja [Str "admin"]
    ropts <- jo [("rules", rules), ("permissions", perms)]
    h <- makeClientH [("rbac", ropts)] Nothing []
    res <- runOpH h (defaultOpArgs { oaOp = "remove", oaMethod = Just "DELETE" })
    bucket <- trackGet (hClient h) "rbac"
    allowed <- bnum bucket "allowed"
    pure (orOk res && allowed == 1)

  runWith c ["rbac"] "feature.rbac_op_rule_and_wildcard_grant" $ do
    rules <- jo [("load", Str "read")]
    perms <- ja [Str "*"]
    ropts <- jo [("rules", rules), ("permissions", perms)]
    h <- makeClientH [("rbac", ropts)] Nothing []
    res <- runOpH h defaultOpArgs
    pure (orOk res)

  runWith c ["rbac"] "feature.rbac_default_allow_and_deny_true" $ do
    permsA <- emptyList
    aopts <- jo [("permissions", permsA)]
    ha <- makeClientH [("rbac", aopts)] Nothing []
    ra <- runOpH ha defaultOpArgs
    permsD <- emptyList
    dopts <- jo [("deny", VBool True), ("permissions", permsD)]
    hd <- makeClientH [("rbac", dopts)] Nothing []
    rd <- runOpH hd defaultOpArgs
    ecode <- case orErr rd of Just e -> errCode e; Nothing -> pure ""
    pure (orOk ra && not (orOk rd) && ecode == "rbac_denied")

  runWith c ["rbac"] "feature.rbac_inactive_is_noop" $ do
    ropts <- jo [("active", VBool False), ("deny", VBool True)]
    h <- makeClientH [("rbac", ropts)] Nothing []
    res <- runOpH h defaultOpArgs
    pure (orOk res)

  ---------------------------------------------------------------- metrics
  runWith c ["metrics", "netsim"] "feature.metrics_counts_ok_and_err_per_op" $ do
    nopts <- jo [("failTimes", VNum 1), ("failStatus", VNum 500)]
    h <- makeClientH [("netsim", nopts), ("metrics", VNoval)] Nothing []
    _ <- runOpH h defaultOpArgs
    _ <- runOpH h defaultOpArgs
    _ <- runOpH h (defaultOpArgs { oaOp = "list" })
    bucket <- trackGet (hClient h) "metrics"
    total <- getp bucket "total"
    count <- bnum total "count"; okN <- bnum total "ok"; errN <- bnum total "err"
    ops <- getp bucket "ops"; wl <- getp ops "widget.load"; wlCount <- bnum wl "count"
    pure (count == 3 && okN == 2 && errN == 1 && wlCount == 2)

  runWith c ["metrics"] "feature.metrics_injected_clock" $ do
    clk <- makeClock
    mopts <- jo [("now", clockNowFn clk)]
    h <- makeClientH [("metrics", mopts)] Nothing []
    _ <- runOpH h defaultOpArgs
    bucket <- trackGet (hClient h) "metrics"
    total <- getp bucket "total"
    count <- bnum total "count"; totalMs <- bnum total "totalMs"
    pure (count == 1 && totalMs == 0)

  runWith c ["metrics"] "feature.metrics_inactive_records_nothing" $ do
    mopts <- jo [("active", VBool False)]
    h <- makeClientH [("metrics", mopts)] Nothing []
    _ <- runOpH h defaultOpArgs
    bucket <- trackGet (hClient h) "metrics"
    total <- getp bucket "total"; count <- bnum total "count"
    pure (count == 0)

  ---------------------------------------------------------------- telemetry
  runWith c ["telemetry"] "feature.telemetry_opens_spans_and_propagates_headers" $ do
    exported <- newIORef ([] :: [Value])
    let exp0 = VFunc (\_ v _ _ -> do modifyIORef exported (++ [v]); pure VNoval)
    topts <- jo [("exporter", exp0)]
    h <- makeClientH [("telemetry", topts)] Nothing []
    res <- runOpH h defaultOpArgs
    tid <- specHeader res "X-Trace-Id"
    tp <- specHeader res "traceparent"
    bucket <- trackGet (hClient h) "telemetry"
    spans <- getp bucket "spans"; sps <- listVals spans
    span0 <- case sps of (s : _) -> pure s; [] -> pure VNoval
    spanTid <- getp span0 "traceId"
    exps <- readIORef exported
    let tps = vstring tp
    pure (length sps == 1 && length exps == 1 && vstring tid == vstring spanTid
          && startsWith "00-" tps && endsW "-01" tps)

  runWith c ["telemetry", "netsim"] "feature.telemetry_records_failed_span" $ do
    nopts <- jo [("failTimes", VNum 1), ("failStatus", VNum 500)]
    h <- makeClientH [("netsim", nopts), ("telemetry", VNoval)] Nothing []
    _ <- runOpH h defaultOpArgs
    bucket <- trackGet (hClient h) "telemetry"
    spans <- getp bucket "spans"; sps <- listVals spans
    span0 <- case sps of (s : _) -> pure s; [] -> pure VNoval
    okV <- getp span0 "ok"
    pure (length sps == 1 && not (isTrueV okV))

  runWith c ["telemetry"] "feature.telemetry_injected_idgen_and_clock" $ do
    clk <- makeClock
    topts <- jo [("idgen", vfnStr (++ "-X")), ("now", clockNowFn clk)]
    h <- makeClientH [("telemetry", topts)] Nothing []
    _ <- runOpH h defaultOpArgs
    bucket <- trackGet (hClient h) "telemetry"
    spans <- getp bucket "spans"; sps <- listVals spans
    span0 <- case sps of (s : _) -> pure s; [] -> pure VNoval
    tid <- getp span0 "traceId"; dur <- bnum span0 "durationMs"
    pure (vstring tid == "trace-X" && dur == 0)

  runWith c ["telemetry"] "feature.telemetry_keeps_the_last_max_spans" $ keepsLast
    (\records more -> do
      exported <- newIORef (0 :: Int)
      topts <- jo (("exporter", vfunc0 (VNoval <$ modifyIORef' exported (+ 1))) : more)
      h <- makeClientH [("telemetry", topts)] Nothing []
      forM_ [1 .. records] $ \i -> runOpH h (defaultOpArgs { oaEntity = 'w' : show i })
      bucket <- trackGet (hClient h) "telemetry"
      active <- bnum bucket "active"
      count <- readIORef exported
      (,) (if active == 0 then count else -1) <$> getp bucket "spans")
    (\r -> (== "w2.load") <$> getStrD r "name" "")

  runWith c ["telemetry"] "feature.telemetry_inactive_records_nothing" $ do
    topts <- jo [("active", VBool False)]
    h <- makeClientH [("telemetry", topts)] Nothing []
    _ <- runOpH h defaultOpArgs
    bucket <- trackGet (hClient h) "telemetry"
    spans <- getp bucket "spans"; sps <- listVals spans
    pure (length sps == 0)

  ---------------------------------------------------------------- debug
  runWith c ["debug"] "feature.debug_redacts_and_honours_onentry_max" $ do
    seen <- newIORef ([] :: [Value])
    let onE = VFunc (\_ v _ _ -> do modifyIORef seen (++ [v]); pure VNoval)
    dopts <- jo [("max", VNum 1), ("onEntry", onE)]
    h <- makeClientH [("debug", dopts)] Nothing []
    _ <- runOpH h (defaultOpArgs { oaHeaders = [("authorization", Str "Bearer secret")] })
    _ <- runOpH h (defaultOpArgs { oaOp = "list" })
    bucket <- trackGet (hClient h) "debug"
    entries <- getp bucket "entries"; es <- listVals entries
    ss <- readIORef seen
    e0 <- case ss of (s : _) -> pure s; [] -> pure VNoval
    hdrs <- getp e0 "headers"; auth <- getp hdrs "authorization"
    pure (length es == 1 && length ss == 2 && vstring auth == "[redacted]")

  runWith c ["debug", "netsim"] "feature.debug_captures_failures" $ do
    nopts <- jo [("failTimes", VNum 1), ("failStatus", VNum 500)]
    h <- makeClientH [("netsim", nopts), ("debug", VNoval)] Nothing []
    _ <- runOpH h defaultOpArgs
    bucket <- trackGet (hClient h) "debug"
    entries <- getp bucket "entries"; es <- listVals entries
    e0 <- case es of (s : _) -> pure s; [] -> pure VNoval
    okV <- getp e0 "ok"
    pure (length es == 1 && not (isTrueV okV))

  runWith c ["debug"] "feature.debug_injected_clock_and_custom_redact" $ do
    clk <- makeClock
    rl <- ja [Str "x-secret"]
    dopts <- jo [("now", clockNowFn clk), ("redact", rl)]
    h <- makeClientH [("debug", dopts)] Nothing []
    _ <- runOpH h (defaultOpArgs { oaHeaders = [("x-secret", Str "hide"), ("x-ok", Str "show")] })
    bucket <- trackGet (hClient h) "debug"
    entries <- getp bucket "entries"; es <- listVals entries
    e0 <- case es of (s : _) -> pure s; [] -> pure VNoval
    hdrs <- getp e0 "headers"; sec <- getp hdrs "x-secret"; okh <- getp hdrs "x-ok"
    pure (vstring sec == "[redacted]" && vstring okh == "show")

  runWith c ["debug"] "feature.debug_a_max_of_zero_or_below_keeps_nothing" $
    keepsNothing "debug" "onEntry" "entries"

  runWith c ["debug"] "feature.debug_inactive_records_nothing" $ do
    dopts <- jo [("active", VBool False)]
    h <- makeClientH [("debug", dopts)] Nothing []
    _ <- runOpH h defaultOpArgs
    bucket <- trackGet (hClient h) "debug"
    entries <- getp bucket "entries"; es <- listVals entries
    pure (length es == 0)

  ---------------------------------------------------------------- audit
  runWith c ["audit", "netsim"] "feature.audit_one_record_per_op_sink_actor" $ do
    sunk <- newIORef ([] :: [Value])
    let sink = VFunc (\_ v _ _ -> do modifyIORef sunk (++ [v]); pure VNoval)
    nopts <- jo [("failTimes", VNum 1), ("failStatus", VNum 500)]
    aopts <- jo [("actor", Str "svc"), ("max", VNum 5), ("sink", sink)]
    h <- makeClientH [("netsim", nopts), ("audit", aopts)] Nothing []
    _ <- runOpH h (defaultOpArgs { oaOp = "remove", oaMethod = Just "DELETE" })
    perCall <- jo [("actor", Str "per-call")]
    _ <- runOpH h (defaultOpArgs { oaCtrl = perCall })
    bucket <- trackGet (hClient h) "audit"
    recs <- getp bucket "records"; rs <- listVals recs
    r0 <- case rs of (x : _) -> pure x; [] -> pure VNoval
    r1 <- case rs of (_ : x : _) -> pure x; _ -> pure VNoval
    outcome0 <- getp r0 "outcome"; actor0 <- getp r0 "actor"; actor1 <- getp r1 "actor"
    ss <- readIORef sunk
    pure (length rs == 2 && vstring outcome0 == "error" && vstring actor0 == "svc"
          && vstring actor1 == "per-call" && length ss == 2)

  runWith c ["audit"] "feature.audit_default_actor_anonymous" $ do
    h <- makeClientH [("audit", VNoval)] Nothing []
    _ <- runOpH h defaultOpArgs
    bucket <- trackGet (hClient h) "audit"
    recs <- getp bucket "records"; rs <- listVals recs
    r0 <- case rs of (x : _) -> pure x; [] -> pure VNoval
    actor <- getp r0 "actor"
    pure (vstring actor == "anonymous")

  runWith c ["audit"] "feature.audit_injected_clock" $ do
    aopts <- jo [("now", vfunc0 (pure (VNum 42)))]
    h <- makeClientH [("audit", aopts)] Nothing []
    _ <- runOpH h defaultOpArgs
    bucket <- trackGet (hClient h) "audit"
    recs <- getp bucket "records"; rs <- listVals recs
    r0 <- case rs of (x : _) -> pure x; [] -> pure VNoval
    ts <- bnum r0 "ts"
    pure (ts == 42)

  runWith c ["audit"] "feature.audit_a_max_of_zero_or_below_keeps_nothing" $
    keepsNothing "audit" "sink" "records"

  runWith c ["audit"] "feature.audit_inactive_records_nothing" $ do
    aopts <- jo [("active", VBool False)]
    h <- makeClientH [("audit", aopts)] Nothing []
    _ <- runOpH h defaultOpArgs
    bucket <- trackGet (hClient h) "audit"
    recs <- getp bucket "records"; rs <- listVals recs
    pure (length rs == 0)

  ---------------------------------------------------------------- clienttrack
  runWith c ["clienttrack"] "feature.clienttrack_stable_id_unique_request_ids_ua" $ do
    (srv, calls) <- recordingServer Nothing
    copts <- jo [("clientName", Str "Acme"), ("clientVersion", Str "2.0.0")]
    h <- makeClientH [("clienttrack", copts)] (Just srv) []
    _ <- runOpH h defaultOpArgs
    _ <- runOpH h defaultOpArgs
    ua0 <- recHeader calls 0 "User-Agent"
    cid0 <- recHeader calls 0 "X-Client-Id"; cid1 <- recHeader calls 1 "X-Client-Id"
    rid0 <- recHeader calls 0 "X-Request-Id"; rid1 <- recHeader calls 1 "X-Request-Id"
    bucket <- trackGet (hClient h) "clienttrack"
    reqs <- bnum bucket "requests"
    pure (vstring ua0 == "Acme/2.0.0" && vstring cid0 == vstring cid1
          && vstring rid0 /= vstring rid1 && reqs == 2)

  runWith c ["clienttrack"] "feature.clienttrack_does_not_clobber_caller_ua" $ do
    (srv, calls) <- recordingServer Nothing
    h <- makeClientH [("clienttrack", VNoval)] (Just srv) []
    _ <- runOpH h (defaultOpArgs { oaHeaders = [("User-Agent", Str "mine")] })
    ua <- recHeader calls 0 "User-Agent"
    pure (vstring ua == "mine")

  runWith c ["clienttrack"] "feature.clienttrack_injected_idgen_fixed_session" $ do
    (srv, calls) <- recordingServer Nothing
    copts <- jo [("sessionId", Str "S1"), ("idgen", vfnStr (++ "-1"))]
    h <- makeClientH [("clienttrack", copts)] (Just srv) []
    _ <- runOpH h defaultOpArgs
    cid <- recHeader calls 0 "X-Client-Id"
    rid <- recHeader calls 0 "X-Request-Id"
    pure (vstring cid == "S1" && vstring rid == "request-1")

  runWith c ["clienttrack"] "feature.clienttrack_each_client_draws_ids_of_its_own" $ do
    ids <- replicateM 2 $ do
      (srv, calls) <- recordingServer Nothing
      h <- makeClientH [("clienttrack", VNoval)] (Just srv) []
      _ <- runOpH h defaultOpArgs
      mapM (fmap vstring . recHeader calls 0) ["X-Client-Id", "X-Request-Id"]
    let shaped sid = take 2 sid `elem` ["s-", "r-"] && hexDigits 18 (drop 2 sid)
    pure (allOfTheirOwn (concat ids) && all shaped (concat ids))

  runWith c ["clienttrack"] "feature.clienttrack_inactive_stamps_nothing" $ do
    (srv, calls) <- recordingServer Nothing
    copts <- jo [("active", VBool False)]
    h <- makeClientH [("clienttrack", copts)] (Just srv) []
    _ <- runOpH h defaultOpArgs
    cid <- recHeader calls 0 "X-Client-Id"
    pure (isNoval cid)

  ---------------------------------------------------------------- paging
  runWith c ["paging"] "feature.paging_stamps_page_limit_and_reads_headers" $ do
    let reply _ _ = do
          d <- do a <- ja [VNum 1, VNum 2]; jo [("items", a)]
          makeResponse 200 d [("x-next-page", Str "2"), ("x-total-count", Str "5"), ("link", Str "</w?page=2>; rel=\"next\"")]
            >>= \r -> pure (r, Nothing)
    (srv, calls) <- recordingServer (Just reply)
    popts <- jo [("limit", VNum 2)]
    h <- makeClientH [("paging", popts)] (Just srv) []
    point <- pagedPoint
    res <- runOpH h (defaultOpArgs { oaOp = "list", oaPath = Just "/w", oaPoint = point })
    u0 <- recUrl calls 0
    paging <- getp (orResult res) "paging"
    np <- bnum paging "nextPage"; tc <- bnum paging "totalCount"; nx <- getp paging "next"
    pure (substrContains u0 "page=1" && substrContains u0 "limit=2"
          && np == 2 && tc == 5 && vstring nx == "/w?page=2")

  runWith c ["paging"] "feature.paging_body_cursor_and_explicit_cursor" $ do
    let reply _ _ = do
          d <- jo [("nextCursor", Str "abc"), ("hasMore", VBool True)]
          makeResponse 200 d [] >>= \r -> pure (r, Nothing)
    (srv, calls) <- recordingServer (Just reply)
    pg <- jo [("cursor", Str "xyz")]
    ctrl <- jo [("paging", pg)]
    h <- makeClientH [("paging", VNoval)] (Just srv) []
    res <- runOpH h (defaultOpArgs { oaOp = "list", oaPath = Just "/w", oaCtrl = ctrl })
    u0 <- recUrl calls 0
    paging <- getp (orResult res) "paging"
    cur <- getp paging "cursor"; hm <- getp paging "hasMore"
    pure (substrContains u0 "cursor=xyz" && vstring cur == "abc" && isTrueV hm)

  runWith c ["paging"] "feature.paging_non_list_not_paged" $ do
    (srv, calls) <- recordingServer Nothing
    h <- makeClientH [("paging", VNoval)] (Just srv) []
    point <- pagedPoint
    _ <- runOpH h (defaultOpArgs { oaPath = Just "/w/1", oaPoint = point })
    u0 <- recUrl calls 0
    pure (not (substrContains u0 "page="))

  runWith c ["paging"] "feature.paging_inactive_stamps_nothing" $ do
    (srv, calls) <- recordingServer Nothing
    popts <- jo [("active", VBool False)]
    h <- makeClientH [("paging", popts)] (Just srv) []
    point <- pagedPoint
    _ <- runOpH h (defaultOpArgs { oaOp = "list", oaPath = Just "/w", oaPoint = point })
    u0 <- recUrl calls 0
    pure (not (substrContains u0 "page="))

  ---------------------------------------------------------------- streaming
  runWith c ["streaming"] "feature.streaming_streams_list_items" $ do
    clk <- makeClock
    let reply _ _ = do d <- ja [Str "a", Str "b", Str "c"]; makeResponse 200 d [] >>= \r -> pure (r, Nothing)
    (srv, _) <- recordingServer (Just reply)
    sopts <- jo [("chunkDelay", VNum 5), ("sleep", clockSleepFn clk)]
    h <- makeClientH [("streaming", sopts)] (Just srv) []
    res <- runOpH h (defaultOpArgs { oaOp = "list", oaPath = Just "/w" })
    streaming <- getp (orResult res) "streaming"
    stream <- getp (orResult res) "stream"
    seen <- callVfn stream VNoval
    its <- listVals seen
    t <- clockNow clk
    pure (isTrueV streaming && map vstring its == ["a", "b", "c"] && t == 15)

  runWith c ["streaming"] "feature.streaming_batches_with_chunksize" $ do
    let reply _ _ = do d <- ja [VNum 1, VNum 2, VNum 3, VNum 4, VNum 5]; makeResponse 200 d [] >>= \r -> pure (r, Nothing)
    (srv, _) <- recordingServer (Just reply)
    sopts <- jo [("chunkSize", VNum 2)]
    h <- makeClientH [("streaming", sopts)] (Just srv) []
    res <- runOpH h (defaultOpArgs { oaOp = "list", oaPath = Just "/w" })
    stream <- getp (orResult res) "stream"
    batches <- callVfn stream VNoval
    bs <- listVals batches
    lens <- mapM (\b -> length <$> listVals b) bs
    flat <- concat <$> mapM listVals bs
    pure (lens == [2, 2, 1] && map vstring flat == ["1", "2", "3", "4", "5"])

  runWith c ["streaming"] "feature.streaming_non_list_not_streamed" $ do
    h <- makeClientH [("streaming", VNoval)] Nothing []
    res <- runOpH h defaultOpArgs
    streaming <- getp (orResult res) "streaming"
    stream <- getp (orResult res) "stream"
    pure (not (isTrueV streaming) && isNoval stream)

  runWith c ["streaming"] "feature.streaming_inactive_is_noop" $ do
    let reply _ _ = do d <- ja [Str "a"]; makeResponse 200 d [] >>= \r -> pure (r, Nothing)
    (srv, _) <- recordingServer (Just reply)
    sopts <- jo [("active", VBool False)]
    h <- makeClientH [("streaming", sopts)] (Just srv) []
    res <- runOpH h (defaultOpArgs { oaOp = "list", oaPath = Just "/w" })
    streaming <- getp (orResult res) "streaming"
    bucket <- trackGet (hClient h) "streaming"
    opened <- bnum bucket "opened"
    pure (not (isTrueV streaming) && (isNoval bucket || opened == 0))

  ---------------------------------------------------------------- proxy
  runWith c ["proxy"] "feature.proxy_routes_through_proxy" $ do
    (srv, calls) <- recordingServer Nothing
    popts <- jo [("url", Str "http://proxy:8080")]
    h <- makeClientH [("proxy", popts)] (Just srv) []
    _ <- runOpH h defaultOpArgs
    fd <- recFetchdef calls 0; px <- getp fd "proxy"
    bucket <- trackGet (hClient h) "proxy"; routed <- bnum bucket "routed"
    pure (vstring px == "http://proxy:8080" && routed == 1)

  -- The client's own constructor, since the harness client carries no
  -- derived clean registry for the userinfo to reach.
  runWith c ["proxy"] "feature.proxy_registers_a_password_holding_a_colon" $ do
    s <- proxyClean "http://user:abc:def@proxy.local:8080" "pw abc:def"
    pure (s == "pw [redacted]")

  runWith c ["proxy"] "feature.proxy_registers_a_password_decoded_as_utf8" $ do
    s <- proxyClean "http://user:p%C3%A4ss@proxy.local:8080" "pw päss"
    pure (s == "pw [redacted]")

  runWith c ["proxy"] "feature.proxy_bypasses_noproxy_hosts" $ do
    (srv, calls) <- recordingServer Nothing
    np <- ja [Str "api.test"]
    popts <- jo [("url", Str "http://proxy:8080"), ("noProxy", np)]
    h <- makeClientH [("proxy", popts)] (Just srv) []
    _ <- runOpH h defaultOpArgs
    fd <- recFetchdef calls 0; px <- getp fd "proxy"
    pure (isNoval px)

  runWith c ["proxy"] "feature.proxy_fromenv_reads_https_proxy" $ do
    prev <- lookupEnv "HTTPS_PROXY"
    setEnv "HTTPS_PROXY" "http://env-proxy:8080"
    (srv, calls) <- recordingServer Nothing
    popts <- jo [("fromEnv", VBool True)]
    h <- makeClientH [("proxy", popts)] (Just srv) []
    _ <- runOpH h defaultOpArgs
    case prev of Just v -> setEnv "HTTPS_PROXY" v; Nothing -> unsetEnv "HTTPS_PROXY"
    fd <- recFetchdef calls 0; px <- getp fd "proxy"
    pure (vstring px == "http://env-proxy:8080")

  runWith c ["proxy"] "feature.proxy_no_url_is_noop" $ do
    (srv, calls) <- recordingServer Nothing
    h <- makeClientH [("proxy", VNoval)] (Just srv) []
    _ <- runOpH h defaultOpArgs
    fd <- recFetchdef calls 0; px <- getp fd "proxy"
    pure (isNoval px)

  runWith c ["proxy"] "feature.proxy_inactive_does_not_wrap" $ do
    (srv, calls) <- recordingServer Nothing
    popts <- jo [("active", VBool False), ("url", Str "http://proxy:8080")]
    h <- makeClientH [("proxy", popts)] (Just srv) []
    _ <- runOpH h defaultOpArgs
    fd <- recFetchdef calls 0; px <- getp fd "proxy"
    pure (isNoval px)

  ---------------------------------------------------------------- composition
  runWith c ["netsim", "cache"] "feature.composition_cache_hit_skips_simulated_failure" $ do
    nopts <- jo [("failEvery", VNum 2)]
    copts <- jo [("ttl", VNum 10000)]
    h <- makeClientH [("netsim", nopts), ("cache", copts)] Nothing []
    r1 <- runOpH h (defaultOpArgs { oaPath = Just "/w" })
    r2 <- runOpH h (defaultOpArgs { oaPath = Just "/w" })
    bucket <- trackGet (hClient h) "netsim"
    calls <- bnum bucket "calls"
    pure (orOk r1 && orOk r2 && calls == 1)

  ---------------------------------------------------------------- cache key, writes, Cache-Control
  runWith c ["cache"] "feature.cache_siphash_reference_vectors" $ do
    -- The SipHash paper's vectors: key 00..0f, message 00..len-1.
    let bytes = [0 .. 63]
        key = take 16 bytes
        vectors = [ (0, "726fdb47dd0e0e31"), (1, "74f839c593dc67fd"), (2, "0d6c8009d9a94f5a")
                  , (3, "85676696d7fb7e2d"), (4, "cf2794e0277187b7"), (5, "18765564cd99a68d")
                  , (6, "cbc9466e58fee3ce"), (7, "ab0200f58b01d137"), (8, "93f5f5799a932462")
                  , (15, "a129ca6149be45e5"), (16, "3f2acc7f57c29bdb"), (63, "958a324ceb064572") ]
    pure (all (\(n, want) -> hex64 (siphash24 key (take n bytes)) == want) vectors)

  runWith c ["cache"] "feature.cache_keys_on_request_headers" $ do
    (srv, calls) <- recordingServer Nothing
    copts <- jo [("ttl", VNum 10000)]
    h <- makeClientH [("cache", copts)] (Just srv) []
    let load v = runOpH h (defaultOpArgs { oaPath = Just "/w/1", oaHeaders = v })
    _ <- load [("x-tenant", Str "tenant-a")]
    _ <- load [("X-Tenant", Str "tenant-b")]
    n1 <- length <$> readIORef calls
    _ <- load [("x-tenant", Str "tenant-b")]
    n2 <- length <$> readIORef calls
    pure (n1 == 2 && n2 == 2)

  runWith c ["cache"] "feature.cache_a_list_or_a_map_in_a_header_keeps_two_requests_apart" $ do
    (srv, calls) <- recordingServer Nothing
    copts <- jo [("ttl", VNum 10000)]
    h <- makeClientH [("cache", copts)] (Just srv) []
    let load v = runOpH h (defaultOpArgs { oaPath = Just "/w/1", oaHeaders = [("x-tags", v)] })
    asked <- sequence [ja [Str "a", Str "b"], ja [Str "a", Str "c"], jo [("a", VNum 1)], jo [("a", VNum 2)]]
    mapM_ load (asked ++ [Str "a,b", Str "a,2"])
    n <- length <$> readIORef calls
    pure (n == 4)

  runWith c ["cache"] "feature.cache_write_drops_path_under_and_parent" $ do
    (srv, calls) <- recordingServer Nothing
    copts <- jo [("ttl", VNum 10000)]
    h <- makeClientH [("cache", copts)] (Just srv) []
    let paths = ["/w/1", "/w", "/w/1/part", "/other/1", "/w/2"]
        loadAll = mapM_ (\p -> runOpH h (defaultOpArgs { oaPath = Just p })) paths
    loadAll
    _ <- runOpH h (defaultOpArgs { oaOp = "update", oaMethod = Just "PUT", oaPath = Just "/w/1" })
    loadAll
    n <- length <$> readIORef calls
    bucket <- trackGet (hClient h) "cache"; hit <- bnum bucket "hit"
    pure (n == 9 && hit == 2)

  runWith c ["cache"] "feature.cache_failed_write_still_drops" $ do
    (srv, calls) <- recordingServer (Just (\_ fd -> do
      m <- getStrD fd "method" "GET"
      r <- makeResponse (if m == "GET" then 200 else 500) VNoval []
      pure (r, Nothing)))
    copts <- jo [("ttl", VNum 10000)]
    h <- makeClientH [("cache", copts)] (Just srv) []
    _ <- runOpH h (defaultOpArgs { oaPath = Just "/w/1" })
    _ <- runOpH h (defaultOpArgs { oaOp = "remove", oaPath = Just "/w/1" })
    _ <- runOpH h (defaultOpArgs { oaPath = Just "/w/1" })
    n <- length <$> readIORef calls
    pure (n == 3)

  runWith c ["cache"] "feature.cache_cache_control_forbids_storing" $ do
    oks <- mapM (\control -> do
      (srv, calls) <- recordingServer (Just (\_ _ -> do r <- makeResponse 200 VNoval [("Cache-Control", Str control)]; pure (r, Nothing)))
      copts <- jo [("ttl", VNum 10000)]
      h <- makeClientH [("cache", copts)] (Just srv) []
      _ <- runOpH h (defaultOpArgs { oaPath = Just "/w" })
      _ <- runOpH h (defaultOpArgs { oaPath = Just "/w" })
      n <- length <$> readIORef calls
      pure (n == 2)) ["no-store", "private", "No-Cache", "max-age=60, private"]
    pure (and oks)

  runWith c ["cache"] "feature.cache_max_age_caps_the_ttl" $ do
    clk <- makeClock
    (srv, calls) <- recordingServer (Just (\_ _ -> do r <- makeResponse 200 VNoval [("cache-control", Str "max-age=1")]; pure (r, Nothing)))
    copts <- jo [("ttl", VNum 10000), ("now", clockNowFn clk)]
    h <- makeClientH [("cache", copts)] (Just srv) []
    _ <- runOpH h (defaultOpArgs { oaPath = Just "/w" })
    clockAdvance clk 500
    _ <- runOpH h (defaultOpArgs { oaPath = Just "/w" })
    n1 <- length <$> readIORef calls
    clockAdvance clk 600
    _ <- runOpH h (defaultOpArgs { oaPath = Just "/w" })
    n2 <- length <$> readIORef calls
    pure (n1 == 1 && n2 == 2)

  ---------------------------------------------------------------- ratelimit, retry
  runWith c ["ratelimit"] "feature.ratelimit_takes_tokens_in_turn" $ do
    waits <- newIORef ([] :: [Double])
    let sleepRec = VFunc (\_ v _ _ -> do { case v of { VNum ms -> modifyIORef waits (++ [ms]); _ -> pure () }; pure VNoval })
        frozen = VFunc (\_ _ _ _ -> pure (VNum 0))
    ropts <- jo [("rate", VNum 4), ("burst", VNum 1), ("now", frozen), ("sleep", sleepRec)]
    h <- makeClientH [("ratelimit", ropts)] Nothing []
    mapM_ (\_ -> runOpH h defaultOpArgs) [1 .. 6 :: Int]
    ws <- readIORef waits
    pure (ws == [250, 500, 750, 1000, 1250])

  runWith c ["retry"] "feature.retry_empty_statuses_retries_nothing" $ do
    (srv, calls) <- recordingServer (Just (\_ _ -> do r <- makeResponse 503 VNoval []; pure (r, Nothing)))
    sts <- emptyList
    ropts <- jo [("retries", VNum 3), ("statuses", sts), ("sleep", VFunc (\_ _ _ _ -> pure VNoval))]
    h <- makeClientH [("retry", ropts)] (Just srv) []
    _ <- runOpH h defaultOpArgs
    n <- length <$> readIORef calls
    pure (n == 1)

  runWith c ["retry"] "feature.retry_after_is_seconds_or_an_imf_fixdate" $ do
    let waitFor header = do
          waits <- newIORef ([] :: [Double])
          counter <- newIORef (0 :: Int)
          let srv _ _ _ = do
                modifyIORef counter (+ 1); n <- readIORef counter
                r <- if n == 1 then makeResponse 503 VNoval [("retry-after", Str header)] else makeResponse 200 VNoval []
                pure (r, Nothing)
              sleepRec = VFunc (\_ v _ _ -> do { case v of { VNum ms -> modifyIORef waits (++ [ms]); _ -> pure () }; pure VNoval })
          ropts <- jo [("retries", VNum 1), ("minDelay", VNum 7), ("maxDelay", VNum 10000000), ("jitter", VBool False), ("sleep", sleepRec)]
          h <- makeClientH [("retry", ropts)] (Just srv) []
          _ <- runOpH h defaultOpArgs
          ws <- readIORef waits
          pure (case ws of [w] -> w; _ -> 0)
    w3 <- waitFor "3"; w3s <- waitFor " 3 "
    bad <- mapM waitFor ["", "-5", "0x10", "1e3", "1.5", "nan", "+5"]
    past <- waitFor "Sun, 06 Nov 1994 08:49:37 GMT"
    future <- waitFor "Fri, 01 Jan 2100 00:00:00 GMT"
    pure (w3 == 3000 && w3s == 3000 && all (== 7) bad && past == 0 && future == 10000000)

  ---------------------------------------------------------------- paging walks
  runWith c ["paging"] "feature.paging_walks_by_cursor_link_and_url" $ do
    let walk reply popts = do
          urls <- newIORef ([] :: [String])
          counter <- newIORef (0 :: Int)
          let srv _ url _ = do
                modifyIORef urls (++ [url]); modifyIORef counter (+ 1); n <- readIORef counter
                reply n
          h <- makeClientH [("paging", popts)] (Just srv) []
          pm <- emptyMap; ctrl <- jo [("paging", pm)]
          let loop i = when (i < (3 :: Int)) $ do
                _ <- runOpH h (defaultOpArgs { oaOp = "list", oaPath = Just "/v1/items", oaCtrl = ctrl })
                more <- getpathS ctrl "paging.hasMore"
                when (isTrueV more) (loop (i + 1))
          loop 0
          readIORef urls
        body n extra = do d <- jo ([("items", VNoval)] ++ extra n); r <- makeResponse 200 d []; pure (r, Nothing)
    none <- emptyMap
    cursors <- walk (\n -> body n (\k -> [("next", Str ("c" ++ show (k + 1))) | k < 3])) none
    links <- walk (\n -> body n (\k -> [("next", Str ("http://api.test/v1/items?page=" ++ show (k + 1))) | k < 3])) none
    headers <- walk (\n -> do d <- emptyMap; r <- makeResponse 200 d [("link", Str ("</v1/items?page=" ++ show (n + 1) ++ ">; rel=\"next\"")) | n < 3]; pure (r, Nothing)) none
    cmode <- jo [("next", Str "cursor")]
    slashed <- walk (\n -> body n (\k -> [("next", Str "/c3") | k < 2])) cmode
    pure (cursors == ["http://api.test/v1/items", "http://api.test/v1/items?cursor=c2", "http://api.test/v1/items?cursor=c3"]
          && links == ["http://api.test/v1/items", "http://api.test/v1/items?page=2", "http://api.test/v1/items?page=3"]
          && headers == links
          && slashed == ["http://api.test/v1/items", "http://api.test/v1/items?cursor=%2Fc3"])

  runWith c ["paging"] "feature.paging_foreign_link_ends_the_walk" $ do
    let srv _ _ _ = do d <- emptyMap; r <- makeResponse 200 d [("link", Str "<http://elsewhere.test/v1/items?page=2>; rel=\"next\"")]; pure (r, Nothing)
    h <- makeClientH [("paging", VNoval)] (Just srv) []
    pm <- emptyMap; ctrl <- jo [("paging", pm)]
    _ <- runOpH h (defaultOpArgs { oaOp = "list", oaPath = Just "/v1/items", oaCtrl = ctrl })
    more <- getpathS ctrl "paging.hasMore"; nx <- getpathS ctrl "paging.next"; fg <- getpathS ctrl "paging.foreign"
    pure (not (isTrueV more) && isNoval nx && vstring fg == "http://elsewhere.test/v1/items?page=2")

  runWith c ["paging"] "feature.paging_reads_the_rel_next_entry_of_a_link_header" $ do
    let srv _ _ _ = do
          d <- emptyMap
          r <- makeResponse 200 d [("link", Str "<http://api.test/v1/items?page=0>; rel=\"prev\", </v1/items?page=3>; rel=\"next\"")]
          pure (r, Nothing)
    h <- makeClientH [("paging", VNoval)] (Just srv) []
    pm <- emptyMap; ctrl <- jo [("paging", pm)]
    _ <- runOpH h (defaultOpArgs { oaOp = "list", oaPath = Just "/v1/items", oaCtrl = ctrl })
    nx <- getpathS ctrl "paging.next"
    pure (vstring nx == "/v1/items?page=3")

  runWith c ["paging"] "feature.paging_relative_link_resolves_against_its_request" $ do
    let second link = do
          urls <- newIORef ([] :: [String])
          counter <- newIORef (0 :: Int)
          let srv _ url _ = do
                modifyIORef urls (++ [url]); modifyIORef counter (+ 1); n <- readIORef counter
                d <- emptyMap; r <- makeResponse 200 d [("link", Str ("<" ++ link ++ ">; rel=\"next\"")) | n < 2]; pure (r, Nothing)
          h <- makeClientH [("paging", VNoval)] (Just srv) []
          pm <- emptyMap; ctrl <- jo [("paging", pm)]
          _ <- runOpH h (defaultOpArgs { oaOp = "list", oaPath = Just "/v1/items", oaCtrl = ctrl })
          _ <- runOpH h (defaultOpArgs { oaOp = "list", oaPath = Just "/v1/items", oaCtrl = ctrl })
          us <- readIORef urls
          pure (if length us > 1 then us !! 1 else "")
    q <- second "?page=2"; p <- second "things?page=2"
    pure (q == "http://api.test/v1/items?page=2" && p == "http://api.test/v1/things?page=2")

  walked <- newIORef (0 :: Int)
  table <- listVals =<< jsonRead (T.pack (map (\ch -> if ch == '\'' then '"' else ch) pagingCases))
  forM_ table $ \cs -> do
    title <- getStrD cs "name" ""
    runWith c ["paging"] ("feature.paging " ++ title) $ do
      turns <- getp cs "answers" >>= listVals
      urls <- getp cs "urls" >>= listVals
      bodies <- getp cs "bodies" >>= listVals
      record <- getp cs "paging"
      opts <- getp cs "options"
      point <- pagingPoint cs
      method <- getStr point "method"
      let answers = if null turns then [cs] else turns
          reply n _ = do
            let answer = answers !! (min n (length answers) - 1)
            res <- getp answer "res"
            sent <- getp answer "headers" >>= mapEntries
            r <- makeResponse 200 res sent
            pure (r, Nothing)
      (srv, calls) <- recordingServer (Just reply)
      h <- makeClientH [("paging", opts)] (Just srv) []
      held <- emptyMap
      ctrl <- jo [("paging", held)]
      forM_ [1 .. length urls] $ \n -> do
        body <- getp cs "body" >>= clone
        _ <- runOpH h (defaultOpArgs { oaOp = "list", oaPath = Just "/w", oaMethod = method
                                     , oaPoint = point, oaBody = body, oaCtrl = ctrl })
        more <- getp held "hasMore"
        when (n < length answers) (ensure (isTrueV more) ("no more after request " ++ show n))
        when (n == length answers) $ do
          parts <- keysof record
          forM_ parts $ \part -> do want <- getp record part; got <- getp held part; sameAs part want got
      total <- length <$> readIORef calls
      asked <- mapM (recUrl calls) [0 .. total - 1]
      ensure (asked == ["http://api.test" ++ vstring url | url <- urls]) ("urls: " ++ unwords asked)
      forM_ (zip [0 ..] bodies) $ \(i, want) -> do
        got <- recFetchdef calls i >>= flip getp "body"
        sameAs ("body " ++ show i) want got
      modifyIORef walked (+ 1)
      pure True
  runWith c ["paging"] "feature.paging every case is walked" $ do
    count <- readIORef walked
    putStrLn ("paging: " ++ show count ++ " case(s) walked")
    pure (count == length table)

  ---------------------------------------------------------------- streaming, sinks, ids
  runWith c ["streaming"] "feature.streaming_failed_result_keeps_no_stream" $ do
    let srv _ _ _ = do d <- emptyList; r <- makeResponse 500 d []; pure (r, Nothing)
    h <- makeClientH [("streaming", VNoval)] (Just srv) []
    r <- runOpH h (defaultOpArgs { oaOp = "list" })
    st <- getp (orResult r) "stream"
    pure (not (orOk r) && isNoval st)

  runWith c ["metrics"] "feature.metrics_sink_gets_a_copy_once_per_op" $ do
    seen <- newIORef ([] :: [Value])
    let sink = VFunc (\_ v _ _ -> do modifyIORef seen (++ [v]); pure VNoval)
        srv _ _ _ = do r <- makeResponse 404 VNoval []; pure (r, Nothing)
    mopts <- jo [("sink", sink)]
    h <- makeClientH [("metrics", mopts)] (Just srv) []
    _ <- runOpH h defaultOpArgs
    _ <- runOpH h defaultOpArgs
    ss <- readIORef seen
    case ss of
      [_, second] -> do
        cnt <- getpathS second "total.count"
        tot <- getp second "total"; setp tot "count" (VNum 99)
        held <- flip getpathS "total.count" =<< trackGet (hClient h) "metrics"
        pure (vstring cnt == "2" && vstring held == "2")
      _ -> pure False

  runWith c ["metrics", "audit", "telemetry", "debug", "cost"] "feature.failing_sinks_never_change_the_outcome" $ do
    let failing = VFunc (\_ _ _ _ -> ioError (userError "sink down"))
    mopts <- jo [("sink", failing)]; aopts <- jo [("sink", failing)]; topts <- jo [("exporter", failing)]; dopts <- jo [("onEntry", failing)]
    copts <- jo [("sink", failing), ("unit", VNum 1)]
    h <- makeClientH [("metrics", mopts), ("audit", aopts), ("telemetry", topts), ("debug", dopts), ("cost", copts)] Nothing []
    r <- runOpH h defaultOpArgs
    recs <- flip getp "records" =<< trackGet (hClient h) "audit"
    nrecs <- blen' recs
    pure (orOk r && nrecs == 1)

  runWith c ["telemetry"] "feature.telemetry_ids_are_w3c_hex" $ do
    h <- makeClientH [("telemetry", VNoval)] Nothing []
    _ <- runOpH h defaultOpArgs
    spans <- flip getp "spans" =<< trackGet (hClient h) "telemetry"
    sps <- listVals spans
    case sps of
      (sp : _) -> do
        tid <- getStrD sp "traceId" ""; sid <- getStrD sp "spanId" ""
        let hex s n = length s == n && all (`elem` "0123456789abcdef") s && any (/= '0') s
        pure (hex tid 32 && hex sid 16)
      [] -> pure False

  ---------------------------------------------------------------- cost
  runWith c ["cost"] "feature.cost_prices_each_op_and_keeps_no_pending_state" $ do
    copts <- jo [("unit", VNum 1)]
    h <- makeClientH [("cost", copts)] Nothing []
    r1 <- runOpH h defaultOpArgs
    r2 <- runOpH h (defaultOpArgs { oaOp = "list" })
    cost <- costOf h; total <- getp cost "total"
    calls <- bnum total "calls"; attempts <- bnum total "attempts"; amount <- bnum total "amount"
    est <- bnum total "estimated"; rep <- bnum total "reported"
    lo <- opBucket cost "widget.load"; li <- opBucket cost "widget.list"
    lastR <- getp cost "last"; lastOp <- getStrD lastR "op" ""; src <- getStrD lastR "source" ""
    sq <- bnum lastR "seq"; spent <- flip bnum "spent" =<< getp cost "budget"
    p1 <- scratchGet (orCtx r1) "cost_pending"; p2 <- scratchGet (orCtx r2) "cost_pending"
    pure (orOk r1 && orOk r2 && calls == 2 && attempts == 2 && amount == 2 && est == 2 && rep == 0
          && lo == (1, 1) && li == (1, 1) && lastOp == "list" && src == "unit" && sq == 2
          && spent == 2 && isNoval p1 && isNoval p2)

  runWith c ["cost", "retry"] "feature.cost_charges_every_retried_attempt" $ do
    n <- newIORef (0 :: Int)
    let srv _ _ _ = do
          modifyIORef n (+ 1); k <- readIORef n
          r <- if k < 2 then makeResponse 503 VNoval [] else do d <- jo [("ok", VBool True)]; makeResponse 200 d []
          pure (r, Nothing)
    copts <- jo [("unit", VNum 1)]
    ropts <- jo [("retries", VNum 2), ("minDelay", VNum 0), ("jitter", VBool False)]
    h <- makeClientH [("cost", copts), ("retry", ropts)] (Just srv) []
    r <- runOpH h defaultOpArgs
    cost <- costOf h; total <- getp cost "total"
    calls <- bnum total "calls"; amount <- bnum total "amount"
    lastAttempts <- flip bnum "attempts" =<< getp cost "last"
    pure (orOk r && calls == 1 && amount == 2 && lastAttempts == 2)

  runWith c ["cost"] "feature.cost_header_is_reported_and_priced_by_per_unit" $ do
    n <- newIORef (0 :: Int)
    let srv _ _ _ = do
          modifyIORef n (+ 1); k <- readIORef n
          d <- jo [("ok", VBool True)]
          r <- makeResponse 200 d [("X-Cost", Str (if k == 1 then "3" else "n/a"))]
          pure (r, Nothing)
    copts <- jo [("header", Str "X-Cost"), ("perUnit", VNum 2), ("unit", VNum 1)]
    h <- makeClientH [("cost", copts)] (Just srv) []
    _ <- runOpH h defaultOpArgs
    cost <- costOf h
    firstSrc <- lastSource cost
    _ <- runOpH h defaultOpArgs
    total <- getp cost "total"
    rep <- bnum total "reported"; est <- bnum total "estimated"; amount <- bnum total "amount"
    secondSrc <- lastSource cost
    pure (firstSrc == "header" && secondSrc == "unit" && rep == 6 && est == 1 && amount == 7)

  runWith c ["cost"] "feature.cost_rate_table_reads_entity_op_then_op_then_star" $ do
    rates <- jo [("widget.load", VNum 0.25), ("load", VNum 0.5), ("*", VNum 0.01)]
    copts <- jo [("rates", rates), ("unit", VNum 9)]
    h <- makeClientH [("cost", copts)] Nothing []
    _ <- runOpH h defaultOpArgs
    _ <- runOpH h (defaultOpArgs { oaOp = "list" })
    cost <- costOf h
    lo <- opBucket cost "widget.load"; li <- opBucket cost "widget.list"
    rates2 <- jo [("load", VNum 0.5), ("*", VNum 0.01)]
    copts2 <- jo [("rates", rates2)]
    h2 <- makeClientH [("cost", copts2)] Nothing []
    _ <- runOpH h2 defaultOpArgs
    lo2 <- flip opBucket "widget.load" =<< costOf h2
    src <- lastSource cost
    pure (lo == (1, 0.25) && li == (1, 0.01) && lo2 == (1, 0.5) && src == "table")

  runWith c ["cost"] "feature.cost_reads_a_price_from_an_answer_of_the_apis_own_origin" $ do
    oks <- forM [ (VNoval, "header", 5), (Str "", "header", 5), (Str "/w", "header", 5)
                , (Str "http://api.test/moved", "header", 5)
                , (Str "http://other.test/w", "unit", 2), (Str "https://api.test/w", "unit", 2) ] $ \(url, source, amount) -> do
      (srv, _) <- recordingServer (Just (\_ _ -> do
        r <- makeResponse 200 VNoval [("x-cost", Str "5")]
        setp r "url" url
        pure (r, Nothing)))
      copts <- jo [("header", Str "x-cost"), ("perUnit", VNum 1), ("unit", VNum 2)]
      h <- makeClientH [("cost", copts)] (Just srv) []
      _ <- runOpH h defaultOpArgs
      cost <- costOf h
      paid <- flip bnum "amount" =<< getp cost "last"
      (== (source, amount)) . flip (,) paid <$> lastSource cost
    pure (and oks)

  runWith c ["cost"] "feature.cost_body_figure_replaces_the_estimate" $ do
    let srv _ _ _ = do
          usage <- jo [("total", VNum 10)]; d <- jo [("usage", usage)]
          r <- makeResponse 200 d []; pure (r, Nothing)
    copts <- jo [("path", Str "usage.total"), ("perUnit", VNum 0.5), ("unit", VNum 1)]
    h <- makeClientH [("cost", copts)] (Just srv) []
    r <- runOpH h defaultOpArgs
    cost <- costOf h; total <- getp cost "total"
    amount <- bnum total "amount"; rep <- bnum total "reported"; est <- bnum total "estimated"
    src <- lastSource cost
    pure (orOk r && amount == 5 && rep == 5 && est == 0 && src == "body")

  runWith c ["cost"] "feature.cost_deny_budget_refuses_before_the_network" $ do
    (srv, calls) <- recordingServer Nothing
    copts <- jo [("unit", VNum 1), ("budget", VNum 2), ("onBudget", Str "deny")]
    h <- makeClientH [("cost", copts)] (Just srv) []
    r1 <- runOpH h defaultOpArgs
    r2 <- runOpH h defaultOpArgs
    r3 <- runOpH h defaultOpArgs
    sent <- length <$> readIORef calls
    cost <- costOf h; budget <- getp cost "budget"
    exceeded <- getp budget "exceeded"; remaining <- bnum budget "remaining"
    ncalls <- flip bnum "calls" =<< getp cost "total"
    (code, msg) <- case orErr r3 of
      Just e -> do cd <- errCode e; m <- errMsg e; pure (cd, m)
      Nothing -> pure ("", "")
    pure (orOk r1 && orOk r2 && not (orOk r3) && sent == 2 && ncalls == 2
          && isTrueV exceeded && remaining == 0 && code == "cost_budget"
          && msg == "Cost budget of 2 USD is spent (2 USD used)")

  runWith c ["cost"] "feature.cost_warn_budget_records_the_overrun_and_proceeds" $ do
    copts <- jo [("unit", VNum 1), ("budget", VNum 1)]
    h <- makeClientH [("cost", copts)] Nothing []
    r1 <- runOpH h defaultOpArgs
    r2 <- runOpH h defaultOpArgs
    cost <- costOf h
    exceeded <- flip getp "exceeded" =<< getp cost "budget"
    ncalls <- flip bnum "calls" =<< getp cost "total"
    pure (orOk r1 && orOk r2 && isTrueV exceeded && ncalls == 2)

  runWith c ["cost"] "feature.cost_failed_call_is_committed_once" $ do
    let srvErr _ _ _ = do e <- mkErr "boom" "boom"; pure (VNoval, Just e)
        srv500 _ _ _ = do r <- makeResponse 500 VNoval []; pure (r, Nothing)
    copts <- jo [("unit", VNum 1)]
    h1 <- makeClientH [("cost", copts)] (Just srvErr) []
    r1 <- runOpH h1 defaultOpArgs
    t1 <- flip getp "total" =<< costOf h1
    c1 <- bnum t1 "calls"; a1 <- bnum t1 "attempts"; m1 <- bnum t1 "amount"
    h2 <- makeClientH [("cost", copts)] (Just srv500) []
    r2 <- runOpH h2 defaultOpArgs
    t2 <- flip getp "total" =<< costOf h2
    c2 <- bnum t2 "calls"
    p1 <- scratchGet (orCtx r1) "cost_pending"
    pure (not (orOk r1) && not (orOk r2) && c1 == 1 && a1 == 1 && m1 == 1 && c2 == 1 && isNoval p1)

  runWith c ["cost"] "feature.cost_attributes_the_actor" $ do
    copts <- jo [("unit", VNum 1), ("actor", Str "svc")]
    h <- makeClientH [("cost", copts)] Nothing []
    forM_ ["alice", "__proto__", "constructor"] $ \actor -> do
      ctrl <- jo [("actor", Str actor)]
      runOpH h (defaultOpArgs { oaCtrl = ctrl })
    _ <- runOpH h defaultOpArgs
    actors <- flip getp "actors" =<< costOf h
    names <- keysof actors
    perActor <- mapM (\nm -> flip bnum "calls" =<< getp actors nm) ["alice", "__proto__", "constructor", "svc"]
    h2 <- makeClientH [("cost", VNoval)] Nothing []
    _ <- runOpH h2 defaultOpArgs
    anon <- flip bnum "calls" =<< flip getp "anonymous" =<< flip getp "actors" =<< costOf h2
    pure (length names == 4 && all (== 1) perActor && anon == 1)

  runWith c ["cost"] "feature.cost_sink_gets_the_cleaned_record" $ do
    seen <- newIORef ([] :: [Value])
    let sink = VFunc (\_ v _ _ -> do modifyIORef seen (++ [v]); pure VNoval)
    copts <- jo [("unit", VNum 1), ("sink", sink)]
    h <- makeClientH [("cost", copts)] Nothing []
    _ <- runOpH h defaultOpArgs
    ss <- readIORef seen
    case ss of
      [rec0] -> do
        ent <- getStrD rec0 "entity" ""; op <- getStrD rec0 "op" ""; actor <- getStrD rec0 "actor" ""
        cur <- getStrD rec0 "currency" ""; src <- getStrD rec0 "source" ""
        amount <- bnum rec0 "amount"; attempts <- bnum rec0 "attempts"; sq <- bnum rec0 "seq"
        pure (ent == "widget" && op == "load" && actor == "anonymous" && cur == "USD"
              && src == "unit" && amount == 1 && attempts == 1 && sq == 1)
      _ -> pure False

  runWith c ["cost"] "feature.cost_direct_is_charged_without_hooks" $ do
    let fetchFn = VFunc (\_ _ _ _ -> do
          hm <- jo [("content-type", Str "application/json")]
          d <- jo [("ok", VBool True)]
          jo [ ("status", VNum 200), ("statusText", Str "OK"), ("headers", hm)
             , ("body", Str "{}"), ("json", jsonThunk d) ])
    sys <- jo [("fetch", fetchFn)]
    co <- jo [("active", VBool True), ("unit", VNum 1)]
    fm <- jo [("cost", co)]
    off <- jo [("active", VBool False)]
    sdk <- newSdkAt =<< jo [("base", Str "http://cost.test"), ("auth", off), ("feature", fm), ("system", sys)]
    fa1 <- jo [("path", Str "/a")]; res1 <- direct sdk fa1
    fa2 <- jo [("path", Str "/b")]; res2 <- direct sdk fa2
    cost <- trackGet sdk "cost"; total <- getp cost "total"
    calls <- bnum total "calls"; attempts <- bnum total "attempts"
    db <- opBucket cost "_.direct"
    lastR <- getp cost "last"; op <- getStrD lastR "op" ""; ent <- getStrD lastR "entity" ""
    ok1 <- getp res1 "ok"; ok2 <- getp res2 "ok"
    pure (isTrueV ok1 && isTrueV ok2 && calls == 2 && attempts == 2 && db == (2, 2)
          && op == "direct" && ent == "_")

  runWith c ["cost"] "feature.cost_inactive_charges_nothing" $ do
    copts <- jo [("active", VBool False), ("unit", VNum 1)]
    h <- makeClientH [("cost", copts)] Nothing []
    r <- runOpH h defaultOpArgs
    total <- flip getp "total" =<< costOf h
    calls <- bnum total "calls"; attempts <- bnum total "attempts"
    pure (orOk r && calls == 0 && attempts == 0)

  ---------------------------------------------------------------- the action
  let publish = defaultOpArgs { oaAction = Just "publish" }

  runWith c ["rbac"] "feature.rbac_rule_keyed_on_the_action" $ do
    rules <- jo [("widget.load:publish", Str "publisher")]
    perms <- emptyList
    ropts <- jo [("rules", rules), ("permissions", perms)]
    h <- makeClientH [("rbac", ropts)] Nothing []
    plain <- runOpH h defaultOpArgs
    acted <- runOpH h publish
    msg <- maybe (pure "") errMsg (orErr acted)
    lastR <- flip getp "last" =<< trackGet (hClient h) "rbac"
    la <- getStrD lastR "action" ""; lr <- getStrD lastR "required" ""
    pure (orOk plain && not (orOk acted) && la == "publish" && lr == "publisher"
          && msg == "Permission \"publisher\" required for operation \"load:publish\"")

  runWith c ["cost"] "feature.cost_prices_and_files_by_the_action" $ do
    rates <- jo [("widget.load:publish", VNum 3), ("widget.load", VNum 1)]
    copts <- jo [("rates", rates)]
    h <- makeClientH [("cost", copts)] Nothing []
    _ <- runOpH h defaultOpArgs
    _ <- runOpH h publish
    cost <- costOf h
    lo <- opBucket cost "widget.load"; lp <- opBucket cost "widget.load:publish"
    lastR <- getp cost "last"; la <- getStrD lastR "action" ""
    pure (lo == (1, 1) && lp == (1, 3) && la == "publish")

  runWith c ["metrics"] "feature.metrics_files_by_the_action" $ do
    h <- makeClientH [("metrics", VNoval)] Nothing []
    _ <- runOpH h defaultOpArgs
    _ <- runOpH h publish
    ops <- flip getp "ops" =<< trackGet (hClient h) "metrics"
    lo <- flip bnum "count" =<< getp ops "widget.load"
    lp <- flip bnum "count" =<< getp ops "widget.load:publish"
    pure (lo == 1 && lp == 1)

  runWith c ["audit"] "feature.audit_records_the_action" $ do
    h <- makeClientH [("audit", VNoval)] Nothing []
    _ <- runOpH h defaultOpArgs
    _ <- runOpH h publish
    recs <- flip getp "records" =<< trackGet (hClient h) "audit"
    rs <- case recs of VList r -> readIORef r; _ -> pure []
    acts <- mapM (\r -> getp r "action") rs
    pure (case acts of [VNoval, Str "publish"] -> True; _ -> False)

  ---------------------------------------------------------------- threads
  runAction c "threads.what_they_count_and_record_at_once_is_all_kept" $ do
    cl <- hClient <$> makeClientH [] Nothing []
    let names = ["bucket" ++ show n | n <- [1 .. 400 :: Int]]
        -- The other threads go on before this one's bucket is there.
        made = do yield; rs <- emptyList; jo [("count", VNum 0), ("records", rs)]
    together 8 $ \_ -> forM_ names $ \name -> do
      bucket <- trackBucket cl name made
      bumpNum bucket "count" 1
      setp bucket "last" (Str name)
      records <- getp bucket "records"
      appendList records (Str name)
    buckets <- mapM (trackGet cl) names
    counted <- sum <$> mapM (`bnum` "count") buckets
    recorded <- sum <$> mapM (`blen` "records") buckets
    ensure ((3200, 3200) == (counted, recorded)) ("of 3200, counted and recorded " ++ show (counted, recorded))

  -- Each thread numbers its records, so a gap in what is left is a record lost.
  runAction c "threads.a_full_list_drops_only_its_oldest_records" $ do
    records <- emptyList
    together 8 $ \t -> forM_ [1 .. 1000] $ \n -> do
      appendList records (vint (1000 * t + n - 1))
      trimList records 2000
    left <- map toInt <$> listItems records
    let gap t = case [n `mod` 1000 | n <- left, t == n `div` 1000] of
          ns@(oldest : _) -> ns /= [oldest .. 999]
          [] -> False
        gaps = filter gap [1 .. 8]
    ensure (2000 == length left && null gaps) ("of 2000 kept " ++ show (length left) ++ ", with gaps in those of threads " ++ show gaps)

  runWith c ["metrics", "audit", "cost", "clienttrack"] "threads.each_of_their_calls_is_counted_and_numbered" $ do
    copts <- jo [("unit", VNum 1), ("budget", VNum 500)]
    h <- makeClientH [("metrics", VNoval), ("audit", VNoval), ("cost", copts), ("clienttrack", VNoval)] Nothing []
    together 8 $ \t -> replicateM_ 25 (runOpH h defaultOpArgs { oaEntity = "widget" ++ show t })
    let track = trackGet (hClient h)
    metrics <- flip getp "total" =<< track "metrics"
    spent <- flip getp "total" =<< track "cost"
    budget <- flip getp "budget" =<< track "cost"
    remaining <- bnum budget "remaining"
    totals <- forM [(metrics, "count"), (spent, "calls"), (spent, "attempts"), (spent, "amount"), (budget, "spent")] (uncurry bnum)
    requests <- flip bnum "requests" =<< track "clienttrack"
    recs <- flip getp "records" =<< track "audit"
    seqs <- mapM (`bnum` "seq") =<< (case recs of VList r -> readIORef r; _ -> pure [])
    pure (all (200 ==) (requests : totals) && 300 == remaining && [1 .. 200] == sort seqs)
  where
    blen' v = case v of VList r -> length <$> readIORef r; _ -> pure (0 :: Int)
    costOf h = trackGet (hClient h) "cost"
    opBucket cost key = do
      ops <- getp cost "ops"; b <- getp ops key
      calls <- bnum b "calls"; amount <- bnum b "amount"
      pure (calls, amount)
    lastSource cost = do l <- getp cost "last"; getStrD l "source" ""
