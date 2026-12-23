-- Whole calls, on a config and over a transport of this suite's own, so every
-- SDK runs every case.

{-# LANGUAGE PatternSynonyms #-}

module TCall (tests) where

import Control.Exception (finally)
import Control.Monad (forM, forM_)
import Data.IORef
import System.Environment (lookupEnv, setEnv, unsetEnv)

import VoxgigStruct (Value (..), pattern Str, clone, emptyMap, listItems)
import SdkTypes
import SdkHelpers
import SdkConfig (makeConfig, makeFeature)
import qualified SdkFeatures as F
import Testutil

-- The one entity of a client's config, with one operation, once `setup` has
-- given the client its transport.
entityOf :: String -> [(String, Value)] -> [(String, Value)] -> (Client -> IO ()) -> IO Entity
entityOf action point options setup = do
  cfg <- clone =<< makeConfig
  args <- emptyMap
  tr <- jo [("req", Str "`reqdata`"), ("res", Str "`body`")]
  pt <- jo [("method", Str "GET"), ("args", args), ("transform", tr)]
  mapM_ (uncurry (setp pt)) point
  setp cfg "entity" =<< nest ["zzmoon", "op", action, "points"] =<< ja [pt]
  off <- authOff
  sdk <- F.makeClientBase cfg makeFeature =<< withRequired =<< atPath
    =<< jo ([("base", Str "http://api.test"), ("auth", off)] ++ options)
  setup sdk
  F.makeEntity sdk "zzmoon" VNoval
  where nest keys inner = foldr (\k made -> jo . (: []) . (,) k =<< made) (pure inner) keys

-- An empty list, under a status.
answer :: Double -> IO (Value, Maybe Value)
answer status = do
  headers <- emptyMap
  items <- ja []
  res <- jo [ ("status", VNum status), ("statusText", Str "OK"), ("body", Str "[]")
            , ("headers", headers), ("json", jsonThunk items) ]
  pure (res, Nothing)

moonPoint :: IO [(String, Value)]
moonPoint = do
  parts <- ja [Str "moon"]
  pure [("orig", Str "/moon"), ("parts", parts)]

tests :: Counters -> IO ()
tests c = followedLinks c >> proxies c

followedLinks :: Counters -> IO ()
followedLinks c = do
  -- The requests of a walk after its first, where the server answers with
  -- these links in turn.
  let walk base links = do
        sent <- newIORef []
        point <- moonPoint
        on <- jo [("active", VBool True)]
        feature <- jo [("paging", on)]
        ent <- entityOf "list" point [("base", Str base), ("feature", feature)] $ \sdk ->
          writeIORef (uFetcher (clUtility sdk)) $ \_ url _ -> do
            n <- length <$> readIORef sent
            modifyIORef' sent (++ [url])
            (res, err) <- answer 200
            headers <- jo [("link", Str ("<" ++ link ++ ">; rel=\"next\"")) | link <- take 1 (drop n links)]
            (res, err) <$ setp res "headers" headers
        match <- emptyMap
        paging <- emptyMap
        ctrl <- jo [("paging", paging)]
        forM_ ("" : links) $ \_ -> eList ent match ctrl
        drop 1 <$> readIORef sent

  runWith c ["paging"] "call.a_followed_link_is_sent_as_the_server_wrote_it" $ do
    urls <- walk "http://api.test" ["/v1//items?page=2", "more/?page=3"]
    pure (urls == ["http://api.test/v1//items?page=2", "http://api.test/v1//more/?page=3"])

  runWith c ["paging"] "call.a_followed_link_that_starts_with_two_slashes_stays_on_the_host" $ do
    urls <- walk "http://api.test" ["/.//other.test/items?page=2"]
    pure (urls == ["http://api.test//other.test/items?page=2"])

  runWith c ["paging"] "call.a_followed_link_names_no_host_where_the_base_has_none" $ do
    urls <- walk "/api" ["/.//other.test/items?page=2"]
    pure (urls == ["/other.test/items?page=2"])

proxies :: Counters -> IO ()
proxies c = do
  let names = ["HTTPS_PROXY", "https_proxy", "HTTP_PROXY", "http_proxy", "NO_PROXY", "no_proxy"]
      put (name, value) = maybe (unsetEnv name) (setEnv name) value
      -- The proxy a request to api.test is marked with, under an environment
      -- and the options `url`, `bypass` and `env`.
      marked env url hosts fromEnv = do
        seen <- newIORef []
        bypass <- ja (map Str hosts)
        proxy <- jo [ ("active", VBool True), ("url", Str url), ("bypass", bypass)
                    , ("env", VBool fromEnv) ]
        feature <- jo [("proxy", proxy)]
        system <- jo [("fetch", VFunc (\_ args _ _ -> do
          sent <- listItems args
          given <- mapM (`getStr` "proxy") (drop 1 (take 2 sent))
          modifyIORef' seen (++ given)
          fst <$> answer 200))]
        point <- moonPoint
        before <- forM names $ \name -> (,) name <$> lookupEnv name
        flip finally (mapM_ put before) $ do
          forM_ names $ \name -> put (name, lookup name env)
          ent <- entityOf "list" point [("feature", feature), ("system", system)] (const (pure ()))
          match <- emptyMap
          ctrl <- emptyMap
          _ <- eList ent match ctrl
          readIORef seen
      routed = [("HTTP_PROXY", "http://env.test:1"), ("no_proxy", "other.test, pi.test")]
      direct hosts = [("http_proxy", "http://env.test:1"), ("NO_PROXY", hosts)]

  runWith c ["proxy"] "call.proxy_from_env_reads_the_proxy_and_the_hosts_that_bypass_it" $ do
    sent <- marked routed "" [] True
    named <- forM ["other.test, api.test", ".test", "*"] $ \hosts -> marked (direct hosts) "" [] True
    pure (sent == [Just "http://env.test:1"] && all (== [Nothing]) named)

  runWith c ["proxy"] "call.proxy_from_env_leaves_an_option_that_is_set" $ do
    url <- marked routed "http://mine.test:2" [] True
    listed <- marked (direct "api.test") "" ["other.test"] True
    pure (url == [Just "http://mine.test:2"] && listed == [Just "http://env.test:1"])

  runWith c ["proxy"] "call.proxy_without_a_url_marks_no_request" $ do
    sent <- marked routed "" [] False
    pure (sent == [Nothing])
