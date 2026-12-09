-- A client built with no credential, outside test mode, as this SDK's config
-- describes it: created, with its one request carrying none, unless the
-- project requires the credential, when construction is refused.

module TConstruction (tests) where

import Control.Exception (try)
import Control.Monad (forM, forM_, unless, when)
import Data.Char (toLower)
import Data.IORef
import Data.List (intercalate, isInfixOf)

import VoxgigStruct (Value (..), emptyMap, keysof, listItems, vint)
import SdkTypes
import SdkHelpers
import qualified SdkClient as C
import qualified SdkFeatures as F
import SdkConfig (makeConfig)
import Testutil

-- A base of its own, so no server variable is needed.
keylessBase :: String
keylessBase = "https://keyless.example.test"

names :: Value -> IO [String]
names v = do xs <- listItems v; pure [s | VStr s <- xs]

ensure :: Bool -> String -> IO ()
ensure ok msg = unless ok (ioError (userError msg))

answer :: Int -> String -> IO Value
answer status text = do
  hm <- jo [("content-type", VStr "application/json")]
  jo [ ("status", vint status), ("statusText", VStr text), ("headers", hm)
     , ("body", VStr "{}"), ("json", VFunc (\_ _ _ _ -> emptyMap)) ]

tests :: Counters -> IO ()
tests c = do
  cfg <- makeConfig
  credential <- names =<< getp cfg "credential"
  keyed <- or <$> forM ["apikey", "secret"] (\n -> do
    v <- getpathS cfg ("options." ++ n)
    pure (case v of VStr s -> not (null s); _ -> False))
  if keyed
    then putStrLn "keyless: skipped, this SDK's config sets a credential"
    else do
      runAction c "construction.keyless" (keyless cfg credential)

keyless :: Value -> [String] -> IO ()
keyless cfg credential = do
  sent <- newIORef ([] :: [(String, [(String, String)])])
  let fetch = VFunc (\_ args _ _ -> do
        xs <- listItems args
        let (url, fd) = case xs of (VStr u : d : _) -> (u, d); _ -> ("", VNoval)
        hv <- case fd of VMap _ -> getp fd "headers"; _ -> pure VNoval
        hs <- case hv of
          VMap _ -> do
            ks <- keysof hv
            concat <$> forM ks (\k -> do
              v <- getp hv k
              pure (case v of VStr s -> [(map toLower k, s)]; _ -> []))
          _ -> pure []
        modifyIORef sent (++ [(url, hs)])
        answer 200 "OK")
  sys <- jo [("fetch", fetch)]
  opts <- jo [("base", VStr keylessBase), ("system", sys)]

  if not (null credential)
    then do
      r <- try (C.newSdk opts) :: IO (Either SdkException Client)
      case r of
        Right _ -> ioError (userError "a client with no credential was created")
        Left (SdkException e) -> do
          code <- errCode e
          msg <- errMsg e
          ensure ("auth_required" == code) (code ++ ": " ++ msg)
          forM_ credential (\n -> ensure (n `isInfixOf` msg) (n ++ ": " ++ msg))
          ensure ("(\"auth\", VNull)" `isInfixOf` msg) msg
      count <- length <$> readIORef sent
      ensure (0 == count) "a request was sent"
      putStrLn ("keyless: refused without " ++ intercalate ", " credential)
    else do
      cl <- C.newSdk opts
      fa <- jo [("path", VStr "/keyless"), ("method", VStr "GET")]
      res <- F.direct cl fa
      okv <- getp res "ok"
      errv <- getp res "err"
      emsg <- case errv of VMap _ -> errMsg errv; _ -> pure (vstring errv)
      ensure (isTrueV okv) ("the request failed: " ++ emsg)
      reqs <- readIORef sent
      ensure (1 == length reqs) ("requests: " ++ show (length reqs))
      let (url, hs) = head reqs
          seen = show reqs
      nameV <- getpathS cfg "options.auth.name"
      inV <- getpathS cfg "options.auth.in"
      let given = case nameV of VStr s -> s; _ -> ""
          place = case inV of VStr s -> map toLower s; _ -> "header"
          scheme v = takeWhile (/= ' ') (map toLower v)
      forM_ (["authorization", "cookie"] ++ [map toLower given | "header" == place, not (null given)])
        (\h -> ensure (Nothing == lookup h hs) (h ++ " was sent: " ++ seen))
      ensure (not (any (\(_, v) -> scheme v `elem` ["basic", "bearer"]) hs))
        ("a credential header was sent: " ++ seen)
      when ("query" == place && not (null given)) $
        ensure (not (any (`isInfixOf` url) ["?" ++ given ++ "=", "&" ++ given ++ "="]))
          ("the credential parameter was sent: " ++ seen)
      putStrLn "keyless: sent 1 request, no credential"
