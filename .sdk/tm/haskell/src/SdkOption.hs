-- ProjectName SDK utility: option.
--
-- Every client option is read through the table make_options builds, by its
-- entry in the generated SdkSchema.optionEntries, at the path the model gives
-- it.

{-# LANGUAGE PatternSynonyms #-}
module SdkOption where

import Data.Array (bounds, listArray, (!))
import Data.Char (isSpace, toUpper)
import Data.IORef
import Data.List (sortBy)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)

import VoxgigStruct
  ( Value (..), pattern Str, getpropRaw, delprop, keysof, emptyMap, mkList, isNullish )
import SdkTypes
import SdkHelpers (OptionEntry (..), blankOption, buildCV, getp, isTrueV, setp, splitOnChar)
import SdkSchema (optionTable)

-- Each option in slot order, then what make_options derives, in the slots after.
optionEntries :: [OptionEntry]
optionEntries = sortBy (comparing oeSlot) optionTable

optionSize :: Int
optionSize = length optionEntries

derivedFeatureorder, derivedTestmode, derivedScheme, derivedAllowmethod, derivedAllowop :: OptionEntry
derivedFeatureorder = blankOption { oeId = "featureorder", oeSlot = optionSize }
derivedTestmode = blankOption { oeId = "testmode", oeSlot = optionSize + 1 }
derivedScheme = blankOption { oeId = "scheme", oeSlot = optionSize + 2 }
derivedAllowmethod = blankOption { oeId = "allowmethod", oeSlot = optionSize + 3 }
derivedAllowop = blankOption { oeId = "allowop", oeSlot = optionSize + 4 }

byId :: Map.Map String OptionEntry
byId = Map.fromList [(oeId e, e) | e <- optionEntries]

-- Each feature's options by the key its source reads.
byFeature :: Map.Map (String, String) OptionEntry
byFeature = Map.fromList [((f, k), e) | e <- optionEntries, Just f <- [oeFeature e], Just k <- [oeKey e]]

-- The active options by the path a caller sets them at.
byPath :: Map.Map String OptionEntry
byPath = Map.fromList [(oePath e, e) | e <- optionEntries, oeActive e]

splitPath :: String -> [String]
splitPath = splitOnChar '.'

-- An option's entry by id. One this SDK has no record of reads as unset.
optionEntry :: String -> OptionEntry
optionEntry oid = Map.findWithDefault
  (blankOption { oeId = oid, oePath = oid, oeKeys = splitPath oid }) oid byId

-- Where a caller sets an option, by its id.
optionPath :: String -> String
optionPath = oePath . optionEntry

featureEntry :: String -> String -> Maybe OptionEntry
featureEntry name key = Map.lookup (name, key) byFeature

-- The value at a path through nested maps; a stored null stays null.
walkKeys :: Value -> [String] -> IO Value
walkKeys node [] = pure node
walkKeys node@(VMap _) (key : rest) = do v <- getpropRaw node key; walkKeys v rest
walkKeys _ _ = pure VNoval

isSetAt :: Value -> [String] -> IO Bool
isSetAt node keys = do
  v <- walkKeys node keys
  pure (case v of VNoval -> False; _ -> True)

-- Sets a value at a path, making the maps on the way.
placeAt :: Value -> [String] -> Value -> IO ()
placeAt node@(VMap _) keys v = go node keys
  where
    go _ [] = pure ()
    go n [lastKey] = setp n lastKey v
    go n (key : rest) = do
      cur <- getpropRaw n key
      next <- case cur of
        VMap _ -> pure cur
        _ -> do m <- emptyMap; setp n key m; pure m
      go next rest
placeAt _ _ _ = pure ()

-- Removes the value at a path, where there is one.
unplaceAt :: Value -> [String] -> IO ()
unplaceAt node@(VMap _) [lastKey] = () <$ delprop node (Str lastKey)
unplaceAt node@(VMap _) (key : rest) = do next <- getpropRaw node key; unplaceAt next rest
unplaceAt _ _ = pure ()

-- The names a comma-separated allow option lists, upper-cased.
allowSet :: Value -> IO Value
allowSet list = do
  set <- emptyMap
  case list of
    Str names -> mapM_ (\name -> setp set name (VBool True))
      (filter (not . null) (map (map toUpper . trim) (splitOnChar ',' names)))
    _ -> pure ()
  pure set
  where trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

allows :: Value -> String -> IO Bool
allows set item
  | null item = pure False
  | otherwise = case set of
      VMap _ -> isSetAt set [map toUpper item]
      _ -> pure False

-- An option as make_options reads it from an options map.
readOption :: Value -> OptionEntry -> IO Value
readOption options e
  | oeSlot e == oeSlot derivedAllowmethod = allowSet =<< walkKeys options (oeKeys (optionEntry "allow.method"))
  | oeSlot e == oeSlot derivedAllowop = allowSet =<< walkKeys options (oeKeys (optionEntry "allow.op"))
  | not (oeActive e) = maybe (pure VNoval) buildCV (oeDefault e)
  | otherwise = walkKeys options (oeKeys e)

-- An option's value at its path in a map, by its id.
readAt :: Value -> String -> IO Value
readAt options oid = walkKeys options (oeKeys (optionEntry oid))

slotOf :: OptionTable -> Int -> Value
slotOf table at =
  let (lo, hi) = bounds table in if lo <= at && at <= hi then table ! at else VNoval

-- A context built by hand has no table: its options map is read as
-- make_options would read it, else its client's table, else its client's options.
untabled :: Context -> OptionEntry -> IO Value
untabled ctx e = do
  options <- readIORef (cOptions ctx)
  mcl <- readIORef (cClient ctx)
  clientTable <- case mcl of
    Just cl -> readIORef (clRootctx cl) >>= maybe (pure Nothing) (readIORef . cOptable)
    Nothing -> pure Nothing
  case (isNullish options, clientTable, mcl) of
    (True, Just table, _) -> pure (slotOf table (oeSlot e))
    (True, Nothing, Just cl) -> do held <- readIORef (clHeld cl); readOption held e
    _ -> readOption options e

-- An option's value, from the table the client's context carries.
option :: Context -> OptionEntry -> IO Value
option ctx e
  | oeSlot e < 0 = pure VNoval
  | otherwise = do
      mt <- readIORef (cOptable ctx)
      case mt of
        Just table -> pure (slotOf table (oeSlot e))
        Nothing -> untabled ctx e

configOption :: Context -> OptionEntry -> IO Value
configOption ctx e = do
  cfg <- readIORef (cConfig ctx)
  opts <- getp cfg "options"
  walkKeys opts (oeKeys e)

-- The option a caller sets at a path, as the config's `needs` names it.
optionAt :: Context -> String -> IO Value
optionAt ctx at = maybe (pure VNoval) (option ctx) (Map.lookup at byPath)

-- A feature's option by the key its source reads.
featureOption :: Context -> String -> String -> IO Value
featureOption ctx name key = case featureEntry name key of
  Just e -> option ctx e
  Nothing -> do fm <- option ctx (optionEntry "feature"); walkKeys fm [name, key]

-- A feature's option by the key its source reads, from an options map.
featureOptionIn :: Value -> String -> String -> IO Value
featureOptionIn options name key = case featureEntry name key of
  Just e -> readOption options e
  Nothing -> walkKeys options (oeKeys (optionEntry "feature") ++ [name, key])

featurePath :: String -> String -> String
featurePath name key = maybe (optionPath "feature" ++ "." ++ name ++ "." ++ key) oePath
  (featureEntry name key)

-- One predicate for the constructor's credential check and the mark a call carries.
secretsActive :: Context -> IO Bool
secretsActive ctx = isTrueV <$> featureOption ctx "secrets" "active"

-- A feature's options in the shape its own model declares, wherever a project sets them.
featureOptions :: Context -> String -> IO Value
featureOptions ctx name = do
  out <- emptyMap
  fm <- option ctx (optionEntry "feature")
  given <- walkKeys fm [name]
  case given of
    VMap _ -> keysof given >>= mapM_ (\k -> getpropRaw given k >>= setp out k)
    _ -> pure ()
  let own = [e | e <- optionEntries, oeFeature e == Just name]
      prefix = oeKeys (optionEntry "feature") ++ [name]
      under (p : ps) (k : ks) | p == k = under ps ks
      under [] rest = Just rest
      under _ _ = Nothing
  -- Every moved key goes before any is restored, since options may swap paths.
  mapM_ (\e -> case (under prefix (oeKeys e), oeKey e) of
      (Just rest@(first : _), Just key) | rest /= [key] -> () <$ delprop out (Str first)
      _ -> pure ()) own
  mapM_ (\e -> case oeKey e of
      Just key -> do
        v <- option ctx e
        case v of VNoval -> pure (); _ -> setp out key v
      Nothing -> pure ()) own
  pure out

-- Each option read once at its path, or its default where it is off, then the derived values.
makeOptionTable :: Value -> [String] -> Bool -> Value -> Value -> Value -> IO OptionTable
makeOptionTable opts featureorder testmode scheme allowmethod allowop = do
  vals <- mapM (\e -> if oeActive e then walkKeys opts (oeKeys e)
                      else maybe (pure VNoval) buildCV (oeDefault e)) optionEntries
  order <- mkList (map Str featureorder)
  let all' = vals ++ [order, VBool testmode, scheme, allowmethod, allowop]
  pure (listArray (0, length all' - 1) all')

-- Where a caller set a moved or retired option: the first, by id.
refusedOption :: Value -> IO (Maybe (OptionEntry, String, Bool))
refusedOption opts = go optionEntries
  where
    go [] = pure Nothing
    go (e : rest) = do
      was <- firstSet (oeWas e)
      case was of
        Just at -> pure (Just (e, at, True))
        Nothing -> do
          retiredSet <- case oeRetired e of
            Just _ -> isSetAt opts (oeKeys e)
            Nothing -> pure False
          if retiredSet then pure (Just (e, oePath e, False)) else go rest
    firstSet [] = pure Nothing
    firstSet (at : more) = do
      set <- isSetAt opts (splitPath at)
      if set then pure (Just at) else firstSet more

-- A string option's value by id; "" where it is not a string.
optionString :: Context -> String -> IO String
optionString ctx oid = do
  v <- option ctx (optionEntry oid)
  pure (case v of Str s -> s; _ -> "")
