-- ProjectName SDK utility: option.
--
-- Every client option is read through the table make_options builds, by its
-- entry in the generated SdkSchema.optionEntries, at the path the model gives
-- it.

{-# LANGUAGE PatternSynonyms #-}
module SdkOption where

import Control.Monad (filterM, foldM)
import Data.Array (bounds, listArray, (!))
import Data.Char (isSpace, toUpper)
import Data.IORef
import Data.List (intercalate, isPrefixOf, sort, sortBy)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)

import VoxgigStruct
  ( Value (..), pattern Str, getpropRaw, delprop, keysof, emptyMap, listItems, mkList, isNullish )
import SdkTypes
import SdkHelpers
  ( OptionEarlier (..), OptionEntry (..), blankOption, buildCV, getp, isTrueV, setp
  , splitOnChar, vstring )
import SdkSchema (optionTable)

-- Each option in slot order, then what make_options derives, in the slots after.
optionEntries :: [OptionEntry]
optionEntries = sortBy (comparing oeSlot) optionTable

optionSize :: Int
optionSize = length optionEntries

derivedFeatureorder, derivedTestmode, derivedSet, derivedAllowmethod, derivedAllowop :: OptionEntry
derivedFeatureorder = blankOption { oeId = "featureorder", oeSlot = optionSize }
derivedTestmode = blankOption { oeId = "testmode", oeSlot = optionSize + 1 }
derivedSet = blankOption { oeId = "set", oeSlot = optionSize + 2 }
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

-- Sets a value at a path, making the maps absent on the way. A value on the
-- way that is not a map is left for validation to refuse.
placeAt :: Value -> [String] -> Value -> IO ()
placeAt node@(VMap _) keys v = go node keys
  where
    go _ [] = pure ()
    go n [lastKey] = setp n lastKey v
    go n (key : rest) = do
      cur <- getpropRaw n key
      case cur of
        VMap _ -> go cur rest
        VNoval -> fresh n key rest
        VNull -> fresh n key rest
        _ -> pure ()
    fresh n key rest = do m <- emptyMap; setp n key m; go m rest
placeAt _ _ _ = pure ()

-- Removes the value at a path, where there is one.
unplaceAt :: Value -> [String] -> IO ()
unplaceAt node@(VMap _) [lastKey] = () <$ delprop node (Str lastKey)
unplaceAt node@(VMap _) (key : rest) = do next <- getpropRaw node key; unplaceAt next rest
unplaceAt _ _ = pure ()

-- A shallow copy of a map; anything else gives an empty one.
copyMap :: Value -> IO Value
copyMap m = do
  out <- emptyMap
  case m of
    VMap _ -> keysof m >>= mapM_ (\k -> getpropRaw m k >>= setp out k)
    _ -> pure ()
  pure out

-- Removes the value at a path from a map, copying each map below it on the
-- way, and a map left empty.
dropCopied :: Value -> [String] -> IO ()
dropCopied node [key] = () <$ delprop node (Str key)
dropCopied node (key : rest) = do
  next <- getpropRaw node key
  case next of
    VMap _ -> do
      mine <- copyMap next
      dropCopied mine rest
      left <- keysof mine
      if null left then () <$ delprop node (Str key) else setp node key mine
    _ -> pure ()
dropCopied _ [] = pure ()

-- Sets a value at a path in a map, copying each map below it on the way.
placeCopied :: Value -> [String] -> Value -> IO ()
placeCopied node [key] v = setp node key v
placeCopied node (key : rest) v = do
  next <- getpropRaw node key
  mine <- copyMap next
  placeCopied mine rest v
  setp node key mine
placeCopied _ [] _ = pure ()

-- The names an allow option lists, upper-cased.
allowSet :: Value -> IO Value
allowSet list = do
  set <- emptyMap
  names <- case list of VList _ -> listItems list; _ -> pure []
  mapM_ (\name -> setp set name (VBool True))
    (filter (not . null) [map toUpper (trim name) | Str name <- names])
  pure set
  where trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

allows :: Value -> String -> IO Bool
allows set item
  | null item = pure False
  | otherwise = case set of
      VMap _ -> isSetAt set [map toUpper item]
      _ -> pure False

-- An allow option as a refusal quotes it.
allowText :: Value -> IO String
allowText list = case list of
  VList _ -> intercalate "," . map vstring <$> listItems list
  _ -> pure (vstring list)

-- An option as make_options reads it from an options map, else the default
-- it fills there.
readOption :: Value -> OptionEntry -> IO Value
readOption options e
  | oeSlot e == oeSlot derivedAllowmethod = allowSet =<< readOption options (optionEntry "allow.method")
  | oeSlot e == oeSlot derivedAllowop = allowSet =<< readOption options (optionEntry "allow.op")
  | not (oeActive e) = maybe (pure VNoval) buildCV (oeDefault e)
  | otherwise = do
      v <- walkKeys options (oeKeys e)
      case (v, oeDefault e) of
        (VNoval, Just d) -> buildCV d
        _ -> pure v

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

-- One predicate for the constructor's credential check and the mark a call
-- carries: whether the secrets or station feature supplies the credential.
secretsActive :: Context -> IO Bool
secretsActive ctx = or <$> mapM (\name -> isTrueV <$> featureOption ctx name "active") ["secrets", "station"]

-- A feature's options by the keys its source reads, a dotted key as a member.
featureOptions :: Context -> String -> IO Value
featureOptions ctx name = do
  fm <- option ctx (optionEntry "feature")
  out <- copyMap =<< walkKeys fm [name]
  let own = [(e, key) | e <- optionEntries, oeFeature e == Just name, Just key <- [oeKey e]]
      prefix = oeKeys (optionEntry "feature") ++ [name]
      under (p : ps) (k : ks) | p == k = under ps ks
      under [] rest = Just rest
      under _ _ = Nothing
  -- Every path a key replaces goes before any key is placed: a key may be another's path.
  mapM_ (\(e, key) -> case under prefix (oeKeys e) of
      Just rest@(_ : _) | rest /= splitPath key -> dropCopied out rest
      _ -> pure ()) own
  mapM_ (\(e, key) -> do
      v <- option ctx e
      case v of VNoval -> pure (); _ -> placeCopied out (splitPath key) v) own
  pure out

-- Each option read once at its path, or its default where it is off, then the derived values.
makeOptionTable :: Value -> [String] -> Bool -> Value -> Value -> Value -> IO OptionTable
makeOptionTable opts featureorder testmode set allowmethod allowop = do
  vals <- mapM (\e -> if oeActive e then walkKeys opts (oeKeys e)
                      else maybe (pure VNoval) buildCV (oeDefault e)) optionEntries
  order <- mkList (map Str featureorder)
  let all' = vals ++ [order, VBool testmode, set, allowmethod, allowop]
  pure (listArray (0, length all' - 1) all')

-- Why a caller's options are refused before they are validated.
data Refusal = Refusal { rfCode :: String, rfAt :: String, rfText :: String }

-- The refusal for the deepest path a caller set in a former form or path, at
-- all where retired, or as a credential no scheme reads, the first by id of
-- paths as deep. A path an active option took over is refused as moved.
refusedOption :: Value -> IO (Maybe Refusal)
refusedOption opts = foldM entry Nothing optionEntries
  where
    deeper Nothing _ = True
    deeper (Just r) at = depth (rfAt r) < depth at
    setAt at = isSetAt opts (splitPath at)
    hit acc at test refusal
      | deeper acc at = do yes <- test; pure (if yes then Just refusal else acc)
      | otherwise = pure acc
    entry acc e = do
      acc1 <- case oeEarlier e of
        Just ea -> hit acc (eaAt ea)
          (do v <- walkKeys opts (splitPath (eaAt ea)); former v (eaAt ea) (eaFrom ea))
          (Refusal (eaCode ea) (eaAt ea) (eaText ea))
        Nothing -> pure acc
      acc2 <- foldM (\a at -> hit a at (setAt at)
          (Refusal "option_moved" at ("has moved: set " ++ movedTo at ++ " instead")))
        acc1 (if oeActive e then oeWas e else [])
      acc3 <- case oeRetired e of
        Just why -> hit acc2 (oePath e) (setAt (oePath e))
          (Refusal "option_retired" (oePath e) ("is retired: " ++ why))
        Nothing -> pure acc2
      case oeUnused e of
        Just why -> foldM (\a at -> if null (movedTo at)
            then hit a at (setAt at) (Refusal "option_unused" at ("is not used: " ++ why))
            else pure a) acc3 (oePath e : oeWas e)
        Nothing -> pure acc3

depth :: String -> Int
depth = length . splitPath

-- A value of the kind an option's former form took. A map where the options
-- now sit beneath the same path is the former form only with a key of its own.
former :: Value -> String -> String -> IO Bool
former v at from
  | kindOf v /= from = pure False
  | "map" /= from = pure True
  | otherwise = do
      let below = [takeWhile (/= '.') (drop (length at + 1) (oePath e))
                  | e <- optionEntries, oeActive e, (at ++ ".") `isPrefixOf` oePath e]
      given <- keysof v
      pure (null below || any (`notElem` below) given)

-- Where an option set at a former path is set now: each option that names it.
movedTo :: String -> String
movedTo at = intercalate " or " (sort [oePath e | e <- optionEntries, oeActive e, at `elem` oeWas e])

-- A value's kind as the table's former forms name it.
kindOf :: Value -> String
kindOf v = case v of
  VNull -> "null"
  VList _ -> "list"
  VMap _ -> "map"
  Str _ -> "string"
  VNum _ -> "number"
  VBool _ -> "boolean"
  _ -> "other"

-- The client's set of schemes: none where auth is off; `declaredSet` either way.
authSet :: Context -> IO Value
authSet ctx = do
  active <- option ctx (optionEntry "auth.active")
  case active of
    VBool False -> pure VNoval
    _ -> declaredSet ctx

-- The chosen set, else the API's first.
declaredSet :: Context -> IO Value
declaredSet ctx = do
  chosen <- option ctx derivedSet
  case chosen of
    VMap _ -> pure chosen
    _ -> do
      cfg <- readIORef (cConfig ctx)
      firstOf =<< getp cfg "sets"

firstOf :: Value -> IO Value
firstOf list = case list of
  VList _ -> do xs <- listItems list; pure (case xs of (x : _) -> x; [] -> VNoval)
  _ -> pure VNoval

setSchemes :: Value -> IO [Value]
setSchemes set = case set of
  VMap _ -> do
    schemes <- getp set "scheme"
    case schemes of VList _ -> listItems schemes; _ -> pure []
  _ -> pure []

-- Unused here, kept for a project's own code: the set's first scheme.
authScheme :: Context -> IO Value
authScheme ctx = do
  active <- option ctx (optionEntry "auth.active")
  case active of
    VBool False -> pure VNoval
    _ -> declaredScheme ctx

declaredScheme :: Context -> IO Value
declaredScheme ctx = do
  schemes <- setSchemes =<< declaredSet ctx
  case schemes of
    [] -> pure VNoval
    (first : _) -> do
      cfg <- readIORef (cConfig ctx)
      declared <- getp cfg "schemes"
      listed <- case declared of VList _ -> listItems declared; _ -> pure []
      name <- getp first "name"
      named <- filterM (\s -> (\n -> vstring n == vstring name) <$> getp s "name") listed
      pure (case named of (s : _) -> s; [] -> first)

-- The slot carrying a kind's credential: Basic's `user`, a signing key's `id`,
-- the token a kind that refreshes its token holds.
credentialSlot :: String -> Maybe String
credentialSlot kind = lookup kind
  [("apikey", "key"), ("bearer", "token"), ("basic", "user"), ("hmac", "id"), ("client", "token"), ("refresh", "token")]

-- The id of the option a slot of a scheme reads; the credential's slot by default.
slotId :: Value -> Maybe String -> IO (Maybe String)
slotId scheme slot = case scheme of
  VMap _ -> do
    kind <- getp scheme "kind"
    slots <- getp scheme "slot"
    let named = case (slot, kind) of
          (Just s, _) -> Just s
          (Nothing, Str k) -> credentialSlot k
          _ -> Nothing
    case (named, slots) of
      (Just n, VMap _) -> do v <- getp slots n; pure (case v of Str s -> Just s; _ -> Nothing)
      _ -> pure Nothing
  _ -> pure Nothing

slotOption :: Context -> Value -> Maybe String -> IO Value
slotOption ctx scheme slot = slotId scheme slot >>= maybe (pure VNoval) (option ctx . optionEntry)

-- A string option's value by id; "" where it is not a string.
optionString :: Context -> String -> IO String
optionString ctx oid = do
  v <- option ctx (optionEntry oid)
  pure (case v of Str s -> s; _ -> "")
