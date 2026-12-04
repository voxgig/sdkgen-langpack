-- VENDORED: @voxgig/plugin sdk-20261130-1801-0 (haskell/src/Export.hs)
-- Source: https://github.com/voxgig/plugin @ 8605cdc5e68a691130ae9b585baf8c0091a66351  [tag: sdk-20261130-1801-0]
-- License: MIT (c) voxgig - see repository LICENSE. Do not edit: resync from upstream.
-- | Exports (§11).
--
-- THE UNQUALIFIED ALIAS IS THE INTERESTING PART. @retry\/client@
-- resolves to the UNTAGGED instance if one exists; if not, and exactly
-- one tagged instance exports that key, it resolves to that one; if two
-- do, it is @plugin_export_ambiguous@ — deliberately diverging from
-- seneca's silent last-wins, because with multi-instance as a headline
-- feature an ambiguous alias is a defect waiting for production.

module Export (resolveExport) where

import Data.List (sort)
import Ref
import Types
import Value

-- | Answers 'Nothing' for "no such export", which is not an error —
-- @export\/missing@ pins that, and is why the answer is a 'Maybe'
-- rather than a null Value.
resolveExport :: Value -> Value -> IO (Maybe Value)
resolveExport spec exported =
  case rsplit s of
    Nothing ->
      raise "plugin_export_ambiguous" ("export spec needs a key: " ++ s)
        (details1 "spec" (VStr s))
    Just (headS, key) -> pick headS key
  where
    s = if isStr spec then asStr spec else ""

    -- THE LAST `/`, not the first: a NAME may hold slashes (§4), a key
    -- may not. `break` stops at the first, so the split is taken on the
    -- REVERSED string and both halves are put back the right way round.
    rsplit str = case break (== '/') (reverse str) of
      (_, []) -> Nothing
      (rkey, _ : rhead) -> Just (reverse rhead, reverse rkey)

    pick headS key = canonRefS headS >>= go headS key

    -- A fully qualified ref: exactly one answer or none.
    --
    -- VALIDATING, not tolerant. The canonical calls @canonRef head@,
    -- which RAISES — so @retry$bad!\/client@ is @plugin_bad_tag@ and
    -- @2fa\/client@ is @plugin_bad_name@. Reading it with 'tryRef'
    -- turned a configuration typo into an ordinary missing export,
    -- which is the error the caller most needs to see, silently
    -- swallowed.
    go headS key want
      | (e : _) <- [x | x <- vitems exported, asStr (vget x "ref") == want, asStr (vget x "key") == key] =
          return (Just (vget e "value"))
      -- An alias: the NAME, not a ref. Look at every instance of it.
      | null byname = return Nothing
      -- The untagged instance wins outright when there is one.
      | (e : _) <- [x | x <- byname, '$' `notElem` asStr (vget x "ref")] =
          return (Just (vget e "value"))
      | [e] <- byname = return (Just (vget e "value"))
      | otherwise =
          raise "plugin_export_ambiguous"
            ("alias " ++ s ++ " matches " ++ show (length byname) ++ " instances: " ++ commas refs)
            (vset (vset (VMap []) "spec" (VStr s)) "refs" (VList (map VStr refs)))
      where
        byname =
          [ x | x <- vitems exported
          , refName (asStr (vget x "ref")) == headS
          , asStr (vget x "key") == key ]
        refs = sort [asStr (vget x "ref") | x <- byname]

commas :: [String] -> String
commas [] = ""
commas [x] = x
commas (x : xs) = x ++ ", " ++ commas xs
