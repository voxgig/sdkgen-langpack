-- One config per process: every client reads the node makeConfig built
-- first, and nothing the suite does writes into it.

module TConfig (snapshot, tests) where

import VoxgigStruct (Value (..))
import SdkHelpers (jo, jsonifyCompact)
import SdkConfig (makeConfig)
import qualified SdkClient as C
import Testutil

-- The shared config as text, taken before the first test runs.
snapshot :: IO String
snapshot = jsonifyCompact =<< makeConfig

tests :: Counters -> String -> IO ()
tests c before = do
  runTest c "config.one_per_process" $ do
    first <- C.testSdk0
    second <- C.testSdk0
    live <- C.newSdk =<< withRequired =<< unsignedAt =<< atPath =<< jo =<< withCredential "k1" []
    held <- makeConfig
    pure (all (sameNode held) [C.clConfig first, C.clConfig second, C.clConfig live])

  runTest c "config.unchanged_by_the_run" $ do
    after <- snapshot
    pure (after == before)

-- The same map, not an equal one.
sameNode :: Value -> Value -> Bool
sameNode (VMap a) (VMap b) = a == b
sameNode _ _ = False
