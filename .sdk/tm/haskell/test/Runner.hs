-- ProjectName SDK test runner. Drives the SDK template test suites (pipeline,
-- call, feature, netsim, custom-utility, primary-utility), the generated
-- per-entity tests, and the vendored struct corpus (the `struct` subtree of the
-- shared ../.sdk/test/test.json). Exits non-zero on any failure.

module Main where

import Control.Monad (forM_)
import Data.IORef
import System.Exit (exitFailure)
import System.Mem (getAllocationCounter)

import Testutil
import StructCorpus (runStructCorpus)
import qualified TPipeline
import qualified TCall
import qualified TFeature
import qualified TNetsim
import qualified TCustomUtility
import qualified TPrimaryUtility
import qualified TPrimaryCorpus
import qualified TClean
import qualified TConstruction
import qualified TJson
import qualified TConfig
-- #SecretsTestImport
import qualified SdkGenTests

main :: IO ()
main = do
  c <- newCounters
  config <- TConfig.snapshot

  alltests <- readJson "../.sdk/test/test.json"

  start <- getAllocationCounter
  TPipeline.tests c
  TCall.tests c
  TFeature.tests c
  TNetsim.tests c
  TCustomUtility.tests c
  TPrimaryUtility.tests c alltests
  TPrimaryCorpus.tests c alltests
  TClean.tests c
  TConstruction.tests c
  TJson.tests c
-- #SecretsTests
  SdkGenTests.genTests c
  TConfig.tests c config

  end <- getAllocationCounter

  fs <- readIORef (failures c)
  forM_ fs putStrLn
  p <- readIORef (npass c)
  f <- readIORef (nfail c)

  (sp, sf) <- runStructCorpus alltests

  putStrLn ("\nSDK    PASS " ++ show p ++ "  FAIL " ++ show f)
  putStrLn ("SDK    ALLOC " ++ show ((start - end) `div` fromIntegral (1000000 * max 1 (p + f))) ++ " MB a test")
  putStrLn ("STRUCT PASS " ++ show sp ++ "  FAIL " ++ show sf)
  putStrLn ("TOTAL  PASS " ++ show (p + sp) ++ "  FAIL " ++ show (f + sf))

  if f + sf > 0 then exitFailure else pure ()
