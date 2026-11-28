-- SPDX-License-Identifier: Apache-2.0
-- | Verification suite for deterministic parallel multi-module,
-- @.hs-boot@, and package-chain @-jN@ builds.
--
-- Coverage: the dissolved-unit pipeline never observes @.hs-boot@
-- files (a boot\/implementation drift seals identical digests there);
-- 'DeclSccMultimodJn.compileMultimodJn' enforces every boot, plans
-- SOURCE-cut module waves, and seals per-module digests on a
-- deterministic parallel pool; 'compilePackageChain' builds
-- self-contained packages concurrently with canonical chain-order
-- merges. @-j1@ versus @-jN@ seal bit-for-bit identical module
-- manifests, boot seals, package digests, and combined digests on the
-- mutual-recursion cycle, the wide module fan-out, and the
-- three-package dependency chain; perturbations and tamper fail
-- closed loudly.
--
-- See Note [Deterministic Multimodule -jN Builds] in
-- 'DeclSccMultimodJn'.
module Main (main) where

import Control.Concurrent
  ( forkIO
  , newEmptyMVar
  , putMVar
  , takeMVar
  , threadDelay
  )
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, sort)
import qualified Data.Map.Strict as Map
import qualified Data.ByteString.Char8 as BSC
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import DeclSccToMstg (DeclUnit (..), SccWork (..), compileDeclUnit)
import DeclSccMultimodJn
import qualified MstgCasHasher as Cas

-- ------------------------------------------------------------ harness

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq ref name want got = do
  check ref name (want == got)
  if want == got
    then return ()
    else hPutStrLn stderr ("  want: " ++ show want ++ "\n  got:  " ++ show got)

mustCompileMm ::
  Counter -> String -> Int -> [(String, String)] -> [(String, String)]
  -> IO (Maybe MultimodReceipt)
mustCompileMm ref name jobs hs boots = do
  r <- compileMultimodJn jobs hs boots
  case r of
    Left err -> do
      check ref name False
      hPutStrLn stderr ("  " ++ err)
      return Nothing
    Right receipt -> do
      check ref name True
      return (Just receipt)

mustFailMm ::
  Counter -> String -> IO (Either String MultimodReceipt) -> (String -> Bool) -> IO ()
mustFailMm ref name action p = do
  r <- action
  case r of
    Left err ->
      if p err
        then check ref name True
        else do
          check ref name False
          hPutStrLn stderr ("  wrong error: " ++ err)
    Right _ -> check ref name False

mustFailChain ::
  Counter -> String -> IO (Either String ChainReceipt) -> (String -> Bool) -> IO ()
mustFailChain ref name action p = do
  r <- action
  case r of
    Left err ->
      if p err
        then check ref name True
        else do
          check ref name False
          hPutStrLn stderr ("  wrong error: " ++ err)
    Right _ -> check ref name False

hashHex :: String -> String
hashHex s = Cas.hashToHex (Cas.hashRaw (BSC.pack s))

-- | Dissolved-unit digest over per-SCC content hashes. The dissolved
-- pipeline seals exactly this and never reads boot files, which is
-- the boot-blindness gap the multimodule layer closes.
dissolvedDigest :: DeclUnit -> String
dissolvedDigest du = hashHex (unlines triples)
  where
    triples =
      [swKey w ++ " " ++ swHsem w ++ " " ++ swHmstg w | w <- duSccWork du]

-- ------------------------------------------------------------ fixtures

fixtureA :: String
fixtureA = unlines
  [ "module A (a) where"
  , "import {-# SOURCE #-} B (b)"
  , "a :: Int -> Bool"
  , "a n = b (n - 1)"
  ]

fixtureB :: String
fixtureB = unlines
  [ "module B (b) where"
  , "import A (a)"
  , "b :: Int -> Bool"
  , "b n = a (n - 1)"
  ]

fixtureBootB :: String
fixtureBootB = unlines
  [ "module B where"
  , "b :: Int -> Bool"
  ]

fixtureBootBDrift :: String
fixtureBootBDrift = unlines
  [ "module B where"
  , "b :: Int"
  ]

fixtureBootGhost :: String
fixtureBootGhost = unlines
  [ "module Ghost where"
  , "g :: Int"
  ]

cycleHs :: [(String, String)]
cycleHs = [("A.hs", fixtureA), ("B.hs", fixtureB)]

cycleBoots :: [(String, String)]
cycleBoots = [("B", fixtureBootB)]

wideMod :: Int -> (String, String)
wideMod i =
  ( "M" ++ show i ++ ".hs"
  , unlines
      [ "module M" ++ show i ++ " (f" ++ show i ++ ") where"
      , "f" ++ show i ++ " :: Int"
      , "f" ++ show i ++ " = " ++ show (100 + i)
      ]
  )

wideHs :: [(String, String)]
wideHs = map wideMod [1 .. 6 :: Int]

pkgBase :: [(String, String)]
pkgBase =
  [ ( "P0.hs"
    , unlines
        [ "module P0 (p0a, p0b) where"
        , "p0a :: Int"
        , "p0a = 1"
        , "p0b :: Int"
        , "p0b = p0a + 2"
        ]
    )
  ]

pkgMid :: [(String, String)]
pkgMid =
  [ ( "P1.hs"
    , unlines
        [ "module P1 (p1a, p1b, p1c) where"
        , "p1a :: Int"
        , "p1a = 10"
        , "p1b :: Int"
        , "p1b = p1a + 1"
        , "p1c :: Int"
        , "p1c = p1b + 1"
        ]
    )
  ]

pkgTop :: [(String, String)]
pkgTop =
  [ ( "P2.hs"
    , unlines
        [ "module P2 (p2) where"
        , "p2 :: Int -> Bool"
        , "p2 n = n == 42"
        ]
    )
  ]

chainPkgs :: [(String, [(String, String)])]
chainPkgs = [("base", pkgBase), ("mid", pkgMid), ("top", pkgTop)]

-- ------------------------------------------------------------ regression

-- | The committed failing-first oracle: merging per-module manifest
-- frames in worker-completion (arrival) order is schedule-sensitive,
-- while the canonical module-order merge is fixed. The pre-fix
-- dissolved pipeline has no module granularity at all, so this hazard
-- is unguarded there; the multimodule seal keeps the canonical merge
-- on the real parallel path.
testRegressionOrderOracle :: Counter -> IO ()
testRegressionOrderOracle ref = do
  m1 <- mustCompileMm ref "regression: cycle compiles on -j8" 8 cycleHs cycleBoots
  case m1 of
    Nothing -> return ()
    Just receipt -> do
      let frames =
            [modName ++ "=" ++ digest ++ "\n" | (modName, digest) <- mmManifest receipt]
          canon = hashHex (concat frames)
          reversed = hashHex (concat (reverse frames))
      check ref "regression: reversed module merge drifts the digest"
        (reversed /= canon)
      checkEq ref "regression: module manifest is canonically ordered"
        (sort (map fst (mmManifest receipt))) (map fst (mmManifest receipt))
      check ref "regression: canonical digest ignores schedule permutation"
        (hashHex (concat (sort frames)) == canon)

-- | The boot-blindness gap: the dissolved-only pipeline compiles the
-- cycle with zero boot consultation, so boot content feeds no
-- dissolved digest. The multimodule entry seals boot content into
-- every owning module digest and fails closed on drift.
testRegressionBootBlindness :: Counter -> IO ()
testRegressionBootBlindness ref = do
  rDissolved <- compileDeclUnit 8 cycleHs
  case rDissolved of
    Left _ -> check ref "regression: dissolved cycle compiles with no boots" False
    Right dissolved -> do
      check ref "regression: dissolved cycle compiles with no boots" True
      rSwapped <- compileDeclUnit 8 (reverse cycleHs)
      case rSwapped of
        Right swapped ->
          checkEq ref "regression: dissolved digest keeps file-split invariance"
            (dissolvedDigest dissolved) (dissolvedDigest swapped)
        Left _ ->
          check ref "regression: dissolved digest keeps file-split invariance" False
      mBare <- mustCompileMm ref "regression: multimod compiles with no boots"
        8 cycleHs []
      mSealed <- mustCompileMm ref "regression: multimod compiles with clean boot"
        8 cycleHs cycleBoots
      case (mBare, mSealed) of
        (Just bare, Just sealed) -> do
          let bareB = lookup "B" (mmManifest bare)
              sealedB = lookup "B" (mmManifest sealed)
          check ref "regression: sealed boot content moves the owning module"
            (bareB /= sealedB)
          checkEq ref "regression: unowned module digest keeps its seal"
            (lookup "A" (mmManifest bare)) (lookup "A" (mmManifest sealed))
        _ -> return ()
      mustFailMm ref "regression: multimod refuses the drifted boot"
        (compileMultimodJn 8 cycleHs [("B", fixtureBootBDrift)])
        ("mismatch" `isInfixOf`)

-- | @-jN@ engages real parallel lanes on the module sealer and the
-- package builder, and @-j1@ parallel equals the sequential seal.
testRegressionLanes :: Counter -> IO ()
testRegressionLanes ref = do
  m1 <- mustCompileMm ref "regression: wide multimod compiles on -j1" 1 wideHs []
  m8 <- mustCompileMm ref "regression: wide multimod compiles on -j8" 8 wideHs []
  case (m1, m8) of
    (Just u1, Just u8) -> do
      checkEq ref "regression: -j1 vs -j8 seal identical module manifests"
        (mmManifest u1) (mmManifest u8)
      check ref "regression: -j8 engages parallel module lanes"
        (mmWorkersUsed u8 > 1)
      checkEq ref "regression: -j1 uses exactly one module lane"
        1 (mmWorkersUsed u1)
      c1 <- compilePackageChain 1 chainPkgs
      c8 <- compilePackageChain 8 chainPkgs
      case (c1, c8) of
        (Right p1, Right p8) -> do
          check ref "regression: package chain builds on -j1/-j8" True
          checkEq ref "regression: -j1 vs -j8 seal identical chain digests"
            (crChainDigest p1) (crChainDigest p8)
          check ref "regression: -j8 engages parallel package lanes"
            (crChainWorkers p8 > 1)
        _ -> check ref "regression: package chain builds on -j1/-j8" False
    _ -> return ()

-- ------------------------------------------------------------ positive

testPositiveCycle :: Counter -> IO ()
testPositiveCycle ref = do
  m1 <- mustCompileMm ref "positive: cycle compiles on -j1" 1 cycleHs cycleBoots
  m2 <- mustCompileMm ref "positive: cycle compiles on -j2" 2 cycleHs cycleBoots
  m4 <- mustCompileMm ref "positive: cycle compiles on -j4" 4 cycleHs cycleBoots
  m8 <- mustCompileMm ref "positive: cycle compiles on -j8" 8 cycleHs cycleBoots
  case (m1, m2, m4, m8) of
    (Just u1, Just u2, Just u4, Just u8) -> do
      check ref "positive: cycle compiles on -j1/-j2/-j4/-j8" True
      checkEq ref "positive: SOURCE cut schedules A before B"
        [["A"], ["B"]] (mmWaves u8)
      checkEq ref "positive: -j1 vs -j2 module manifest" (mmManifest u1) (mmManifest u2)
      checkEq ref "positive: -j1 vs -j4 module manifest" (mmManifest u1) (mmManifest u4)
      checkEq ref "positive: -j1 vs -j8 module manifest" (mmManifest u1) (mmManifest u8)
      checkEq ref "positive: -j1 vs -j8 manifest digest"
        (mmManifestDigest u1) (mmManifestDigest u8)
      checkEq ref "positive: -j1 vs -j8 combined digest"
        (mmCombined u1) (mmCombined u8)
      checkEq ref "positive: boot seal covers exactly B" 1 (length (mmBootSeals u8))
      checkEq ref "positive: cycle spans one dissolved value SCC" 1 (mmValueSccCount u8)
      checkEq ref "positive: module manifest covers A and B"
        ["A", "B"] (map fst (mmManifest u8))
      check ref "positive: module digests are 64 hex digits"
        (all (== 64) (map (length . snd) (mmManifest u8)))
      mAgain <- mustCompileMm ref "positive: cycle recompiles on -j8" 8 cycleHs cycleBoots
      case mAgain of
        Just uAgain ->
          checkEq ref "positive: repeated -j8 seals identical combined"
            (mmCombined u8) (mmCombined uAgain)
        Nothing -> return ()
    _ -> check ref "positive: cycle compiles on -j1/-j2/-j4/-j8" False

testPositiveWide :: Counter -> IO ()
testPositiveWide ref = do
  m1 <- mustCompileMm ref "positive: wide multimod compiles on -j1" 1 wideHs []
  m8 <- mustCompileMm ref "positive: wide multimod compiles on -j8" 8 wideHs []
  case (m1, m8) of
    (Just u1, Just u8) -> do
      checkEq ref "positive: wide fans into one module wave"
        [["M1", "M2", "M3", "M4", "M5", "M6"]] (mmWaves u8)
      checkEq ref "positive: wide -j1 vs -j8 manifest digest"
        (mmManifestDigest u1) (mmManifestDigest u8)
      checkEq ref "positive: wide -j1 vs -j8 combined digest"
        (mmCombined u1) (mmCombined u8)
      checkEq ref "positive: wide covers six modules" 6 (length (mmManifest u8))
      checkEq ref "positive: wide seals no boot files" [] (mmBootSeals u8)
      rShuffled <- compileMultimodJn 8 (reverse wideHs) []
      case rShuffled of
        Right uShuffled ->
          checkEq ref "positive: shuffled inputs keep combined digest"
            (mmCombined u8) (mmCombined uShuffled)
        Left err -> do
          check ref "positive: shuffled inputs keep combined digest" False
          hPutStrLn stderr ("  " ++ err)
    _ -> return ()

testPositiveChain :: Counter -> IO ()
testPositiveChain ref = do
  c1 <- compilePackageChain 1 chainPkgs
  c8 <- compilePackageChain 8 chainPkgs
  case (c1, c8) of
    (Right p1, Right p8) -> do
      check ref "positive: package chain builds on -j1/-j8" True
      checkEq ref "positive: chain covers three packages"
        ["base", "mid", "top"] (map fst (crPackages p8))
      checkEq ref "positive: -j1 vs -j8 per-package digests"
        (crPackages p1) (crPackages p8)
      checkEq ref "positive: -j1 vs -j8 chain digest"
        (crChainDigest p1) (crChainDigest p8)
      check ref "positive: package digests are 64 hex digits"
        (all (== 64) (map (length . snd) (crPackages p8)))
      cAgain <- compilePackageChain 8 chainPkgs
      case cAgain of
        Right pAgain ->
          checkEq ref "positive: repeated -j8 seals identical chain"
            (crChainDigest p8) (crChainDigest pAgain)
        Left _ -> check ref "positive: repeated -j8 seals identical chain" False
    _ -> check ref "positive: package chain builds on -j1/-j8" False

testPositiveBoundary :: Counter -> IO ()
testPositiveBoundary ref = do
  mEmpty <- mustCompileMm ref "positive: empty multimod seals" 8 [] []
  case mEmpty of
    Just u -> do
      checkEq ref "positive: empty multimod has no waves" [] (mmWaves u)
      checkEq ref "positive: empty multimod seals no modules" [] (mmManifest u)
      checkEq ref "positive: empty multimod seals no boots" [] (mmBootSeals u)
      checkEq ref "positive: empty multimod uses no lanes" 0 (mmWorkersUsed u)
    Nothing -> return ()
  cEmpty <- compilePackageChain 8 []
  case cEmpty of
    Right p -> do
      checkEq ref "positive: empty chain seals no packages" [] (crPackages p)
      checkEq ref "positive: empty chain uses no lanes" 0 (crChainWorkers p)
    Left _ -> check ref "positive: empty chain seals no packages" False

-- ------------------------------------------------------------ negative

testNegativeBoot :: Counter -> IO ()
testNegativeBoot ref = do
  mustFailMm ref "negative: drifted boot signature refused"
    (compileMultimodJn 8 cycleHs [("B", fixtureBootBDrift)])
    ("mismatch" `isInfixOf`)
  mustFailMm ref "negative: boot data without implementation refused"
    (compileMultimodJn 8 cycleHs [("B", "module B where\ndata Ghost\n")])
    ("mismatch" `isInfixOf`)
  mustFailMm ref "negative: orphan boot without .hs refused"
    (compileMultimodJn 8 cycleHs [("Ghost", fixtureBootGhost)])
    ("orphan" `isInfixOf`)
  mustFailMm ref "negative: duplicate boot modules refused"
    (compileMultimodJn 8 cycleHs [("B", fixtureBootB), ("B", fixtureBootB)])
    ("duplicate" `isInfixOf`)
  mustFailMm ref "negative: empty source refused"
    (compileMultimodJn 8 [("Empty.hs", "")] [])
    ("parse" `isInfixOf`)

testNegativeCycle :: Counter -> IO ()
testNegativeCycle ref = do
  let cHs = "module C (c) where\nimport D (d)\nc :: Int\nc = d\n"
      dHs = "module D (d) where\nimport C (c)\nd :: Int\nd = c\n"
  mustFailMm ref "negative: SOURCE-less cycle refused"
    (compileMultimodJn 8 [("C.hs", cHs), ("D.hs", dHs)] [])
    ("cycle" `isInfixOf`)
  mustFailChain ref "negative: duplicate package names refused"
    (compilePackageChain 8 [("dup", pkgBase), ("dup", pkgMid)])
    ("duplicate" `isInfixOf`)
  mustFailChain ref "negative: ill-typed package refused"
    (compilePackageChain 8 [("bad", [("Bad.hs", "module Bad (f) where\nf :: Int\nf = True\n")])])
    ("typecheck" `isInfixOf`)

testNegativePerturb :: Counter -> IO ()
testNegativePerturb ref = do
  let editedM3 =
        [ (fname, src)
        | (fname, src) <- wideHs
        , fname /= "M3.hs"
        ] ++ [("M3.hs", unlines
                [ "module M3 (f3) where"
                , "f3 :: Int"
                , "f3 = 999"
                ])]
  mBase <- mustCompileMm ref "negative: wide base compiles" 8 wideHs []
  mEdit <- mustCompileMm ref "negative: body-edited wide compiles" 8 editedM3 []
  case (mBase, mEdit) of
    (Just uBase, Just uEdit) -> do
      let baseMap = Map.fromList (mmManifest uBase)
          editMap = Map.fromList (mmManifest uEdit)
          moved =
            [m | m <- Map.keys baseMap
               , Map.lookup m baseMap /= Map.lookup m editMap]
      checkEq ref "negative: body edit moves exactly one module" ["M3"] moved
      check ref "negative: body edit moves the manifest digest"
        (mmManifestDigest uBase /= mmManifestDigest uEdit)
      check ref "negative: body edit moves the combined digest"
        (mmCombined uBase /= mmCombined uEdit)
    _ -> return ()
  cBase <- compilePackageChain 8 chainPkgs
  let editedMid =
        [ (name, files)
        | (name, files) <- chainPkgs
        , name /= "mid"
        ] ++ [("mid", [("P1.hs", unlines
                [ "module P1 (p1a, p1b, p1c) where"
                , "p1a :: Int"
                , "p1a = 11"
                , "p1b :: Int"
                , "p1b = p1a + 1"
                , "p1c :: Int"
                , "p1c = p1b + 1"
                ])])]
  cEdit <- compilePackageChain 8 editedMid
  case (cBase, cEdit) of
    (Right pBase, Right pEdit) -> do
      let baseMap = Map.fromList (crPackages pBase)
          editMap = Map.fromList (crPackages pEdit)
          moved =
            [m | m <- Map.keys baseMap
               , Map.lookup m baseMap /= Map.lookup m editMap]
      checkEq ref "negative: package edit moves exactly one package" ["mid"] moved
      check ref "negative: package edit moves the chain digest"
        (crChainDigest pBase /= crChainDigest pEdit)
    _ -> check ref "negative: package edit moves the chain digest" False

testNegativeTamper :: Counter -> IO ()
testNegativeTamper ref = do
  mBase <- mustCompileMm ref "negative: tamper base compiles" 8 cycleHs cycleBoots
  case mBase of
    Just uBase -> do
      case verifyModuleManifest (mmManifest uBase) of
        Right () -> check ref "negative: intact manifest seals" True
        Left _ -> check ref "negative: intact manifest seals" False
      case mmManifest uBase of
        [] -> check ref "negative: tampered manifest digest refused" False
        ((m, d) : rest) ->
          case verifyModuleManifest ((m, flipHex d) : rest) of
            Left _ -> check ref "negative: tampered manifest digest refused" True
            Right _ -> check ref "negative: tampered manifest digest refused" False
      case mmManifest uBase of
        (_first : _rest) ->
          case verifyModuleManifest (reverse (mmManifest uBase)) of
            Left _ -> check ref "negative: reordered manifest refused" True
            Right _ -> check ref "negative: reordered manifest refused" False
        [] -> check ref "negative: reordered manifest refused" False
      let tamperedCombined = multimodCombinedOf (mmManifest uBase) "tampered"
      check ref "negative: tampered scheme input moves the combined seal"
        (tamperedCombined /= mmCombined uBase)
    Nothing -> return ()
  where
    flipHex digest = case digest of
      [] -> "x"
      (_c : rest) -> 'x' : rest

-- | Arrival-order merge of per-module manifest frames: one thread per
-- module with a scheduling jitter collects frames in completion order
-- through a single shared slot. The content matches the canonical
-- manifest exactly (no dropped or doubled module), but the order is
-- scheduler-chosen.
arrivalFrames :: [(String, String)] -> IO [String]
arrivalFrames manifest = do
  mv <- newEmptyMVar
  mapM_ (spawn mv) frames
  mapM (const (takeMVar mv)) frames
  where
    frames =
      [modName ++ "=" ++ digest ++ "\n" | (modName, digest) <- manifest]
    spawn mv frame = forkIO $ do
      threadDelay (length frame `mod` 7)
      putMVar mv frame

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0 :: Int, 0 :: Int)
  testRegressionOrderOracle ref
  testRegressionBootBlindness ref
  testRegressionLanes ref
  testPositiveCycle ref
  testPositiveWide ref
  testPositiveChain ref
  testPositiveBoundary ref
  testNegativeBoot ref
  testNegativeCycle ref
  testNegativePerturb ref
  testNegativeTamper ref
  -- The arrival-order probe runs live: content matches canonically.
  mProbe <- compileMultimodJn 8 cycleHs cycleBoots
  case mProbe of
    Right receipt -> do
      arrived <- arrivalFrames (mmManifest receipt)
      let canon =
            [modName ++ "=" ++ digest ++ "\n" | (modName, digest) <- mmManifest receipt]
      checkEq ref "regression: arrival merge carries canonical content"
        (sort arrived) (sort canon)
    Left err -> do
      check ref "regression: arrival merge carries canonical content" False
      hPutStrLn stderr ("  " ++ err)
  (passed, failed) <- readIORef ref
  putStrLn ("passed " ++ show passed ++ "/" ++ show (passed + failed) ++ " checks")
  if failed == 0 then exitSuccess else exitFailure
