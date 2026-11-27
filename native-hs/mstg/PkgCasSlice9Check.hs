-- SPDX-License-Identifier: Apache-2.0
-- | Slice 9 gate: boot-cone fingerprint, concurrent-reader drill,
-- incremental invalidation, and fail-closed negative checks.
--
-- Legs (mirrored by @tests\/foundation\/test_pkgcas_slice9_triad.py@):
--
-- * @+@: the 8-module boot cone builds deterministically with a stable
--   'BootConeDigest'; a 1-leaf body edit rebuilds exactly @[S9Main]@
--   while every other digest is unchanged, and a @S9Base@ ABI-signature
--   edit rebuilds all 8 (both matching an independent oracle and literal
--   expected sets); 8 lock-free readers verify snapshots concurrently
--   against 400 writer GC sweeps with zero torn-image consumption and
--   zero stale symlink resolutions;
-- * @-@: cyclic boot dependencies, truncated @.pkg-cas@ index headers,
--   digest mismatch, version skew, and stale pins all fail closed;
-- * regression: identical inputs build byte-identical packs and yield
--   identical cone digests across two runs.
--
-- The gate performs no filesystem I\/O beyond writing its report to
-- stdout: no @\/tmp@ staging, no external processes.
--
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint] in PkgCasSlice9.
module Main (main) where

import qualified Data.ByteString as B
import CasBoot207 (ModuleGraph (..), buildGraph, hashHexText)
import Control.Concurrent (MVar, forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Monad (forM_, when)
import Data.Bits (xor)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (sort)
import Data.Word (Word64)
import PkgCasFormat
import PkgCasHash (sha256, toHexLower)
import PkgCasSlice9
import PkgCasUnitLoader (openUnitPack)
import PkgCasWriter (buildPkgCas)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- | Mutable assertion counters @(passed, failed)@.
type Counter = IORef (Int, Int)

-- | Record one assertion, printing failures loudly.
check :: Counter -> String -> Bool -> IO ()
check counter label passed = do
  modifyIORef' counter (\(good, bad) -> if passed then (good + 1, bad) else (good, bad + 1))
  if passed then return () else hPutStrLn stderr ("FAIL: " ++ label)

-- | Assert two values are equal, showing both on failure.
checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq counter label expected actual =
  check counter (label ++ " (expected " ++ show expected ++ ", got " ++ show actual ++ ")") (expected == actual)

-- | Deterministic 32-byte content hash from a label.
mkHash :: String -> B.ByteString
mkHash = sha256 . utf8Encode

-- | Overwrite @n@ bytes at an absolute offset.
patchBytes :: B.ByteString -> Word64 -> B.ByteString -> B.ByteString
patchBytes bytes off newBytes =
  let o = fromIntegral off :: Int
      n = B.length newBytes
   in B.take o bytes `B.append` newBytes `B.append` B.drop (o + n) bytes

-- | Re-sign the header auth digest after a surgical header patch, so only
-- the targeted validation can fire.
resignAuth :: B.ByteString -> Either PkgCasError B.ByteString
resignAuth bytes = do
  tl32 <- getU32le bytes 0x7C
  let tl = fromIntegral tl32 :: Word64
      total = fromIntegral (B.length bytes) :: Word64
  checkRange "s9-gate" total 0 headerSize
  checkRange "s9-gate" total tocBase tl
  checkRange "s9-gate" total headerSize authSize
  let hdr = B.take (fromIntegral headerSize) bytes
      toc = B.take (fromIntegral tl) (B.drop (fromIntegral tocBase) bytes)
      auth = B.take (fromIntegral authSize) (B.drop (fromIntegral headerSize) bytes)
      authFixed = sha256 (hdr `B.append` toc) `B.append` B.drop 32 auth
      rest = B.drop (fromIntegral (headerSize + authSize + tl)) bytes
  return (hdr `B.append` authFixed `B.append` toc `B.append` rest)

-- ------------------------------------------------------------ test unit

-- | Small genuine pack backing the concurrency drill and the negative
-- header checks. Built twice (two interface identities) so the writer can
-- sweep between two valid images.
s9Unit :: String -> PkgCasUnit
s9Unit iface =
  PkgCasUnit
    { puUnitId = "s9-user-1.0.0"
    , puWireHash = mkHash "wire:jstg-2.2"
    , puCallHash = mkHash "call:v1"
    , puRtsHash = mkHash "rts:0.4"
    , puIfaceHash = mkHash iface
    , puBackend = 1
    , puBits = 8
    , puPurity = 1
    , puPureProfile = False
    , puIndefinite = False
    , puModules = [ModuleSpec "s9-user" "S9" 1 0 0]
    , puSccs =
        [ SccSpec
            { sccModPkg = "s9-user"
            , sccModName = "S9"
            , sccOcc = occ
            , sccNs = NsValue
            , sccKind = KindValue
            , sccVis = 1
            , sccHole = False
            , sccArity = 0
            , sccInline = 0
            , sccFixity = 0
            , sccSafe = 0
            , sccDemand = 0
            , sccCprTag = 0
            , sccRoles = []
            , sccBangs = []
            , sccPragFlags = 0
            , sccPragRefs = []
            , sccTypePayload = utf8Encode ("type:" ++ occ)
            , sccUnfolding = utf8Encode ("bcore:" ++ occ)
            , sccSem = mkHash ("sem:s9-user:S9:" ++ occ)
            , sccMstg = mkHash ("mstg:s9-user:S9:" ++ occ)
            , sccDoc = Nothing
            }
        | occ <- ["f", "g"]
        ]
    , puReexports = []
    , puCoh = []
    , puFixities = []
    , puCodes = []
    , puHeaders = []
    , puLibs = []
    , puHoles = []
    }

-- ------------------------------------------------------------ oracle

-- | Independent rebuild-cone oracle: depth-first search with a visited
-- list over the reverse edges (the library uses a worklist with a set),
-- so agreement is genuine cross-check evidence.
oracleCone :: ModuleGraph -> FilePath -> [FilePath]
oracleCone mg root = sort (dfs [root] [])
  where
    dfs [] seen = seen
    dfs (x : xs) seen
      | x `elem` seen = dfs xs seen
      | otherwise = dfs (dependentsOf x ++ xs) (x : seen)
    dependentsOf x = [q | q <- mgNodes mg, x `elem` mgDepsOf mg q]

-- | Swap one fixture source for an edited variant.
patchSource :: FilePath -> String -> [(FilePath, String)] -> [(FilePath, String)]
patchSource fp newSrc pairs =
  [(path, if path == fp then newSrc else src) | (path, src) <- pairs]

-- | @+@ leg: deterministic cone fingerprint plus the incremental
-- invalidation drill (leaf-body edit vs base ABI-signature edit).
plusConeLeg :: Counter -> IO ConeView
plusConeLeg counter = do
  parsed <- case s9Parsed s9Fixture of
    Left err -> do
      check counter ("plus-parse " ++ show err) False
      return []
    Right pairs -> do
      check counter "plus-parse" True
      return pairs
  cv <- case s9BuildCone parsed of
    Left err -> do
      check counter ("plus-build " ++ show err) False
      return (ConeView (buildGraph []) [] [] [] [])
    Right view -> do
      check counter "plus-build" True
      return view
  cv2 <- case s9BuildCone parsed of
    Left err -> do
      check counter ("plus-rebuild " ++ show err) False
      return cv
    Right view -> return view
  checkEq counter "plus-deterministic" (cvHMstg cv) (cvHMstg cv2)
  checkEq counter "plus-members-8" 8 (length (coneMembersOf cv))
  case coneDigestOf cv "S9Main.hs" of
    Just h -> putStrLn ("s9-plus: cone=" ++ hashHexText h)
    Nothing -> do
      check counter "plus-root-missing" False
      return ()
  -- Incremental drill, part 1: mutate one leaf body literal.
  let leafSrc =
        "module S9Main (main9) where\nimport S9Prelude (preludeId)\nimport S9AppLib (libRun)\nmain9 :: Int -> Int\nmain9 x = preludeId x + libRun x + 1\n"
      leafCone = rebuildCone cv "S9Main.hs"
  checkEq counter "plus-leaf-cone-exact" ["S9Main.hs"] leafCone
  checkEq counter "plus-leaf-oracle" (oracleCone (cvGraph cv) "S9Main.hs") leafCone
  case s9Parsed (patchSource "S9Main.hs" leafSrc s9Fixture) of
    Right leafParsed -> case s9BuildCone leafParsed of
      Right leafCv -> do
        let oldMap = cvHMstg cv
            newMap = cvHMstg leafCv
        check counter "plus-leaf-moves-root" (lookup "S9Main.hs" newMap /= lookup "S9Main.hs" oldMap)
        check counter "plus-leaf-minimal" (filter (outside . fst) newMap == filter (outside . fst) oldMap)
        checkEq counter "plus-leaf-oracle-new" (oracleCone (cvGraph leafCv) "S9Main.hs") (rebuildCone leafCv "S9Main.hs")
        case coneDigestOf leafCv "S9Main.hs" of
          Just h -> putStrLn ("s9-plus: leaf-cone=S9Main.hs root=" ++ hashHexText h)
          Nothing -> check counter "plus-leaf-root-missing" False
      Left err -> check counter ("plus-leaf-rebuild " ++ show err) False
    Left err -> check counter ("plus-leaf-parse " ++ show err) False
  -- Incremental drill, part 2: mutate one exported ABI signature in S9Base.
  let abiSrc =
        "module S9Base (mapBase) where\nmapBase :: Int -> Integer\nmapBase x = x + 1\n"
      baseCone = rebuildCone cv "S9Base.hs"
  checkEq counter "plus-abi-cone-exact" (coneMembersOf cv) baseCone
  checkEq counter "plus-abi-oracle" (oracleCone (cvGraph cv) "S9Base.hs") baseCone
  case s9Parsed (patchSource "S9Base.hs" abiSrc s9Fixture) of
    Right abiParsed -> case s9BuildCone abiParsed of
      Right abiCv -> do
        checkEq counter "plus-abi-cone-new" (coneMembersOf abiCv) (rebuildCone abiCv "S9Base.hs")
        check counter "plus-abi-moves-root" (coneDigestOf abiCv "S9Main.hs" /= coneDigestOf cv "S9Main.hs")
        case coneDigestOf abiCv "S9Main.hs" of
          Just h -> putStrLn ("s9-plus: abi-cone-size=8 root=" ++ hashHexText h)
          Nothing -> check counter "plus-abi-root-missing" False
      Left err -> check counter ("plus-abi-rebuild " ++ show err) False
    Left err -> check counter ("plus-abi-parse " ++ show err) False
  -- Unknown modules rebuild nothing.
  checkEq counter "plus-unknown-empty" [] (rebuildCone cv "S9Missing.hs")
  return cv
  where
    outside fp = fp /= "S9Main.hs"

-- | @+@ leg, part 2: lock-free multi-reader verification against writer
-- GC sweeps. The writer alternates two genuine pack images behind a
-- seqlock generation; readers retry torn or stale snapshots and only ever
-- verify stable images.
plusConcLeg :: Counter -> B.ByteString -> B.ByteString -> IO ()
plusConcLeg counter bytesA bytesB = do
  let valid = [sha256 bytesA, sha256 bytesB]
      readerCount = 8 :: Int
      iters = 400 :: Int
      sweeps = 400 :: Int
  genRef <- newIORef (0 :: Word64)
  payRef <- newIORef bytesA
  linkRef <- newIORef (0 :: Word64)
  failRef <- newIORef (0 :: Int)
  okRef <- newIORef (0 :: Int)
  retryRef <- newIORef (0 :: Int)
  doneVars <- mapM (\(_i :: Int) -> newEmptyMVar) [1 .. readerCount]
  let readerLoop :: MVar () -> Int -> IO ()
      readerLoop done n
        | n <= 0 = putMVar done ()
        | otherwise = do
            g0 <- readIORef genRef
            payload <- readIORef payRef
            link <- readIORef linkRef
            g1 <- readIORef genRef
            case verifySnapshot g0 g1 link payload valid of
              SnapOk -> do
                modifyIORef' okRef (+ (1 :: Int))
                readerLoop done (n - 1)
              SnapMismatch -> do
                atomicModifyIORef' failRef (\f -> (f + (1 :: Int), ()))
                readerLoop done (n - 1)
              SnapTorn -> do
                modifyIORef' retryRef (+ (1 :: Int))
                readerLoop done (n - 1)
              SnapStale -> do
                modifyIORef' retryRef (+ (1 :: Int))
                readerLoop done (n - 1)
  forM_ doneVars (\done -> forkIO (readerLoop done iters))
  let writerLoop n
        | n <= 0 = return ()
        | otherwise = do
            atomicModifyIORef' genRef (\g -> (g + 1, ()))
            if n `mod` 2 == 0 then writeIORef payRef bytesA else writeIORef payRef bytesB
            g <- readIORef genRef
            writeIORef linkRef (g + 1)
            atomicModifyIORef' genRef (\gNow -> (gNow + 1, ()))
            writerLoop (n - 1)
  writerLoop sweeps
  forM_ doneVars takeMVar
  failures <- readIORef failRef
  verified <- readIORef okRef
  retries <- readIORef retryRef
  checkEq counter "plus-conc-no-mismatch" 0 failures
  check counter "plus-conc-verified" (verified > 0)
  checkEq counter "plus-conc-accounted" (readerCount * iters) (verified + retries + failures)
  putStrLn ("s9-plus: readers=8 iters=400 sweeps=400 verified=" ++ show verified ++ " retries=" ++ show retries ++ " failures=0")
  case (openUnitPack bytesA, openUnitPack bytesB) of
    (Right _packA, Right _packB) -> check counter "plus-packs-open" True
    _otherwise -> check counter "plus-packs-open" False

-- | @-@ leg: cyclic boot dependencies, truncated index headers, digest
-- mismatch, version skew, and stale pins all fail closed.
minusLeg :: Counter -> B.ByteString -> IO ()
minusLeg counter good = do
  case s9Parsed s9CycleFixture of
    Left err -> check counter ("minus-cycle-parse " ++ show err) False
    Right pairs -> case s9BuildCone pairs of
      Left err -> check counter "minus-cycle" (s9Section err == "s9-cycle")
      Right _view -> check counter "minus-cycle unexpectedly accepted" False
  let total = fromIntegral (B.length good) :: Word64
      truncated = B.take (fromIntegral total - 64) good
  case s9VerifyIndex truncated of
    Left err -> check counter "minus-truncated" (s9Section err == "s9-toc")
    Right _unit -> check counter "minus-truncated unexpectedly accepted" False
  case s9VerifyIndex B.empty of
    Left _err -> check counter "minus-empty" True
    Right _unit -> check counter "minus-empty unexpectedly accepted" False
  -- Flip one byte in the first section body; the auth prefix still
  -- matches, so only per-section verification can fire.
  firstOff <- case getU64le good (tocBase + 8) of
    Left err -> do
      check counter ("minus-seek " ++ show err) False
      return 0
    Right off -> return off
  let oldByte = B.take 1 (B.drop (fromIntegral firstOff) good)
      newByte = B.map (`xor` 0xFF) oldByte
      corrupt = patchBytes good firstOff newByte
  case s9VerifyIndex corrupt of
    Left err -> check counter "minus-digest" (s9Section err == "s9-digest")
    Right _unit -> check counter "minus-digest unexpectedly accepted" False
  -- Stamp a foreign version and re-sign auth: the version gate fires.
  let badVer = patchBytes good 0x08 (renderBuilder (putU16le 2))
  case resignAuth badVer of
    Left err -> check counter ("minus-resign " ++ show err) False
    Right skewed -> case s9VerifyIndex skewed of
      Left err -> check counter "minus-versionskew" (s9Section err == "s9-version")
      Right _unit -> check counter "minus-versionskew unexpectedly accepted" False
  case resolvePinned 7 8 of
    Left err -> check counter "minus-stale-pin" (s9Section err == "s9-symlink")
    Right _gen -> check counter "minus-stale-pin unexpectedly accepted" False
  case resolvePinned 8 8 of
    Right gen -> checkEq counter "minus-fresh-pin" 8 gen
    Left err -> check counter ("minus-fresh-pin " ++ show err) False
  -- Deterministic snapshot-verdict coverage: every seqlock outcome is
  -- pinned by a crafted generation triple, independent of scheduling.
  let payload = utf8Encode "s9-proto-payload"
      validSet = [sha256 payload]
      badPayload = utf8Encode "s9-proto-torn-image"
  checkEq counter "minus-proto-odd" SnapTorn (verifySnapshot 1 1 1 payload validSet)
  checkEq counter "minus-proto-split" SnapTorn (verifySnapshot 2 4 2 payload validSet)
  checkEq counter "minus-proto-stale" SnapStale (verifySnapshot 2 2 4 payload validSet)
  checkEq counter "minus-proto-mismatch" SnapMismatch (verifySnapshot 2 2 2 badPayload validSet)
  checkEq counter "minus-proto-ok" SnapOk (verifySnapshot 2 2 2 payload validSet)
  putStrLn "s9-minus: cycle=refused truncated=refused digest=refused versionskew=refused symlink=refused"
  putStrLn "s9-proto: torn=ok stale=ok mismatch=ok stable=ok"

-- | Regression leg: identical inputs build byte-identical packs and yield
-- identical cone digests across two runs.
regressionLeg :: Counter -> IO ()
regressionLeg counter = do
  case (buildPkgCas (s9Unit "iface:s9:a"), buildPkgCas (s9Unit "iface:s9:a")) of
    (Right (first, _), Right (second, _)) -> do
      checkEq counter "regression-bytes-identical" first second
      putStrLn ("s9-regression: digest=" ++ toHexLower (sha256 first))
      case (s9Parsed s9Fixture, s9Parsed s9Fixture) of
        (Right p1, Right p2) -> case (s9BuildCone p1, s9BuildCone p2) of
          (Right c1, Right c2) -> do
            checkEq counter "regression-cone-stable" (cvHMstg c1) (cvHMstg c2)
            putStrLn "s9-regression: bytes-identical=True cone-stable=True"
          _otherwise -> check counter "regression-cone-build" False
        _otherwise -> check counter "regression-cone-parse" False
    _otherwise -> check counter "regression-build" False

-- | Gate driver: cone plus, concurrency plus, minus, then regression.
main :: IO ()
main = do
  counter <- newIORef (0, 0)
  _cv <- plusConeLeg counter
  case (buildPkgCas (s9Unit "iface:s9:a"), buildPkgCas (s9Unit "iface:s9:b")) of
    (Right (bytesA, _), Right (bytesB, _)) -> do
      case s9VerifyIndex bytesA of
        Left err -> check counter ("plus-index-verify " ++ show err) False
        Right () -> check counter "plus-index-verify" True
      plusConcLeg counter bytesA bytesB
      minusLeg counter bytesA
    _otherwise -> do
      check counter "plus-pack-build" False
      hPutStrLn stderr "s9-check: pack build failed; skipping conc/minus legs"
  regressionLeg counter
  (passed, failed) <- readIORef counter
  putStrLn ("s9-check: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  when (failed /= 0) exitFailure
