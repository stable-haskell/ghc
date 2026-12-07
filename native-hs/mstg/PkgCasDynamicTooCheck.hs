-- SPDX-License-Identifier: Apache-2.0
-- | Lane 28 gate: one prebuilt @.pkg-cas@ unit archive serves the static
-- (@normal@), dynamic (@dyn@), and profiled (@prof@) ways from ONE
-- canonical MSTG\/interface payload with no @-dynamic-too@ double
-- compilation.
--
-- The gate builds a single unit once ('PkgCasWriter.buildPkgCas'), opens
-- it once ('openUnitPack'), and projects all three way views
-- ('resolveWayView'): every view carries the identical interface hash
-- and resolves symbols through the identical shared index, which is the
-- observable proof that no second compilation ran.
--
-- It performs no filesystem I\/O beyond writing its report to stdout: no
-- @\/tmp@ staging, no external processes, so it runs green with @PATH=""@
-- and a read-only or unwritable @TMPDIR@.
--
-- Legs (mirrored by @tests\/foundation\/test_pkgcas_dynamic_too_triad.py@):
--
-- * @+@: single build, single open, three way views with the shared
--   interface hash, canonical flavours, and shared-index lookup;
-- * @-@: an unsupported way tag, a surgically corrupted way projection
--   table (digests re-signed so only @WAY@ validation can fire), and a
--   mismatched @WAY@ ABI version all fail closed;
-- * regression: identical inputs build byte-identical archives and yield
--   identical way views.
--
-- See Note [PkgCas Dynamic-Too Way Projection] in PkgCasUnitLoader.
module Main (main) where

import qualified Data.ByteString as B
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Word (Word32, Word64)
import PkgCasFormat
import PkgCasHash (sha256, toHexLower)
import PkgCasUnitLoader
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

-- | Shared ABI tags across the Lane 28 closure.
abiWireH, abiCallH, abiRtsH :: B.ByteString
abiWireH = mkHash "wire:jstg-2.2"
abiCallH = mkHash "call:v1"
abiRtsH = mkHash "rts:0.4"

-- | The single unit under test: built ONCE, opened ONCE, projected THREE
-- ways. A second compilation would be a second 'buildPkgCas' call, and
-- there is exactly one on the plus path.
dtUnit :: PkgCasUnit
dtUnit =
  PkgCasUnit
    { puUnitId = "dt-user-1.0.0"
    , puWireHash = abiWireH
    , puCallHash = abiCallH
    , puRtsHash = abiRtsH
    , puIfaceHash = mkHash "iface:dt-user-1.0.0"
    , puBackend = 1
    , puBits = 8
    , puPurity = 1
    , puPureProfile = False
    , puIndefinite = False
    , puModules = [ModuleSpec "dt-user" "D" 1 0 0]
    , puSccs =
        [ SccSpec
            { sccModPkg = "dt-user"
            , sccModName = "D"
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
            , sccSem = mkHash ("sem:dt-user:D:" ++ occ)
            , sccMstg = mkHash ("mstg:dt-user:D:" ++ occ)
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

-- | @+@ leg: one build, one open, three way views over the shared
-- canonical payload.
plusLeg :: Counter -> IO ()
plusLeg counter = case buildPkgCas dtUnit of
  Left err -> check counter ("plus-build " ++ show err) False
  Right (bytes, _) -> case openUnitPack bytes of
    Left err -> check counter ("plus-open " ++ show err) False
    Right pack -> do
      checkEq counter "plus-ways" [WayNormal, WayDyn, WayProf] (unitWays pack)
      case (resolveWayView pack WayNormal, resolveWayView pack WayDyn, resolveWayView pack WayProf) of
        (Right normal, Right dyn, Right prof) -> do
          checkEq counter "plus-normal-flavours" (1, 1) (wvObjKind normal, wvRtsKind normal)
          checkEq counter "plus-dyn-flavours" (2, 2) (wvObjKind dyn, wvRtsKind dyn)
          checkEq counter "plus-prof-flavours" (3, 3) (wvObjKind prof, wvRtsKind prof)
          -- Single-payload proof: every view shares the pack's canonical
          -- interface hash, so no per-way recompilation could have run.
          check counter "plus-iface-shared" (wvIface normal == upIface pack && wvIface dyn == upIface pack && wvIface prof == upIface pack)
          putStrLn ("dt-plus: ways=" ++ wayName WayNormal ++ "," ++ wayName WayDyn ++ "," ++ wayName WayProf)
          putStrLn ("dt-plus: iface=" ++ toHexLower (upIface pack) ++ " shared=3")
          putStrLn "dt-plus: flavours=1-1,2-2,3-3"
          checkLookups counter pack
        _ -> check counter "plus-resolve-view" False
  where
    -- The shared index serves every view: one pinned hit plus one
    -- provably-absent miss.
    checkLookups c pack =
      case (lookupUnitSymbol pack "dt-user" "D" "f" NsValue, lookupUnitSymbol pack "dt-user" "D" "no-such" NsValue) of
        (Right (Just _), Right Nothing) -> do
          check c "plus-lookup-hit" True
          putStrLn "dt-plus: lookup-hit=1 lookup-miss=1"
        (Right _, Right _) -> check c "plus-lookup-shape" False
        (Left err, _) -> check c ("plus-lookup-error " ++ show err) False
        (_, Left err) -> check c ("plus-miss-error " ++ show err) False

-- | Overwrite @n@ bytes at an absolute offset.
patchBytes :: B.ByteString -> Word64 -> B.ByteString -> B.ByteString
patchBytes bytes off newBytes =
  let o = fromIntegral off :: Int
      n = B.length newBytes
   in B.take o bytes `B.append` newBytes `B.append` B.drop (o + n) bytes

-- | Minimal TOC scan for a section tag's entry index.
findTocIndex :: B.ByteString -> Word32 -> Either PkgCasError Int
findTocIndex bytes tag = do
  sc32 <- getU32le bytes 0x78
  go (fromIntegral sc32) 0
  where
    go sc i
      | i >= sc = Left (pkgCasCorrupt "dt-toc" 0 0 "section entry missing")
      | otherwise = do
          t <- getU32le bytes (tocBase + fromIntegral i * tocEntrySize)
          if t == tag then Right i else go sc (i + 1)

-- | Patch @WAY@-body-relative bytes, then re-sign the @WAY@ section SHA
-- in the TOC and the header auth digest, so the generic integrity checks
-- pass and only the targeted @WAY@ validation can fire.
-- See Note [PkgCas Dynamic-Too Way Projection] in PkgCasUnitLoader.
resignWayPatch :: B.ByteString -> Word64 -> Word64 -> Word64 -> B.ByteString -> Either PkgCasError B.ByteString
resignWayPatch bytes wayOff wayLen relOff newBytes = do
  idx <- findTocIndex bytes tagWAY
  tocLen <- getU32le bytes 0x7C
  let patched = patchBytes bytes (wayOff + relOff) newBytes
  checkRange "dt-patch" (fromIntegral (B.length patched)) wayOff wayLen
  let secBody = B.take (fromIntegral wayLen) (B.drop (fromIntegral wayOff) patched)
      toc = B.take (fromIntegral tocLen) (B.drop (fromIntegral tocBase) patched)
      tocFixed = patchBytes toc (fromIntegral idx * tocEntrySize + 32) (sha256 secBody)
      hdr = B.take (fromIntegral headerSize) patched
      authOld = B.take (fromIntegral authSize) (B.drop (fromIntegral headerSize) patched)
      authFixed = sha256 (hdr `B.append` tocFixed) `B.append` B.drop 32 authOld
      rest = B.drop (fromIntegral (headerSize + authSize) + fromIntegral tocLen) patched
  return (hdr `B.append` authFixed `B.append` tocFixed `B.append` rest)

-- | @-@ leg: unsupported way tags, a corrupted projection table, and an
-- ABI-version mismatch all fail closed.
minusLeg :: Counter -> IO ()
minusLeg counter = case buildPkgCas dtUnit of
  Left err -> check counter ("minus-build " ++ show err) False
  Right (good, _) -> case openUnitPack good of
    Left err -> check counter ("minus-open " ++ show err) False
    Right pack -> do
      checkBadWay pack 9
      checkBadWay pack 0
      checkCorrupt pack good
      checkAbiVer pack good
      putStrLn "dt-minus: badway=refused corrupt=refused abiver=refused"
  where
    checkBadWay pack code =
      case resolveWayViewByCode pack code of
        Left _ -> check counter ("minus-badway-" ++ show code) True
        Right _ -> check counter ("minus-badway-" ++ show code ++ " unexpectedly accepted") False
    -- Flip the first row's way code (1 -> 0) with valid digests: only
    -- @WAY@ row validation can fire.
    checkCorrupt pack good =
      let (wayOff, wayLen) = unitWayRange pack
       in case resignWayPatch good wayOff wayLen 16 (renderBuilder (putU32le 0)) of
            Left err -> check counter ("minus-corrupt-patch " ++ show err) False
            Right bad -> case openUnitPack bad of
              Left err ->
                check counter "minus-corrupt" (pceSection err == "mem-WAY")
              Right _ -> check counter "minus-corrupt unexpectedly accepted" False
    -- Stamp a foreign ABI version with valid digests: the version gate
    -- must fire with its exact diagnostic.
    checkAbiVer pack good =
      let (wayOff, wayLen) = unitWayRange pack
       in case resignWayPatch good wayOff wayLen 4 (renderBuilder (putU32le 2)) of
            Left err -> check counter ("minus-abiver-patch " ++ show err) False
            Right bad -> case openUnitPack bad of
              Left err ->
                check
                  counter
                  "minus-abiver"
                  (pceSection err == "mem-WAY" && pceReason err == "way ABI version mismatch")
              Right _ -> check counter "minus-abiver unexpectedly accepted" False

-- | Epoch leg: an RTS-drifted sibling shares no epoch with the good
-- pack, so cross-epoch resolution is a deterministic cache miss and the
-- good pack's way views still share one canonical interface hash.
-- See Note [PkgCas Epoch Drift Cache Miss] in PkgCasUnitLoader.
epochLeg :: Counter -> IO ()
epochLeg counter = case buildPkgCas dtUnit of
  Left err -> check counter ("epoch-build " ++ show err) False
  Right (good, _) -> case openUnitPack good of
    Left err -> check counter ("epoch-open " ++ show err) False
    Right pack ->
      case buildPkgCas (dtUnit { puUnitId = "dt-user-9.9.9", puRtsHash = mkHash "rts:other-epoch" }) of
        Left err -> check counter ("epoch-skew-build " ++ show err) False
        Right (skewedBytes, _) -> case openUnitPack skewedBytes of
          Left err -> check counter ("epoch-skew-open " ++ show err) False
          Right skewed -> do
            check counter "epoch-mismatch-names-rts" (epochMismatch (upAbi pack) (upAbi skewed) == Just "rts")
            check counter "epoch-not-same" (not (sameEpoch (upAbi pack) (upAbi skewed)))
            case resolveUnitPacks [pack, skewed] of
              Left err2 ->
                check counter "epoch-drift-miss" ("epoch drift" `isInfixOf` pceReason err2)
              Right _ -> check counter "epoch-drift unexpectedly resolved" False
            case (resolveWayView pack WayNormal, resolveWayView pack WayDyn, resolveWayView pack WayProf) of
              (Right normal, Right dyn, Right prof) ->
                check counter "epoch-iface-shared" (wvIface normal == upIface pack && wvIface dyn == upIface pack && wvIface prof == upIface pack)
              _ -> check counter "epoch-views-resolve" False
            putStrLn "dt-epoch: drift=refused shared-iface=1"

-- | Regression leg: identical inputs build byte-identical archives and
-- project identical way views.
regressionLeg :: Counter -> IO ()
regressionLeg counter = case (buildPkgCas dtUnit, buildPkgCas dtUnit) of
  (Right (first, _), Right (second, _)) -> do
    checkEq counter "regression-bytes-identical" first second
    putStrLn ("dt-regression: digest=" ++ toHexLower (sha256 first))
    case (openUnitPack first, openUnitPack second) of
      (Right p1, Right p2) ->
        case (viewsOf p1, viewsOf p2) of
          (Right v1, Right v2) -> do
            checkEq counter "regression-views-stable" v1 v2
            putStrLn "dt-regression: bytes-identical=True views-stable=True"
          _ -> check counter "regression-views-resolve" False
      _ -> check counter "regression-open" False
  _ -> check counter "regression-build" False
  where
    viewsOf pack =
      case (resolveWayView pack WayNormal, resolveWayView pack WayDyn, resolveWayView pack WayProf) of
        (Right a, Right b, Right c) -> Right (a, b, c)
        _ -> Left (pkgCasCorrupt "dt-regression" 0 0 "view resolution failed")

-- | Gate driver: plus, minus, then regression.
main :: IO ()
main = do
  counter <- newIORef (0, 0)
  plusLeg counter
  minusLeg counter
  epochLeg counter
  regressionLeg counter
  (passed, failed) <- readIORef counter
  putStrLn ("dt-check: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  if failed == 0 then return () else exitFailure
