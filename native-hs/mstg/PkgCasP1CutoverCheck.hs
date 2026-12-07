-- SPDX-License-Identifier: Apache-2.0
-- | Slice 6 gate for the zero-@\/tmp@ @PATH=""@-safe in-memory @.pkg-cas@
-- pipeline and prebuilt unit loader (@WO-P1@).
--
-- The gate builds four prebuilt unit archives (@base@, @ghc-prim@,
-- @bytestring@, @user-app@) with 'PkgCasWriter.buildPkgCas', opens them
-- purely from memory with 'openUnitPack', resolves the multi-unit closure
-- with 'resolveUnitPacks', and probes symbols with 'lookupUnitSymbol'.
-- It performs no filesystem I\/O beyond writing its report to stdout: no
-- @\/tmp@ staging, no external processes, so it runs green with @PATH=""@
-- and a read-only or unwritable @TMPDIR@.
--
-- Legs (mirrored by @tests\/foundation\/test_pkgcas_p1_cutover_triad.py@):
--
-- * @+@: end-to-end multi-unit lookup plus dependency-first resolution;
-- * @-@: corrupt magic, truncation, SHA-256 payload bit-flip, cyclic,
--   missing-provider, and ABI-skew inputs all fail closed;
-- * regression: identical inputs build byte-identical archives and yield
--   the identical resolution order (also across permuted input order).
module Main (main) where

import qualified Data.ByteString as B
import Data.Bits (xor)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Word (Word32)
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

-- | Shared ABI tags across the Slice 6 closure.
abiWireH, abiCallH, abiRtsH :: B.ByteString
abiWireH = mkHash "wire:jstg-2.2"
abiCallH = mkHash "call:v1"
abiRtsH = mkHash "rts:0.4"

-- | One interface symbol in a unit.
mkScc :: String -> String -> String -> NsTag -> SccSpec
mkScc pkg modName occ ns =
  SccSpec
    { sccModPkg = pkg
    , sccModName = modName
    , sccOcc = occ
    , sccNs = ns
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
    , sccSem = mkHash ("sem:" ++ pkg ++ modName ++ occ)
    , sccMstg = mkHash ("mstg:" ++ pkg ++ modName ++ occ)
    , sccDoc = Nothing
    }

-- | Minimal valid unit: one module family, shared ABI, no cold sections.
mkUnit :: String -> String -> String -> [String] -> [ReExportSpec] -> PkgCasUnit
mkUnit uid pkg modName occs reexports =
  PkgCasUnit
    { puUnitId = uid
    , puWireHash = abiWireH
    , puCallHash = abiCallH
    , puRtsHash = abiRtsH
    , puIfaceHash = mkHash ("iface:" ++ uid)
    , puBackend = 1
    , puBits = 8
    , puPurity = 1
    , puPureProfile = False
    , puIndefinite = False
    , puModules = [ModuleSpec pkg modName 1 0 0]
    , puSccs = [mkScc pkg modName occ NsValue | occ <- occs]
    , puReexports = reexports
    , puCoh = []
    , puFixities = []
    , puCodes = []
    , puHeaders = []
    , puLibs = []
    , puHoles = []
    }

-- | The Slice 6 closure: three leaf providers plus one user unit that
-- re-exports one symbol from each provider.
baseUnit, primUnit, bsUnit, userUnit :: PkgCasUnit
baseUnit = mkUnit "base-4.18.0" "base" "Prelude" ["map", "foldr"] []
primUnit = mkUnit "ghc-prim-0.11.0" "ghc-prim" "GHC.Prim" ["seq"] []
bsUnit = mkUnit "bytestring-0.12.0" "bytestring" "Data.ByteString" ["pack"] []
userUnit =
  mkUnit "user-app-1.0.0" "user-app" "Main" ["app"]
    [ ReExportSpec "Main" "baseMap" NsValue "base-4.18.0" "Prelude" "map"
    , ReExportSpec "Main" "primSeq" NsValue "ghc-prim-0.11.0" "GHC.Prim" "seq"
    , ReExportSpec "Main" "bsPack" NsValue "bytestring-0.12.0" "Data.ByteString" "pack"
    ]

-- | Expected deterministic resolution order: dependencies first,
-- lexicographic tie-break, user unit last.
expectedOrder :: [String]
expectedOrder = ["base-4.18.0", "bytestring-0.12.0", "ghc-prim-0.11.0", "user-app-1.0.0"]

-- | Build all four closure units to their exact pack bytes.
buildClosure :: Either PkgCasError [(String, B.ByteString)]
buildClosure = mapM buildOne [baseUnit, primUnit, bsUnit, userUnit]
  where
    buildOne u = case buildPkgCas u of
      Left err -> Left err
      Right (bytes, _) -> Right (puUnitId u, bytes)

-- | Open every resident image; all four must verify.
openClosure :: [(String, B.ByteString)] -> Either PkgCasError [UnitPack]
openClosure = mapM (openUnitPack . snd)

-- | @+@ leg: end-to-end multi-unit lookup plus dependency-first
-- resolution, entirely in memory.
plusLeg :: Counter -> IO ()
plusLeg counter = case buildClosure of
  Left err -> check counter ("plus-build " ++ show err) False
  Right images -> case openClosure images of
    Left err -> check counter ("plus-open " ++ show err) False
    Right packs -> do
      checkEq counter "plus-pack-count" 4 (length packs)
      case resolveUnitPacks packs of
        Left err -> check counter ("plus-resolve " ++ show err) False
        Right ordered -> do
          let order = map upUnitId ordered
          checkEq counter "plus-resolve-order" expectedOrder order
          putStrLn ("p1-plus: open=4 resolve-order=" ++ joinComma order)
          checkLookups counter ordered
  where
    joinComma [] = ""
    joinComma [x] = x
    joinComma (x : xs) = x ++ "," ++ joinComma xs

-- | Look up one pinned symbol per provider unit plus the user entry
-- point, and one provably-absent occurrence.
checkLookups :: Counter -> [UnitPack] -> IO ()
checkLookups counter ordered = do
  let byUid = [(upUnitId p, p) | p <- ordered]
      find uid = case [p | (u, p) <- byUid, u == uid] of
        [p] -> Right p
        _ -> Left (pkgCasCorrupt "p1-plus" 0 0 ("unit missing: " ++ uid))
  case (find "base-4.18.0", find "ghc-prim-0.11.0", find "bytestring-0.12.0", find "user-app-1.0.0") of
    (Right base, Right prim, Right bs, Right user) -> do
      checkHit counter base "base" "Prelude" "map"
      checkHit counter prim "ghc-prim" "GHC.Prim" "seq"
      checkHit counter bs "bytestring" "Data.ByteString" "pack"
      checkHit counter user "user-app" "Main" "app"
      case lookupUnitSymbol base "base" "Prelude" "no-such-symbol" NsValue of
        Right Nothing -> check counter "plus-absent-miss" True
        Right (Just r) -> check counter ("plus-absent-hit " ++ show r) False
        Left err -> check counter ("plus-absent-error " ++ show err) False
      putStrLn "p1-plus: lookup-hit=4 lookup-miss=1"
    _ -> check counter "plus-units-missing" False
  where
    checkHit c pack pkg modName occ =
      case lookupUnitSymbol pack pkg modName occ NsValue of
        Right (Just _) -> check c ("plus-hit-" ++ occ) True
        Right Nothing -> check c ("plus-hit-miss-" ++ occ) False
        Left err -> check c ("plus-hit-error-" ++ occ ++ " " ++ show err) False

-- | Replace the byte at an offset (offsets are validated by the caller).
patchByte :: B.ByteString -> Int -> Word32 -> B.ByteString
patchByte bs off val =
  case B.splitAt off bs of
    (pre, rest) -> case B.uncons rest of
      Nothing -> bs
      Just (_, post) -> pre `B.append` B.cons (fromIntegral val) post

-- | Flip the low bit of the byte at an offset.
flipByte :: B.ByteString -> Int -> B.ByteString
flipByte bs off =
  case B.splitAt off bs of
    (pre, rest) -> case B.uncons rest of
      Nothing -> bs
      Just (w, post) -> pre `B.append` B.cons (w `xor` 1) post

-- | A cyclic two-unit closure: @cyc-a@ and @cyc-b@ re-export each other.
cycA, cycB :: PkgCasUnit
cycA =
  mkUnit "cyc-a-1" "cyc-a" "A" ["x"]
    [ReExportSpec "A" "y" NsValue "cyc-b-1" "B" "y"]
cycB =
  mkUnit "cyc-b-1" "cyc-b" "B" ["y"]
    [ReExportSpec "B" "x" NsValue "cyc-a-1" "A" "x"]

-- | A unit depending on a provider that is never loaded.
ghostUser :: PkgCasUnit
ghostUser =
  mkUnit "ghost-user-1" "ghost-user" "G" ["g"]
    [ReExportSpec "G" "h" NsValue "ghost-9.9.9" "Ghost" "h"]

-- | A well-formed unit stamped with a skewed ABI tag.
skewUnit :: PkgCasUnit
skewUnit =
  (mkUnit "skew-1" "skew" "S" ["s"] [])
    { puWireHash = mkHash "wire:other-abi" }

-- | Full INV-COMP-008 epoch matrix: one well-formed variant per drifted
-- cache-key component. Every variant must miss deterministically at
-- resolution, never reusing a stale shard.
-- See Note [PkgCas Epoch Drift Cache Miss] in PkgCasUnitLoader.
epochVariants :: [(String, PkgCasUnit -> PkgCasUnit)]
epochVariants =
  [ ("wire", \u -> u { puWireHash = mkHash "wire:other-abi" })
  , ("call", \u -> u { puCallHash = mkHash "call:other-abi" })
  , ("rts", \u -> u { puRtsHash = mkHash "rts:other-abi" })
  , ("backend", \u -> u { puBackend = 2 })
  , ("bits", \u -> u { puBits = 4 })
  , ("purity", \u -> u { puPurity = 2 })
  ]

-- | @-@ leg: every corrupt or out-of-contract input fails closed with a
-- 'Left' (no crash, no hang: all checks are pure and probe-bounded).
minusLeg :: Counter -> IO ()
minusLeg counter = case buildPkgCas baseUnit of
  Left err -> check counter ("minus-build " ++ show err) False
  Right (good, _) -> do
    checkRefused counter "minus-magic" (openUnitPack (patchByte good 0 0x00))
    checkRefused counter "minus-trunc-1" (openUnitPack (B.take (B.length good - 1) good))
    checkRefused counter "minus-trunc-0" (openUnitPack (B.take 0 good))
    if B.length good > 200
      then checkRefused counter "minus-bitflip-200" (openUnitPack (flipByte good 200))
      else check counter "minus-bitflip-range" False
    checkCycle counter
    checkGhost counter
    checkSkew counter
    putStrLn "p1-minus: magic=refused trunc=refused bitflip=refused cycle=refused missing=refused abi=refused"
  where
    checkRefused c label result = case result of
      Left _ -> check c label True
      Right _ -> check c (label ++ " unexpectedly accepted") False

-- | The cyclic closure must fail closed at resolution, not hang.
checkCycle :: Counter -> IO ()
checkCycle counter =
  case (buildPkgCas cycA, buildPkgCas cycB) of
    (Right (aBytes, _), Right (bBytes, _)) ->
      case (openUnitPack aBytes, openUnitPack bBytes) of
        (Right a, Right b) -> case resolveUnitPacks [a, b] of
          Left _ -> check counter "minus-cycle" True
          Right _ -> check counter "minus-cycle unexpectedly resolved" False
        _ -> check counter "minus-cycle-open" False
    _ -> check counter "minus-cycle-build" False

-- | A dependency on an unloaded provider must fail closed.
checkGhost :: Counter -> IO ()
checkGhost counter =
  case (buildPkgCas ghostUser, buildPkgCas baseUnit) of
    (Right (gBytes, _), Right (bBytes, _)) ->
      case (openUnitPack gBytes, openUnitPack bBytes) of
        (Right g, Right b) -> case resolveUnitPacks [g, b] of
          Left _ -> check counter "minus-missing" True
          Right _ -> check counter "minus-missing unexpectedly resolved" False
        _ -> check counter "minus-missing-open" False
    _ -> check counter "minus-missing-build" False

-- | An ABI-skewed unit must fail closed at resolution.
checkSkew :: Counter -> IO ()
checkSkew counter =
  case (buildPkgCas skewUnit, buildPkgCas baseUnit) of
    (Right (sBytes, _), Right (bBytes, _)) ->
      case (openUnitPack sBytes, openUnitPack bBytes) of
        (Right s, Right b) -> case resolveUnitPacks [s, b] of
          Left err ->
            check counter "minus-abi" ("epoch drift" `isInfixOf` pceReason err)
          Right _ -> check counter "minus-abi unexpectedly resolved" False
        _ -> check counter "minus-abi-open" False
    _ -> check counter "minus-abi-build" False

-- | Epoch matrix leg: every drifted INV-COMP-008 component (plus the
-- CAS-schema tag via 'epochMismatch') is a deterministic cache miss
-- with an attributed @"epoch drift"@ diagnostic, never a stale reuse.
-- See Note [PkgCas Epoch Drift Cache Miss] in PkgCasUnitLoader.
epochLeg :: Counter -> IO ()
epochLeg counter = case buildPkgCas baseUnit of
  Left err -> check counter ("epoch-build " ++ show err) False
  Right (goodBytes, _) -> case openUnitPack goodBytes of
    Left err -> check counter ("epoch-open " ++ show err) False
    Right good -> do
      mapM_ (checkVariant good) epochVariants
      check counter "epoch-schema-names-field" (epochMismatch (upAbi good) ((upAbi good) { abiCasSchema = mkHash "pkg-cas-schema:other" }) == Just "cas-schema")
      check counter "epoch-same" (sameEpoch (upAbi good) (upAbi good))
      putStrLn "p1-epoch: wire=refused call=refused rts=refused backend=refused bits=refused purity=refused schema=refused"
  where
    checkVariant good (field, skew) =
      let unit = (skew (mkUnit "skew-epoch" "skew" "S" ["s"] [])) { puUnitId = "skew-" ++ field }
       in case buildPkgCas unit of
            Left err -> check counter ("epoch-build-" ++ field ++ " " ++ show err) False
            Right (badBytes, _) -> case openUnitPack badBytes of
              Left err -> check counter ("epoch-open-" ++ field ++ " " ++ show err) False
              Right bad -> do
                check counter ("epoch-names-" ++ field) (epochMismatch (upAbi good) (upAbi bad) == Just field)
                case resolveUnitPacks [good, bad] of
                  Left err2 ->
                    check counter ("epoch-" ++ field) (("epoch drift: " ++ field) `isInfixOf` pceReason err2)
                  Right _ -> check counter ("epoch-" ++ field ++ " unexpectedly resolved") False

-- | Regression leg: identical inputs build byte-identical archives and
-- yield the identical resolution order, including across permuted input
-- order.
regressionLeg :: Counter -> IO ()
regressionLeg counter = case (buildPkgCas userUnit, buildPkgCas userUnit) of
  (Right (first, _), Right (second, _)) -> do
    checkEq counter "regression-bytes-identical" first second
    putStrLn ("p1-regression: digest=" ++ toHexLower (sha256 first))
    case buildClosure of
      Left err -> check counter ("regression-build " ++ show err) False
      Right images -> case openClosure images of
        Left err -> check counter ("regression-open " ++ show err) False
        Right packs -> do
          let orderOf ps = case resolveUnitPacks ps of
                Left err -> Left err
                Right ordered -> Right (map upUnitId ordered)
          case (orderOf packs, orderOf (reverse packs)) of
            (Right o1, Right o2) -> do
              checkEq counter "regression-order" expectedOrder o1
              checkEq counter "regression-order-permuted" o1 o2
              putStrLn "p1-regression: bytes-identical=True order-stable=True"
            (Left err, _) -> check counter ("regression-resolve " ++ show err) False
            (_, Left err) -> check counter ("regression-resolve-permuted " ++ show err) False
  _ -> check counter "regression-build" False

-- | Gate driver: plus, minus, epoch matrix, then regression.
main :: IO ()
main = do
  counter <- newIORef (0, 0)
  plusLeg counter
  minusLeg counter
  epochLeg counter
  regressionLeg counter
  (passed, failed) <- readIORef counter
  putStrLn ("p1-cutover-check: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  if failed == 0 then return () else exitFailure
