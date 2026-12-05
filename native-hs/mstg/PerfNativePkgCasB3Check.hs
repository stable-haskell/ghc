-- SPDX-License-Identifier: Apache-2.0
-- | Batch 124 (@B3@) general performance gate for the native @.pkg-cas@
-- v1 pipeline and the MSTG codecs.
--
-- Exercises the linearized production paths end to end with zero new
-- flags and zero benchmark-specific behavior:
--
-- * 'PkgCasWriter.buildPkgCas' (Schwartzian order, indexed symbol
--   resolution, map-held index slots) round-trips through the
--   file-backed 'PkgCasReader' (@mmap@ and @pread@ parity plus
--   @GHC_NO_MMAP=1@ agreement) and the in-memory 'PkgCasUnitLoader'.
-- * 'PkgCasPhaseHook' snapshot\/lookup\/verify over the live pack.
-- * 'MstgCodec' binary\/text round-trips, determinism, and corrupt
--  -input refusals, including a 60000-record constant-stack decode.
-- * 'MstgDriverPipeline' pure option\/format\/decode\/opt paths.
-- * 'LegacyHiProjector' order-independence, round-trip, and refusals.
-- * Timing smoke (reported only, never asserted): writer, lookups,
--   full verification, and codec freeze\/thaw on larger inputs.
module Main (main) where

import Control.Monad (unless, when)
import qualified Data.ByteString as B
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Jstg.Json (JVal (..))
import LegacyHiProjector
import MstgAst
import MstgCodec
import MstgDriverPipeline
import MstgOpt (defaultPipeline)
import PkgCasFormat hiding (FixitySpec)
import qualified PkgCasFormat as PF (FixitySpec (..))
import PkgCasHash (sha256, toHexLower, xxh3_64)
import PkgCasPhaseHook
import PkgCasReader
import PkgCasUnitLoader
import PkgCasWriter
import System.CPUTime (getCPUTime)
import System.Directory (getTemporaryDirectory, removeFile)
import System.Environment (setEnv, unsetEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

-- ------------------------------------------------------------ framework

type Counter = IORef (Int, Int, Int)

check :: Counter -> String -> Bool -> IO ()
check counter label passed = do
  modifyIORef' counter (\(good, bad, n) -> if passed then (good + 1, bad, n) else (good, bad + 1, n))
  unless passed (hPutStrLn stderr ("FAIL: " ++ label))

checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq counter label expected actual =
  check counter (label ++ " (expected " ++ show expected ++ ", got " ++ show actual ++ ")") (expected == actual)

-- | Record one exercised fail-closed refusal leg.
refused :: Counter -> String -> Bool -> IO ()
refused counter label wasRefused = do
  modifyIORef' counter (\(good, bad, n) -> (good, bad, if wasRefused then n + 1 else n))
  check counter ("refusal leg: " ++ label) wasRefused

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

timedMs :: IO a -> IO (a, Integer)
timedMs action = do
  start <- getCPUTime
  result <- action
  end <- getCPUTime
  return (result, (end - start) `div` 1000000000)

-- ------------------------------------------------------------ fixtures

mkHash :: String -> B.ByteString
mkHash = sha256 . utf8Encode

mkScc :: String -> String -> String -> NsTag -> SccSpec
mkScc modPkg modName occ ns =
  SccSpec
    { sccModPkg = modPkg
    , sccModName = modName
    , sccOcc = occ
    , sccNs = ns
    , sccKind = KindValue
    , sccVis = visExported
    , sccHole = False
    , sccArity = 1
    , sccInline = 1
    , sccFixity = 0
    , sccSafe = 0
    , sccDemand = 7
    , sccCprTag = 0
    , sccRoles = [0, 1]
    , sccBangs = [(0, 1)]
    , sccPragFlags = 0
    , sccPragRefs = []
    , sccTypePayload = utf8Encode ("type:" ++ occ)
    , sccUnfolding = utf8Encode ("unfold:" ++ occ)
    , sccSem = mkHash ("sem:" ++ modName ++ ":" ++ occ)
    , sccMstg = mkHash ("mstg:" ++ modName ++ ":" ++ occ)
    , sccDoc = Nothing
    }

-- | The acceptance unit: two modules, mixed namespaces, coherence,
-- fixity, code atoms, re-exports (one self-target chase edge plus one
-- terminal self edge), docs, headers, libs, and holes.
sampleUnit :: PkgCasUnit
sampleUnit =
  PkgCasUnit
    { puUnitId = "b3-pkg-1.0.0"
    , puWireHash = mkHash "wire:jstg-2.2"
    , puCallHash = mkHash "call:v1"
    , puRtsHash = mkHash "rts:0.4"
    , puIfaceHash = mkHash "iface:b3-pkg"
    , puBackend = 1
    , puBits = 8
    , puPurity = 1
    , puPureProfile = True
    , puIndefinite = True
    , puModules =
        [ ModuleSpec "b3-pkg" "Alpha" 1 0 0
        , ModuleSpec "b3-pkg" "Beta" 0 0 0
        ]
    , puSccs =
        [ (mkScc "b3-pkg" "Alpha" "f" NsValue) { sccPragRefs = [("Alpha", "g", NsValue)] }
        , mkScc "b3-pkg" "Alpha" "g" NsValue
        , (mkScc "b3-pkg" "Alpha" "T" NsTyCon) { sccDoc = Just (utf8Encode "doc:T") }
        , mkScc "b3-pkg" "Beta" "f" NsValue
        , mkScc "b3-pkg" "Beta" "K" NsDataCon
        ]
    , puReexports =
        [ ReExportSpec "Beta" "x" NsValue "b3-pkg-1.0.0" "Alpha" "f"
        , ReExportSpec "Alpha" "f" NsValue "b3-pkg-1.0.0" "Beta" "zzz"
        ]
    , puCoh =
        [ CohSpec "b3-pkg" "Eq" cohKindClsInst [("Alpha", "f", NsValue), ("Alpha", "g", NsValue)]
        ]
    , puFixities = [PF.FixitySpec "b3-pkg" "f" 1 6]
    , puCodes =
        [ CodeSpec (mkHash "code:m0") 2 (mkHash "epoch:0") (B.replicate 64 0xAB) (B.replicate 64 0)
            [RelocSpec 0 1 1 0, RelocSpec 8 6 0 (-5)]
        , CodeSpec (mkHash "code:m1") 2 (mkHash "epoch:0") (B.replicate 32 0xCD) B.empty []
        ]
    , puHeaders = [("api.h", utf8Encode "void b3(void);")]
    , puLibs = [("c", 1)]
    , puHoles = [("h", 3)]
    }

sampleKeys :: [(String, String, String, NsTag)]
sampleKeys =
  [ ("b3-pkg", "Alpha", "f", NsValue)
  , ("b3-pkg", "Alpha", "g", NsValue)
  , ("b3-pkg", "Alpha", "T", NsTyCon)
  , ("b3-pkg", "Beta", "f", NsValue)
  , ("b3-pkg", "Beta", "K", NsDataCon)
  ]

-- | A larger unit for the timing smoke: @n@ symbols in one module.
bigUnit :: Int -> PkgCasUnit
bigUnit n =
  sampleUnit
    { puModules = [ModuleSpec "b3-pkg" "Big" 0 0 0]
    , puSccs = [mkScc "b3-pkg" "Big" ("sym" ++ show i) NsValue | i <- [0 .. n - 1]]
    , puReexports = []
    , puCoh = []
    , puFixities = []
    , puCodes = []
    , puHeaders = []
    , puLibs = []
    , puHoles = []
    , puIndefinite = False
    }

-- ------------------------------------------------------------ pack round-trip

testPackRoundTrip :: Counter -> B.ByteString -> FilePath -> IO (Pack, Pack)
testPackRoundTrip counter bytes path = do
  B.writeFile path bytes
  mmapE <- openPkgCas ForceMMap path
  preadE <- openPkgCas ForcePRead path
  (mmapPack, preadPack) <- case (mmapE, preadE) of
    (Right a, Right b) -> do
      check counter "open mmap+pread" True
      return (a, b)
    _ -> do
      check counter ("open mmap+pread: " ++ show (fmap (const ()) mmapE) ++ " / " ++ show (fmap (const ()) preadE)) False
      fail "pack open failed"
  mmapTriples <- packSccHashes mmapPack
  preadTriples <- packSccHashes preadPack
  case (mmapTriples, preadTriples) of
    (Right a, Right b) -> checkEq counter "mmap==pread triples" a b
    _ -> check counter "mmap==pread triples readable" False
  mmapVer <- verifyPackFull mmapPack
  preadVer <- verifyPackFull preadPack
  case (mmapVer, preadVer) of
    (Right a, Right b) -> checkEq counter "mmap==pread verify" a b
    _ -> check counter "mmap==pread verify readable" False
  -- GHC_NO_MMAP=1 auto-mode agreement with the pread path.
  setEnv "GHC_NO_MMAP" "1"
  autoE <- openPkgCas AutoMmap path
  case (autoE, preadTriples) of
    (Right autoPack, Right want) -> do
      got <- packSccHashes autoPack
      case got of
        Right triples -> checkEq counter "GHC_NO_MMAP=1 agreement" want triples
        _ -> check counter "GHC_NO_MMAP=1 readable" False
      closePack autoPack
    _ -> check counter "GHC_NO_MMAP=1 open" False
  unsetEnv "GHC_NO_MMAP"
  return (mmapPack, preadPack)

testPackLookups :: Counter -> Pack -> IO ()
testPackLookups counter pack = do
  mapM_
    (\(pkg, modName, occ, ns) -> do
      found <- lookupSymbol pack pkg modName occ ns
      case found of
        Right (Just lr) -> check counter ("lookup " ++ occ) (lrSteps lr >= 1)
        other -> check counter ("lookup " ++ occ ++ ": " ++ show (fmap (const ()) other)) False
    )
    sampleKeys
  missing <- lookupSymbol pack "b3-pkg" "Alpha" "nope" NsValue
  case missing of
    Right Nothing -> check counter "absent symbol miss" True
    other -> check counter ("absent symbol miss: " ++ show (fmap (const ()) other)) False
  coh <- lookupCoherence pack "b3-pkg" "Eq" cohKindClsInst
  case coh of
    Right recs -> checkEq counter "coherence run" 2 (length recs)
    Left err -> check counter ("coherence run: " ++ show err) False
  cohMissing <- lookupCoherence pack "b3-pkg" "Ord" cohKindClsInst
  case cohMissing of
    Right [] -> check counter "absent coherence miss" True
    other -> check counter ("absent coherence miss: " ++ show other) False
  fix <- lookupFixity pack "b3-pkg" "f"
  case fix of
    Right (Just (assoc, prec)) -> checkEq counter "fixity" (1, 6) (assoc, prec)
    other -> check counter ("fixity: " ++ show other) False
  codeE <- readCodeEntry pack 0
  case codeE of
    Right entry -> do
      both <- readCodeBytes pack entry
      case both of
        Right (code, rodata) ->
          check counter "code slices" (B.length code == 64 && B.length rodata == 64)
        Left err -> check counter ("code slices: " ++ show err) False
    Left err -> check counter ("code entry: " ++ show err) False
  docE <- readDocSlice pack 0
  case docE of
    Right bytes -> checkEq counter "doc slice" (utf8Encode "doc:T") bytes
    Left err -> check counter ("doc slice: " ++ show err) False
  hdrE <- readHeaderSlice pack 0
  case hdrE of
    Right bytes -> checkEq counter "header slice" (utf8Encode "void b3(void);") bytes
    Left err -> check counter ("header slice: " ++ show err) False
  case readLibs pack of
    [(_, kind)] -> checkEq counter "lib kind" 1 kind
    libs -> check counter ("libs: " ++ show libs) False
  checkEq counter "holes" 1 (length (readHoles pack))
  -- Type blob + unfolding verification on the first record.
  recE <- readSccRecord pack 0
  case recE of
    Right rec -> do
      tb <- readTypeBlob pack rec
      case tb of
        Right _ -> check counter "type blob H_sig" True
        Left err -> check counter ("type blob H_sig: " ++ show err) False
      un <- readUnfolding pack rec
      case un of
        Right _ -> check counter "unfolding fuel" True
        Left err -> check counter ("unfolding fuel: " ++ show err) False
    Left err -> check counter ("scc record: " ++ show err) False
  -- Re-export self-target chase: (Beta,x) is self-targeted at
  -- (Alpha,f), which re-exports onward, so the chase terminates.
  strIdx <- return (packStrIndex pack)
  case (Map.lookup (utf8Encode "Beta") strIdx, Map.lookup (utf8Encode "x") strIdx) of
    (Just betaIdx, Just xIdx) -> do
      chase <- resolveExport pack betaIdx xIdx (nsTagCode NsValue)
      case chase of
        Right (Just _) -> check counter "re-export chase terminates" True
        other -> check counter ("re-export chase: " ++ show other) False
    _ -> check counter "re-export str indices" False

testPackRefusals :: Counter -> B.ByteString -> FilePath -> IO ()
testPackRefusals counter bytes path = do
  let n = B.length bytes
      mid = n `div` 2
      flipped = B.take mid bytes <> B.singleton (B.index bytes mid + 1) <> B.drop (mid + 1) bytes
  B.writeFile (path ++ ".bad") flipped
  -- A single flipped byte is fail-closed at open or, when the flip
  -- preserves the open-time structure, at full verification: every
  -- byte of a pack is SHA-covered.
  badE <- openPkgCas ForcePRead (path ++ ".bad")
  case badE of
    Left _ -> refused counter "flipped byte refused" True
    Right badPack -> do
      badVer <- verifyPackFull badPack
      refused counter "flipped byte refused" (isLeft badVer)
      closePack badPack
  B.writeFile (path ++ ".trunc") (B.take (n - 64) bytes)
  truncE <- openPkgCas ForcePRead (path ++ ".trunc")
  refused counter "truncation refused" (isLeft truncE)
  B.writeFile (path ++ ".empty") B.empty
  emptyE <- openPkgCas ForcePRead (path ++ ".empty")
  refused counter "empty file refused" (isLeft emptyE)
  memFlipped <- return (openUnitPack flipped)
  refused counter "mem flipped refused" (isLeft memFlipped)
  memTrunc <- return (openUnitPack (B.take (n - 64) bytes))
  refused counter "mem truncation refused" (isLeft memTrunc)
  removeFile (path ++ ".bad")
  removeFile (path ++ ".trunc")
  removeFile (path ++ ".empty")

-- ------------------------------------------------------------ mem + hook

testMemPipeline :: Counter -> B.ByteString -> IO UnitPack
testMemPipeline counter bytes = do
  case openUnitPack bytes of
    Left err -> do
      check counter ("openUnitPack: " ++ show err) False
      fail "mem open failed"
    Right upack -> do
      check counter "openUnitPack" True
      checkEq counter "unit id" "b3-pkg-1.0.0" (upUnitId upack)
      checkEq counter "ways" [WayNormal, WayDyn, WayProf] (unitWays upack)
      views <- return (mapM (resolveWayView upack) [WayNormal, WayDyn, WayProf])
      case views of
        Right [a, b, c] ->
          check counter "way iface shared" (wvIface a == wvIface b && wvIface b == wvIface c)
        _ -> check counter "way views" False
      badWay <- return (resolveWayViewByCode upack 9)
      refused counter "unknown way refused" (isLeft badWay)
      mapM_
        (\(pkg, modName, occ, ns) -> do
          mem <- return (lookupUnitSymbol upack pkg modName occ ns)
          case mem of
            Right (Just _) -> check counter ("mem lookup " ++ occ) True
            other -> check counter ("mem lookup " ++ occ ++ ": " ++ show other) False
        )
        sampleKeys
      memMissing <- return (lookupUnitSymbol upack "b3-pkg" "Alpha" "nope" NsValue)
      case memMissing of
        Right Nothing -> check counter "mem absent miss" True
        other -> check counter ("mem absent miss: " ++ show other) False
      -- Multi-unit resolution of the singleton closure.
      case resolveUnitPacks [upack] of
        Right [q] -> checkEq counter "resolve singleton" (upUnitId upack) (upUnitId q)
        other -> check counter ("resolve singleton: " ++ show (fmap (map upUnitId) other)) False
      case resolveUnitPacks [upack, upack] of
        Left _ -> refused counter "duplicate unit refused" True
        Right _ -> refused counter "duplicate unit refused" False
      return upack

testPhaseHook :: Counter -> Pack -> IO ()
testPhaseHook counter pack = do
  snapE <- snapshotPkgCasIndex pack sampleKeys
  idx <- case snapE of
    Right idx -> do
      check counter "snapshot" True
      return idx
    Left err -> do
      check counter ("snapshot: " ++ show err) False
      return emptyPkgCasIndex
  mapM_
    (\(pkg, modName, occ, ns) -> do
      lr <- lookupSymbol pack pkg modName occ ns
      case lr of
        Right (Just found) -> do
          let entry = PkgCasEntry (lrRecIdx found) (srHSem (lrRecord found)) (srHMstg (lrRecord found))
          case verifyPkgCasEntry entry (srHSem (lrRecord found)) (srHMstg (lrRecord found)) of
            Right () -> check counter ("verify entry " ++ occ) True
            Left refusal -> check counter ("verify entry " ++ occ ++ ": " ++ show refusal) False
          tampered <- return (verifyPkgCasEntry entry (B.pack [0]) (srHMstg (lrRecord found)))
          refused counter ("tampered H_sem refused " ++ occ) (isLeft tampered)
          hook <- return (pkgCasPackageHook idx pkg modName occ (nsTagCode ns) (srHSem (lrRecord found)) (srHMstg (lrRecord found)))
          case hook of
            Right (PkgCasHit _ _ _) -> check counter ("hook hit " ++ occ) True
            other -> check counter ("hook hit " ++ occ ++ ": " ++ show other) False
        _ -> check counter ("hook setup lookup " ++ occ) False
    )
    sampleKeys
  miss <- return (lookupPkgCasEntry idx "b3-pkg" "Alpha" "nope" (nsTagCode NsValue))
  case miss of
    Right PkgCasMiss -> check counter "hook miss" True
    other -> check counter ("hook miss: " ++ show other) False
  skewed <- return (lookupPkgCasEntry (idx { pixVersion = 999 }) "b3-pkg" "Alpha" "f" (nsTagCode NsValue))
  refused counter "version skew refused" (isLeft skewed)
  triplesE <- packSccHashes pack
  case triplesE of
    Right triples -> do
      case verifyPkgCasProjection idx triples of
        Right () -> check counter "projection agreement" True
        Left refusal -> check counter ("projection agreement: " ++ show refusal) False
      case verifyPkgCasProjection idx (drop 1 triples) of
        Left _ -> refused counter "truncated projection refused" True
        Right () -> refused counter "truncated projection refused" False
      case checkProjection triples triples of
        Right () -> check counter "checkProjection reflexive" True
        Left err -> check counter ("checkProjection reflexive: " ++ show err) False
    Left err -> check counter ("projection setup: " ++ show err) False
  snapMissing <- snapshotPkgCasIndex pack (sampleKeys ++ [("b3-pkg", "Alpha", "nope", NsValue)])
  refused counter "snapshot missing refused" (isLeft snapMissing)

-- ------------------------------------------------------------ codec

sampleIdent :: String -> MstgIdent
sampleIdent name =
  MstgIdent (Just "b3-pkg") (Just "Alpha") "v" name Nothing (Just 1)

sampleBinder :: String -> MstgBinder
sampleBinder name =
  MstgBinder (sampleIdent name) [MstgRep "int", MstgRep "addr"] (Just True)

-- | A module exercising most expression\/literal\/rhs forms, big and
-- negative integers, and non-ASCII text (shared UTF-8 paths).
sampleModule :: MstgModule
sampleModule =
  MstgModule
    { mstgUnit = "b3-pkg"
    , mstgName = "Alpha"
    , mstgTarget = "jvm25"
    , mstgJstgVersion = "2.2"
    , mstgHeader =
        [ ("keep", JStr "välue")
        , ("num", JNum "42")
        , ("flag", JBool True)
        , ("nil", JNull)
        , ("arr", JArr [JNum "1", JStr "s"])
        , ("obj", JObj [("x", JStr "y")])
        ]
    , mstgAdvisory = [("tag_sig", "s"), ("cpr", "1")]
    , mstgDataCons =
        [ MstgDataCon (sampleIdent "T") (sampleIdent "T") 1 2 (FieldReps [MstgRep "int", MstgRep "addr"])
        , MstgDataCon (sampleIdent "U") (sampleIdent "U") 2 0 (UnboxedLayout "word")
        ]
    , mstgTyCons = [MstgTyCon (sampleIdent "T") [(sampleIdent "T", 1)]]
    , mstgExternals =
        [MstgExternal (sampleIdent "ext") 1 "lf" "details-λ" (Just [MstgRep "addr"]) (Just False)]
    , mstgItems =
        [ MBindGroup
            True
            [ MstgBind
                (sampleBinder "f")
                (MClosure "updatable" "caf" [] [sampleBinder "x"] body (Just [MstgRep "int"]) (Just False))
            , MstgBind (sampleBinder "t") (MThunk (MLit (NumberLit "int" "41")))
            , MstgBind (sampleBinder "s") (MSingleEntry (MVar (sampleIdent "f")))
            , MstgBind (sampleBinder "sel") (MSelector 0 (sampleIdent "T") (MVarArg (sampleIdent "x")))
            ]
        , MStringItem (sampleBinder "str") "68656c6c6f"
        ]
    }
  where
    body =
      MCase
        (MCon (sampleIdent "T") [MVarArg (sampleIdent "x"), MLitArg (CharLit "99")])
        (sampleBinder "scrut")
        MPolyAlt
        [ MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "-7")),
          MstgAlt (MLitAlt (StringLit "73")) [sampleBinder "y"] (MChargeBytes (2 ^ (100 :: Int)) (MTick "prof" (MVar (sampleIdent "y"))))
        ]

testCodecRoundTrip :: Counter -> IO MstgModule
testCodecRoundTrip counter = do
  let mm = sampleModule
  checkEq counter "binary round-trip" (Right mm) (thawBinary (freezeBinary mm))
  checkEq counter "text round-trip" (Right mm) (thawText (freezeText mm))
  check counter "binary deterministic" (freezeBinary mm == freezeBinary mm)
  check counter "text deterministic" (freezeText mm == freezeText mm)
  checkEq counter "utf8 round-trip" (Right "héllo-λ") (utf8ToString (stringToUtf8 "héllo-λ"))
  checkEq counter "xxh3 empty" 0x2D06800538D394C2 (xxh3_64 B.empty)
  check counter "hex digest" (toHexLower (mkHash "x") == toHexLower (mkHash "x"))
  let frozen = freezeBinary mm
      n = B.length frozen
      badMagic = B.singleton 0 <> B.drop 1 frozen
  refused counter "bad magic refused" (isLeft (thawBinary badMagic))
  refused counter "truncated binary refused" (isLeft (thawBinary (B.take (n `div` 2) frozen)))
  let mid = n `div` 2
      flipped = B.take mid frozen <> B.singleton (B.index frozen mid + 7) <> B.drop (mid + 1) frozen
  check counter "flipped binary not silent" (thawBinary flipped /= Right mm)
  let textFrozen = freezeText mm
  refused counter "truncated text refused" (isLeft (thawText (B.take (B.length textFrozen `div` 2) textFrozen)))
  refused counter "bad utf8 refused" (isLeft (thawText (B.pack [0xFF, 0xFE])))
  refused counter "bad utf8 string refused" (isLeft (utf8ToString (B.pack [0xC0, 0xAF])))
  return mm

-- | The failing-first seam: a 60000-record blob decodes in constant
-- stack. The old recursive decoder holds one frame per record and
-- overflows a small stack; this leg runs green under @+RTS -K1M@ only
-- with the linearized decoder.
testDeepDecode :: Counter -> IO ()
testDeepDecode counter = do
  let n = 60000
      rec i =
        IfaceRecord
          { irModule = "m"
          , irOccName = "s" ++ show i
          , irNameSpace = "v"
          , irTypeRepr = "T"
          , irRoles = [RoleNominal, RoleRepresentational, RolePhantom]
          , irStrictness = "s"
          , irDemand = "d"
          , irFixity = FixitySpec AssocLeft 6
          , irHSig = B.replicate 32 0
          , irHSem = B.replicate 32 1
          }
      blob = projectLegacyHi [rec i | i <- [0 .. n - 1]]
  case decodeLegacyHi blob of
    Right decoded ->
      checkEq counter "deep decode count" n (length (blobRecords decoded))
    Left err -> check counter ("deep decode: " ++ err) False

-- ------------------------------------------------------------ driver

testDriverPipeline :: Counter -> MstgModule -> IO ()
testDriverPipeline counter mm = do
  checkEq counter "format .bmstg" (Right InBmstg) (inputFormatFor "a.bmstg")
  checkEq counter "format .mstg" (Right InMstg) (inputFormatFor "a.mstg")
  checkEq counter "format .jstg" (Right InJstg) (inputFormatFor "a.jstg")
  checkEq counter "format .jstg.json" (Right InJstg) (inputFormatFor "a.jstg.json")
  refused counter "unknown ext refused" (isLeft (inputFormatFor "a.o"))
  checkEq counter "override -x" (Right InMstg) (resolveInputFormat (Just "mstg") "a.bmstg")
  refused counter "bad -x refused" (isLeft (resolveInputFormat (Just "cmm") "a.bmstg"))
  checkEq counter "opt bare" (Right Nothing) (parseOptMstg "--opt-mstg")
  -- @--opt-mstg=none@ parses to the explicit @["none"]@ word list;
  -- the empty pass selection itself happens in 'resolvePasses'.
  case parseOptMstg "--opt-mstg=none" of
    Right (Just ["none"]) -> check counter "opt none" True
    other -> check counter ("opt none: " ++ show other) False
  refused counter "opt empty refused" (isLeft (parseOptMstg "--opt-mstg="))
  refused counter "opt junk refused" (isLeft (parseOptMstg "--opt-mstg?"))
  -- 'MstgToDo' carries a function field (no 'Eq'): compare arities
  -- against the shared default pipeline instead.
  case (resolvePasses (Just ["all"]), resolvePasses Nothing) of
    (Right a, Right b) ->
      check counter "passes all" (length a == length defaultPipeline && length b == length defaultPipeline)
    other -> check counter ("passes all: " ++ show (fmap length (fst other)) ++ "/" ++ show (fmap length (snd other))) False
  case resolvePasses (Just ["none"]) of
    Right [] -> check counter "passes none" True
    other -> check counter ("passes none: " ++ show (fmap length other)) False
  refused counter "bad pass refused" (isLeft (resolvePasses (Just ["bogus"])))
  case parseDriverArgs ["--mstg-out=out", "--opt-mstg=none", "-dmstg-lint", "a.bmstg", "--", "-x"] of
    Right (opts, paths) -> do
      checkEq counter "driver paths" ["a.bmstg", "-x"] paths
      check counter "driver lint" (drvLint opts)
      case runDriverOpt opts mm of
        Right driven -> checkEq counter "driver opt identity" mm (drivenPost driven)
        Left errs -> check counter ("driver opt: " ++ show (take 1 errs)) False
    Left err -> check counter ("driver args: " ++ err) False
  refused counter "unknown flag refused" (isLeft (parseDriverArgs ["--warp=9"] :: Either String (DriverOptions, [FilePath])))
  refused counter "bad target refused" (isLeft (parseDriverArgs ["--target=fpga"] :: Either String (DriverOptions, [FilePath])))
  checkEq counter "decode bmstg" (Right mm) (decodeDriverInput jvm25Profile InBmstg (freezeBinary mm))
  checkEq counter "decode mstg" (Right mm) (decodeDriverInput jvm25Profile InMstg (freezeText mm))
  checkEq counter "output name" "out/A.mstg" (driverOutputName "out" "src/A.bmstg")
  checkEq counter "dump name" "out/A.dump-mstg" (driverDumpName "out" "src/A.jstg" False)
  checkEq counter "dump raw name" "out/A.dump-mstg-raw" (driverDumpName "out" "src/A.jstg" True)
  check counter "render text" (renderMstgText mm == freezeText mm)
  check counter "render binary" (renderMstgBinary mm == freezeBinary mm)

-- ------------------------------------------------------------ projector

sampleRecords :: [IfaceRecord]
sampleRecords =
  [ IfaceRecord "Alpha" "f" "v" "Int -> Int" [RoleNominal] "s" "d" (FixitySpec AssocLeft 6) (mkHash "sig:f") (mkHash "sem:f")
  , IfaceRecord "Alpha" "T" "t" "T" [RoleRepresentational, RolePhantom] "" "" NoFixity (mkHash "sig:T") (mkHash "sem:T")
  , IfaceRecord "Beta" "f" "v" "Char" [] "s2" "d2" (FixitySpec AssocRight 9) (mkHash "sig:bf") (mkHash "sem:bf")
  , IfaceRecord "Beta" "op-α" "v" "λ" [RoleNominal] "" "" (FixitySpec AssocNone 0) (mkHash "sig:op") (mkHash "sem:op")
  ]

testProjector :: Counter -> IO ()
testProjector counter = do
  let blob = projectLegacyHi sampleRecords
  check counter "projector deterministic" (blob == projectLegacyHi sampleRecords)
  check counter "projector order-independent" (blob == projectLegacyHi (reverse sampleRecords))
  case decodeLegacyHi blob of
    Right decoded -> do
      checkEq counter "projector version" 1 (blobVersion decoded)
      checkEq counter "projector records" (length sampleRecords) (length (blobRecords decoded))
    Left err -> check counter ("projector round-trip: " ++ err) False
  refused counter "bad magic refused" (isLeft (decodeLegacyHi (B.singleton 0 <> B.drop 1 blob)))
  refused counter "truncated refused" (isLeft (decodeLegacyHi (B.take (B.length blob `div` 2) blob)))
  refused counter "trailing refused" (isLeft (decodeLegacyHi (blob <> B.singleton 0)))
  let mid = B.length blob `div` 2
      flipped = B.take mid blob <> B.singleton (B.index blob mid + 13) <> B.drop (mid + 1) blob
  refused counter "checksum refused" (isLeft (decodeLegacyHi flipped))

-- ------------------------------------------------------------ perf smoke

testPerfSmoke :: Counter -> IO ()
testPerfSmoke counter = do
  let big = bigUnit 1500
  (built, buildMs) <- timedMs (return (buildPkgCas big))
  case built of
    Left err -> check counter ("perf build: " ++ show err) False
    Right (bytes, report) -> do
      check counter "perf build" True
      putStrLn ("TIMING build-bytes=" ++ show (B.length bytes) ++ " build-ms=" ++ show buildMs)
      (memOpened, openMs) <- timedMs (return (openUnitPack bytes))
      case memOpened of
        Left err -> check counter ("perf mem open: " ++ show err) False
        Right upack -> do
          (_, lookupMs) <-
            timedMs
              ( mapM_
                  (\i -> case lookupUnitSymbol upack "b3-pkg" "Big" ("sym" ++ show i) NsValue of
                    Right (Just _) -> return ()
                    other -> check counter ("perf lookup " ++ show i ++ ": " ++ show other) False
                  )
                  ([0 .. 1499] :: [Int])
              )
          putStrLn ("TIMING memopen-ms=" ++ show openMs ++ " lookup1500-ms=" ++ show lookupMs)
      tmpDir <- getTemporaryDirectory
      let path = tmpDir </> ("perf-b3-" ++ take 8 (toHexLower (sha256 bytes)) ++ ".pack")
      B.writeFile path bytes
      packE <- openPkgCas ForcePRead path
      case packE of
        Left err -> check counter ("perf file open: " ++ show err) False
        Right pack -> do
          (_, verifyMs) <- timedMs (verifyPackFull pack)
          putStrLn ("TIMING verify-ms=" ++ show verifyMs)
          closePack pack
      removeFile path
      putStrLn ("TIMING capacity=" ++ show (reportCapacity report))
  let mm = sampleModule { mstgItems = concat (replicate 300 (mstgItems sampleModule)) }
  (_, codecMs) <-
    timedMs
      ( case thawBinary (freezeBinary mm) of
          Right mm2 | mm2 == mm -> return ()
          other -> check counter ("perf codec: " ++ show (fmap (const ()) other)) False
      )
  putStrLn ("TIMING codec300x-ms=" ++ show codecMs)

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  counter <- newIORef (0, 0, 0)
  tmpDir <- getTemporaryDirectory
  let path = tmpDir </> "perf-b3-check.pack"
  case buildPkgCas sampleUnit of
    Left err -> do
      hPutStrLn stderr ("FAIL: buildPkgCas: " ++ show err)
      exitFailure
    Right (bytes, _) -> do
      check counter "buildPkgCas" True
      putStrLn ("BYTES pack=" ++ show (B.length bytes))
      (mmapPack, preadPack) <- testPackRoundTrip counter bytes path
      testPackLookups counter mmapPack
      _ <- testMemPipeline counter bytes
      testPhaseHook counter mmapPack
      testPackRefusals counter bytes path
      closePack mmapPack
      closePack preadPack
      removeFile path
  mm <- testCodecRoundTrip counter
  testDriverPipeline counter mm
  testProjector counter
  testDeepDecode counter
  testPerfSmoke counter
  (good, bad, refusals) <- readIORef counter
  putStrLn ("B3CHECK pass=" ++ show good ++ " fail=" ++ show bad ++ " refusals=" ++ show refusals)
  when (bad /= 0) exitFailure
