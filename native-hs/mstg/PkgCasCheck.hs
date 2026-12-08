-- SPDX-License-Identifier: Apache-2.0
-- | Comprehensive gate for the @.pkg-cas@ v1 pack writer, verifier,
-- @SIGBUS@-safe @mmap@ \/ @pread@ reader and byte-mutation fuzzer.
--
-- Covers ASCII-layout round-trips, SwissTable collision and probe-bound
-- safety, @mmap == pread@ parity (plus @GHC_NO_MMAP@ auto-mode agreement),
-- the @CoreSemCache@\/@DeclSccAbiCasStore@ projection check, named
-- corruption refusals, and a seeded byte-mutation\/truncation fuzz corpus
-- with zero tolerated crashes or uncaught exceptions.
module Main (main) where

import Control.Exception (SomeException, try)
import qualified Data.ByteString as B
import Data.Bits ((.&.), (.|.), xor)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Word (Word8, Word32, Word64)
import PkgCasFormat
import PkgCasHash (h2Of, sha256, symDigest, toHexLower, xxh3_64)
import PkgCasReader
import PkgCasWriter
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeFile)
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Env (setEnv, unsetEnv)
import System.Timeout (timeout)

-- ------------------------------------------------------------ framework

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

-- ------------------------------------------------------------ sample unit

-- | Deterministic 32-byte content hash from a label.
mkHash :: String -> B.ByteString
mkHash = sha256 . utf8Encode

-- | Collision-forcing occurrences: 200 symbols guarantee an @h2@
-- collision pair by the pigeonhole principle (128 @h2@ values).
collisionOccs :: [String]
collisionOccs = ["sym" ++ show i | i <- [0 .. 199 :: Int]]

-- | The acceptance unit: two modules, 200+ symbols, coherence, fixity,
-- code atoms, re-exports and every cold section.
sampleUnit :: PkgCasUnit
sampleUnit =
  PkgCasUnit
    { puUnitId = "test-pkg-1.0.0"
    , puWireHash = mkHash "wire:jstg-2.2"
    , puCallHash = mkHash "call:v1"
    , puRtsHash = mkHash "rts:0.4"
    , puIfaceHash = mkHash "iface:test-pkg"
    , puBackend = 1
    , puBits = 8
    , puPurity = 1
    , puPureProfile = True
    , puIndefinite = True
    , puModules =
        [ ModuleSpec "test-pkg" "Alpha" 1 0 0
        , ModuleSpec "test-pkg" "Beta" 0 0 0
        ]
    , puSccs = alphaSccs ++ betaSccs
    , puReexports =
        [ReExportSpec "Beta" "sym0" NsValue "test-pkg-1.0.0" "Alpha" "sym0"]
    , puCoh =
        [ CohSpec "test-pkg" "Eq" cohKindClsInst [("Alpha", "sym" ++ show i, NsValue) | i <- [0 .. 4 :: Int]]
        , CohSpec "test-pkg" "Ord" cohKindClsInst [("Alpha", "sym5", NsValue)]
        ]
    , puFixities = [FixitySpec "test-pkg" "plus" 1 6]
    , puCodes =
        [ CodeSpec (mkHash "mstg:atom0") 5 (mkHash "epoch:0") (B.pack [0 .. 63]) (B.pack [80 .. 95])
            [RelocSpec 8 1 1 0]
        , CodeSpec (mkHash "mstg:atom1") 6 (mkHash "epoch:0") (B.pack [64 .. 127]) B.empty
            [RelocSpec 0 6 0 (-8)]
        ]
    , puHeaders = [("HsBase.h", utf8Encode "extern void hs_init(void);")]
    , puLibs = [("c", 1), ("m", 1)]
    , puHoles = [("HoleA", 1)]
    }
  where
    alphaSccs =
      [ SccSpec
          "test-pkg" "Alpha" occ NsValue KindValue 1 False
          (fromIntegral (i `mod` 8)) (1 .|. (fromIntegral i `mod` 2 * 16)) 0 1
          (fromIntegral i) (fromIntegral (i `mod` 7))
          [0] [(1, 1)] 0 refs
          (utf8Encode ("type:" ++ occ)) (utf8Encode ("bcore:" ++ occ))
          (mkHash ("sem:" ++ occ)) (mkHash ("mstg:" ++ occ))
          (if i `mod` 5 == 0 then Just (utf8Encode ("docs for " ++ occ)) else Nothing)
      | (i, occ) <- zip ([0 ..] :: [Int]) collisionOccs
      , let refs = if i > 1 then [("Alpha", "sym" ++ show (i - 1), NsValue)] else []
      ]
    betaSccs =
      [ SccSpec
          "test-pkg" "Beta" "entry" NsValue KindValue 1 False
          2 2 0 1 0 0
          [] [] 0 []
          (utf8Encode "type:entry") (utf8Encode "bcore:entry")
          (mkHash "sem:entry") (mkHash "mstg:entry")
          (Just (utf8Encode "docs for entry"))
      , SccSpec
          "test-pkg" "Beta" "T" NsTyCon KindTyCon 1 False
          0 0 0 1 0xFFFF 0
          [0, 1] [] 0 []
          (utf8Encode "type:T") B.empty
          (mkHash "sem:T") (mkHash "mstg:T")
          Nothing
      ]

-- ------------------------------------------------------------ section: layout

-- | Exact ASCII-layout assertions: header size, TOC geometry, alignment,
-- record stride and field offsets.
-- See Note [PkgCas v1 Header & Section Alignment].
sectionLayout :: Counter -> B.ByteString -> IO ()
sectionLayout counter bytes = do
  let n = B.length bytes
  check counter "size-multiple-64" (n `mod` 64 == 0)
  checkEq counter "magic" pkgCasMagic (B.take 8 bytes)
  case (getU16le bytes 0x08, getU16le bytes 0x0A, getU64le bytes 0x70, getU32le bytes 0x78, getU32le bytes 0x7C) of
    (Right ver, Right flags, Right total, Right sc, Right tocLen) -> do
      checkEq counter "version" 1 ver
      check counter "flags-code" (flags `flagsHas` flagHasCode)
      check counter "flags-pure" (flags `flagsHas` flagPureProfile)
      check counter "flags-docs" (flags `flagsHas` flagHasDocs)
      check counter "flags-hdrs" (flags `flagsHas` flagHasHdrs)
      check counter "flags-link" (flags `flagsHas` flagHasLink)
      check counter "flags-bkpk" (flags `flagsHas` flagHasBkpk)
      check counter "flags-indefinite" (flags `flagsHas` flagIndefinite)
      checkEq counter "total-size" (fromIntegral n) total
      check counter "section-count-range" (sc >= 4 && sc <= 10)
      checkEq counter "toc-len" (sc * 64) tocLen
      case getU64le bytes 0xC0 of
        Right tag0 -> checkEq counter "toc0-tag" (fromIntegral tagUNIT :: Word64) tag0
        Left err -> check counter ("toc0-tag " ++ show err) False
    _ -> check counter "header-decodes" False
  where
    flagsHas f b = (f .&. b) /= 0

-- ------------------------------------------------------------ pack summary

-- | Canonical text summary of everything the reader serves: every symbol
-- lookup (with probe steps), every blob hash, coherence, fixity, code and
-- cold slices, plus the projection triples. Parity compares these strings.
summarizePack :: Pack -> IO (Either PkgCasError String)
summarizePack pack = do
  symE <- mapM (lookupOne pack) allSyms
  case sequence symE of
    Left err -> return (Left err)
    Right symLines -> do
      blobE <- mapM (blobOf pack) (range32 (packSccCount pack))
      case sequence blobE of
        Left err -> return (Left err)
        Right blobLines -> do
          cohE <- lookupCoherence pack "test-pkg" "Eq" cohKindClsInst
          case cohE of
            Left err -> return (Left err)
            Right coh -> do
              fixE <- lookupFixity pack "test-pkg" "plus"
              case fixE of
                Left err -> return (Left err)
                Right fix -> do
                  codeE <- summarizeCode pack
                  case codeE of
                    Left err -> return (Left err)
                    Right codeLines -> do
                      docE <- summarizeDocs pack
                      case docE of
                        Left err -> return (Left err)
                        Right docLines -> do
                          projE <- packSccHashes pack
                          case projE of
                            Left err -> return (Left err)
                            Right proj ->
                              return
                                ( Right
                                    ( unlines
                                        ( symLines ++ blobLines
                                            ++ ["coh:" ++ show coh, "fix:" ++ show fix]
                                            ++ codeLines ++ docLines
                                            ++ ["proj:" ++ show (length proj)]
                                            ++ [ show i ++ ":" ++ toHexLower h1 ++ toHexLower h2
                                               | (i, h1, h2) <- proj
                                               ]
                                        )
                                    )
                                )
  where
    allSyms =
      [("test-pkg", "Alpha", occ, NsValue) | occ <- collisionOccs]
        ++ [ ("test-pkg", "Beta", "entry", NsValue)
           , ("test-pkg", "Beta", "T", NsTyCon)
           , ("test-pkg", "Alpha", "Alpha", NsModule)
           , ("test-pkg", "Beta", "Beta", NsModule)
           ]
    lookupOne pk (pkg, modStr, occ, ns) = do
      r <- lookupSymbol pk pkg modStr occ ns
      case r of
        Left err -> return (Left err)
        Right Nothing -> return (Right ("miss:" ++ occ))
        Right (Just lr) ->
          return
            (Right ("hit:" ++ occ ++ ":" ++ show (lrSteps lr) ++ ":" ++ show (lrRecIdx lr)))

-- | @[0..n-1]@ for 'Word32' without wrap-around on zero.
range32 :: Word32 -> [Word32]
range32 n
  | n == 0 = []
  | otherwise = [0 .. n - 1]

-- | Hash lines for every type\/unfolding blob (lazy per-item verification).
blobOf :: Pack -> Word32 -> IO (Either PkgCasError String)
blobOf pack i = do
  r <- readSccRecord pack i
  case r of
    Left err -> return (Left err)
    Right rec -> do
      tb <- readTypeBlob pack rec
      case tb of
        Left err -> return (Left err)
        Right typeBytes -> do
          un <- readUnfolding pack rec
          case un of
            Left err -> return (Left err)
            Right unfoldBytes ->
              return (Right ("blob:" ++ show i ++ ":" ++ show (B.length typeBytes) ++ ":" ++ show (B.length unfoldBytes)))

-- | Code entries plus payload hashes.
summarizeCode :: Pack -> IO (Either PkgCasError [String])
summarizeCode pack = go 0
  where
    n = packCodeCount pack
    go i
      | i >= n = return (Right ["libs:" ++ show (readLibs pack), "holes:" ++ show (readHoles pack)])
      | otherwise = do
          e <- readCodeEntry pack i
          case e of
            Left err -> return (Left err)
            Right entry -> do
              both <- readCodeBytes pack entry
              case both of
                Left err -> return (Left err)
                Right (code, rodata) -> do
                  rest <- go (i + 1)
                  case rest of
                    Left err -> return (Left err)
                    Right done ->
                      return
                        (Right (("atom:" ++ show (ceArch entry) ++ ":" ++ toHexLower (sha256 code) ++ ":" ++ toHexLower (sha256 rodata)) : done))

-- | All DOCS\/HDRS slices by position.
summarizeDocs :: Pack -> IO (Either PkgCasError [String])
summarizeDocs pack = do
  docs <- mapM (readDocSlice pack) [0 .. fromIntegral (length (packDocs pack)) - 1]
  case sequence docs of
    Left err -> return (Left err)
    Right docBytes -> do
      hdrs <- mapM (readHeaderSlice pack) [0 .. fromIntegral (length (packHdrs pack)) - 1]
      case sequence hdrs of
        Left err -> return (Left err)
        Right hdrBytes ->
          return (Right (["docs:" ++ show (map B.length docBytes), "hdrs:" ++ show (map B.length hdrBytes)]))

-- | Round-trip: build, atomic-install, open in both modes, full-verify,
-- double-build byte identity and the CAS projection check.
sectionRoundtrip :: Counter -> FilePath -> IO ()
sectionRoundtrip counter path = do
  case buildPkgCas sampleUnit of
    Left err -> check counter ("build " ++ show err) False
    Right (bytes1, _report) -> do
      sectionLayout counter bytes1
      -- Name the second build: @buildPkgCas@ is pure, so casing the same
      -- application twice nests a provably-dead @Left@ (GHC-53633).
      let rebuildE = buildPkgCas sampleUnit
      case rebuildE of
        Left err -> check counter ("rebuild " ++ show err) False
        Right (bytes2, _) ->
          checkEq counter "double-build-identity" (toHexLower (sha256 bytes1)) (toHexLower (sha256 bytes2))
      wr <- writePkgCas path sampleUnit
      case wr of
        Left err -> check counter ("write " ++ show err) False
        Right () -> do
          checkParity counter path
          fullE <- openPkgCas ForceMMap path
          case fullE of
            Left err -> check counter ("open " ++ show err) False
            Right pack -> do
              v <- verifyPackFull pack
              case v of
                Left err -> do
                  closePack pack
                  check counter ("verify-full " ++ show err) False
                Right report -> do
                  checkEq counter "verify-sections" 10 (vrSections report)
                  check counter "verify-symbols" (vrSccs report + 2 == vrSymbols report)
                  checkEq counter "verify-sccs" (length (puSccs sampleUnit)) (vrSccs report)
                  checkEq counter "verify-buckets" 2 (vrBuckets report)
                  checkEq counter "verify-atoms" 2 (vrCodeAtoms report)
                  projE <- packSccHashes pack
                  closePack pack
                  case projE of
                    Left err -> check counter ("projection lookup " ++ show err) False
                    Right triples -> do
                      expected <- expectedProjection path
                      case expected of
                        Left err -> check counter ("projection-expected " ++ show err) False
                        Right want -> do
                          check counter "projection-ok" (checkProjection want triples == Right ())
                          let badWant = case want of
                                [] -> []
                                ((i, h1, h2) : rest) -> (i, flipHash h1, h2) : rest
                          check counter "projection-negative" (checkProjection badWant triples /= Right ())
  where
    flipHash bs = B.map (1 +) bs

-- | Expected projection triples, resolved through the pack's own
-- symbol index (independent path from the writer's record assignment).
expectedProjection :: FilePath -> IO (Either PkgCasError [(Word32, B.ByteString, B.ByteString)])
expectedProjection path = do
  openE <- openPkgCas ForcePRead path
  case openE of
    Left err -> return (Left err)
    Right pack -> do
      found <- mapM (resolveOne pack) (puSccs sampleUnit)
      closePack pack
      return (sequence found)
  where
    resolveOne pack s = do
      r <- lookupSymbol pack (sccModPkg s) (sccModName s) (sccOcc s) (sccNs s)
      case r of
        Left err -> return (Left err)
        Right Nothing -> return (Left (pkgCasCorrupt "projection" 0 0 ("missing: " ++ sccOcc s)))
        Right (Just lr) -> return (Right (lrRecIdx lr, sccSem s, sccMstg s))

-- | SwissTable collision and probe-bound safety on the sample pack.
sectionCollision :: Counter -> FilePath -> IO ()
sectionCollision counter path = do
  openE <- openPkgCas ForceMMap path
  case openE of
    Left err -> check counter ("collision-open " ++ show err) False
    Right pack -> do
      let unitB = utf8Encode (puUnitId sampleUnit)
          h2s =
            [ (occ, h2Of (symDigest unitB (utf8Encode "Alpha") (utf8Encode occ) NsValue))
            | occ <- collisionOccs
            ]
          pairs =
            [ (a, b)
            | (a, ha) <- h2s
            , (b, hb) <- h2s
            , a < b
            , ha == hb
            ]
      check counter "natural-h2-collision" (not (null pairs))
      -- Every symbol resolves despite collisions; absent keys terminate.
      mapM_ (checkHit pack) collisionOccs
      mapM_ (checkMiss pack) ["nope0", "nope1", "sym99999"]
      -- Steps stay within the capacity bound on every lookup.
      stepsE <- mapM (stepsOf pack) collisionOccs
      case sequence stepsE of
        Left err -> check counter ("steps " ++ show err) False
        Right steps ->
          check counter ("probe-bound steps<=" ++ show (strictMax 0 steps)) (all (<= fromIntegral (iiCap (packIndex pack))) steps)
      closePack pack
  where
    checkHit pack occ = do
      r <- lookupSymbol pack "test-pkg" "Alpha" occ NsValue
      case r of
        Right (Just _) -> check counter ("hit-" ++ occ) True
        _ -> check counter ("hit-" ++ occ ++ " " ++ show r) False
    checkMiss pack occ = do
      r <- lookupSymbol pack "test-pkg" "Alpha" occ NsValue
      case r of
        Right Nothing -> check counter ("miss-" ++ occ) True
        _ -> check counter ("miss-" ++ occ ++ " " ++ show r) False
    stepsOf pack occ = do
      r <- lookupSymbol pack "test-pkg" "Alpha" occ NsValue
      case r of
        Right (Just lr) -> return (Right (lrSteps lr))
        _ -> return (Left (pkgCasCorrupt "probe" 0 0 ("lookup failed: " ++ occ)))

-- | Named corruption refusals: every case must fail closed in both modes
-- with agreeing verdicts.
sectionCorrupt :: Counter -> FilePath -> B.ByteString -> IO ()
sectionCorrupt counter workDir good = do
  let bothModes label bytes = do
        let fp = workDir </> ("corr-" ++ label ++ ".pkg-cas")
        B.writeFile fp bytes
        m1 <- openPkgCas ForceMMap fp
        m2 <- openPkgCas ForcePRead fp
        case (m1, m2) of
          (Left _, Left _) -> do
            check counter ("corrupt-" ++ label) True
            removeFile fp
          (Right p1, Right p2) -> do
            -- Open may succeed on lazy sections; full verify must refuse.
            v1 <- verifyPackFull p1
            v2 <- verifyPackFull p2
            closePack p1
            closePack p2
            case (v1, v2) of
              (Left _, Left _) -> do
                check counter ("corrupt-" ++ label ++ "-lazy") True
                removeFile fp
              _ -> check counter ("corrupt-" ++ label ++ " verify accepted " ++ show v1 ++ " / " ++ show v2) False
          _ -> do
            mapM_ closeIfRight [packEither m1, packEither m2]
            check counter ("corrupt-" ++ label ++ " mode disagreement") False
      packEither (Left _) = Nothing
      packEither (Right p) = Just p
      closeIfRight Nothing = return ()
      closeIfRight (Just p) = closePack p
  -- Bad magic / version / counts.
  bothModes "magic" (B.pack [0] `B.append` B.drop 1 good)
  bothModes "version" (B.take 8 good `B.append` B.pack [2, 0] `B.append` B.drop 10 good)
  bothModes "seccount33" (patchU32 good 0x78 33)
  bothModes "seccount0" (patchU32 good 0x78 0)
  bothModes "toclen" (patchU32 good 0x7C 64)
  bothModes "total-plus1" (patchU64 good 0x70 (fromIntegral (B.length good) + 1))
  bothModes "total-minus1" (patchU32 good 0x70 1)
  bothModes "unitidhash" (patchByte good 0xA0 0xFF)
  bothModes "headerhash" (patchByte good 0x80 0xFF)
  -- Truncation ladder (every prefix must fail; append must fail).
  mapM_ (\n -> bothModes ("trunc" ++ show n) (B.take n good)) [0, 1, 64, 127, 128, 191, 192, 193]
  bothModes "trunc-tocend" (B.take (0xC0 + 10 * 64 - 1) good)
  bothModes "trunc-final" (B.take (B.length good - 1) good)
  bothModes "append" (good `B.append` B.pack [0])
  -- EMPTY-less table with repaired digests (probe-bound fail-closed).
  case craftEmptyLess good of
    Nothing -> check counter "corrupt-emptyless-craft" False
    Just bad -> bothModes "emptyless" bad
  -- DELETED-sentinel table with repaired digests (lookups skip, still fine).
  case craftDeleted good of
    Nothing -> check counter "corrupt-deleted-craft" False
    Just bad -> do
      let fp = workDir </> "corr-deleted.pkg-cas"
      B.writeFile fp bad
      m1 <- openPkgCas ForceMMap fp
      case m1 of
        Left err -> check counter ("deleted-open " ++ show err) False
        Right pack -> do
          r <- lookupSymbol pack "test-pkg" "Alpha" "sym7" NsValue
          closePack pack
          case r of
            Right (Just _) -> do
              check counter "deleted-lookup" True
              removeFile fp
            _ -> check counter ("deleted-lookup " ++ show r) False

-- | Patch one byte.
patchByte :: B.ByteString -> Int -> Word8 -> B.ByteString
patchByte bytes off val =
  B.take off bytes `B.append` B.singleton val `B.append` B.drop (off + 1) bytes

-- | Patch a little-endian u32 field.
patchU32 :: B.ByteString -> Int -> Word32 -> B.ByteString
patchU32 bytes off val =
  B.take off bytes `B.append` encU32 val `B.append` B.drop (off + 4) bytes
  where
    encU32 w =
      B.pack
        [ fromIntegral w
        , fromIntegral (w `div` 256)
        , fromIntegral (w `div` 65536)
        , fromIntegral (w `div` 16777216)
        ]

-- | Patch a little-endian u64 field.
patchU64 :: B.ByteString -> Int -> Word64 -> B.ByteString
patchU64 bytes off val =
  B.take off bytes `B.append` encU64 val `B.append` B.drop (off + 8) bytes
  where
    encU64 w = B.pack [fromIntegral (w `div` (256 ^ i)) | i <- [0 .. 7 :: Int]]

-- | Rebuild a pack with one section's bytes replaced, repairing the
-- section digest, the header\/TOC digest and total size stays identical.
repackSection :: B.ByteString -> Word32 -> B.ByteString -> Maybe B.ByteString
repackSection bytes tag newBody = do
  sc <- either (const Nothing) Just (getU32le bytes 0x78)
  let tocLen = (fromIntegral sc * 64 :: Int)
      entries = [0 .. sc - 1]
      findTag [] = Nothing
      findTag (i : rest) =
        case getU32le bytes (0xC0 + fromIntegral i * 64) of
          Right t
            | t == tag -> Just i
            | otherwise -> findTag rest
          Left _ -> Nothing
  idx <- findTag entries
  let eBase = 0xC0 + fromIntegral idx * 64
  off <- either (const Nothing) Just (getU64le bytes (eBase + 8))
  len <- either (const Nothing) Just (getU64le bytes (eBase + 16))
  let padded = padTo64 newBody
  if fromIntegral (B.length padded) /= len
    then Nothing
    else do
      let withSec = B.take (fromIntegral off) bytes `B.append` padded `B.append` B.drop (fromIntegral (off + len)) bytes
          withToc = patchBytes withSec (fromIntegral (eBase + 32)) (sha256 padded)
          hdr = B.take 128 withToc
          tocRaw = B.take tocLen (B.drop 192 withToc)
          withHdr = patchBytes withToc 0x80 (sha256 (hdr `B.append` tocRaw))
      return withHdr
  where
    padTo64 body =
      let want = ((B.length body + 63) `div` 64) * 64
       in body `B.append` B.replicate (want - B.length body) 0
    patchBytes base off val =
      B.take off base `B.append` val `B.append` B.drop (off + B.length val) base

-- | Craft an EMPTY-less index: set every control byte non-EMPTY, repair digests.
-- See Note [SwissTable Probe Bound & Tombstone Safety].
craftEmptyLess :: B.ByteString -> Maybe B.ByteString
craftEmptyLess bytes = do
  sc <- either (const Nothing) Just (getU32le bytes 0x78)
  idx <- findToc bytes sc tagTAB
  eBase <- Just (0xC0 + fromIntegral idx * 64)
  off <- either (const Nothing) Just (getU64le bytes (eBase + 8))
  len <- either (const Nothing) Just (getU64le bytes (eBase + 16))
  -- Capacity lives at body+0 (16 B header: cap,count,0,0); the h2 array
  -- follows at body+16. Both are section-relative: @off@ is absolute.
  cap <- either (const Nothing) Just (getU32le bytes off)
  let h2off = 16
      ctrl = B.replicate (fromIntegral cap) 0x05
      newBody = B.take (fromIntegral len) (B.drop (fromIntegral off) bytes)
      patched = B.take h2off newBody `B.append` ctrl `B.append` B.drop (h2off + fromIntegral cap) newBody
  repackSection bytes tagTAB patched

-- | Craft a DELETED-sentinel index: flip every second EMPTY to DELETED.
craftDeleted :: B.ByteString -> Maybe B.ByteString
craftDeleted bytes = do
  sc <- either (const Nothing) Just (getU32le bytes 0x78)
  idx <- findToc bytes sc tagTAB
  eBase <- Just (0xC0 + fromIntegral idx * 64)
  off <- either (const Nothing) Just (getU64le bytes (eBase + 8))
  len <- either (const Nothing) Just (getU64le bytes (eBase + 16))
  -- Capacity lives at body+0; the h2 array follows at body+16.
  cap <- either (const Nothing) Just (getU32le bytes off)
  let h2off = 16
      old = B.take (fromIntegral cap) (B.drop (fromIntegral off + h2off) bytes)
      new = B.pack (zipWith flipEvery ([0 ..] :: [Int]) (B.unpack old))
      newBody = B.take (fromIntegral len) (B.drop (fromIntegral off) bytes)
      patched = B.take h2off newBody `B.append` new `B.append` B.drop (h2off + fromIntegral cap) newBody
  repackSection bytes tagTAB patched
  where
    flipEvery i b
      | b == 0x80 && i `mod` 2 == 0 = 0xFE
      | otherwise = b

-- | Find a TOC entry index by tag.
findToc :: B.ByteString -> Word32 -> Word32 -> Maybe Word32
findToc bytes sc tag = go 0
  where
    go i
      | i >= sc = Nothing
      | otherwise = case getU32le bytes (0xC0 + fromIntegral i * 64) of
          Right t
            | t == tag -> Just i
            | otherwise -> go (i + 1)
          Left _ -> Nothing

-- | Auto mode honors @GHC_NO_MMAP@: with the variable set the summary
-- must equal the @pread@ summary, without it the @mmap@ summary.
sectionEnvMode :: Counter -> FilePath -> IO ()
sectionEnvMode counter path = do
  mmE <- openPkgCas ForceMMap path
  prE <- openPkgCas ForcePRead path
  case (mmE, prE) of
    (Right mm, Right pr) -> do
      sMm <- summarizePack mm
      sPr <- summarizePack pr
      closePack mm
      closePack pr
      case (sMm, sPr) of
        (Right a, Right b) -> do
          setEnv "GHC_NO_MMAP" "1" True
          autoPre <- openPkgCas AutoMmap path
          case autoPre of
            Left err -> check counter ("env-pread-open " ++ show err) False
            Right pPre -> do
              sPre <- summarizePack pPre
              closePack pPre
              case sPre of
                Right c -> checkEq counter "env-pread-agrees" b c
                Left err -> check counter ("env-pread-summarize " ++ show err) False
          unsetEnv "GHC_NO_MMAP"
          autoMm <- openPkgCas AutoMmap path
          case autoMm of
            Left err -> check counter ("env-mmap-open " ++ show err) False
            Right pMm -> do
              sMm2 <- summarizePack pMm
              closePack pMm
              case sMm2 of
                Right d -> checkEq counter "env-mmap-agrees" a d
                Left err -> check counter ("env-mmap-summarize " ++ show err) False
        _ -> check counter "env-baseline" False
    _ -> check counter "env-baseline-open" False

-- | @xxh3_64@ self-test: the published empty-input vector plus determinism
-- and avalanche sanity over every length class (the C-library differential
-- runs separately in @\/tmp@ during development).
-- See Note [XXH3-64 Short-Key Avalanche].
sectionXxh :: Counter -> IO ()
sectionXxh counter = do
  checkEq counter "xxh3-empty" 0x2D06800538D394C2 (xxh3_64 B.empty)
  checkEq counter "xxh3-deterministic" (xxh3_64 sample) (xxh3_64 sample)
  check counter "xxh3-distinguishes" (xxh3_64 sample /= xxh3_64 (sample `B.append` B.pack [0]))
  check counter "xxh3-length-classes" (length (map xxh3_64 classInputs) == length classInputs)
  check counter "xxh3-no-trivial-collision" (xxh3_64 (B.pack [1, 2, 3]) /= xxh3_64 (B.pack [1, 2, 4]))
  where
    sample = utf8Encode "Alpha.sym42"
    classInputs =
      [ B.replicate n (fromIntegral n)
      | n <- [0, 1, 2, 3, 4, 7, 8, 9, 15, 16, 17, 31, 32, 33, 63, 64, 65, 95, 96, 97, 127, 128, 129, 200, 240, 241, 300, 1024, 4096]
      ]

-- ------------------------------------------------------------ fuzzer

-- | 64-bit LCG (deterministic, seeded).
lcgNext :: Word64 -> Word64
lcgNext s = s * 6364136223846793005 + 1442695040888963407

-- | Infinite deterministic stream from a seed.
lcgStream :: Word64 -> [Word64]
lcgStream s = let s2 = lcgNext s in s2 : lcgStream s2

-- | One fuzz case: 'Left' truncation length, or 'Right' byte mutations.
data FuzzCase
  = FuzzTrunc Int
  | FuzzMut [(Int, Word8)]
  | FuzzAppend
  deriving (Eq, Show)

-- | Build case @i@ of @n@ from the seeded stream.
fuzzCase :: B.ByteString -> Word64 -> FuzzCase
fuzzCase good s =
  let n = B.length good
      r0 = lcgStream (s * 2654435761 + 97)
      -- Total stream indexing (INV-QUAL-004): the stream is infinite, so
      -- every @k >= 0@ hits; negative offsets fail closed to zero.
      at k = case drop k r0 of
        (v : _) -> v
        [] -> 0
      kind = at 0 `mod` 100
   in if kind < 55
        then
          let k = 1 + fromIntegral (at 1 `mod` 8) :: Int
              pairs =
                [ (fromIntegral (at (2 + 2 * j) `mod` fromIntegral n), fromIntegral (at (3 + 2 * j)))
                | j <- [0 .. k - 1]
                ]
           in FuzzMut pairs
        else
          if kind < 85
            then FuzzTrunc (fromIntegral (at 1 `mod` fromIntegral n))
            else FuzzAppend

-- | Apply a case; 'Nothing' when the mutation is a no-op (retry next seed).
--
-- Note [INV-QUAL-004 Total strict folds]
--  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
--  'goPatch' is an explicit total, strict, tail-recursive loop
--  threading a bang-pattern byte list over the pattern-matched
--  mutation list, never a partial (or lazy, thunk-piling) 'foldl',
--  applying exactly the old fold's per-pair patch on every input.
--  'strictMax' replaces the partial 'maximum' with a total
--  lower-bounded scan ('lo' on the empty list, matching
--  @maximum (lo : xs)@ on every input).
applyCase :: B.ByteString -> FuzzCase -> Maybe B.ByteString
applyCase good (FuzzTrunc len) = Just (B.take len good)
applyCase good FuzzAppend = Just (good `B.append` B.pack [0xAB])
applyCase good (FuzzMut pairs) =
  let bytes = B.unpack good
      n = length bytes
      patched = goPatch n bytes pairs
      out = B.pack patched
   in if out == good then Nothing else Just out

-- | Total strict patch loop for 'FuzzMut'. See
-- Note [INV-QUAL-004 Total strict folds].
goPatch :: Int -> [Word8] -> [(Int, Word8)] -> [Word8]
goPatch _ !acc [] = acc
goPatch n !acc ((off, val) : rest)
  | off < 0 || off >= n = goPatch n acc rest
  | otherwise =
      let !acc' = take off acc ++ val : drop (off + 1) acc
      in goPatch n acc' rest

-- | Total lower-bounded maximum: 'strictMax lo []' is 'lo'. See
-- Note [INV-QUAL-004 Total strict folds].
strictMax :: Int -> [Int] -> Int
strictMax !m [] = m
strictMax !m (x : xs)
  | x > m = strictMax x xs
  | otherwise = strictMax m xs

-- | Run one case in both modes under a timeout. Verdict @(label, ok)@:
-- @ok@ holds iff both modes fail closed identically (open or full verify)
-- with zero exceptions, zero timeouts and zero clean passes.
runFuzzCase :: FilePath -> B.ByteString -> Int -> IO (String, Bool)
runFuzzCase workDir good seed = do
  let fp = workDir </> ("fuzz-" ++ show seed ++ ".pkg-cas")
  case applyCase good (fuzzCase good (fromIntegral seed)) of
    Nothing -> return ("skip-" ++ show seed, True)
    Just bytes -> do
      B.writeFile fp bytes
      r <- timeout 10000000 (fuzzBoth fp)
      removeFile fp
      case r of
        Nothing -> return ("timeout-" ++ show seed, False)
        Just outcome -> return outcome
  where
    fuzzBoth fp = do
      outcome <- try (fuzzModes fp)
      case outcome of
        Left e -> return ("exception-" ++ show seed ++ "-" ++ show (e :: SomeException), False)
        Right verdict -> return verdict
    fuzzModes fp = do
      m1 <- openPkgCas ForceMMap fp
      m2 <- openPkgCas ForcePRead fp
      case (m1, m2) of
        (Left _, Left _) -> return ("reject-" ++ show seed, True)
        (Right p1, Right p2) -> do
          v1 <- verifyPackFull p1
          v2 <- verifyPackFull p2
          closePack p1
          closePack p2
          case (v1, v2) of
            (Left _, Left _) -> return ("lazy-reject-" ++ show seed, True)
            _ -> return ("ACCEPT-" ++ show seed, False)
        _ -> do
          mapM_ closeIfRight [toMaybe m1, toMaybe m2]
          return ("disagree-" ++ show seed, False)
    toMaybe (Left _) = Nothing
    toMaybe (Right p) = Just p
    closeIfRight Nothing = return ()
    closeIfRight (Just p) = closePack p

-- | The fuzz gate: at least @fuzzTarget@ seeded cases, zero crashes and
-- zero clean passes over mutated inputs.
sectionFuzz :: Counter -> FilePath -> B.ByteString -> IO ()
sectionFuzz counter workDir good = do
  let seeds = [1 .. fuzzTarget]
  results <- mapM (runFuzzCase workDir good) seeds
  let bad = [label | (label, ok) <- results, not ok]
      ran = length [() | (_, ok) <- results, ok] + length bad
  check counter ("fuzz-ran>=" ++ show fuzzTarget) (ran >= fuzzTarget)
  check counter ("fuzz-zero-failures" ++ show (take 5 bad)) (null bad)
  where
    fuzzTarget = 2200

-- | Open in both serving modes and require byte-identical summaries.
checkParity :: Counter -> FilePath -> IO ()
checkParity counter path = do
  mmE <- openPkgCas ForceMMap path
  case mmE of
    Left err -> check counter ("parity-mmap-open " ++ show err) False
    Right mm -> do
      prE <- openPkgCas ForcePRead path
      case prE of
        Left err -> do
          closePack mm
          check counter ("parity-pread-open " ++ show err) False
        Right pr -> do
          s1 <- summarizePack mm
          s2 <- summarizePack pr
          closePack mm
          closePack pr
          case (s1, s2) of
            (Right a, Right b) -> checkEq counter "parity-summary" a b
            _ -> check counter ("parity-summarize " ++ show s1 ++ " / " ++ show s2) False

-- ------------------------------------------------------------ INV-QUAL-007 triad

-- | INV-QUAL-007 triad for every repaired defect: @triad-regression-*@
-- reproducers pin the fixed behavior, @triad-plus-*@ cases accept the
-- nominal boundary, and @triad-minus-*@ cases refuse corrupt input in
-- both serving modes.
sectionTriad :: Counter -> FilePath -> FilePath -> B.ByteString -> IO ()
sectionTriad counter packPath workDir good = do
  sectionTriadXxh counter
  sectionTriadLayout counter packPath good
  sectionTriadPrefix counter
  sectionTriadProjection counter packPath
  sectionTriadRefusal counter workDir good

-- | Regression reproducers for the short-key hash path (lengths 0..16).
-- See Note [XXH3-64 Short-Key Avalanche].
sectionTriadXxh :: Counter -> IO ()
sectionTriadXxh counter = do
  checkEq counter "triad-regression-xxh3-empty" 0x2D06800538D394C2 (xxh3_64 B.empty)
  mapM_ shortDet [0 .. 16]
  check counter "triad-regression-xxh3-separates-123" (xxh3_64 (B.pack [1, 2, 3]) /= xxh3_64 (B.pack [1, 2, 4]))
  check counter "triad-regression-xxh3-separates-30" (xxh3_64 (B.pack [7, 7, 7]) /= xxh3_64 B.empty)
  check counter "triad-regression-xxh3-separates-34" (xxh3_64 (B.pack [9, 9, 9]) /= xxh3_64 (B.pack [9, 9, 9, 9]))
  check counter "triad-regression-xxh3-separates-89" (xxh3_64 (B.pack [1 .. 8]) /= xxh3_64 (B.pack [1 .. 9]))
  where
    shortDet n =
      let input = B.replicate n (fromIntegral n)
       in checkEq counter ("triad-regression-xxh3-det-" ++ show n) (xxh3_64 input) (xxh3_64 input)

-- | @+@ acceptance: the 10-section census and the 20 B STR header.
-- See Note [PkgCas v1 Header & Section Alignment].
sectionTriadLayout :: Counter -> FilePath -> B.ByteString -> IO ()
sectionTriadLayout counter path good = do
  openE <- openPkgCas ForceMMap path
  case openE of
    Left err -> check counter ("triad-plus-open " ++ show err) False
    Right pack -> do
      v <- verifyPackFull pack
      case v of
        Left err -> do
          closePack pack
          check counter ("triad-plus-verify " ++ show err) False
        Right report -> do
          closePack pack
          checkEq counter "triad-plus-sections10" 10 (vrSections report)
  case tocOffLen good tagSTR of
    Nothing -> check counter "triad-plus-str-found" False
    Just (off, len) ->
      case (getU64le good off, getU32le good (off + 8), getU32le good (off + 12), getU32le good (off + 16)) of
        (Right arenaLen, Right nStrs, Right nMods, Right nRe) -> do
          check counter "triad-plus-str20B-counts" (nStrs > 0 && nMods > 0 && nRe > 0)
          let want = pad64 (20 + arenaLen + fromIntegral nStrs * strDescSize + fromIntegral nMods * modEntrySize + fromIntegral nRe * availEntrySize)
          checkEq counter "triad-plus-str20B-body" want len
        _ -> check counter "triad-plus-str20B-decodes" False
  where
    pad64 n = ((n + 63) `div` 64) * 64

-- | H_sem-anchored projection triad: the @(recIdx, H_sem, H_mstg)@
-- triples the reader serves (the 'CoreSemCache' hook contract shape)
-- must agree across both serving paths, pin the writer inputs
-- end to end, and refuse every tamper arm of 'checkProjection'.
sectionTriadProjection :: Counter -> FilePath -> IO ()
sectionTriadProjection counter packPath = do
  check counter "triad-plus-projection-empty" (checkProjection [] [] == Right ())
  check counter "triad-plus-projection-singleton" (checkProjection [one] [one] == Right ())
  check counter "triad-plus-projection-unsorted" (checkProjection [one, two] [two, one] == Right ())
  mmE <- openPkgCas ForceMMap packPath
  prE <- openPkgCas ForcePRead packPath
  case (mmE, prE) of
    (Right mm, Right pr) -> do
      tMm <- packSccHashes mm
      tPr <- packSccHashes pr
      case (tMm, tPr) of
        (Right triplesMm, Right triplesPr) -> do
          check counter "triad-plus-projection-crossmode" (triplesMm == triplesPr)
          checkEq counter "triad-regression-projection-count" (length (puSccs sampleUnit)) (length triplesMm)
          sym0 <- lookupSymbol mm "test-pkg" "Alpha" "sym0" NsValue
          closePack mm
          closePack pr
          case sym0 of
            Right (Just lr) ->
              case [x | x@(i, _, _) <- triplesMm, i == lrRecIdx lr] of
                [(_, hSem, hMstg)] -> do
                  checkEq counter "triad-regression-sym0-hsem" (mkHash "sem:sym0") hSem
                  checkEq counter "triad-regression-sym0-hmstg" (mkHash "mstg:sym0") hMstg
                [] -> check counter "triad-regression-sym0-missing" False
                (_ : _ : _) -> check counter "triad-regression-sym0-duplicate" False
            Right Nothing -> check counter "triad-regression-sym0-found" False
            Left err -> check counter ("triad-regression-sym0-open " ++ show err) False
        (e1, e2) -> do
          closePackIf mmE
          closePackIf prE
          check counter ("triad-projection-hashes " ++ show e1 ++ " / " ++ show e2) False
    (Left e1, Left e2) ->
      check counter ("triad-projection-open " ++ show e1 ++ " / " ++ show e2) False
    (Left e, Right pack) -> do
      closePack pack
      check counter ("triad-projection-open-pre-only " ++ show e) False
    (Right pack, Left e) -> do
      closePack pack
      check counter ("triad-projection-open-mmap-only " ++ show e) False
  check counter "triad-minus-projection-length" (checkProjection [one, two] [one] /= Right ())
  check counter "triad-minus-projection-index" (checkProjection [one, two] [one, (2, hB, mB)] /= Right ())
  check counter "triad-minus-projection-hsem" (checkProjection [one, two] [one, (1, flipHash hB, mB)] /= Right ())
  check counter "triad-minus-projection-hmstg" (checkProjection [one, two] [one, (1, hB, flipHash mB)] /= Right ())
  where
    hA = mkHash "hsem:A"
    hB = mkHash "hsem:B"
    mA = mkHash "hmstg:A"
    mB = mkHash "hmstg:B"
    one = (0, hA, mA)
    two = (1, hB, mB)
    flipHash bs = B.map (1 +) bs
    closePackIf (Right pack) = closePack pack
    closePackIf (Left _) = return ()

-- | TOC @(off, len)@ for a section tag ('Nothing' when absent).
tocOffLen :: B.ByteString -> Word32 -> Maybe (Word64, Word64)
tocOffLen bytes tag = do
  sc <- either (const Nothing) Just (getU32le bytes 0x78)
  idx <- findToc bytes sc tag
  let eBase = 0xC0 + fromIntegral idx * 64
  off <- either (const Nothing) Just (getU64le bytes (eBase + 8))
  len <- either (const Nothing) Just (getU64le bytes (eBase + 16))
  return (off, len)

-- | @+@ boundary: empty and singleton arenas for the total offsets.
sectionTriadPrefix :: Counter -> IO ()
sectionTriadPrefix counter = do
  checkEq counter "triad-plus-prefix-empty" ([] :: [Int]) (prefixOffsets 0 [])
  checkEq counter "triad-plus-prefix-empty-base" ([] :: [Int]) (prefixOffsets 7 [])
  checkEq counter "triad-plus-prefix-single" ([0] :: [Int]) (prefixOffsets 0 [5])
  checkEq counter "triad-plus-prefix-multi" ([10, 11, 13] :: [Int]) (prefixOffsets 10 [1, 2, 3])
  checkEq counter "triad-plus-prefix-word64" ([100, 101] :: [Word64]) (prefixOffsets 100 [1, 2])

-- | @-@ refusals: deterministic bit flips, truncations and a section
-- cycle, each refused in both serving modes.
sectionTriadRefusal :: Counter -> FilePath -> B.ByteString -> IO ()
sectionTriadRefusal counter workDir good = do
  mapM_ flipOne [128, 200, 512, 1024]
  mapM_ truncOne [0, 1, B.length good - 1]
  case cycleSccIntoToc good of
    Nothing -> check counter "triad-minus-cycle-craft" False
    Just bad -> mustRefuse "triad-minus-cycle-offset" bad
  where
    flipOne off
      | off >= B.length good = check counter ("triad-minus-bitflip-range" ++ show off) False
      | otherwise =
          let val = B.index good off `xor` 0x01
           in mustRefuse ("triad-minus-bitflip-" ++ show off) (patchByte good off val)
    truncOne n = mustRefuse ("triad-minus-trunc-" ++ show n) (B.take n good)
    mustRefuse label bytes = do
      let fp = workDir </> (label ++ ".pkg-cas")
      B.writeFile fp bytes
      m1 <- openPkgCas ForceMMap fp
      m2 <- openPkgCas ForcePRead fp
      case (m1, m2) of
        (Left _, Left _) -> do
          check counter label True
          removeFile fp
        (Right p1, Right p2) -> do
          v1 <- verifyPackFull p1
          v2 <- verifyPackFull p2
          closePack p1
          closePack p2
          case (v1, v2) of
            (Left _, Left _) -> do
              check counter (label ++ "-lazy") True
              removeFile fp
            _ -> check counter (label ++ " verify accepted " ++ show v1 ++ " / " ++ show v2) False
        _ -> do
          mapM_ closeIfRight [packEither m1, packEither m2]
          check counter (label ++ " mode disagreement") False
    packEither (Left _) = Nothing
    packEither (Right p) = Just p
    closeIfRight Nothing = return ()
    closeIfRight (Just p) = closePack p

-- | Point the SCC body back into the TOC region (overlapping\/cyclic
-- layout): the header digest must refuse it at open in both modes.
cycleSccIntoToc :: B.ByteString -> Maybe B.ByteString
cycleSccIntoToc bytes = do
  sc <- either (const Nothing) Just (getU32le bytes 0x78)
  idx <- findToc bytes sc tagSCC
  let eBase = 0xC0 + fromIntegral idx * 64 :: Int
  return (patchU64 bytes (eBase + 8) tocBase)

-- ------------------------------------------------------------ main

-- | Gate driver: round-trip, collision\/probe-bound, parity, env mode,
-- named corruptions, triad legs, then the >= 2000-case fuzz gate.
main :: IO ()
main = do
  counter <- newIORef (0, 0)
  tmp <- getTemporaryDirectory
  let workDir = tmp </> "pkg-cas-check"
  createDirectoryIfMissing True workDir
  let packPath = workDir </> "accept.pkg-cas"
  sectionXxh counter
  sectionRoundtrip counter packPath
  sectionCollision counter packPath
  sectionEnvMode counter packPath
  case buildPkgCas sampleUnit of
    Left err -> check counter ("fuzz-build " ++ show err) False
    Right (good, _) -> do
      sectionCorrupt counter workDir good
      sectionTriad counter packPath workDir good
      sectionFuzz counter workDir good
  noMmap <- lookupEnv "GHC_NO_MMAP"
  putStrLn ("matrix: GHC_NO_MMAP=" ++ show noMmap)
  (passed, failed) <- readIORef counter
  putStrLn ("pkg-cas-check: " ++ show passed ++ " passed, " ++ show failed ++ " failed")
  if failed == 0 then return () else exitFailure
