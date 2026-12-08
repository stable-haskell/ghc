-- SPDX-License-Identifier: Apache-2.0
-- | Slice 9: deterministic boot-dependency-cone fingerprint ('BootConeDigest')
-- plus the lock-free multi-reader verification protocol and the
-- incremental-invalidation cone analysis over the boot-207 dependency DAG.
--
-- The cone digest reuses the 'CasBoot207' content hashes ('hSemOf' over the
-- alpha normal form, 'hMstgOf' over sorted direct-dependency hashes bound to
-- the ABI tag), so every fingerprint here is the production boot-207
-- fingerprint restricted to one transitive cone. The reader protocol is a
-- seqlock-style generation discipline: writers publish new pack images
-- behind odd\/even generation bumps and readers retry torn snapshots
-- instead of ever observing a torn image or resolving a stale pinned
-- symlink. All failures are 'Left' values; nothing here performs I\/O.
--
-- Note [PkgCas Slice 9 Boot Cone Fingerprint]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A boot cone rooted at module @m@ is the set of modules @m@ transitively
-- depends on (its 'mgDepsOf' closure). 'BootConeDigest' is the 'H_mstg'
-- entry of the cone root: 'hMstgOf' over the sorted @(module, H_sem)@
-- direct-dependency pairs and the module's own 'H_sem', computed bottom-up
-- over the cone's Kahn layers. Recomputing the cone map twice over the
-- same sources yields byte-identical digests, and any semantic edit inside
-- the cone moves the root digest while edits outside the cone leave it
-- untouched. The reverse (rebuild) cone of an edited module is the exact
-- set of transitive dependents including the module itself; the gate
-- proves it minimal by comparing 'rebuildCone' against an independent
-- oracle and against literal expected sets, and by showing every module
-- outside the leaf cone keeps its digest. Cyclic boot dependencies,
-- truncated @.pkg-cas@ index headers, digest mismatches, and version skew
-- all fail closed with an attributed 'Slice9Error'.
--
-- Note [B3 PkgCas Slices Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 linearizes this slice to @O(N log N)@: 'coneDigestMap'
-- builds one strict 'Map.Map' digest index per cone view instead of
-- a linear 'lookup' per 'coneDigestOf' call; 'cvRevIndex' builds the
-- reverse-dependency index in one pass (cons-lists finished by a
-- single 'reverse', never per-step '(++)'), so 'directDependents' is
-- one map lookup and 'rebuildCone' reuses a single index for the
-- whole traversal instead of rescanning every adjacency list per
-- visited node; 'verifySnapshot' tests digest membership against a
-- strict 'Set.Set' instead of a linear 'elem' scan. Rendered
-- digests, cone sets, verdicts, and refusals are byte-identical.
module PkgCasSlice9
  ( Slice9Error (..)
  , s9Fail
  , s9Fixture
  , s9CycleFixture
  , s9Parsed
  , ConeView (..)
  , s9BuildCone
  , coneDigestOf
  , coneMembersOf
  , directDependents
  , rebuildCone
  , SnapVerdict (..)
  , verifySnapshot
  , resolvePinned
  , s9VerifyIndex
  , s9CheckVersion
  , s9CheckTocBounds
  , s9CheckAuth
  , s9CheckSections
  , s9AbiTag
  ) where

import qualified Data.ByteString as B
import CasBoot207
  ( CorpusError (..)
  , CorpusModule (..)
  , HashHex
  , ModuleGraph (..)
  , buildGraph
  , hMstgOf
  , hSemOf
  , moduleSccs
  , parseCorpusModule
  , sccLayers
  )
import Data.List (sort, sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word64)
import PkgCasFormat
import PkgCasHash (sha256)

-- | Attributed Slice 9 failure. Every leg fails closed with one of these.
data Slice9Error = Slice9Error
  { s9Section :: !String
  , s9Off :: !Word64
  , s9Len :: !Word64
  , s9Reason :: !String
  } deriving (Eq, Show)

-- | Fail closed with an attributed error.
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint].
s9Fail :: String -> Word64 -> Word64 -> String -> Either Slice9Error a
s9Fail section off len reason =
  Left (Slice9Error section off len reason)

-- | ABI tag bound into every Slice 9 cone digest.
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint].
s9AbiTag :: String
s9AbiTag = "mstg-3.0/pkgcas-slice9/v1"

-- ------------------------------------------------------------ fixtures

-- | The 8-module synthetic boot cone. @S9Base@ plays the role of
-- @GHC.Internal.Base@: every other module transitively depends on it.
-- @S9Main@ is the leaf: nothing depends on it.
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint].
s9Fixture :: [(FilePath, String)]
s9Fixture =
  [ ( "S9Base.hs"
    , "module S9Base (mapBase) where\nmapBase :: Int -> Int\nmapBase x = x + 1\n"
    )
  , ( "S9List.hs"
    , "module S9List (mapList) where\nimport S9Base (mapBase)\nmapList :: [Int] -> [Int]\nmapList xs = [mapBase x | x <- xs]\n"
    )
  , ( "S9Maybe.hs"
    , "module S9Maybe (mapMaybe) where\nimport S9Base (mapBase)\nmapMaybe :: Maybe Int -> Maybe Int\nmapMaybe m = case m of\n  Nothing -> Nothing\n  Just x -> Just (mapBase x)\n"
    )
  , ( "S9Either.hs"
    , "module S9Either (mapEither) where\nimport S9Maybe (mapMaybe)\nmapEither :: Either Int Int -> Either Int Int\nmapEither e = case e of\n  Left x -> Left x\n  Right y -> Right (case mapMaybe (Just y) of\n    Nothing -> y\n    Just z -> z)\n"
    )
  , ( "S9Types.hs"
    , "module S9Types (boxPair) where\nimport S9Base (mapBase)\nimport S9List (mapList)\nboxPair :: Int -> [Int] -> (Int, [Int])\nboxPair a bs = (mapBase a, mapList bs)\n"
    )
  , ( "S9Prelude.hs"
    , "module S9Prelude (preludeId) where\nimport S9List (mapList)\nimport S9Maybe (mapMaybe)\nimport S9Types (boxPair)\npreludeId :: Int -> Int\npreludeId x = case mapMaybe (Just x) of\n  Nothing -> case mapList [x] of\n    [] -> case boxPair x [] of\n      (y, _) -> y\n    (y : _) -> y\n  Just y -> y\n"
    )
  , ( "S9AppLib.hs"
    , "module S9AppLib (libRun) where\nimport S9Either (mapEither)\nimport S9Types (boxPair)\nlibRun :: Int -> Int\nlibRun x = case mapEither (Right x) of\n  Left y -> y\n  Right y -> case boxPair y [y] of\n    (z, _) -> z\n"
    )
  , ( "S9Main.hs"
    , "module S9Main (main9) where\nimport S9Prelude (preludeId)\nimport S9AppLib (libRun)\nmain9 :: Int -> Int\nmain9 x = preludeId x + libRun x\n"
    )
  ]

-- | A 2-cycle fixture: boot dependencies must never be cyclic.
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint].
s9CycleFixture :: [(FilePath, String)]
s9CycleFixture =
  [ ("S9CycA.hs", "module S9CycA (a) where\nimport S9CycB (b)\na :: Int\na = b\n")
  , ("S9CycB.hs", "module S9CycB (b) where\nimport S9CycA (a)\nb :: Int\nb = a\n")
  ]

-- | Parse fixture sources; malformed sources fail closed.
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint].
s9Parsed :: [(FilePath, String)] -> Either Slice9Error [(FilePath, CorpusModule)]
s9Parsed pairs = traverseOne pairs
  where
    traverseOne [] = Right []
    traverseOne ((fp, src) : rest) = case parseCorpusModule fp src of
      Left err -> Left (corpusToError err)
      Right cm -> case traverseOne rest of
        Left bad -> Left bad
        Right cms -> Right ((fp, cm) : cms)
    corpusToError err = case err of
      CorruptNul fp ln ->
        Slice9Error "s9-parse" (fromIntegral ln) 1 ("NUL byte in " ++ fp)
      InvalidUtf8 fp ln ->
        Slice9Error "s9-parse" (fromIntegral ln) 1 ("invalid UTF-8 in " ++ fp)
      UnterminatedComment fp ln ->
        Slice9Error "s9-parse" (fromIntegral ln) 1 ("unclosed comment in " ++ fp)
      UnterminatedString fp ln ->
        Slice9Error "s9-parse" (fromIntegral ln) 1 ("unclosed literal in " ++ fp)
      MissingModuleHeader fp ->
        Slice9Error "s9-parse" 0 0 ("missing module header in " ++ fp)

-- ------------------------------------------------------------ cone view

-- | A verified dependency cone: the graph, its deterministic partition,
-- layering, and the bottom-up content hashes.
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint].
data ConeView = ConeView
  { cvGraph :: !ModuleGraph
  , cvSccs :: ![[FilePath]]
  , cvLayers :: ![[[FilePath]]]
  , cvHSem :: ![(FilePath, HashHex)]
  , cvHMstg :: ![(FilePath, HashHex)]
  }

-- | Build and verify a cone: cycles fail closed, then hashes are computed
-- bottom-up over Kahn layers.
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint].
s9BuildCone :: [(FilePath, CorpusModule)] -> Either Slice9Error ConeView
s9BuildCone parsed = do
  let mg = buildGraph parsed
      sccs = moduleSccs mg
      layers = sccLayers mg
  case filter (isCyclicScc mg) sccs of
    (bad : _) ->
      s9Fail "s9-cycle" 0 0 ("cyclic boot dependency: " ++ show bad)
    [] -> Right (ConeView mg sccs layers (hsems parsed) (hmstgs mg layers parsed))
  where
    isCyclicScc graph vs = case vs of
      [] -> False
      [v] -> v `elem` mgDepsOf graph v
      (_second : _third : _rest) -> True
    hsems pairs = [(fp, hSemOf cm) | (fp, cm) <- pairs]
    hmstgs graph layering pairs = Map.toList (goInsert Map.empty ordered)
      where
        hsemMap = Map.fromList [(fp, hSemOf cm) | (fp, cm) <- pairs]
        ordered = [fp | sccGroup <- layering, scc <- sccGroup, fp <- scc]
        -- Total strict tail recursion over the ordered member spine:
        -- the accumulator is forced at every step (the lazy left fold
        -- never forced it), byte-identical output.
        goInsert acc [] = acc
        goInsert acc (fp : rest) =
          let acc' = insertOne acc fp in acc' `seq` goInsert acc' rest
        insertOne acc fp =
          let selfH = case Map.lookup fp hsemMap of
                Just h -> h
                Nothing -> hSemOf (CorpusModule fp "" [] [])
              depPairs =
                [(mgNameOf graph d, depHash acc d) | d <- mgDepsOf graph fp]
          in Map.insert fp (hMstgOf depPairs selfH) acc
        depHash acc d = case Map.lookup d acc of
          Just h -> h
          Nothing -> case Map.lookup d hsemMap of
            Just h -> h
            Nothing -> hSemOf (CorpusModule d "" [] [])

-- | Strict digest index over one cone view: a single-pass
-- 'Map.fromList' build, so repeated 'coneDigestOf' lookups share one
-- @O(N log N)@ index instead of one linear 'lookup' each.
-- See Note [B3 PkgCas Slices Perf].
coneDigestMap :: ConeView -> Map.Map FilePath HashHex
coneDigestMap cv = Map.fromList (cvHMstg cv)

-- | Reverse-dependency index over one cone view: every module maps to
-- its direct dependents in 'mgNodes' order. Built in one strict
-- left fold with per-edge cons and one 'reverse' per key (never
-- per-step '(++)'), for @O(N + E)@ total.
-- See Note [B3 PkgCas Slices Perf].
cvRevIndex :: ConeView -> Map.Map FilePath [FilePath]
cvRevIndex cv =
  Map.map reverse (goInsert Map.empty edges)
  where
    graph = cvGraph cv
    edges = [(dep, q) | q <- mgNodes graph, dep <- mgDepsOf graph q]
    -- Total strict tail recursion over the reverse-edge spine: the
    -- accumulator is forced at every step, byte-identical output.
    goInsert acc [] = acc
    goInsert acc (edge : rest) =
      let acc' = insertOne acc edge in acc' `seq` goInsert acc' rest
    insertOne acc (dep, dependent) =
      Map.insert dep (dependent : Map.findWithDefault [] dep acc) acc

-- | The 'BootConeDigest' of one cone member, if present.
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint].
coneDigestOf :: ConeView -> FilePath -> Maybe HashHex
coneDigestOf cv fp = Map.lookup fp (coneDigestMap cv)

-- | All cone members, sorted.
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint].
coneMembersOf :: ConeView -> [FilePath]
coneMembersOf cv = sort (map fst (cvHMstg cv))

-- | Direct dependents of one module (reverse edges), sorted.
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint].
-- See Note [B3 PkgCas Slices Perf].
directDependents :: ConeView -> FilePath -> [FilePath]
directDependents cv fp =
  sort (Map.findWithDefault [] fp (cvRevIndex cv))

-- | The exact minimal transitive rebuild cone of an edited module: the
-- module itself plus every transitive dependent, sorted. Unknown modules
-- rebuild nothing.
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint].
-- See Note [B3 PkgCas Slices Perf].
rebuildCone :: ConeView -> FilePath -> [FilePath]
rebuildCone cv root
  | root `Set.member` nodeSet = sort (Set.toList (work [root] Set.empty))
  | otherwise = []
  where
    nodeSet = Set.fromList (mgNodes (cvGraph cv))
    revIdx = cvRevIndex cv
    work [] seen = seen
    work (x : xs) seen
      | x `Set.member` seen = work xs seen
      | otherwise =
          work (Map.findWithDefault [] x revIdx ++ xs) (Set.insert x seen)

-- ------------------------------------------------------------ reader protocol

-- | One lock-free snapshot read outcome.
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint].
data SnapVerdict
  = SnapTorn
  | SnapStale
  | SnapOk
  | SnapMismatch
  deriving (Eq, Show)

-- | Verify one seqlock snapshot: odd or split generations mean the writer
-- swept mid-read (retry, never consume); a pinned-link generation behind
-- the snapshot means a stale symlink resolution was avoided (retry); only
-- a stable snapshot whose payload digest is in the valid set verifies.
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint].
verifySnapshot
  :: Word64
  -> Word64
  -> Word64
  -> B.ByteString
  -> [B.ByteString]
  -> SnapVerdict
verifySnapshot gen0 gen1 linkGen payload validDigests
  | gen0 `mod` 2 == 1 = SnapTorn
  | gen1 `mod` 2 == 1 = SnapTorn
  | gen0 /= gen1 = SnapTorn
  | linkGen /= gen0 = SnapStale
  | sha256 payload `Set.member` validSet = SnapOk
  | otherwise = SnapMismatch
  where
    -- One strict 'Set.Set' build replaces the linear 'elem' scan over
    -- the valid digests (see Note [B3 PkgCas Slices Perf]).
    validSet = Set.fromList validDigests

-- | Resolve a pinned symlink generation against the installed generation:
-- a stale pin fails closed instead of serving the old image.
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint].
resolvePinned :: Word64 -> Word64 -> Either Slice9Error Word64
resolvePinned linkGen installedGen
  | linkGen == installedGen = Right installedGen
  | otherwise =
      s9Fail "s9-symlink" linkGen installedGen "stale pinned generation"

-- ------------------------------------------------------------ index checks

-- | Lift a 'PkgCasError' check into 'Slice9Error' without losing the
-- section attribution.
liftPkgCas :: Either PkgCasError a -> Either Slice9Error a
liftPkgCas result = case result of
  Right a -> Right a
  Left err ->
    Left (Slice9Error (pceSection err) (pceOff err) (pceLen err) (pceReason err))

-- | Reject a wrong @.pkg-cas@ version before touching any index bytes.
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint].
s9CheckVersion :: B.ByteString -> Either Slice9Error ()
s9CheckVersion bytes = do
  liftPkgCas (checkRange "s9-version" total 0 headerSize)
  ver <- liftPkgCas (getU16le bytes 0x08)
  if ver == pkgCasVersion
    then Right ()
    else s9Fail "s9-version" 0x08 2 "version skew: unsupported .pkg-cas version"
  where
    total = fromIntegral (B.length bytes) :: Word64

-- | Reject truncated @.pkg-cas@ index headers: the claimed total must
-- match, the TOC length must agree with the section count, the TOC must
-- sit inside the image, and every section must be 64-aligned, in-bounds,
-- and non-overlapping.
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint].
s9CheckTocBounds :: B.ByteString -> Either Slice9Error (Word64, Word64)
s9CheckTocBounds bytes = do
  let total = fromIntegral (B.length bytes) :: Word64
  liftPkgCas (checkRange "s9-toc" total 0 headerSize)
  claimed <- liftPkgCas (getU64le bytes 0x70)
  if claimed == total
    then Right ()
    else s9Fail "s9-toc" 0x70 8 "totalByteSize mismatch: truncated image"
  sc32 <- liftPkgCas (getU32le bytes 0x78)
  tl32 <- liftPkgCas (getU32le bytes 0x7C)
  let sc = fromIntegral sc32 :: Word64
      tl = fromIntegral tl32 :: Word64
  if sc < 4 || sc > 11
    then s9Fail "s9-toc" 0x78 4 "sectionCount outside v1 4..11"
    else Right ()
  if tl == sc * tocEntrySize
    then Right ()
    else s9Fail "s9-toc" 0x7C 4 "tocByteLen != sectionCount*64"
  let tocEnd = tocBase + tl
  liftPkgCas (checkRange "s9-toc" total tocBase tl)
  if tocEnd > total
    then s9Fail "s9-toc" tocBase tl "TOC past end of image"
    else Right ()
  entries <- readEntries total sc
  checkEntries total sc entries
  return (sc, tl)
  where
    readEntries _total sc = go 0 []
      where
        go i acc
          | i >= sc = Right (reverse acc)
          | otherwise = do
              let base = tocBase + i * tocEntrySize
              tag <- liftPkgCas (getU32le bytes base)
              off <- liftPkgCas (getU64le bytes (base + 8))
              len <- liftPkgCas (getU64le bytes (base + 16))
              go (i + 1) ((tag, off, len) : acc)
    checkEntries total count entries = do
      mapM_ (checkOne total count) entries
      checkOverlap (sortOn secondOf entries)
    checkOne total count (_tag, off, len) = do
      liftPkgCas (checkRange "s9-toc" total off len)
      liftPkgCas (checkAligned "s9-toc" off 64 len)
      if len `mod` 64 /= 0
        then s9Fail "s9-toc" off len "section length not 64-multiple"
        else Right ()
      if off < tocBase + tocEntrySize * count
        then s9Fail "s9-toc" off len "section overlaps header/TOC"
        else Right ()
    secondOf (_tag, off, _len) = off
    checkOverlap entries = case entries of
      [] -> Right ()
      [_one] -> Right ()
      ((_t1, o1, l1) : rest@((_t2, o2, _l2) : _)) ->
        if o2 < o1 + l1
          then s9Fail "s9-toc" o2 l1 "overlapping sections"
          else checkOverlap rest

-- | Range-checked slice of a pack image.
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint].
sliceOff :: B.ByteString -> String -> Word64 -> Word64 -> Either PkgCasError B.ByteString
sliceOff bytes section off len = do
  let total = fromIntegral (B.length bytes) :: Word64
  checkRange section total off len
  return (B.take (fromIntegral len) (B.drop (fromIntegral off) bytes))

-- | Reject digest mismatch between the header\/TOC and the auth prefix.
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint].
s9CheckAuth :: B.ByteString -> Word64 -> Either Slice9Error ()
s9CheckAuth bytes tocLen = do
  hdr <- liftPkgCas (sliceOff bytes "s9-auth" 0 headerSize)
  toc <- liftPkgCas (sliceOff bytes "s9-auth" tocBase tocLen)
  auth <- liftPkgCas (sliceOff bytes "s9-auth" headerSize authSize)
  if sha256 (hdr `B.append` toc) == B.take 32 auth
    then Right ()
    else s9Fail "s9-auth" 0 192 "header+TOC digest mismatch"

-- | Re-verify every section body against its TOC digest.
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint].
s9CheckSections :: B.ByteString -> Word64 -> Word64 -> Either Slice9Error ()
s9CheckSections bytes sectionCount _tocLen = go 0
  where
    go i
      | i >= sectionCount = Right ()
      | otherwise = do
          let base = tocBase + i * tocEntrySize
          off <- liftPkgCas (getU64le bytes (base + 8))
          len <- liftPkgCas (getU64le bytes (base + 16))
          want <- liftPkgCas (sliceOff bytes "s9-digest" (base + 32) 32)
          body <- liftPkgCas (sliceOff bytes "s9-digest" off len)
          if sha256 body == want
            then go (i + 1)
            else s9Fail "s9-digest" off len "section digest mismatch"

-- | Full fail-closed index verification: version, truncated-header
-- bounds, auth digest, then per-section digests.
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint].
s9VerifyIndex :: B.ByteString -> Either Slice9Error ()
s9VerifyIndex bytes = do
  s9CheckVersion bytes
  (sc, tl) <- s9CheckTocBounds bytes
  s9CheckAuth bytes tl
  s9CheckSections bytes sc tl

-- ------------------------------------------------------------ end
-- See Note [PkgCas Slice 9 Boot Cone Fingerprint].
