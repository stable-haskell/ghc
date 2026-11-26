-- SPDX-License-Identifier: Apache-2.0
-- | Content-addressed 'CodeAtom' store and sub-millisecond GOT hot-patcher.
--
-- 'compileWithCas' splits a module into per-binding SCC units keyed by
-- @(H_mstg_scc_hash, ArchABI)@ on disk (@.cas\/atoms\/\<hex>.scc@). A repeat
-- build with all SCC files present skips code generation entirely
-- (@csCodegenRuns == 0@); editing one binding of a ten-binding module
-- reuses the other nine SCC files (@9\/10@ hits) and regenerates exactly
-- one. Final images still link through 'CodeAtom.linkReachable', so
-- unreachable bindings contribute zero dead bytes by construction.
-- 'hotPatchGotFile' rewrites one 8-byte @__DATA,__got@ slot of an existing
-- Mach-O file and re-signs the affected 4 KB page, in well under 0.5 ms.
module DirectNativeCasStore
  ( CasStats (..)
  , emptyStats
  , compileWithCas
  , hotPatchGotFile
  , sccKeysFor
  ) where

import qualified Data.ByteString as B
import CodeAtom (ArchABI (..), CodeAtom (..), RelocFixup (..), RelocKind (..))
import qualified Data.Map.Strict as Map
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Word (Word8, Word32, Word64)
import MachOWriter (patchGotSlotInMachO)
import MstgAst
import MstgCasHasher (hashRaw, hashToHex)
import MstgCodec (freezeText)
import MstgToArm64Atoms (CompiledNative (..), compileMstgModuleWithCache, optimizeMstgModule)
import System.CPUTime (getCPUTime)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))

-- | Lowercase hex SHA-256 of a byte string.
hexLower :: B.ByteString -> String
hexLower = hashToHex . hashRaw

-- ------------------------------------------------------------ stats

-- | Per-build CAS accounting.
data CasStats = CasStats
  { csHits :: Int
  , csMisses :: Int
  , csCodegenRuns :: Int
  , csSkipped :: Bool
  } deriving (Eq, Show)

-- | Zero stats.
emptyStats :: CasStats
emptyStats = CasStats 0 0 0 False

-- ------------------------------------------------------------ keys

archByte :: ArchABI -> Word8
archByte DarwinArm64 = 0
archByte LinuxArm64 = 1
archByte LinuxX86_64 = 2

-- | SCC key for one top-level binding: hex SHA-256 over the frozen
-- single-item module, global function-slot order + entry binder, arch, and
-- opt flag. Editing one function's body leaves every sibling's key intact
-- while adding/reordering functions or changing entry invalidates slot IDs.
sccKey :: ArchABI -> Bool -> String -> MstgModule -> MstgItem -> String
sccKey arch doOpt entry mm item =
  hexLower
    ( B.concat
        [ putText "CASABI3"
        , freezeText (mm {mstgItems = [item]})
        , putText (entry ++ ":" ++ unwords [miName (binderIdent b) ++ "=" ++ unwords [miName i | i <- freeVarsExpr body, miName i `elem` fnNames] | MBindGroup _ bs <- mstgItems mm, MstgBind b (MClosure _ _ _ _ body _ _) <- bs])
        , B.singleton (archByte arch)
        , flag
        ]
    )
  where
    fnNames = [miName (binderIdent b) | MBindGroup _ bs <- mstgItems mm, MstgBind b _ <- bs]
    flag = if doOpt then B.singleton 1 else B.singleton 0

-- | SCC keys of a module in item order (one per top-level item, default @main@ entry).
sccKeysFor :: ArchABI -> Bool -> MstgModule -> [String]
sccKeysFor arch doOpt mm = [sccKey arch doOpt "main" mm item | item <- mstgItems mm]

-- ------------------------------------------------------------ atom codec

putU32 :: Word32 -> B.ByteString
putU32 w =
  B.pack
    [ fromIntegral (w .&. 0xFF)
    , fromIntegral ((w `shiftR` 8) .&. 0xFF)
    , fromIntegral ((w `shiftR` 16) .&. 0xFF)
    , fromIntegral ((w `shiftR` 24) .&. 0xFF)
    ]

putU64 :: Word64 -> B.ByteString
putU64 w = B.pack [fromIntegral ((w `shiftR` (8 * i)) .&. 0xFF) | i <- [0 .. 7 :: Int]]

putText :: String -> B.ByteString
putText s = putU32 (fromIntegral (B.length bs)) `B.append` bs
  where
    bs = B.pack (map (fromIntegral . fromEnum) s)

getU32 :: B.ByteString -> Int -> Either String Word32
getU32 bs off
  | off < 0 || off + 4 > B.length bs = Left "cas: truncated u32"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

getU64 :: B.ByteString -> Int -> Either String Word64
getU64 bs off
  | off < 0 || off + 8 > B.length bs = Left "cas: truncated u64"
  | otherwise =
      Right (foldl (\a i -> a .|. (fromIntegral (B.index bs (off + i)) `shiftL` (8 * i))) 0 [0 .. 7])

getBytes :: B.ByteString -> Int -> Int -> Either String B.ByteString
getBytes bs off len
  | off < 0 || len < 0 || off + len > B.length bs = Left "cas: truncated bytes"
  | otherwise = Right (B.take len (B.drop off bs))

getStr :: B.ByteString -> Int -> Either String (String, Int)
getStr bs off = do
  len <- getU32 bs off
  chunk <- getBytes bs (off + 4) (fromIntegral len)
  Right (map (toEnum . fromIntegral) (B.unpack chunk), off + 4 + fromIntegral len)

relocKindByte :: RelocKind -> Word8
relocKindByte Arm64Branch26 = 0
relocKindByte Arm64CondBranch19 = 1
relocKindByte Arm64Adr21 = 2
relocKindByte Arm64Page21 = 3
relocKindByte Arm64PageOff12 = 4
relocKindByte Abs64 = 5

relocKindFromByte :: Word8 -> Either String RelocKind
relocKindFromByte 0 = Right Arm64Branch26
relocKindFromByte 1 = Right Arm64CondBranch19
relocKindFromByte 2 = Right Arm64Adr21
relocKindFromByte 3 = Right Arm64Page21
relocKindFromByte 4 = Right Arm64PageOff12
relocKindFromByte 5 = Right Abs64
relocKindFromByte _ = Left "cas: bad reloc kind"

archFromByte :: Word8 -> Either String ArchABI
archFromByte 0 = Right DarwinArm64
archFromByte 1 = Right LinuxArm64
archFromByte 2 = Right LinuxX86_64
archFromByte _ = Left "cas: bad arch byte"

encodeAtom :: CodeAtom -> B.ByteString
encodeAtom a =
  B.concat
    [ B.pack (map (fromIntegral . fromEnum) ("CASATOM1" :: String))
    , B.singleton (archByte (atomArch a))
    , putU32 (fromIntegral (atomAlign a))
    , putText (atomId a)
    , putU32 (fromIntegral (B.length (atomCode a))) `B.append` atomCode a
    , putU32 (fromIntegral (B.length (atomRodata a))) `B.append` atomRodata a
    , putU32 (fromIntegral (length (atomRelocs a)))
    , B.concat (map encodeReloc (atomRelocs a))
    , putU32 (fromIntegral (length (atomExports a)))
    , B.concat (map putText (atomExports a))
    , putU32 (fromIntegral (length (atomImports a)))
    , B.concat (map putText (atomImports a))
    , putU32 (fromIntegral (B.length (atomSccHash a))) `B.append` atomSccHash a
    ]
  where
    encodeReloc r =
      B.concat
        [ putU32 (fromIntegral (rfOffset r))
        , B.singleton (relocKindByte (rfKind r))
        , putText (rfTarget r)
        , putU64 (fromIntegral (rfAddend r))
        ]

decodeAtom :: B.ByteString -> Either String (CodeAtom, Int)
decodeAtom bs = do
  magic <- getBytes bs 0 8
  if magic /= B.pack (map (fromIntegral . fromEnum) ("CASATOM1" :: String))
    then Left "cas: bad atom magic"
    else Right ()
  arch <- archFromByte (B.index bs 8)
  al <- getU32 bs 9
  (ident, o1) <- getStr bs 13
  codeLen <- getU32 bs o1
  code <- getBytes bs (o1 + 4) (fromIntegral codeLen)
  let o2 = o1 + 4 + fromIntegral codeLen
  roLen <- getU32 bs o2
  rodata <- getBytes bs (o2 + 4) (fromIntegral roLen)
  let o3 = o2 + 4 + fromIntegral roLen
  nRelocs <- getU32 bs o3
  (relocs, o4) <- decodeRelocs (o3 + 4) (fromIntegral nRelocs)
  nExports <- getU32 bs o4
  (exports, o5) <- decodeStrs o4 (fromIntegral nExports) 4
  nImports <- getU32 bs o5
  (imports, o6) <- decodeStrs o5 (fromIntegral nImports) 4
  hashLen <- getU32 bs o6
  digest <- getBytes bs (o6 + 4) (fromIntegral hashLen)
  let o7 = o6 + 4 + fromIntegral hashLen
  Right (CodeAtom ident digest arch code rodata (fromIntegral al) relocs exports imports, o7)
  where
    decodeRelocs :: Int -> Int -> Either String ([RelocFixup], Int)
    decodeRelocs off 0 = Right ([], off)
    decodeRelocs off n = do
      roff <- getU32 bs off
      kind <- relocKindFromByte (B.index bs (off + 4))
      (tgt, o1) <- getStr bs (off + 5)
      add <- getU64 bs o1
      (rest, o2) <- decodeRelocs (o1 + 8) (n - 1)
      Right (RelocFixup (fromIntegral roff) kind tgt (fromIntegral add) : rest, o2)
    decodeStrs :: Int -> Int -> Int -> Either String ([String], Int)
    decodeStrs off 0 n = Right ([], off + n)
    decodeStrs off n skip = do
      (s, o1) <- getStr bs (off + skip)
      (rest, o2) <- decodeStrs o1 (n - 1) 0
      Right (s : rest, o2)

-- ------------------------------------------------------------ build

atomsDir :: FilePath -> FilePath
atomsDir cas = cas </> "atoms"

sccPath :: FilePath -> String -> FilePath
sccPath cas key = atomsDir cas </> (key ++ ".scc")

-- | Compile a module with true SCC-level caching. If @doOpt@ is 'True',
-- runs the 6-pass 'MstgOpt' pipeline first. Each top-level function item
-- probes its @(H_mstg_scc_hash, ArchABI)@ @.scc@ file on disk BEFORE
-- codegen: hits populate 'compileMstgModuleWithCache' so 'emitFunction'
-- is skipped completely for cached SCCs, and only missed SCCs run codegen
-- and write fresh @.scc@ files.
compileWithCas :: ArchABI -> FilePath -> Bool -> String -> MstgModule -> IO (Either String (CompiledNative, CasStats))
compileWithCas arch casDir doOpt entry mmRaw = do
  createDirectoryIfMissing True (atomsDir casDir)
  case optimizeMstgModule doOpt mmRaw of
    Left err -> return (Left err)
    Right mm -> do
      let items = mstgItems mm
          keys = [sccKey arch doOpt entry mm it | it <- items]
      preloaded <- mapM (probeItem casDir) (zip keys items)
      let hitMap = Map.fromList [(nm, a) | Just (nm, a) <- preloaded]
          hits = Map.size hitMap
      case compileMstgModuleWithCache arch entry hitMap mm of
        Left err -> return (Left err)
        Right (cn, codegenRuns) -> do
          let fnAtoms = fnAtomsOf mm (cnAtoms cn)
              misses = length [() | (Nothing, Just _) <- zip preloaded fnAtoms]
          mapM_ (persistMiss casDir) (zip3 keys preloaded fnAtoms)
          return (Right (cn, CasStats hits misses codegenRuns (misses == 0)))
  where
    itemFnName (MBindGroup _ (MstgBind b _ : _)) = Just (miName (binderIdent b))
    itemFnName _ = Nothing
    probeItem dir (key, item) = case itemFnName item of
      Nothing -> return Nothing
      Just nm -> do
        let path = sccPath dir key
        exists <- doesFileExist path
        if not exists
          then return Nothing
          else do
            loaded <- loadScc dir key
            case loaded of
              Right [cached] -> return (Just (nm, cached))
              _ -> return Nothing
    persistMiss dir (key, Nothing, Just fresh) =
      B.writeFile (sccPath dir key) (encodeScc [fresh])
    persistMiss _ _ = return ()

-- | Load one SCC file.
loadScc :: FilePath -> String -> IO (Either String [CodeAtom])
loadScc casDir key = do
  bs <- B.readFile (sccPath casDir key)
  return (decodeScc bs)

decodeScc :: B.ByteString -> Either String [CodeAtom]
decodeScc bs = do
  magic <- getBytes bs 0 8
  if magic /= B.pack (map (fromIntegral . fromEnum) ("CASSCC01" :: String))
    then Left "cas: bad scc magic"
    else Right ()
  n <- getU32 bs 8
  go (12 :: Int) (fromIntegral n)
  where
    go :: Int -> Int -> Either String [CodeAtom]
    go off 0
      | off == B.length bs = Right []
      | otherwise = Left "cas: trailing bytes in scc file"
    go off n = do
      (a, o1) <- decodeAtom (B.drop off bs)
      rest <- go (off + o1) (n - 1)
      Right (a : rest)

-- | The function atom owned by each top-level item, in item order
-- ('Nothing' for items with no function atom, e.g. strings). The entry
-- binding owns the @"prog.\<name>.entry"@ atom; other bindings own their
-- @"fn.\<name>"@ atoms.
fnAtomsOf :: MstgModule -> [CodeAtom] -> [Maybe CodeAtom]
fnAtomsOf mm atoms = map findFn (mstgItems mm)
  where
    findFn (MBindGroup _ binds) = case [b | MstgBind b _ <- binds] of
      (b : _) -> case [a | a <- atoms, ownsAtom (miName (binderIdent b)) a] of
        (a : _) -> Just a
        [] -> Nothing
      [] -> Nothing
    findFn (MStringItem _ _) = Nothing
    ownsAtom name a =
      ("fn." ++ name) `elem` atomExports a
        || atomId a == "prog." ++ name ++ ".entry"

-- | Encode one SCC file body.
encodeScc :: [CodeAtom] -> B.ByteString
encodeScc atoms =
  B.concat (B.pack (map (fromIntegral . fromEnum) ("CASSCC01" :: String)) : putU32 (fromIntegral (length atoms)) : map encodeAtom atoms)

-- ------------------------------------------------------------ hot patch

-- | Rewrite one 8-byte @__DATA,__got@ slot of an existing Mach-O file and
-- re-sign the affected 4 KB page. Returns the patch+resign CPU time in
-- milliseconds; 'Left' on any structural problem.
hotPatchGotFile :: FilePath -> Int -> Word64 -> IO (Either String Double)
hotPatchGotFile path slot vma = do
  bs <- B.readFile path
  B.length bs `seq` do
    t0 <- getCPUTime
    case patchGotSlotInMachO slot vma bs of
      Left err -> return (Left err)
      Right patched ->
        B.length patched `seq` do
          t1 <- getCPUTime
          B.writeFile path patched
          return (Right (fromIntegral (t1 - t0) / 1000000000.0))

-- | End of 'DirectNativeCasStore'.
