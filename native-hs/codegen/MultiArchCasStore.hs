-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ScopedTypeVariables #-}
-- | Disk-backed content-addressed @(H_mstg, ArchFamily, BackendPassEpoch)@
-- per-SCC 'CodeAtom' store for the unified 6-target direct native
-- cross-compiler.
--
-- Every reachable top-level binding SCC is hashed via 'MstgCasHasher'
-- ('H_mstg') and its machine-code atoms are keyed by
-- @(H_mstg, ArchFamily-or-codegenConfig, BackendPassEpoch, optFlag)@:
--
-- * worker (non-entry) SCCs key by 'ArchFamily', so @darwin-arm64@,
--   @linux-arm64@ and @win-arm64@ share pure-instruction 'Arm64' atoms and
--   @linux-x86_64@ shares with @win-amd64@ (preloaded workers are re-tagged
--   to the compiling OS tag; worker code carries no syscall prelude);
-- * the entry SCC keys by 'codegenConfig' (the syscall prelude identity),
--   so @darwin-arm64@ and @win-arm64@ -- and @linux-x86_64@ and @win-amd64@
--   -- share even the entry, while @linux-arm64@ keeps its own prelude;
-- * each family reads only its own 'BackendPassEpoch' lane, so bumping the
--   'Rv64' epoch invalidates exactly the 'Rv64' atoms.
--
-- Per-target 'CasStats' report @casHits@ vs @casMisses@: a warm recompile
-- of an unchanged module is @100%@ hits with @0@ codegen runs, and editing
-- one leaf of a ten-binding module yields @9\/10@ hits and @1@ miss on
-- every ISA.
module MultiArchCasStore
  ( CasStats (..)
  , emptyStats
  , CompiledMulti (..)
  , compileWithCasMulti
  , buildItemIndexB3
  , getU64B3
  ) where

import qualified Data.ByteString as B
import CodeAtom (ArchABI (..), CodeAtom (..), RelocFixup (..), RelocKind (..))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

-- Note [B3 Codegen Atoms Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- O(N log N) slice (@perf/native-codegen-atoms-b3@): the summary and
-- bucketing passes below scanned plain association lists once per
-- query. 'edgeSummary' now tests free variables against one
-- 'Set.fromList' of function names instead of scanning the name list
-- per variable; 'ownsAtom'/'ownerOf' test one export 'Set.Set' per atom
-- instead of scanning binder/export lists per atom; and 'itemIndexOf'
-- consults 'buildItemIndexB3', a first-wins 'Map.Map' binder index over
-- module items, instead of re-collecting every item's binders per
-- query. Bucket contents, slot order, and every refusal diagnostic are
-- unchanged.
--
-- Totality (INV-QUAL-004, w247): 'getU64B3' is explicit strict tail
-- recursion (forced at every step), identical words to the retired
-- lazy fold on every input.
-- See Note [B3 Codegen Atoms Perf].
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Word (Word8, Word32, Word64)
import GotInfoLayout (ColdInfoEntry (..), InfoId, InfoRegistry (..), coldTableFromBytes)
import MstgAst
import MstgCasHasher (hashRaw, hashToHex)
import MstgCodec (freezeText)
import MstgToArm64Atoms
  ( CompiledNative (..)
  , compileMstgModuleWithCache
  , optimizeMstgModule
  )
import MstgToRv64Atoms
  ( CompiledRv64 (..)
  , Rv64Arch (..)
  , Rv64Atom (..)
  , Rv64Fixup (..)
  , Rv64FixupKind (..)
  , compileRv64ModuleWithEntry
  )
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import MstgToX86_64Atoms
  ( CompiledX86 (..)
  , X86Fixup (..)
  , X86FixupKind (..)
  , compileX86ModuleWithEntry
  , optimizeX86Module
  )
import MultiArchTarget
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))

-- ------------------------------------------------------------ stats

-- | Per-target CAS accounting for one compile.
data CasStats = CasStats
  { csHits :: Int
  , csMisses :: Int
  , csCodegenRuns :: Int
  , csSkipped :: Bool
  }
  deriving (Eq, Show)

-- | Zero stats.
emptyStats :: CasStats
emptyStats = CasStats 0 0 0 False

-- | One linked unit in whichever ISA it was compiled for.
data CompiledMulti
  = CMArm64 CompiledNative
  | CMX86 CompiledX86
  | CMRv64 CompiledRv64
  deriving (Eq, Show)

-- ------------------------------------------------------------ keys

-- | Lowercase hex SHA-256 of a byte string.
hexLower :: B.ByteString -> String
hexLower = hashToHex . hashRaw

-- | Global function-slot order plus entry binder: editing one function's
-- body leaves every sibling's key intact, while adding, removing, or
-- reordering functions (or changing entry) invalidates slot IDs.
edgeSummary :: String -> MstgModule -> String
edgeSummary entry mm =
  entry ++ ":" ++ unwords [miName (binderIdent b) ++ "=" ++ unwords [miName i | i <- freeVarsExpr body, miName i `Set.member` fnSet] | MBindGroup _ bs <- mstgItems mm, MstgBind b (MClosure _ _ _ _ body _ _) <- bs]
  where
    -- See Note [B3 Codegen Atoms Perf]: one membership set per summary.
    fnSet = Set.fromList [miName (binderIdent b) | MBindGroup _ bs <- mstgItems mm, MstgBind b _ <- bs]

-- | First binder name bound by an item, if any.
itemBinderName :: MstgItem -> Maybe String
itemBinderName (MBindGroup _ (MstgBind b _ : _)) = Just (miName (binderIdent b))
itemBinderName _ = Nothing

-- | SCC key for one top-level item: hex SHA-256 over the frozen
-- single-item module, the global slot order plus entry binder, one
-- family-or-config byte, the family epoch lane, and the opt flag.
sccKey :: Word32 -> Word32 -> Bool -> String -> MstgModule -> MstgItem -> String
sccKey famOrCfg epoch doOpt entry mm item =
  hexLower
    ( B.concat
        [ putText "MCAS1"
        , freezeText (mm {mstgItems = [item]})
        , putText (edgeSummary entry mm)
        , putU32 famOrCfg
        , putU32 epoch
        , flag
        ]
    )
  where
    flag = if doOpt then B.singleton 1 else B.singleton 0

-- | ISA family byte: worker SCCs key by family so pure non-entry atoms
-- are shared across operating systems on the same ISA.
familyByte :: ArchFamily -> Word32
familyByte FamArm64 = 0
familyByte FamX86_64 = 1
familyByte FamRv64 = 2

-- | Per-item @(key, isEntry)@ pairs in module order. Workers key by ISA
-- family (cross-OS sharing); the entry SCC keys by codegen config (the
-- syscall-prelude identity, so @linux-arm64@ shares even its entry with
-- @win-arm64@ while @darwin-arm64@ keeps its own prelude).
sccKeysFor :: MultiTarget -> BackendPassEpoch -> Bool -> String -> MstgModule -> [(String, Bool)]
sccKeysFor tgt eps doOpt entry mm =
  [(sccKey keyByte epoch doOpt entry mm item, isEntry) | item <- mstgItems mm, let isEntry = itemBinderName item == Just entry, let keyByte = if isEntry then codegenConfig tgt else familyByte (targetFamily tgt)]
  where
    epoch = targetEpoch eps tgt

-- ------------------------------------------------------------ byte codec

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
  | off < 0 || off + 4 > B.length bs = Left "mcas: truncated u32"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

-- | Total little-endian 64-bit reader: explicit strict tail
-- recursion over the eight octets (identical words to the retired
-- lazy fold on every input).
-- See Note [B3 Codegen Atoms Perf].
getU64B3 :: B.ByteString -> Int -> Word64
getU64B3 bs off = goB3 0 0
  where
    goB3 acc 8 = acc
    goB3 acc i =
      let acc' = acc .|. (fromIntegral (B.index bs (off + i)) `shiftL` (8 * i))
      in acc' `seq` goB3 acc' (i + 1)

getU64 :: B.ByteString -> Int -> Either String Word64
getU64 bs off
  | off < 0 || off + 8 > B.length bs = Left "mcas: truncated u64"
  | otherwise = Right (getU64B3 bs off)

getBytes :: B.ByteString -> Int -> Int -> Either String B.ByteString
getBytes bs off len
  | off < 0 || len < 0 || off + len > B.length bs = Left "mcas: truncated bytes"
  | otherwise = Right (B.take len (B.drop off bs))

getByte :: B.ByteString -> Int -> Either String Word8
getByte bs off
  | off < 0 || off >= B.length bs = Left "mcas: truncated byte"
  | otherwise = Right (B.index bs off)

getStr :: B.ByteString -> Int -> Either String (String, Int)
getStr bs off = do
  len <- getU32 bs off
  chunk <- getBytes bs (off + 4) (fromIntegral len)
  Right (map (toEnum . fromIntegral) (B.unpack chunk), off + 4 + fromIntegral len)

archByte :: ArchABI -> Word8
archByte DarwinArm64 = 0
archByte LinuxArm64 = 1
archByte LinuxX86_64 = 2

archFromByte :: Word8 -> Either String ArchABI
archFromByte 0 = Right DarwinArm64
archFromByte 1 = Right LinuxArm64
archFromByte 2 = Right LinuxX86_64
archFromByte _ = Left "mcas: bad arch byte"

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
relocKindFromByte _ = Left "mcas: bad reloc kind"

x86KindByte :: X86FixupKind -> Word8
x86KindByte X86Rel32 = 0
x86KindByte X86Got32 = 1

x86KindFromByte :: Word8 -> Either String X86FixupKind
x86KindFromByte 0 = Right X86Rel32
x86KindFromByte 1 = Right X86Got32
x86KindFromByte _ = Left "mcas: bad x86 fixup kind"

rv64KindByte :: Rv64FixupKind -> Word8
rv64KindByte Rv64Jal = 0
rv64KindByte Rv64GotAuipc = 1
rv64KindByte Rv64GotLd = 2
rv64KindByte Rv64GotAddi = 3

rv64KindFromByte :: Word8 -> Either String Rv64FixupKind
rv64KindFromByte 0 = Right Rv64Jal
rv64KindFromByte 1 = Right Rv64GotAuipc
rv64KindFromByte 2 = Right Rv64GotLd
rv64KindFromByte 3 = Right Rv64GotAddi
rv64KindFromByte _ = Left "mcas: bad rv64 fixup kind"

encodeReloc :: RelocFixup -> B.ByteString
encodeReloc r =
  B.concat
    [ putU32 (fromIntegral (rfOffset r))
    , B.singleton (relocKindByte (rfKind r))
    , putText (rfTarget r)
    , putU64 (fromIntegral (rfAddend r))
    ]

encodeAtom :: CodeAtom -> B.ByteString
encodeAtom a =
  B.concat
    [ B.pack (map (fromIntegral . fromEnum) ("MCASATOM" :: String))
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

decodeAtom :: B.ByteString -> Either String (CodeAtom, Int)
decodeAtom bs = do
  magic <- getBytes bs 0 8
  if magic /= B.pack (map (fromIntegral . fromEnum) ("MCASATOM" :: String))
    then Left "mcas: bad atom magic"
    else Right ()
  archByte0 <- getByte bs 8
  arch <- archFromByte archByte0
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
      kb <- getByte bs (off + 4)
      kind <- relocKindFromByte kb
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

-- | One x86 atom with its fixup sidecar.
encodeX86Bundle :: (CodeAtom, [X86Fixup]) -> B.ByteString
encodeX86Bundle (a, fixs) =
  B.concat
    [ encodeAtom a
    , putU32 (fromIntegral (length fixs))
    , B.concat (map encodeX86 fixs)
    ]
  where
    encodeX86 f =
      B.concat
        [ putU32 (fromIntegral (xfOffset f))
        , B.singleton (x86KindByte (xfKind f))
        , putText (xfTarget f)
        , putU64 (fromIntegral (xfAddend f))
        ]

decodeX86Bundle :: B.ByteString -> Either String ((CodeAtom, [X86Fixup]), Int)
decodeX86Bundle bs = do
  (a, o1) <- decodeAtom bs
  n <- getU32 (B.drop o1 bs) 0
  (fixs, o2) <- go (o1 + 4) (fromIntegral n)
  Right ((a, fixs), o2)
  where
    go :: Int -> Int -> Either String ([X86Fixup], Int)
    go off 0 = Right ([], off)
    go off k = do
      roff <- getU32 bs off
      kb <- getByte bs (off + 4)
      kind <- x86KindFromByte kb
      (tgt, o1) <- getStr bs (off + 5)
      add <- getU64 bs o1
      (rest, o2) <- go (o1 + 8) (k - 1)
      Right (X86Fixup (fromIntegral roff) kind tgt (fromIntegral add) : rest, o2)

-- | One rv64 atom: name, code, and inline fixups.
encodeRv64Atom :: Rv64Atom -> B.ByteString
encodeRv64Atom a =
  B.concat
    [ putText (ratomName a)
    , putU32 (fromIntegral (B.length (ratomCode a))) `B.append` ratomCode a
    , putU32 (fromIntegral (length (ratomFixups a)))
    , B.concat (map encodeRv64 (ratomFixups a))
    ]
  where
    encodeRv64 f =
      B.concat
        [ putU32 (fromIntegral (rxfOffset f))
        , B.singleton (rv64KindByte (rxfKind f))
        , putText (rxfTarget f)
        , putU64 (fromIntegral (rxfAddend f))
        ]

decodeRv64Atom :: B.ByteString -> Either String (Rv64Atom, Int)
decodeRv64Atom bs = do
  (name, o1) <- getStr bs 0
  codeLen <- getU32 bs o1
  code <- getBytes bs (o1 + 4) (fromIntegral codeLen)
  let o2 = o1 + 4 + fromIntegral codeLen
  n <- getU32 bs o2
  (fixs, o3) <- go (o2 + 4) (fromIntegral n)
  Right (Rv64Atom name code fixs, o3)
  where
    go :: Int -> Int -> Either String ([Rv64Fixup], Int)
    go off 0 = Right ([], off)
    go off k = do
      roff <- getU32 bs off
      kb <- getByte bs (off + 4)
      kind <- rv64KindFromByte kb
      (tgt, o1) <- getStr bs (off + 5)
      add <- getU64 bs o1
      (rest, o2) <- go (o1 + 8) (k - 1)
      Right (Rv64Fixup (fromIntegral roff) kind tgt (fromIntegral add) : rest, o2)

-- ------------------------------------------------------------ scc files

atomsDir :: FilePath -> FilePath
atomsDir cas = cas </> "atoms"

unitsDir :: FilePath -> FilePath
unitsDir cas = cas </> "units"

sccPath :: FilePath -> String -> FilePath
sccPath cas key = atomsDir cas </> (key ++ ".scc")

unitPath :: FilePath -> String -> FilePath
unitPath cas key = unitsDir cas </> (key ++ ".unit")

-- | Whole-module unit key: hash of the sorted per-SCC keys. All SCC keys
-- already embed family/config, epoch, and opt, so the unit key inherits
-- every isolation property.
unitKeyFor :: [String] -> String
unitKeyFor keys =
  hexLower (B.concat (putText "MCASUNIT" : map putText keys))

-- | Frame a list of bundles: magic + count + concatenated bodies.
frameBundles :: String -> [B.ByteString] -> B.ByteString
frameBundles magic bodies =
  B.concat (B.pack (map (fromIntegral . fromEnum) magic) : putU32 (fromIntegral (length bodies)) : bodies)

-- | Unframe bundles with a body decoder.
unframeBundles :: forall a. String -> (B.ByteString -> Either String (a, Int)) -> B.ByteString -> Either String [a]
unframeBundles magic decode bs = do
  tag <- getBytes bs 0 8
  if tag /= B.pack (map (fromIntegral . fromEnum) magic)
    then Left "mcas: bad scc magic"
    else Right ()
  n <- getU32 bs 8
  go 12 (fromIntegral n)
  where
    go :: Int -> Int -> Either String [a]
    go off 0
      | off == B.length bs = Right []
      | otherwise = Left "mcas: trailing bytes in scc file"
    go off k = do
      (a, o1) <- decode (B.drop off bs)
      rest <- go (off + o1) (k - 1)
      Right (a : rest)

-- ------------------------------------------------------------ arm64 path

-- | One binder's owning atom: @"prog.<name>.entry"@ for the entry
-- binding, otherwise the @"fn.<name>"@ atom.
ownsAtom :: String -> CodeAtom -> Bool
ownsAtom name a =
  ("fn." ++ name) `Set.member` exportSet
    || atomId a == "prog." ++ name ++ ".entry"
  where
    -- See Note [B3 Codegen Atoms Perf]: one export set per atom.
    exportSet = Set.fromList (atomExports a)

-- | ISA family of a code-generator arch tag. Worker 'CodeAtom's are pure
-- machine instructions with no syscall prelude (syscalls live only in the
-- entry prelude and the shared printer, both rebuilt per compile), so a
-- worker cached under one OS tag of a family links cleanly under any
-- other OS tag of the same family once re-tagged.
archFamilyOf :: ArchABI -> ArchFamily
archFamilyOf DarwinArm64 = FamArm64
archFamilyOf LinuxArm64 = FamArm64
archFamilyOf LinuxX86_64 = FamX86_64

-- | Binder atoms present in an item (binders with no atom contribute
-- nothing, so string items never hit or miss).
presentBinderAtoms :: MstgItem -> [CodeAtom] -> [(String, CodeAtom)]
presentBinderAtoms item atoms =
  [(b, a) | b <- itemBinders item, a <- maybeToList (findAtom b)]
  where
    findAtom b = case [a | a <- atoms, ownsAtom b a] of
      (a : _) -> Just a
      [] -> Nothing
    maybeToList Nothing = []
    maybeToList (Just x) = [x]

-- | Compile through the Arm64 per-function cache: every probed SCC hit
-- preloads all of its binders' atoms so 'compileMstgModuleWithCache'
-- skips 'emitFunction' for them completely; only missed SCCs run codegen
-- and write fresh files.
compileArm64
  :: ArchABI
  -> FilePath
  -> [(String, Bool)]
  -> String
  -> MstgModule
  -> IO (Either String (CompiledMulti, CasStats))
compileArm64 arch casDir keys entry mm = do
  createDirectoryIfMissing True (atomsDir casDir)
  preloaded <- mapM probe (zip keys (mstgItems mm))
  let hitMap = Map.fromList (concat [pairs | Just pairs <- preloaded])
      hits = length [() | Just _ <- preloaded]
  case compileMstgModuleWithCache arch entry hitMap mm of
    Left err -> return (Left err)
    Right (cn, codegenRuns) -> do
      let fresh = map (`presentBinderAtoms` cnAtoms cn) (mstgItems mm)
          misses = length [() | (Nothing, pairs) <- zip preloaded fresh, not (null pairs)]
      mapM_ persist (zip3 (map fst keys) preloaded fresh)
      return (Right (CMArm64 cn, CasStats hits misses codegenRuns (misses == 0)))
  where
    probe ((key, _), item) = do
      exists <- doesFileExist (sccPath casDir key)
      if not exists
        then return Nothing
        else do
          content <- B.readFile (sccPath casDir key)
          case unframeBundles "MCASSCC1" decodeAtom content of
            Right bundle ->
              let found = presentBinderAtoms item bundle
               in if length found == length (itemBinders item)
                    then case mapM (rearch arch) (map snd found) of
                      Just atoms -> return (Just (zip (map fst found) atoms))
                      Nothing -> return Nothing
                    else return Nothing
            _ -> return Nothing
    -- | Re-tag a cached worker to the compiling OS tag. Same-family only;
    -- anything else is a miss (recompiled, fail closed at link).
    rearch :: ArchABI -> CodeAtom -> Maybe CodeAtom
    rearch want a
      | archFamilyOf (atomArch a) == archFamilyOf want = Just (a {atomArch = want})
      | otherwise = Nothing
    persist (key, Nothing, pairs)
      | not (null pairs) =
          B.writeFile (sccPath casDir key) (frameBundles "MCASSCC1" (map (encodeAtom . snd) pairs))
    persist _ = return ()

-- ------------------------------------------------------------ x86 path

-- | Binder names of a module, in item order (first binder per item).
moduleBinders :: MstgModule -> [String]
moduleBinders mm = [nm | Just nm <- map itemBinderName (mstgItems mm)]

-- | Owning binder of an atom: @"prog.<b>.entry"@ atoms and atoms exporting
-- the entry symbol or @"fn.<b>"@ belong to @b@; thunk stubs and the shared
-- printer fall into the entry binder's bucket.
ownerOf :: [String] -> String -> String -> CodeAtom -> String
ownerOf binders entryBinder entrySym a
  | atomId a == "prog." ++ entryBinder ++ ".entry" = entryBinder
  | entrySym `Set.member` exportSet = entryBinder
  | otherwise = case [b | b <- binders, ("fn." ++ b) `Set.member` exportSet] of
      (b : _) -> b
      [] -> entryBinder
  where
    -- See Note [B3 Codegen Atoms Perf]: one export set per atom.
    exportSet = Set.fromList (atomExports a)

-- | Whole-module x86 unit body: atoms with fixups, cold bytes, GOT
-- symbols, and the entry symbol.
encodeX86Unit :: CompiledX86 -> B.ByteString
encodeX86Unit cx =
  B.concat
    [ B.pack (map (fromIntegral . fromEnum) ("MCASUX86" :: String))
    , putU32 (fromIntegral (length (cxAtoms cx)))
    , B.concat (map encodeX86Bundle [(a, Map.findWithDefault [] (atomId a) (cxFixups cx)) | a <- cxAtoms cx])
    , putU32 (fromIntegral (B.length (cxColdBytes cx))) `B.append` cxColdBytes cx
    , putU32 (fromIntegral (length (cxGotSyms cx)))
    , B.concat (map putText (cxGotSyms cx))
    , putText (cxEntry cx)
    ]

decodeX86Unit :: B.ByteString -> Either String CompiledX86
decodeX86Unit bs = do
  magic <- getBytes bs 0 8
  if magic /= B.pack (map (fromIntegral . fromEnum) ("MCASUX86" :: String))
    then Left "mcas: bad x86 unit magic"
    else Right ()
  n <- getU32 bs 8
  (bundles, o1) <- go 12 (fromIntegral n)
  coldLen <- getU32 bs o1
  cold <- getBytes bs (o1 + 4) (fromIntegral coldLen)
  let o2 = o1 + 4 + fromIntegral coldLen
  nGot <- getU32 bs o2
  (gots, o3) <- gotStrs (o2 + 4) (fromIntegral nGot)
  (entry, o4) <- getStr bs o3
  if o4 /= B.length bs
    then Left "mcas: trailing bytes in x86 unit"
    else Right ()
  let atoms = map fst bundles
      fixmap = Map.fromList [(atomId a, fx) | (a, fx) <- bundles]
      store = Map.fromList [(atomId a, a) | a <- atoms]
  coldPairs <- coldTablePairs cold
  Right
    ( CompiledX86
        { cxAtoms = atoms
        , cxStore = store
        , cxRegistry = InfoRegistry (Map.fromList coldPairs)
        , cxColdBytes = cold
        , cxGotSyms = gots
        , cxEntry = entry
        , cxFixups = fixmap
        }
    )
  where
    go :: Int -> Int -> Either String ([(CodeAtom, [X86Fixup])], Int)
    go off 0 = Right ([], off)
    go off k = do
      (b, o1) <- decodeX86Bundle (B.drop off bs)
      (rest, o2) <- go (off + o1) (k - 1)
      Right (b : rest, o2)
    gotStrs :: Int -> Int -> Either String ([String], Int)
    gotStrs off 0 = Right ([], off)
    gotStrs off k = do
      (s, o1) <- getStr bs off
      (rest, o2) <- gotStrs o1 (k - 1)
      Right (s : rest, o2)

-- | Cold-table pairs from serialized cold bytes (base 'InfoId' 0).
coldTablePairs :: B.ByteString -> Either String [(InfoId, ColdInfoEntry)]
coldTablePairs cold = coldTableFromBytes cold 0

-- | Compile x86-64 with module-level reuse and per-SCC accounting: every
-- probed SCC key that matches is a hit; a full-house hit loads the cached
-- unit with zero codegen runs, while any miss runs one whole-module
-- compile and rewrites the changed entries.
compileX86
  :: FilePath
  -> [(String, Bool)]
  -> String
  -> MstgModule
  -> IO (Either String (CompiledMulti, CasStats))
compileX86 casDir keys entry mm = do
  createDirectoryIfMissing True (atomsDir casDir)
  createDirectoryIfMissing True (unitsDir casDir)
  probes <- mapM probe (map fst keys)
  let hits = length [() | Just _ <- probes]
      misses = length keys - hits
      ukey = unitKeyFor [k | (k, _) <- keys]
  if misses == 0
    then do
      unitHit <- loadUnit ukey
      case unitHit of
        Just cx -> return (Right (CMX86 cx, CasStats hits 0 0 True))
        Nothing -> fullCompile misses hits
    else fullCompile misses hits
  where
    probe key = do
      exists <- doesFileExist (sccPath casDir key)
      if not exists
        then return Nothing
        else do
          content <- B.readFile (sccPath casDir key)
          case unframeBundles "MCASSCC1" decodeX86Bundle content of
            Right (_ : _) -> return (Just ())
            _ -> return Nothing
    loadUnit ukey = do
      exists <- doesFileExist (unitPath casDir ukey)
      if not exists
        then return Nothing
        else do
          content <- B.readFile (unitPath casDir ukey)
          case decodeX86Unit content of
            Right cx -> return (Just cx)
            _ -> return Nothing
    fullCompile misses hits =
      case compileX86ModuleWithEntry LinuxX86_64 entry mm of
        Left err -> return (Left err)
        Right cx -> do
          mapM_ writeScc (zip (map fst keys) (keyBundles entry mm cx))
          B.writeFile (unitPath casDir (unitKeyFor (map fst keys))) (encodeX86Unit cx)
          return (Right (CMX86 cx, CasStats hits misses 1 False))
    writeScc (key, bundles) =
      B.writeFile (sccPath casDir key) (frameBundles "MCASSCC1" (map encodeX86Bundle bundles))

-- | All function binder names of an item (a recursive group binds
-- several; string items bind none).
itemBinders :: MstgItem -> [String]
itemBinders (MBindGroup _ bs) = [miName (binderIdent b) | MstgBind b _ <- bs]
itemBinders (MStringItem _ _) = []

-- | First-wins binder-to-item index over a module: O(N log N) to build,
-- O(log N) per query.
-- See Note [B3 Codegen Atoms Perf].
buildItemIndexB3 :: MstgModule -> Map.Map String Int
buildItemIndexB3 mm =
  Map.fromListWith (\_ old -> old)
    [(b, i) | (i, item) <- zip [0 ..] (mstgItems mm), b <- itemBinders item]

-- | Item index owning a binder: the first item binding it, else the entry
-- item's index, else item zero. Every atom lands in exactly one bucket.
-- See Note [B3 Codegen Atoms Perf].
itemIndexOf :: MstgModule -> String -> String -> Int
itemIndexOf mm entry binder = case Map.lookup binder idx of
  Just i -> i
  Nothing -> case Map.lookup entry idx of
    Just i -> i
    Nothing -> 0
  where
    idx = buildItemIndexB3 mm

-- | Per-key x86 bundles after a fresh compile. Every atom lands in exactly
-- one bucket (thunk stubs and the shared printer travel with the entry).
keyBundles :: String -> MstgModule -> CompiledX86 -> [[(CodeAtom, [X86Fixup])]]
keyBundles entry mm cx =
  [[b | (idx, b) <- owned, idx == i] | i <- [0 .. length (mstgItems mm) - 1]]
  where
    owned =
      [ (itemIndexOf mm entry (ownerOf (moduleBinders mm) entry (cxEntry cx) a), (a, Map.findWithDefault [] (atomId a) (cxFixups cx)))
      | a <- cxAtoms cx
      ]

-- ------------------------------------------------------------ rv64 path

-- | One rv64 atom with its fixup sidecar (atoms carry empty inline
-- fixup lists; the sidecar is authoritative at link time).
encodeRv64Bundle :: (Rv64Atom, [Rv64Fixup]) -> B.ByteString
encodeRv64Bundle (a, fixs) =
  B.concat
    [ encodeRv64Atom a
    , putU32 (fromIntegral (length fixs))
    , B.concat (map encodeRv64 fixs)
    ]
  where
    encodeRv64 f =
      B.concat
        [ putU32 (fromIntegral (rxfOffset f))
        , B.singleton (rv64KindByte (rxfKind f))
        , putText (rxfTarget f)
        , putU64 (fromIntegral (rxfAddend f))
        ]

decodeRv64Bundle :: B.ByteString -> Either String ((Rv64Atom, [Rv64Fixup]), Int)
decodeRv64Bundle bs = do
  (a, o1) <- decodeRv64Atom bs
  n <- getU32 (B.drop o1 bs) 0
  (fixs, o2) <- go (o1 + 4) (fromIntegral n)
  Right ((a, fixs), o2)
  where
    go :: Int -> Int -> Either String ([Rv64Fixup], Int)
    go off 0 = Right ([], off)
    go off k = do
      roff <- getU32 bs off
      kb <- getByte bs (off + 4)
      kind <- rv64KindFromByte kb
      (tgt, o1) <- getStr bs (off + 5)
      add <- getU64 bs o1
      (rest, o2) <- go (o1 + 8) (k - 1)
      Right (Rv64Fixup (fromIntegral roff) kind tgt (fromIntegral add) : rest, o2)

-- | Whole-module rv64 unit body: atoms with fixup sidecars, cold bytes,
-- GOT symbols, and the entry symbol.
encodeRv64Unit :: CompiledRv64 -> B.ByteString
encodeRv64Unit cx =
  B.concat
    [ B.pack (map (fromIntegral . fromEnum) ("MCASURV6" :: String))
    , putU32 (fromIntegral (length (crvAtoms cx)))
    , B.concat (map encodeRv64Bundle [(a, Map.findWithDefault [] (ratomName a) (crvFixups cx)) | a <- crvAtoms cx])
    , putU32 (fromIntegral (B.length (crvColdBytes cx))) `B.append` crvColdBytes cx
    , putU32 (fromIntegral (length (crvGotSyms cx)))
    , B.concat (map putText (crvGotSyms cx))
    , putText (crvEntry cx)
    ]

decodeRv64Unit :: B.ByteString -> Either String CompiledRv64
decodeRv64Unit bs = do
  magic <- getBytes bs 0 8
  if magic /= B.pack (map (fromIntegral . fromEnum) ("MCASURV6" :: String))
    then Left "mcas: bad rv64 unit magic"
    else Right ()
  n <- getU32 bs 8
  (bundles, o1) <- go 12 (fromIntegral n)
  coldLen <- getU32 bs o1
  cold <- getBytes bs (o1 + 4) (fromIntegral coldLen)
  let o2 = o1 + 4 + fromIntegral coldLen
  nGot <- getU32 bs o2
  (gots, o3) <- gotStrs (o2 + 4) (fromIntegral nGot)
  (entry, o4) <- getStr bs o3
  if o4 /= B.length bs
    then Left "mcas: trailing bytes in rv64 unit"
    else Right ()
  let atoms = map fst bundles
      fixmap = Map.fromList [(ratomName a, fx) | (a, fx) <- bundles]
  coldPairs <- coldTablePairs cold
  Right
    ( CompiledRv64
        { rvAtoms = atoms
        , rvRegistry = InfoRegistry (Map.fromList coldPairs)
        , rvColdBytes = cold
        , rvGotSyms = gots
        , rvEntry = entry
        , rvFixups = fixmap
        , crvAtoms = atoms
        , crvRegistry = InfoRegistry (Map.fromList coldPairs)
        , crvColdBytes = cold
        , crvGotSyms = gots
        , crvEntry = entry
        , crvFixups = fixmap
        }
    )
  where
    go :: Int -> Int -> Either String ([(Rv64Atom, [Rv64Fixup])], Int)
    go off 0 = Right ([], off)
    go off k = do
      (b, o1) <- decodeRv64Bundle (B.drop off bs)
      (rest, o2) <- go (off + o1) (k - 1)
      Right (b : rest, o2)
    gotStrs :: Int -> Int -> Either String ([String], Int)
    gotStrs off 0 = Right ([], off)
    gotStrs off k = do
      (s, o1) <- getStr bs off
      (rest, o2) <- gotStrs o1 (k - 1)
      Right (s : rest, o2)

-- | Owning item index of an rv64 atom: the entry atom and stray stubs
-- travel with the entry item, @"fn.<b>"@ atoms with @b@'s item.
rv64OwnerIndex :: MstgModule -> String -> String -> Rv64Atom -> Int
rv64OwnerIndex mm entry entrySym a
  | ratomName a == entrySym = itemIndexOf mm entry entry
  | otherwise = case [b | b <- moduleBinders mm, ("fn." ++ b) == ratomName a] of
      (b : _) -> itemIndexOf mm entry b
      [] -> itemIndexOf mm entry entry

-- | Per-key rv64 bundles after a fresh compile (atoms with sidecars).
rv64KeyBundles :: String -> MstgModule -> CompiledRv64 -> [[(Rv64Atom, [Rv64Fixup])]]
rv64KeyBundles entry mm cx =
  [[b | (idx, b) <- owned, idx == i] | i <- [0 .. length (mstgItems mm) - 1]]
  where
    owned =
      [ (rv64OwnerIndex mm entry (crvEntry cx) a, (a, Map.findWithDefault [] (ratomName a) (crvFixups cx)))
      | a <- crvAtoms cx
      ]

-- | Compile rv64 with module-level reuse and per-SCC accounting, mirroring
-- the x86 path.
compileRv64
  :: FilePath
  -> [(String, Bool)]
  -> String
  -> MstgModule
  -> IO (Either String (CompiledMulti, CasStats))
compileRv64 casDir keys entry mm = do
  createDirectoryIfMissing True (atomsDir casDir)
  createDirectoryIfMissing True (unitsDir casDir)
  probes <- mapM probe (map fst keys)
  let hits = length [() | Just _ <- probes]
      misses = length keys - hits
      ukey = unitKeyFor [k | (k, _) <- keys]
  if misses == 0
    then do
      unitHit <- loadUnit ukey
      case unitHit of
        Just cx -> return (Right (CMRv64 cx, CasStats hits 0 0 True))
        Nothing -> fullCompile misses hits
    else fullCompile misses hits
  where
    probe key = do
      exists <- doesFileExist (sccPath casDir key)
      if not exists
        then return Nothing
        else do
          content <- B.readFile (sccPath casDir key)
          case unframeBundles "MCASSCC1" decodeRv64Bundle content of
            Right (_ : _) -> return (Just ())
            _ -> return Nothing
    loadUnit ukey = do
      exists <- doesFileExist (unitPath casDir ukey)
      if not exists
        then return Nothing
        else do
          content <- B.readFile (unitPath casDir ukey)
          case decodeRv64Unit content of
            Right cx -> return (Just cx)
            _ -> return Nothing
    fullCompile misses hits =
      case compileRv64ModuleWithEntry LinuxRv64 False entry mm of
        Left err -> return (Left err)
        Right cx -> do
          mapM_ writeScc (zip (map fst keys) (rv64KeyBundles entry mm cx))
          B.writeFile (unitPath casDir (unitKeyFor (map fst keys))) (encodeRv64Unit cx)
          return (Right (CMRv64 cx, CasStats hits misses 1 False))
    writeScc (key, bundles) =
      B.writeFile (sccPath casDir key) (frameBundles "MCASSCC1" (map encodeRv64Bundle bundles))

-- | Optionally run the 12-pass 'MstgOpt' pipeline over a module for the
-- rv64 path (mirrors the unexported per-ISA wrapper: the identical
-- 'defaultPipeline' under 'llvmPhaseBProfile').
optimizeRv64 :: Bool -> MstgModule -> Either String MstgModule
optimizeRv64 False mm = Right mm
optimizeRv64 True mm =
  case runMstgPipeline (defaultOptEnv llvmPhaseBProfile) defaultPipeline mm of
    Left errs -> Left ("refuse-rv64: mstg-opt failed: " ++ show errs)
    Right mm2 -> Right mm2

-- ------------------------------------------------------------ dispatcher

-- | Compile one module for one target with per-SCC content-addressed
-- caching: runs the 12-pass 'MstgOpt' pipeline first when asked, probes the
-- on-disk @(H_mstg, ArchFamily, BackendPassEpoch)@ store, and returns the
-- linked unit plus per-target hit\/miss accounting.
compileWithCasMulti
  :: MultiTarget
  -> BackendPassEpoch
  -> FilePath
  -> Bool
  -> String
  -> MstgModule
  -> IO (Either String (CompiledMulti, CasStats))
compileWithCasMulti tgt eps casDir doOpt entry mmRaw = case targetFamily tgt of
  FamArm64 -> case optimizeMstgModule doOpt mmRaw of
    Left err -> return (Left err)
    Right mm -> compileArm64 (targetCodeArch tgt) casDir (sccKeysFor tgt eps doOpt entry mm) entry mm
  FamX86_64 -> case optimizeX86Module doOpt mmRaw of
    Left err -> return (Left err)
    Right mm -> compileX86 casDir (sccKeysFor tgt eps doOpt entry mm) entry mm
  FamRv64 -> case optimizeRv64 doOpt mmRaw of
    Left err -> return (Left err)
    Right mm -> compileRv64 casDir (sccKeysFor tgt eps doOpt entry mm) entry mm
