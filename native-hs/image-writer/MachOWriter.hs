-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell 64-bit ARM64 macOS @MH_EXECUTE@ PIE emitter with a
-- deterministic ad-hoc @LC_CODE_SIGNATURE@, plus a multi-symbol
-- @MH_DYLIB@ emitter and an in-place slot patcher that re-signs only the
-- touched 4 KB pages.
--
-- The writer lowers a linked 'CodeAtom' DAG ('linkReachable' order) into a
-- complete Mach-O image: @__PAGEZERO@, @__TEXT@ (@__text@ + @__cstring@,
-- 16 KB segment alignment), @__LINKEDIT@, @LC_DYLD_INFO_ONLY@ (empty: the
-- images trap to no dyld imports), @LC_DYLD_EXPORTS_TRIE@, @LC_SYMTAB@
-- \/@LC_DYSYMTAB@, @LC_LOAD_DYLINKER@, @LC_UUID@ (content-hash derived),
-- @LC_BUILD_VERSION@, @LC_MAIN@ (executables) or @LC_ID_DYLIB@ (dylibs),
-- @LC_LOAD_DYLIB@ (@libSystem@), and @LC_CODE_SIGNATURE@ (ad-hoc
-- @CS_CodeDirectory@ with per-4 KB page SHA-256 digests computed via
-- 'MstgCasHasher.sha256'; flags carry only @CS_ADHOC@).
module MachOWriter
  ( emitMachO
  , machOBase
  , machOSegAlign
  , buildTrie
  , buildTrieMulti
  , emitMachODylib
  , patchMachOAtomInPlace
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.List (sortOn)
import Data.Word (Word8, Word32, Word64)
import System.CPUTime (getCPUTime)
import CodeAtom
import MstgCasHasher (sha256)

-- | Canonical ARM64 macOS image base.
machOBase :: Word64
machOBase = 0x100000000

-- | Apple Silicon segment alignment (16 KB).
machOSegAlign :: Int
machOSegAlign = 0x4000

-- ------------------------------------------------------------ constants

mhMagic64, cpuArm64 :: Word32
mhMagic64 = 0xFEEDFACF
cpuArm64 = 0x0100000C

mhExecute :: Word32
mhExecute = 2

mhDylib :: Word32
mhDylib = 6

mhFlags :: Word32
mhFlags = 0x200085 -- MH_PIE | MH_DYLDLINK | MH_NOUNDEFS | MH_TWOLEVEL

-- | Dylib flags: @MH_NOUNDEFS | MH_DYLDLINK | MH_TWOLEVEL@ (no @MH_PIE@;
-- executables, not libraries, carry @MH_PIE@).
mhDylibFlags :: Word32
mhDylibFlags = 0x85

lcSegment64, lcSymtab, lcDysymtab :: Word32
lcSegment64 = 0x19
lcSymtab = 0x2
lcDysymtab = 0xB

lcIdDylib :: Word32
lcIdDylib = 0xD

lcLoadDylinker, lcUuid, lcBuildVersion, lcMain, lcLoadDylib :: Word32
lcLoadDylinker = 0xE
lcUuid = 0x1B
lcBuildVersion = 0x32
lcMain = 0x80000028
lcLoadDylib = 0xC

lcDyldInfoOnly, lcDyldExportsTrie, lcCodeSignature :: Word32
lcDyldInfoOnly = 0x22
lcDyldExportsTrie = 0x33
lcCodeSignature = 0x1D

csMagicSuperblob, csMagicCodedir :: Word32
csMagicSuperblob = 0xFADE0CC0
csMagicCodedir = 0xFADE0C02

csVersion :: Word32
csVersion = 0x20400

csFlags :: Word32
csFlags = 0x2 -- CS_ADHOC only (exactly what `codesign -s -` emits)

pageShift :: Word8
pageShift = 12 -- 2^12 = 4096

-- ------------------------------------------------------------ small builders

-- | Unsigned LEB128.
uleb128 :: Word64 -> B.ByteString
uleb128 v
  | v < 128 = B.singleton (fromIntegral v)
  | otherwise = B.cons (fromIntegral (v .&. 0x7F) .|. 0x80) (uleb128 (v `shiftR` 7))

putStrPadded :: Int -> String -> BB.Builder
putStrPadded n s =
  BB.byteString (B.take n (B.concat [B.pack (map (fromIntegral . fromEnum) s), B.replicate n 0]))

putZeros :: Int -> BB.Builder
putZeros n = BB.byteString (B.replicate n 0)

-- ------------------------------------------------------------ emission

-- | Emit a complete Mach-O executable.
--
-- Arguments: linked-order atoms (entry first, as 'linkReachable' returns),
-- the entry symbol (@"_main"@), and the code-directory identity (program
-- name). Fails on non-Darwin atoms, missing entries, or trie-size drift.
emitMachO :: [CodeAtom] -> String -> String -> Either String B.ByteString
emitMachO atoms entry ident = do
  mapM_ requireDarwin atoms
  lay <- layoutAtoms atoms
  let codeLen = alCodeSize lay
      rodataLen = alRodataSize lay
      hasRodata = rodataLen > 0
      nsects = if hasRodata then 2 else 1 :: Int
      names = concatMap atomExports atoms
      strtab = B.concat (B.singleton 0 : [B.pack (map (fromIntegral . fromEnum) (n ++ "\0")) | n <- names])
      strLen = B.length strtab
      nsyms = length names
      trieLenGuess = length entry + 12
  -- Command sizes (fixed given nsects / nsyms / trie length guess).
  let pagezeroSize = 72
      segTextSize = 72 + 80 * nsects
      segLinkeditSize = 72
      dyldInfoSize = 48
      exportsTrieSize = 16
      symtabSize = 24
      dysymtabSize = 80
      dylinkerSize = 12 + alignUp (length ("/usr/lib/dyld" :: String) + 1) 8
      uuidSize = 24
      buildVerSize = 24
      mainSize = 24
      dylibPath = "/usr/lib/libSystem.B.dylib" :: String
      dylibSize = 24 + alignUp (length dylibPath + 1) 8
      codesigSize = 16
      ncmds = 13
      sizeofcmds =
        pagezeroSize + segTextSize + segLinkeditSize + dyldInfoSize + exportsTrieSize + symtabSize + dysymtabSize + dylinkerSize + uuidSize + buildVerSize + mainSize + dylibSize + codesigSize
      hdrSize = 32 + sizeofcmds
      textOff = alignUp hdrSize 16
      textVma = machOBase + fromIntegral textOff
      rodataOff = alignUp (textOff + codeLen) 8
      rodataVma = machOBase + fromIntegral rodataOff
      sigOff = alignUp (rodataOff + rodataLen) machOSegAlign
      nSlots = (sigOff + 4095) `div` 4096
      identBytes = B.pack (map (fromIntegral . fromEnum) (ident ++ "\0"))
      identPad = alignUp (B.length identBytes) 8
      cdLen = 88 + identPad + 32 * nSlots
      sigSize = 20 + cdLen
      trieOff = 0
      symOff = alignUp (trieOff + trieLenGuess) 8
      strOff = symOff + 16 * nsyms
      sigDataOff = alignUp (strOff + strLen) 8
  img <- placeAndPatch DarwinArm64 textVma rodataVma entry lay
  let trie = buildTrie entry (liEntryVma img)
  if B.length trie /= trieLenGuess
    then Left "emitMachO: exports-trie size drift (address width changed)"
    else Right ()
  entryCodeOff <- maybe (Left "emitMachO: entry atom missing") Right (lookup entry [(e, paCodeOff p) | p <- liPlaced img, e <- atomExports (paAtom p)])
  -- LINKEDIT prefix (everything before the signature blob).
  let symtab = buildSymtab img strtab
      linkPrefix =
        B.concat
          [ trie
          , B.replicate (symOff - B.length trie) 0
          , symtab
          , strtab
          , B.replicate (sigDataOff - strOff - strLen) 0
          ]
  -- Headers with a zero UUID; the UUID is the content hash of the
  -- pre-signature file, so it must be computed before page hashing.
  let hdr0 = buildHeaders ncmds sizeofcmds textOff rodataOff sigOff nsects codeLen rodataLen textVma rodataVma nsyms (symOff + sigOff) (strOff + sigOff) strLen (sigDataOff + sigOff) sigSize trieLenGuess (entryCodeOff + textOff) B.empty
  if B.length hdr0 /= hdrSize
    then Left "emitMachO: header size mismatch (load-command accounting drift)"
    else Right ()
  let preSig0 = B.concat [hdr0, B.replicate (textOff - B.length hdr0) 0, liCode img, B.replicate (rodataOff - textOff - B.length (liCode img)) 0, liRodata img, B.replicate (sigOff - rodataOff - B.length (liRodata img)) 0]
      uuid = B.take 16 (sha256 preSig0)
      hdr = buildHeaders ncmds sizeofcmds textOff rodataOff sigOff nsects codeLen rodataLen textVma rodataVma nsyms (symOff + sigOff) (strOff + sigOff) strLen (sigDataOff + sigOff) sigSize trieLenGuess (entryCodeOff + textOff) uuid
      preSig = B.concat [hdr, B.replicate (textOff - B.length hdr) 0, liCode img, B.replicate (rodataOff - textOff - B.length (liCode img)) 0, liRodata img, B.replicate (sigOff - rodataOff - B.length (liRodata img)) 0]
  if B.length preSig /= sigOff
    then Left "emitMachO: pre-signature size mismatch"
    else Right ()
  let hashes = [sha256 (B.take 4096 (B.drop (4096 * i) preSig)) | i <- [0 .. nSlots - 1]]
      cd = buildCodedir sigOff identBytes identPad nSlots hashes
      -- NOTE: code-signing blobs are big-endian (Apple network order) even
      -- though the surrounding Mach-O structures are little-endian. The
      -- CodeDirectory lives at SuperBlob index slot 0 (CSSLOT_CODEDIRECTORY).
      superblob = B.concat [word32be csMagicSuperblob, word32be (fromIntegral (20 + B.length cd)), word32be 1, word32be 0, word32be 20, cd]
  Right (B.concat [preSig, linkPrefix, superblob])
  where
    requireDarwin a =
      if atomArch a /= DarwinArm64
        then Left ("emitMachO: non-DarwinArm64 atom: " ++ atomId a)
        else Right ()
    word32be = BL.toStrict . BB.toLazyByteString . BB.word32BE

-- | Emit a complete @MH_DYLIB@ image exporting every atom export.
--
-- Arguments: linked-order atoms (entry first, as 'linkReachable' returns),
-- the entry symbol (required to be exported, for VMA sanity, but no
-- @LC_MAIN@ is emitted: dylibs have no entry point), and the identity
-- (install name for @LC_ID_DYLIB@ plus the code-directory identifier).
-- The exports trie maps every exported symbol to its VMA (sorted by name).
-- Fails on non-Darwin atoms or a missing entry symbol.
--
-- The 'CS_CodeDirectory' @codeLimit@ covers the whole file prefix up to the
-- signature blob (headers, code, rodata, and the LINKEDIT tables), because
-- dyld refuses to load a dylib whose signature does not cover everything
-- up to the signature (@code signature does not cover entire file@).
emitMachODylib :: [CodeAtom] -> String -> String -> Either String B.ByteString
emitMachODylib atoms entry ident = do
  mapM_ requireDarwin atoms
  lay <- layoutAtoms atoms
  let codeLen = alCodeSize lay
      rodataLen = alRodataSize lay
      hasRodata = rodataLen > 0
      nsects = if hasRodata then 2 else 1 :: Int
      names = concatMap atomExports atoms
      strtab = B.concat (B.singleton 0 : [B.pack (map (fromIntegral . fromEnum) (n ++ "\0")) | n <- names])
      strLen = B.length strtab
      nsyms = length names
      pagezeroSize = 72
      segTextSize = 72 + 80 * nsects
      segLinkeditSize = 72
      dyldInfoSize = 48
      exportsTrieSize = 16
      symtabSize = 24
      dysymtabSize = 80
      dylinkerSize = 12 + alignUp (length ("/usr/lib/dyld" :: String) + 1) 8
      uuidSize = 24
      buildVerSize = 24
      idDylibSize = 24 + alignUp (length ident + 1) 8
      dylibPath = "/usr/lib/libSystem.B.dylib" :: String
      dylibSize = 24 + alignUp (length dylibPath + 1) 8
      codesigSize = 16
      ncmds = 13
      sizeofcmds =
        pagezeroSize + segTextSize + segLinkeditSize + dyldInfoSize + exportsTrieSize + symtabSize + dysymtabSize + dylinkerSize + uuidSize + buildVerSize + idDylibSize + dylibSize + codesigSize
      hdrSize = 32 + sizeofcmds
      textOff = alignUp hdrSize 16
      textVma = machOBase + fromIntegral textOff
      rodataOff = alignUp (textOff + codeLen) 8
      rodataVma = machOBase + fromIntegral rodataOff
      sigOff = alignUp (rodataOff + rodataLen) machOSegAlign
      identBytes = B.pack (map (fromIntegral . fromEnum) (ident ++ "\0"))
      identPad = alignUp (B.length identBytes) 8
  -- 'placeAndPatch' fails when @entry@ is not exported; the entry VMA is
  -- only a sanity anchor since no LC_MAIN is emitted.
  img <- placeAndPatch DarwinArm64 textVma rodataVma entry lay
  let trie = buildTrieMulti [(n, v) | (n, v, _) <- liSymbols img]
      trieLen = B.length trie
      symOff = alignUp trieLen 8
      strOff = symOff + 16 * nsyms
      sigDataOff = alignUp (strOff + strLen) 8
      -- Everything up to the signature blob is hashed (dyld requirement).
      codeLimit = sigOff + sigDataOff
      nSlots = (codeLimit + 4095) `div` 4096
      cdLen = 88 + identPad + 32 * nSlots
      sigSize = 20 + cdLen
      symtab = buildSymtab img strtab
      linkPrefix =
        B.concat
          [ trie
          , B.replicate (symOff - B.length trie) 0
          , symtab
          , strtab
          , B.replicate (sigDataOff - strOff - strLen) 0
          ]
      hdr0 = buildHeadersDylib ncmds sizeofcmds textOff rodataOff sigOff nsects codeLen rodataLen textVma rodataVma nsyms (symOff + sigOff) (strOff + sigOff) strLen (sigDataOff + sigOff) sigSize trieLen ident B.empty
  if B.length hdr0 /= hdrSize
    then Left "emitMachODylib: header size mismatch (load-command accounting drift)"
    else Right ()
  if B.length linkPrefix /= sigDataOff
    then Left "emitMachODylib: linkedit prefix size mismatch"
    else Right ()
  let preSig0 = B.concat [hdr0, B.replicate (textOff - B.length hdr0) 0, liCode img, B.replicate (rodataOff - textOff - B.length (liCode img)) 0, liRodata img, B.replicate (sigOff - rodataOff - B.length (liRodata img)) 0]
      uuid = B.take 16 (sha256 preSig0)
      hdr = buildHeadersDylib ncmds sizeofcmds textOff rodataOff sigOff nsects codeLen rodataLen textVma rodataVma nsyms (symOff + sigOff) (strOff + sigOff) strLen (sigDataOff + sigOff) sigSize trieLen ident uuid
      preSig = B.concat [hdr, B.replicate (textOff - B.length hdr) 0, liCode img, B.replicate (rodataOff - textOff - B.length (liCode img)) 0, liRodata img, B.replicate (sigOff - rodataOff - B.length (liRodata img)) 0, linkPrefix]
  if B.length preSig /= codeLimit
    then Left "emitMachODylib: pre-signature size mismatch"
    else Right ()
  let hashes = [sha256 (B.take (min 4096 (codeLimit - 4096 * i)) (B.drop (4096 * i) preSig)) | i <- [0 .. nSlots - 1]]
      cd = buildCodedir codeLimit identBytes identPad nSlots hashes
      -- NOTE: code-signing blobs are big-endian (Apple network order) even
      -- though the surrounding Mach-O structures are little-endian. The
      -- CodeDirectory lives at SuperBlob index slot 0 (CSSLOT_CODEDIRECTORY).
      -- 'preSig' already ends with the LINKEDIT prefix; only the SuperBlob
      -- follows.
      superblob = B.concat [word32be csMagicSuperblob, word32be (fromIntegral (20 + B.length cd)), word32be 1, word32be 0, word32be 20, cd]
  Right (B.concat [preSig, superblob])
  where
    requireDarwin a =
      if atomArch a /= DarwinArm64
        then Left ("emitMachODylib: non-DarwinArm64 atom: " ++ atomId a)
        else Right ()
    word32be = BL.toStrict . BB.toLazyByteString . BB.word32BE

-- | Map an entry symbol to its section number (1 = @__text@, 2 = @__cstring@).
sectionOf :: LinkedImage -> String -> Word8
sectionOf img e = case [k | (n, _, k) <- liSymbols img, n == e] of
  (SymRodata : _) -> 2
  _ -> 1

-- | @LC_SYMTAB@ contents: @nlist_64@ array in link order.
-- The string table is @"\\0" <> name <> "\\0" ...@, so @n_strx@ is a prefix
-- scan over name lengths.
buildSymtab :: LinkedImage -> B.ByteString -> B.ByteString
buildSymtab img _ = B.concat (go 1 (liSymbols img))
  where
    go _ [] = []
    go off ((n, v, _) : rest) =
      B.concat [word32le (fromIntegral off), B.pack [0x0F, sectionOf img n, 0, 0], word64le v]
        : go (off + length n + 1) rest
    word32le w = BL.toStrict (BB.toLazyByteString (BB.word32LE w))
    word64le w = BL.toStrict (BB.toLazyByteString (BB.word64LE w))

-- | Minimal exports trie mapping the entry name to its VMA:
-- root node (@terminalSize 0@, one child) plus a terminal child node
-- (@flags 0@, address, no children). Defined via 'buildTrieMulti'; the
-- single-entry encoding is byte-identical to the original formula.
buildTrie :: String -> Word64 -> B.ByteString
buildTrie name vma = buildTrieMulti [(name, vma)]

-- | Multi-symbol exports trie: the root node has @terminalSize 0@ and one
-- child per export (sorted by name, so emission is deterministic). Each
-- child edge is the full symbol name (NUL-terminated); each child node is
-- terminal (@terminalSize = 1 + len(address) + 1@, @flags 0@, address as
-- @uLEB128@, @nchildren 0@).
--
-- Child offsets are resolved by fixpoint iteration: an edge encodes the
-- offset of its child node, but that offset depends on the encoded length
-- of the earlier edges, which depends on the offsets. Offset magnitudes
-- only grow, so starting from all-one-byte widths converges in a couple of
-- rounds.
buildTrieMulti :: [(String, Word64)] -> B.ByteString
buildTrieMulti pairs =
  let sorted = sortOn fst pairs
      n = length sorted
      edges = [B.pack (map (fromIntegral . fromEnum) (nm ++ "\0")) | (nm, _) <- sorted]
      nodes = [childNode v | (_, v) <- sorted]
      childNode v =
        let addrBytes = uleb128 v
         in B.concat [uleb128 (fromIntegral (1 + B.length addrBytes + 1)), B.singleton 0, addrBytes, B.singleton 0]
      -- Layout for one assignment of per-edge offset widths: the root
      -- length and the child offsets.
      layout ws =
        let rootLenBytes = 1 + B.length (uleb128 (fromIntegral n)) + sum (zipWith (+) (map B.length edges) ws)
         in (rootLenBytes, take n (scanl (+) rootLenBytes (map B.length nodes)))
      -- One round: child offsets implied by the current widths, and their
      -- resulting widths.
      step ws = let (_, childOffs) = layout ws in map (B.length . uleb128 . fromIntegral) childOffs
      fixpoint ws =
        let next = step ws
         in if next == ws then ws else fixpoint next
      widths = fixpoint (replicate n 1)
      (_, offs) = layout widths
      root = B.concat ([B.singleton 0, uleb128 (fromIntegral n)] ++ zipWith B.append edges (map (uleb128 . fromIntegral) offs))
   in B.concat (root : nodes)

-- | All 13 load commands plus the 32-byte header.
buildHeaders
  :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Word64 -> Word64 -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> B.ByteString -> B.ByteString
buildHeaders ncmds sizeofcmds textOff rodataOff sigOff nsects codeLen rodataLen textVma rodataVma nsyms symOff strOff strLen sigDataAbs sigSize trieLen entryOff uuid =
  BL.toStrict
    ( BB.toLazyByteString
        ( mconcat
            [ BB.word32LE mhMagic64
            , BB.word32LE cpuArm64
            , BB.word32LE 0 -- cpusubtype: CPU_SUBTYPE_ARM64_ALL
            , BB.word32LE mhExecute
            , BB.word32LE (fromIntegral ncmds)
            , BB.word32LE (fromIntegral sizeofcmds)
            , BB.word32LE mhFlags
            , BB.word32LE 0 -- reserved
            -- LC_SEGMENT_64 __PAGEZERO
            , BB.word32LE lcSegment64
            , BB.word32LE 72
            , putStrPadded 16 "__PAGEZERO"
            , BB.word64LE 0
            , BB.word64LE machOBase -- vmsize 0x100000000
            , BB.word64LE 0
            , BB.word64LE 0
            , BB.word32LE 0
            , BB.word32LE 0
            , BB.word32LE 0
            , BB.word32LE 0
            -- LC_SEGMENT_64 __TEXT
            , BB.word32LE lcSegment64
            , BB.word32LE (fromIntegral (72 + 80 * nsects))
            , putStrPadded 16 "__TEXT"
            , BB.word64LE machOBase
            , BB.word64LE (fromIntegral sigOff) -- vmsize
            , BB.word64LE 0 -- fileoff
            , BB.word64LE (fromIntegral sigOff) -- filesize
            , BB.word32LE 5 -- maxprot R-X
            , BB.word32LE 5 -- initprot R-X
            , BB.word32LE (fromIntegral nsects)
            , BB.word32LE 0 -- flags
            -- section_64 __text
            , putStrPadded 16 "__text"
            , putStrPadded 16 "__TEXT"
            , BB.word64LE textVma
            , BB.word64LE (fromIntegral codeLen)
            , BB.word32LE (fromIntegral textOff)
            , BB.word32LE 2 -- align: 2^2
            , BB.word32LE 0 -- reloff
            , BB.word32LE 0 -- nreloc
            , BB.word32LE 0x80000400 -- PURE_INSTRUCTIONS | SOME_INSTRUCTIONS
            , BB.word32LE 0
            , BB.word32LE 0
            , BB.word32LE 0
            -- section_64 __cstring (only when rodata is present)
            , if rodataLen > 0
                then
                  mconcat
                    [ putStrPadded 16 "__cstring"
                    , putStrPadded 16 "__TEXT"
                    , BB.word64LE rodataVma
                    , BB.word64LE (fromIntegral rodataLen)
                    , BB.word32LE (fromIntegral rodataOff)
                    , BB.word32LE 0 -- align: 2^0
                    , BB.word32LE 0
                    , BB.word32LE 0
                    , BB.word32LE 0x2 -- S_CSTRING_LITERALS
                    , BB.word32LE 0
                    , BB.word32LE 0
                    , BB.word32LE 0
                    ]
                else mempty
            -- LC_SEGMENT_64 __LINKEDIT
            , BB.word32LE lcSegment64
            , BB.word32LE 72
            , putStrPadded 16 "__LINKEDIT"
            , BB.word64LE (machOBase + fromIntegral sigOff)
            , BB.word64LE (fromIntegral (alignUp (sigDataAbs - sigOff + sigSize) machOSegAlign)) -- vmsize
            , BB.word64LE (fromIntegral sigOff) -- fileoff
            , BB.word64LE (fromIntegral (sigDataAbs - sigOff + sigSize)) -- filesize
            , BB.word32LE 1 -- maxprot R--
            , BB.word32LE 1 -- initprot R--
            , BB.word32LE 0 -- nsects
            , BB.word32LE 0 -- flags
            -- LC_DYLD_INFO_ONLY (empty: no rebase/bind/export opcodes)
            , BB.word32LE lcDyldInfoOnly
            , BB.word32LE 48
            , putZeros 40
            -- LC_DYLD_EXPORTS_TRIE
            , BB.word32LE lcDyldExportsTrie
            , BB.word32LE 16
            , BB.word32LE (fromIntegral sigOff) -- dataoff (LINKEDIT start)
            , BB.word32LE (fromIntegral trieLen) -- datasize
            -- LC_SYMTAB
            , BB.word32LE lcSymtab
            , BB.word32LE 24
            , BB.word32LE (fromIntegral symOff)
            , BB.word32LE (fromIntegral nsyms)
            , BB.word32LE (fromIntegral strOff)
            , BB.word32LE (fromIntegral strLen)
            -- LC_DYSYMTAB (all symbols are external definitions)
            , BB.word32LE lcDysymtab
            , BB.word32LE 80
            , BB.word32LE 0 -- ilocalsym
            , BB.word32LE 0 -- nlocalsym
            , BB.word32LE 0 -- iextdefsym
            , BB.word32LE (fromIntegral nsyms) -- nextdefsym
            , BB.word32LE (fromIntegral nsyms) -- iundefsym
            , BB.word32LE 0 -- nundefsym
            , putZeros 48
            -- LC_LOAD_DYLINKER
            , BB.word32LE lcLoadDylinker
            , BB.word32LE (fromIntegral (12 + alignUp (length ("/usr/lib/dyld" :: String) + 1) 8))
            , BB.word32LE 12
            , putStrPadded (alignUp (length ("/usr/lib/dyld" :: String) + 1) 8) "/usr/lib/dyld"
            -- LC_UUID (content-hash derived; zero while hashing)
            , BB.word32LE lcUuid
            , BB.word32LE 24
            , BB.byteString (B.take 16 (B.concat [uuid, B.replicate 16 0]))
            -- LC_BUILD_VERSION (macOS 11.0 min, 14.0 SDK)
            , BB.word32LE lcBuildVersion
            , BB.word32LE 24
            , BB.word32LE 1 -- PLATFORM_MACOS
            , BB.word32LE 0x0B0000 -- minos 11.0.0
            , BB.word32LE 0x0E0000 -- sdk 14.0.0
            , BB.word32LE 0 -- ntools
            -- LC_MAIN
            , BB.word32LE lcMain
            , BB.word32LE 24
            , BB.word64LE (fromIntegral entryOff)
            , BB.word64LE 0 -- stacksize
            -- LC_LOAD_DYLIB libSystem
            , BB.word32LE lcLoadDylib
            , BB.word32LE (fromIntegral (24 + alignUp (length ("/usr/lib/libSystem.B.dylib" :: String) + 1) 8))
            , BB.word32LE 24
            , BB.word32LE 2 -- timestamp
            , BB.word32LE ((1345 `shiftL` 16) .|. (0 `shiftL` 8) .|. 0) -- current_version
            , BB.word32LE ((1 `shiftL` 16) .|. (0 `shiftL` 8) .|. 0) -- compatibility_version
            , putStrPadded (alignUp (length ("/usr/lib/libSystem.B.dylib" :: String) + 1) 8) "/usr/lib/libSystem.B.dylib"
            -- LC_CODE_SIGNATURE
            , BB.word32LE lcCodeSignature
            , BB.word32LE 16
            , BB.word32LE (fromIntegral sigDataAbs)
            , BB.word32LE (fromIntegral sigSize)
            ]
        )
    )

-- | All 13 dylib load commands plus the 32-byte header: identical to
-- 'buildHeaders' except the filetype is @MH_DYLIB@, the flags drop
-- @MH_PIE@, and the @LC_MAIN@ slot carries @LC_ID_DYLIB@ (a
-- @dylib_command@: name offset, timestamp, current and compatibility
-- versions, then the NUL-terminated install name). Kept as a deliberate
-- copy so 'buildHeaders' stays byte-identical.
buildHeadersDylib
  :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Word64 -> Word64 -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> String -> B.ByteString -> B.ByteString
buildHeadersDylib ncmds sizeofcmds textOff rodataOff sigOff nsects codeLen rodataLen textVma rodataVma nsyms symOff strOff strLen sigDataAbs sigSize trieLen ident uuid =
  BL.toStrict
    ( BB.toLazyByteString
        ( mconcat
            [ BB.word32LE mhMagic64
            , BB.word32LE cpuArm64
            , BB.word32LE 0 -- cpusubtype: CPU_SUBTYPE_ARM64_ALL
            , BB.word32LE mhDylib
            , BB.word32LE (fromIntegral ncmds)
            , BB.word32LE (fromIntegral sizeofcmds)
            , BB.word32LE mhDylibFlags
            , BB.word32LE 0 -- reserved
            -- LC_SEGMENT_64 __PAGEZERO
            , BB.word32LE lcSegment64
            , BB.word32LE 72
            , putStrPadded 16 "__PAGEZERO"
            , BB.word64LE 0
            , BB.word64LE machOBase -- vmsize 0x100000000
            , BB.word64LE 0
            , BB.word64LE 0
            , BB.word32LE 0
            , BB.word32LE 0
            , BB.word32LE 0
            , BB.word32LE 0
            -- LC_SEGMENT_64 __TEXT
            , BB.word32LE lcSegment64
            , BB.word32LE (fromIntegral (72 + 80 * nsects))
            , putStrPadded 16 "__TEXT"
            , BB.word64LE machOBase
            , BB.word64LE (fromIntegral sigOff) -- vmsize
            , BB.word64LE 0 -- fileoff
            , BB.word64LE (fromIntegral sigOff) -- filesize
            , BB.word32LE 5 -- maxprot R-X
            , BB.word32LE 5 -- initprot R-X
            , BB.word32LE (fromIntegral nsects)
            , BB.word32LE 0 -- flags
            -- section_64 __text
            , putStrPadded 16 "__text"
            , putStrPadded 16 "__TEXT"
            , BB.word64LE textVma
            , BB.word64LE (fromIntegral codeLen)
            , BB.word32LE (fromIntegral textOff)
            , BB.word32LE 2 -- align: 2^2
            , BB.word32LE 0 -- reloff
            , BB.word32LE 0 -- nreloc
            , BB.word32LE 0x80000400 -- PURE_INSTRUCTIONS | SOME_INSTRUCTIONS
            , BB.word32LE 0
            , BB.word32LE 0
            , BB.word32LE 0
            -- section_64 __cstring (only when rodata is present)
            , if rodataLen > 0
                then
                  mconcat
                    [ putStrPadded 16 "__cstring"
                    , putStrPadded 16 "__TEXT"
                    , BB.word64LE rodataVma
                    , BB.word64LE (fromIntegral rodataLen)
                    , BB.word32LE (fromIntegral rodataOff)
                    , BB.word32LE 0 -- align: 2^0
                    , BB.word32LE 0
                    , BB.word32LE 0
                    , BB.word32LE 0x2 -- S_CSTRING_LITERALS
                    , BB.word32LE 0
                    , BB.word32LE 0
                    , BB.word32LE 0
                    ]
                else mempty
            -- LC_SEGMENT_64 __LINKEDIT
            , BB.word32LE lcSegment64
            , BB.word32LE 72
            , putStrPadded 16 "__LINKEDIT"
            , BB.word64LE (machOBase + fromIntegral sigOff)
            , BB.word64LE (fromIntegral (alignUp (sigDataAbs - sigOff + sigSize) machOSegAlign)) -- vmsize
            , BB.word64LE (fromIntegral sigOff) -- fileoff
            , BB.word64LE (fromIntegral (sigDataAbs - sigOff + sigSize)) -- filesize
            , BB.word32LE 1 -- maxprot R--
            , BB.word32LE 1 -- initprot R--
            , BB.word32LE 0 -- nsects
            , BB.word32LE 0 -- flags
            -- LC_DYLD_INFO_ONLY (empty: no rebase/bind/export opcodes)
            , BB.word32LE lcDyldInfoOnly
            , BB.word32LE 48
            , putZeros 40
            -- LC_DYLD_EXPORTS_TRIE
            , BB.word32LE lcDyldExportsTrie
            , BB.word32LE 16
            , BB.word32LE (fromIntegral sigOff) -- dataoff (LINKEDIT start)
            , BB.word32LE (fromIntegral trieLen) -- datasize
            -- LC_SYMTAB
            , BB.word32LE lcSymtab
            , BB.word32LE 24
            , BB.word32LE (fromIntegral symOff)
            , BB.word32LE (fromIntegral nsyms)
            , BB.word32LE (fromIntegral strOff)
            , BB.word32LE (fromIntegral strLen)
            -- LC_DYSYMTAB (all symbols are external definitions)
            , BB.word32LE lcDysymtab
            , BB.word32LE 80
            , BB.word32LE 0 -- ilocalsym
            , BB.word32LE 0 -- nlocalsym
            , BB.word32LE 0 -- iextdefsym
            , BB.word32LE (fromIntegral nsyms) -- nextdefsym
            , BB.word32LE (fromIntegral nsyms) -- iundefsym
            , BB.word32LE 0 -- nundefsym
            , putZeros 48
            -- LC_LOAD_DYLINKER
            , BB.word32LE lcLoadDylinker
            , BB.word32LE (fromIntegral (12 + alignUp (length ("/usr/lib/dyld" :: String) + 1) 8))
            , BB.word32LE 12
            , putStrPadded (alignUp (length ("/usr/lib/dyld" :: String) + 1) 8) "/usr/lib/dyld"
            -- LC_UUID (content-hash derived; zero while hashing)
            , BB.word32LE lcUuid
            , BB.word32LE 24
            , BB.byteString (B.take 16 (B.concat [uuid, B.replicate 16 0]))
            -- LC_BUILD_VERSION (macOS 11.0 min, 14.0 SDK)
            , BB.word32LE lcBuildVersion
            , BB.word32LE 24
            , BB.word32LE 1 -- PLATFORM_MACOS
            , BB.word32LE 0x0B0000 -- minos 11.0.0
            , BB.word32LE 0x0E0000 -- sdk 14.0.0
            , BB.word32LE 0 -- ntools
            -- LC_ID_DYLIB (install name; compat matches libSystem's 1.0.0)
            , BB.word32LE lcIdDylib
            , BB.word32LE (fromIntegral (24 + alignUp (length ident + 1) 8))
            , BB.word32LE 24 -- name offset
            , BB.word32LE 2 -- timestamp
            , BB.word32LE ((1 `shiftL` 16) .|. (0 `shiftL` 8) .|. 0) -- current_version 1.0.0
            , BB.word32LE ((1 `shiftL` 16) .|. (0 `shiftL` 8) .|. 0) -- compatibility_version 1.0.0
            , putStrPadded (alignUp (length ident + 1) 8) ident
            -- LC_LOAD_DYLIB libSystem
            , BB.word32LE lcLoadDylib
            , BB.word32LE (fromIntegral (24 + alignUp (length ("/usr/lib/libSystem.B.dylib" :: String) + 1) 8))
            , BB.word32LE 24
            , BB.word32LE 2 -- timestamp
            , BB.word32LE ((1345 `shiftL` 16) .|. (0 `shiftL` 8) .|. 0) -- current_version
            , BB.word32LE ((1 `shiftL` 16) .|. (0 `shiftL` 8) .|. 0) -- compatibility_version
            , putStrPadded (alignUp (length ("/usr/lib/libSystem.B.dylib" :: String) + 1) 8) "/usr/lib/libSystem.B.dylib"
            -- LC_CODE_SIGNATURE
            , BB.word32LE lcCodeSignature
            , BB.word32LE 16
            , BB.word32LE (fromIntegral sigDataAbs)
            , BB.word32LE (fromIntegral sigSize)
            ]
        )
    )

-- | Ad-hoc @CS_CodeDirectory@ (version @0x20400@, ad-hoc + linker-signed
-- flags, 4 KB pages, SHA-256) followed by the page hashes. All multi-byte
-- fields are big-endian per Apple's code-signing format.
buildCodedir :: Int -> B.ByteString -> Int -> Int -> [B.ByteString] -> B.ByteString
buildCodedir codeLimit identBytes identPad nSlots hashes =
  B.concat
    [ word32be csMagicCodedir
    , word32be (fromIntegral cdLen)
    , word32be csVersion
    , word32be csFlags
    , word32be (fromIntegral hashOff) -- hashOffset
    , word32be 88 -- identOffset
    , word32be 0 -- nSpecialSlots
    , word32be (fromIntegral nSlots) -- nCodeSlots
    , word32be (fromIntegral codeLimit) -- codeLimit
    , B.pack [32, 2, 1, pageShift] -- hashSize, hashType, platform, pageSize
    , word32be 0 -- spare2
    , word32be 0 -- scatterOffset
    , word32be 0 -- teamOffset
    , word32be 0 -- spare3
    , word64be (fromIntegral codeLimit) -- codeLimit64
    , word64be 0 -- execSegBase (file offset of __TEXT)
    , word64be (fromIntegral codeLimit) -- execSegLimit
    , word64be 1 -- execSegFlags (main binary)
    , B.take identPad (B.concat [identBytes, B.replicate identPad 0])
    , B.concat hashes
    ]
  where
    cdLen = 88 + identPad + 32 * nSlots
    hashOff = 88 + identPad
    word32be w = BL.toStrict (BB.toLazyByteString (BB.word32BE w))
    word64be w = BL.toStrict (BB.toLazyByteString (BB.word64BE w))

-- ------------------------------------------------------------ in-place patching

-- | Splice a replacement atom's code into an already-emitted image and
-- re-sign only the touched 4 KB pages.
--
-- This is 'CodeAtom.patchAtomInImage' operating on emitted bytes: the
-- replacement must keep the same atom identity, arch, alignment, and export
-- set, and its code must fit the old code slot (shorter replacements are
-- zero-padded). The replacement code is treated as unlinked input: its
-- relocs are re-patched at the atom's unchanged VMA (resolved against the
-- relaid-out symbol table, exactly like 'CodeAtom.placeAndPatch'), then the
-- linked span is spliced at the @__text@ file offset plus the atom's layout
-- offset; every 4 KB page intersecting the span is re-hashed with SHA-256
-- and the affected CodeDirectory digests are rewritten. Returns the patched
-- image plus the patch+resign CPU time in picoseconds (measured with
-- 'getCPUTime', hence 'IO').
--
-- Header parsing is deliberately local (little-endian readers plus one
-- big-endian reader for the code-signing blob) so the writer stays
-- dependency-free: @MachOVerifier@ does not import @MachOWriter@ either,
-- so importing it here would be cycle-safe, but a few local parsers avoid
-- coupling the emitter to the verifier's evolving checks.
patchMachOAtomInPlace :: [CodeAtom] -> String -> B.ByteString -> CodeAtom -> IO (Either String (B.ByteString, Integer))
patchMachOAtomInPlace atoms _entry img new = do
  t0 <- getCPUTime
  case patchPure of
    Left err -> return (Left err)
    Right patched ->
      -- Force the spine before stopping the clock; the byte arrays inside a
      -- strict 'B.ByteString' are already fully copied by 'spliceAt'.
      B.length patched `seq` do
        t1 <- getCPUTime
        return (Right (patched, t1 - t0))
  where
    patchPure :: Either String B.ByteString
    patchPure = do
      lay <- layoutAtoms atoms
      let ids = map atomId (alAtoms lay)
      idx <- maybe (Left ("patchMachOAtomInPlace: unknown atom: " ++ atomId new)) Right (findIdx (atomId new) ids)
      old <- maybe (Left "patchMachOAtomInPlace: index out of bounds") Right (indexAt (alAtoms lay) idx)
      coff <- maybe (Left "patchMachOAtomInPlace: index out of bounds") Right (indexAt (alCodeOffs lay) idx)
      if atomArch new /= atomArch old
        then Left "patchMachOAtomInPlace: arch changed"
        else Right ()
      if atomAlign new /= atomAlign old
        then Left "patchMachOAtomInPlace: alignment changed"
        else Right ()
      if atomExports new /= atomExports old
        then Left "patchMachOAtomInPlace: export set changed"
        else Right ()
      let slotLen = B.length (atomCode old)
          repCode = atomCode new
      if B.length repCode > slotLen
        then Left "patchMachOAtomInPlace: replacement code exceeds reserved slot"
        else Right ()
      textOff <- findTextOff img
      segBase <- findTextSegBase img
      (hashBase, nSlots, codeLimit) <- findSigInfo img
      -- Unchanged VMAs: the layout (hence every offset) is identical to
      -- emission time, so relocs re-patch to the same addresses.
      let codeBase = segBase + fromIntegral textOff
          rodataOff = alignUp (textOff + alCodeSize lay) 8
          rodataBase = segBase + fromIntegral rodataOff
          symVmas =
            concat
              [ [(e, vma) | e <- atomExports a]
              | (a, co, ro) <- zip3 (alAtoms lay) (alCodeOffs lay) (alRodataOffs lay)
              , let vma = if B.null (atomCode a) then rodataBase + fromIntegral ro else codeBase + fromIntegral co
              ]
          atomVma = codeBase + fromIntegral coff
          padded = B.concat [repCode, B.replicate (slotLen - B.length repCode) 0]
      linked <- foldRelocs symVmas atomVma repCode padded (atomRelocs new)
      let codeAbs = textOff + coff
      if codeAbs < 0 || codeAbs + slotLen > codeLimit
        then Left "patchMachOAtomInPlace: patch span outside codeLimit"
        else Right ()
      if codeAbs + slotLen > B.length img
        then Left "patchMachOAtomInPlace: patch span outside image"
        else Right ()
      spliced <- spliceAt img codeAbs linked
      let pageRange
            | slotLen <= 0 = []
            | otherwise = [(codeAbs `div` 4096) .. ((codeAbs + slotLen - 1) `div` 4096)]
      if any (\p -> p < 0 || p >= nSlots) pageRange
        then Left "patchMachOAtomInPlace: page outside code slots"
        else Right ()
      resign spliced hashBase codeLimit spliced pageRange
    -- Re-patch one atom's relocs at its unchanged VMA. Reloc sites must lie
    -- within the replacement code (not the zero tail).
    foldRelocs _ _ _ acc [] = Right acc
    foldRelocs symVmas atomVma repCode acc (r : rs) = do
      tvma <- maybe (Left ("patchMachOAtomInPlace: unresolved reloc target: " ++ rfTarget r)) Right (lookup (rfTarget r) symVmas)
      let target = tvma + fromIntegral (rfAddend r)
          place = atomVma + fromIntegral (rfOffset r)
          need = if rfKind r == Abs64 then 8 else 4
          off = rfOffset r
      if off < 0 || off + need > B.length repCode
        then Left "patchMachOAtomInPlace: reloc out of bounds of replacement code"
        else Right ()
      acc' <- case rfKind r of
        Abs64 -> patchAbs64 acc off target
        k -> do
          oldW <- getW32le acc off
          newW <- applyCodeReloc place k target oldW
          putW32le acc off newW
      foldRelocs symVmas atomVma repCode acc' rs
    -- Total list helpers (CodeAtom's are not exported).
    findIdx :: String -> [String] -> Maybe Int
    findIdx _ [] = Nothing
    findIdx w (x : xs)
      | w == x = Just 0
      | otherwise = fmap (+ 1) (findIdx w xs)
    indexAt :: [a] -> Int -> Maybe a
    indexAt [] _ = Nothing
    indexAt (x : _) 0 = Just x
    indexAt (_ : xs) n = indexAt xs (n - 1)
    -- Rewrite the digest of every touched page. Digests are hashed from the
    -- code image @ref@ (pages live below @codeLimit@, digests above it, so
    -- splicing digests never perturbs a page hash).
    resign _ _ _ acc [] = Right acc
    resign ref hashBase codeLimit acc (p : ps) = do
      let pageStart = 4096 * p
          pageEnd = min (pageStart + 4096) codeLimit
          digest = sha256 (B.take (pageEnd - pageStart) (B.drop pageStart ref))
      acc' <- spliceAt acc (hashBase + p * 32) digest
      resign ref hashBase codeLimit acc' ps

-- | Little-endian 32-bit reader for header parsing.
getL32 :: B.ByteString -> Int -> Either String Int
getL32 bs off
  | off < 0 || off + 4 > B.length bs = Left "patchMachOAtomInPlace: header out of bounds (u32)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            + fromIntegral (B.index bs (off + 1)) * 256
            + fromIntegral (B.index bs (off + 2)) * 65536
            + fromIntegral (B.index bs (off + 3)) * 16777216
        )

-- | Big-endian 32-bit reader (code-signing blobs are network order).
getB32 :: B.ByteString -> Int -> Either String Int
getB32 bs off
  | off < 0 || off + 4 > B.length bs = Left "patchMachOAtomInPlace: header out of bounds (u32be)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off) * 16777216
            + fromIntegral (B.index bs (off + 1)) * 65536
            + fromIntegral (B.index bs (off + 2)) * 256
            + fromIntegral (B.index bs (off + 3))
        )

-- | Little-endian 64-bit reader for header parsing.
getL64 :: B.ByteString -> Int -> Either String Word64
getL64 bs off = do
  lo <- getL32 bs off
  hi <- getL32 bs (off + 4)
  Right (fromIntegral lo + fromIntegral hi * 4294967296)

-- | Little-endian 32-bit word reader over an image.
getW32le :: B.ByteString -> Int -> Either String Word32
getW32le bs off = do
  v <- getL32 bs off
  Right (fromIntegral v)

-- | Overwrite one little-endian 32-bit word (bounds-checked).
putW32le :: B.ByteString -> Int -> Word32 -> Either String B.ByteString
putW32le bs off w
  | off < 0 || off + 4 > B.length bs = Left "patchMachOAtomInPlace: word splice out of bounds"
  | otherwise =
      let nb = B.pack [fromIntegral (((w `shiftR` (8 * i)) .&. 0xFF) :: Word32) | i <- [0 .. 3 :: Int]]
       in Right (B.concat [B.take off bs, nb, B.drop (off + 4) bs])

-- | Raw byte-range reader for header parsing.
getBs :: B.ByteString -> Int -> Int -> Either String B.ByteString
getBs bs off len
  | off < 0 || len < 0 || off + len > B.length bs = Left "patchMachOAtomInPlace: header out of bounds (bytes)"
  | otherwise = Right (B.take len (B.drop off bs))

-- | Overwrite @len@ bytes at @off@ with @chunk@ (must match in length).
spliceAt :: B.ByteString -> Int -> B.ByteString -> Either String B.ByteString
spliceAt bs off chunk
  | off < 0 || off + B.length chunk > B.length bs = Left "patchMachOAtomInPlace: splice out of bounds"
  | otherwise = Right (B.concat [B.take off bs, chunk, B.drop (off + B.length chunk) bs])

-- | File offset of @__text@ (first section of the @__TEXT@ segment).
findTextOff :: B.ByteString -> Either String Int
findTextOff bs = do
  magic <- getL32 bs 0
  if magic /= 0xFEEDFACF
    then Left "patchMachOAtomInPlace: bad magic"
    else Right ()
  ncmds <- getL32 bs 16
  go 32 ncmds
  where
    go _ 0 = Left "patchMachOAtomInPlace: no __TEXT segment"
    go off n = do
      cmd <- getL32 bs off
      size <- getL32 bs (off + 4)
      if size < 8 || off + size > B.length bs
        then Left "patchMachOAtomInPlace: bad load-command size"
        else
          if cmd /= 0x19
            then go (off + size) (n - 1)
            else do
              name <- getBs bs (off + 8) 16
              if B.take 6 name /= B.pack (map (fromIntegral . fromEnum) ("__TEXT" :: String))
                then go (off + size) (n - 1)
                else do
                  _nsects <- getL32 bs (off + 64)
                  getL32 bs (off + 72 + 48)

-- | @vmaddr@ of the @__TEXT@ segment (its @fileoff@ is 0, so this plus a
-- file offset is the VMA).
findTextSegBase :: B.ByteString -> Either String Word64
findTextSegBase bs = do
  magic <- getL32 bs 0
  if magic /= 0xFEEDFACF
    then Left "patchMachOAtomInPlace: bad magic"
    else Right ()
  ncmds <- getL32 bs 16
  go 32 ncmds
  where
    go _ 0 = Left "patchMachOAtomInPlace: no __TEXT segment"
    go off n = do
      cmd <- getL32 bs off
      size <- getL32 bs (off + 4)
      if size < 8 || off + size > B.length bs
        then Left "patchMachOAtomInPlace: bad load-command size"
        else
          if cmd /= 0x19
            then go (off + size) (n - 1)
            else do
              name <- getBs bs (off + 8) 16
              if B.take 6 name /= B.pack (map (fromIntegral . fromEnum) ("__TEXT" :: String))
                then go (off + size) (n - 1)
                else getL64 bs (off + 24)

-- | @(hashBase, nSlots, codeLimit)@ of the @LC_CODE_SIGNATURE@ blob:
-- absolute file offset of the first page digest, slot count, and covered
-- prefix length.
findSigInfo :: B.ByteString -> Either String (Int, Int, Int)
findSigInfo bs = do
  ncmds <- getL32 bs 16
  (dataoff, datasize) <- go 32 ncmds
  if dataoff < 0 || datasize < 20 || dataoff + datasize > B.length bs
    then Left "patchMachOAtomInPlace: signature blob out of bounds"
    else Right ()
  superMagic <- getB32 bs dataoff
  if superMagic /= 0xFADE0CC0
    then Left "patchMachOAtomInPlace: bad SuperBlob magic"
    else Right ()
  slotType <- getB32 bs (dataoff + 12)
  if slotType /= 0
    then Left "patchMachOAtomInPlace: expected CodeDirectory at slot 0"
    else Right ()
  slotOff <- getB32 bs (dataoff + 16)
  let cd = dataoff + slotOff
  cdMagic <- getB32 bs cd
  if cdMagic /= 0xFADE0C02
    then Left "patchMachOAtomInPlace: bad CodeDirectory magic"
    else Right ()
  hashOff <- getB32 bs (cd + 16)
  nSlots <- getB32 bs (cd + 28)
  codeLimit <- getB32 bs (cd + 32)
  let hashBase = cd + hashOff
  if hashBase < 0 || hashBase + nSlots * 32 > B.length bs
    then Left "patchMachOAtomInPlace: page hashes out of bounds"
    else Right ()
  if nSlots <= 0 || codeLimit <= 0
    then Left "patchMachOAtomInPlace: implausible code slots"
    else Right ()
  Right (hashBase, nSlots, codeLimit)
  where
    go _ 0 = Left "patchMachOAtomInPlace: no LC_CODE_SIGNATURE"
    go off n = do
      cmd <- getL32 bs off
      size <- getL32 bs (off + 4)
      if size < 8 || off + size > B.length bs
        then Left "patchMachOAtomInPlace: bad load-command size"
        else
          if cmd /= 0x1D
            then go (off + size) (n - 1)
            else do
              dataoff <- getL32 bs (off + 8)
              datasize <- getL32 bs (off + 12)
              Right (dataoff, datasize)
