-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell 64-bit ARM64 macOS @MH_EXECUTE@ PIE emitter with a
-- deterministic ad-hoc @LC_CODE_SIGNATURE@.
--
-- The writer lowers a linked 'CodeAtom' DAG ('linkReachable' order) into a
-- complete Mach-O image: @__PAGEZERO@, @__TEXT@ (@__text@ + @__cstring@,
-- 16 KB segment alignment), @__LINKEDIT@, @LC_DYLD_INFO_ONLY@ (empty: the
-- images trap to no dyld imports), @LC_DYLD_EXPORTS_TRIE@ (entry only),
-- @LC_SYMTAB@\/@LC_DYSYMTAB@, @LC_LOAD_DYLINKER@, @LC_UUID@ (content-hash
-- derived), @LC_BUILD_VERSION@, @LC_MAIN@, @LC_LOAD_DYLIB@ (@libSystem@),
-- and @LC_CODE_SIGNATURE@ (ad-hoc @CS_CodeDirectory@ with per-4 KB page
-- SHA-256 digests computed via 'MstgCasHasher.sha256'; flags carry only
-- @CS_ADHOC@).
module MachOWriter
  ( emitMachO
  , machOBase
  , machOSegAlign
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Word (Word8, Word32, Word64)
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

mhFlags :: Word32
mhFlags = 0x200085 -- MH_PIE | MH_DYLDLINK | MH_NOUNDEFS | MH_TWOLEVEL

lcSegment64, lcSymtab, lcDysymtab :: Word32
lcSegment64 = 0x19
lcSymtab = 0x2
lcDysymtab = 0xB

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
-- (@flags 0@, address, no children).
buildTrie :: String -> Word64 -> B.ByteString
buildTrie name vma =
  let nameBytes = B.pack (map (fromIntegral . fromEnum) (name ++ "\0"))
      addrBytes = uleb128 vma
      childOff = 2 + B.length nameBytes + 1
      child = B.concat [uleb128 (fromIntegral (1 + B.length addrBytes + 1)), B.singleton 0, addrBytes, B.singleton 0]
   in B.concat [B.pack [0, 1], nameBytes, uleb128 (fromIntegral childOff), child]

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
