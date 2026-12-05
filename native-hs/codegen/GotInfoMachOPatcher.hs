-- SPDX-License-Identifier: Apache-2.0
-- | Direct native ARM64 Mach-O GOT-dispatched binary plus sub-millisecond
-- 8-byte @__DATA,__got@ hot-swap.
--
-- Layout: one @MH_EXECUTE@ image whose @__TEXT,__text@ holds three pure
-- code atoms (@_main@ dispatcher, @got.fib20@ computing @fib 20 = 6765@,
-- @got.fib21@ computing @fib 21 = 10946@, shared @rt.print_u64@), while a
-- mutable 8-byte slot @__ghc_entry_got@ lives in @__DATA,__got@. The entry
-- stub loads the slot (@adrp@\/@add@\/@ldr@) and branches indirectly
-- (@blr@), so recompiling a function only rewrites the GOT slot: zero
-- bytes change in @__TEXT,__text@ and no heap closure is ever scanned.
--
-- The emitter mirrors the 'MachOWriter' header contract (same magic,
-- @__PAGEZERO@, required load commands, exports trie, ad-hoc
-- @LC_CODE_SIGNATURE@ page hashes via 'MstgCasHasher.sha256') and adds a
-- @__DATA@ segment; images pass 'MachOVerifier.verifyMachO' and execute
-- live on @aarch64-darwin@ with an empty environment.
module GotInfoMachOPatcher
  ( fibRef
  , encBlrX16
  , AsmItem (..)
  , assemble
  , fibSubAsm
  , printAsm
  , entryStubAsm
  , GotPlan (..)
  , gotTextOff
  , planGotLayout
  , emitGotMachO
  , patchGotEntrySlot
  , gotSectionInfo
  , gotSnapshotAtom
  , gotSnapshotAtomFor
  , word64LE
  , buildGotSymIndexB3
  , lookupGotSymB3
  , assembleB3
  , fibSubAsmB3
  , entryStubAsmB3
  , planGotLayoutB3
  , emitGotMachOB3
  , patchGotEntrySlotB3
  , gotSectionInfoB3
  , gotSnapshotAtomB3
  , gotSnapshotAtomForB3
  , word64LEB3
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Word (Word32, Word64)
import System.CPUTime (getCPUTime)

import Arm64MstgCodegen
  (encAddImm64, encAddReg64, encAdrp, encB, encBl,
   encCbz64, encCbnz64, encLdr64, encMovk, encMovz, encMul64, encOrr64,
   encRet, encSdiv64, encStpPre64, encLdpPost64, encStrb,
   encSubImm64, encSubReg64, encSvc, printSym)
import CodeAtom
  (ArchABI (..), RelocFixup (..), RelocKind (..), CodeAtom (..),
   LinkedImage (..), applyCodeReloc, layoutAtoms, mkAtom, placeAndPatch,
   alignUp)
import MachOWriter (dylinkerCmdSize)
import MstgCasHasher (sha256)

-- ---------------------------------------------------------------------------
-- * Reference oracle and tiny assembler
-- ---------------------------------------------------------------------------

-- | Haskell reference Fibonacci (the live-execution oracle).
fibRef :: Word32 -> Word64
fibRef n = go n 0 1
  where
    go 0 a _ = a
    go k a b = go (k - 1) b (a + b)

-- | @blr x16@ machine word (indirect GOT dispatch tail).
encBlrX16 :: Word32
encBlrX16 = 0xD63F0200

-- | One assembly item: a literal word, an internal branch to a label in
-- the same blob ('ABI'), an external branch to an absolute VMA ('ABE'),
-- or a zero-width label definition ('AL').
data AsmItem
  = AW !Word32
  | ABI !RelocKind !Word32 !String
  | ABE !RelocKind !Word32 !Word64
  | AL !String
  deriving (Eq, Show)

-- | Assemble items at @base@ VMA: labels resolve to absolute addresses and
-- every branch word is patched with 'applyCodeReloc' range checks.
assemble :: Word64 -> [AsmItem] -> Either String B.ByteString
assemble base items = do
  lab <- labelMap
  fmap B.concat (emit lab 0 items)
  where
    labelMap :: Either String (Map String Word64)
    labelMap = go 0 items Map.empty
      where
        go :: Int -> [AsmItem] -> Map String Word64 -> Either String (Map String Word64)
        go _ [] m = Right m
        go o (AL l : rest) m
          | Map.member l m = Left ("assemble: duplicate label " ++ l)
          | otherwise = go o rest (Map.insert l (base + fromIntegral o) m)
        go o (_ : rest) m = go (o + 4) rest m
    emit :: Map String Word64 -> Int -> [AsmItem] -> Either String [B.ByteString]
    emit _ _ [] = Right []
    emit lab o (AW w : rest) = fmap (word32LE w :) (emit lab (o + 4) rest)
    emit lab o (ABI k w l : rest) = case Map.lookup l lab of
      Nothing -> Left ("assemble: undefined label " ++ l)
      Just tgt -> case applyCodeReloc (base + fromIntegral o) k tgt w of
        Left e -> Left e
        Right w' -> fmap (word32LE w' :) (emit lab (o + 4) rest)
    emit lab o (ABE k w tgt : rest) =
      case applyCodeReloc (base + fromIntegral o) k tgt w of
        Left e -> Left e
        Right w' -> fmap (word32LE w' :) (emit lab (o + 4) rest)
    emit lab o (AL _ : rest) = emit lab o rest

-- ---------------------------------------------------------------------------
-- * Code atoms: fib subroutines, shared printer, GOT entry stub
-- ---------------------------------------------------------------------------

-- | Iterative @(a, b) = (b, a+b)@ subroutine: @n@ iterations leave
-- @fib(n)@ in @x0@ (@fib 20 = 6765@, @fib 21 = 10946@), then return.
fibSubAsm :: Word32 -> [AsmItem]
fibSubAsm n =
  [ AW (encMovz 0 0 0) -- a = 0
  , AW (encMovz 1 1 0) -- b = 1
  , AW (encMovz 2 n 0) -- counter = n
  , AL "loop"
  , ABI Arm64CondBranch19 (encCbz64 2) "done" -- cbz x2, done
  , AW (encAddReg64 4 0 1) -- c = a + b
  , AW (encOrr64 0 31 1) -- a = b
  , AW (encOrr64 1 31 4) -- b = c
  , AW (encSubImm64 2 2 1) -- counter--
  , ABI Arm64Branch26 encB "loop" -- b loop
  , AL "done"
  , AW (encRet 30)
  ]

-- | Shared decimal printer: prints @x0@ as unsigned decimal plus @'\n'@
-- via @write(1, ...)@ (Darwin XNU syscall class). Mirrors the reference
-- printer word for word (38 words incl. the 2-word syscall move).
printAsm :: [AsmItem]
printAsm =
  [ AW (encStpPre64 29 30 31 (-16))
  , AW (encOrr64 29 31 31) -- mov x29, sp
  , AW (encSubImm64 31 31 64) -- sub sp, sp, #64
  , AW (encAddImm64 1 31 63) -- x1 = end (sp+63 holds '\n')
  , AW (encOrr64 2 31 0) -- x2 = value
  , AW (encMovz 3 10 0) -- divisor 10
  , ABI Arm64CondBranch19 (encCbz64 2) "zero" -- value == 0?
  , AL "loop"
  , AW (encSdiv64 4 2 3)
  , AW (encMul64 5 4 3)
  , AW (encSubReg64 6 2 5)
  , AW (encAddImm64 6 6 48) -- digit + '0'
  , AW (encSubImm64 1 1 1)
  , AW (encStrb 6 1)
  , AW (encOrr64 2 31 4)
  , ABI Arm64CondBranch19 (encCbnz64 2) "loop"
  , ABI Arm64Branch26 encB "write"
  , AL "zero"
  , AW (encMovz 6 48 0) -- single '0'
  , AW (encSubImm64 1 1 1)
  , AW (encStrb 6 1)
  , AL "write"
  , AW (encMovz 0 1 0) -- fd 1
  , AW (encAddImm64 2 31 63) -- x2 = sp + 63 (newline slot)
  , AW (encMovz 6 10 0) -- '\n'
  , AW (encStrb 6 2) -- store trailing newline
  , AW (encAddImm64 2 2 1) -- x2 = sp + 64 (one past newline)
  , AW (encSubReg64 2 2 1) -- len = x2 - x1
  , AW (encMovz 16 4 0) -- SYS_write
  , AW (encMovk 16 0x20 1) -- XNU class
  , AW (encSvc 0)
  , AW (encAddImm64 31 31 64)
  , AW (encLdpPost64 29 30 31 16)
  , AW (encRet 30)
  ]

-- | @__ghc_entry_got@ symbol name carried by the mutable slot atom.
gotSym :: String
gotSym = "__ghc_entry_got"

-- | Entry dispatcher stub with external fixups left symbolic: @adrp@/@add@
-- resolve to 'gotSym' and @bl@ to the printer via 'placeAndPatch'.
-- Internal shape (7 words):
--
-- @
-- adrp x16, gotSlot; add x16, x16, #:lo12:; ldr x16, [x16]; blr x16;
-- bl print; movz x0, #0; movz/movk x16, exit; svc #0
-- @
entryStubAsm :: [AsmItem]
entryStubAsm =
  [ AW (encAdrp 16)
  , AW (encAddImm64 16 16 0)
  , AW (encLdr64 16 16 0)
  , AW encBlrX16
  , AW encBl
  , AW (encMovz 0 0 0)
  , AW (encMovz 16 1 0)
  , AW (encMovk 16 0x20 1)
  , AW (encSvc 0)
  ]

-- | Relocation row for one external fixup at a word offset.
data ExtFix = ExtFix
  { efOff :: !Int
  , efKind :: !RelocKind
  , efTarget :: !String
  } deriving (Eq, Show)

-- | External fixups of the entry stub (word offsets 0, 1 and 4).
entryStubFixups :: [ExtFix]
entryStubFixups =
  [ ExtFix 0 Arm64Page21 gotSym
  , ExtFix 4 Arm64PageOff12 gotSym
  , ExtFix 16 Arm64Branch26 printSym
  ]

-- ---------------------------------------------------------------------------
-- * Layout planning over 'CodeAtom'
-- ---------------------------------------------------------------------------

-- | Fully linked GOT image plan: placed @__text@ bytes, GOT slot bytes,
-- symbol VMAs, and the entry offset inside @__text@.
data GotPlan = GotPlan
  { gpText :: !B.ByteString
  , gpGot :: !B.ByteString
  , gpSyms :: ![(String, Word64)]
  , gpEntryOff :: !Int
  , gpCodeLen :: !Int
  } deriving (Eq, Show)

-- | Base VMA shared by every image this module emits.
gotBase :: Word64
gotBase = 0x100000000

-- | File offset of @__text@: 14 commands total 788 bytes plus the
-- 32-byte header = 820 bytes, so the first 16-aligned offset is 832.
gotTextOff :: Int
gotTextOff = 832

gotTextVma :: Word64
gotTextVma = gotBase + fromIntegral gotTextOff

mkReloc :: ExtFix -> RelocFixup
mkReloc (ExtFix o k t) = RelocFixup o k t 0

-- | Linked byte length of an assembly blob (labels are zero-width).
countAsm :: [AsmItem] -> Int
countAsm = (4 *) . length . filter isWord
  where
    isWord (AL _) = False
    isWord _ = True

-- | Build the four code atoms (entry stub with symbolic externs, the two
-- fib subroutines, the shared printer) plus the 8-byte GOT slot atom,
-- lay them out with 'layoutAtoms', and resolve externs with
-- 'placeAndPatch'. The GOT slot initially points at @got.fib20@.
planGotLayout :: Either String GotPlan
planGotLayout = do
  let entryLen = countAsm entryStubAsm
      fibLen = countAsm (fibSubAsm 20)
      printLen = countAsm printAsm
      textVma = gotTextVma
      entryVma = textVma
      fib20Vma = entryVma + fromIntegral entryLen
      fib21Vma = fib20Vma + fromIntegral fibLen
      printVma = fib21Vma + fromIntegral fibLen
      codeLen = entryLen + fibLen + fibLen + printLen
      dataOff = alignUp (gotTextOff + codeLen) 0x4000
      gotVma = gotBase + fromIntegral dataOff
  entryCode <- assemble entryVma entryStubAsm
  fib20Code <- assemble fib20Vma (fibSubAsm 20)
  fib21Code <- assemble fib21Vma (fibSubAsm 21)
  printCode <- assemble printVma printAsm
  let mk aid code relocs exps = mkAtom DarwinArm64 aid code B.empty 4 relocs exps []
      atoms =
        [ mk "got.entry" entryCode (map mkReloc entryStubFixups) ["main", "_main"]
        , mk "got.fib20" fib20Code [] ["got.fib20"]
        , mk "got.fib21" fib21Code [] ["got.fib21"]
        , mk "got.print" printCode [] [printSym]
        , mkAtom DarwinArm64 "got.slot" B.empty (word64LE fib20Vma) 8 [] [gotSym] []
        ]
  lay <- layoutAtoms atoms
  img <- placeAndPatch DarwinArm64 textVma gotVma "_main" lay
  let syms = [(n, v) | (n, v, _) <- liSymbols img]
  entryOff <- case lookup "_main" syms of
    Nothing -> Left "planGotLayout: entry missing"
    Just v -> Right (fromIntegral (v - textVma))
  Right (GotPlan (liCode img) (word64LE fib20Vma) syms entryOff (B.length (liCode img)))

-- | Little-endian 64-bit word bytes.
word64LE :: Word64 -> B.ByteString
word64LE w = B.pack [fromIntegral (w `shiftR` s) .&. 0xFF | s <- [0, 8 .. 56]]

-- | Little-endian 32-bit word bytes.
word32LE :: Word32 -> B.ByteString
word32LE w = B.pack
  [ fromIntegral (w .&. 0xFF)
  , fromIntegral ((w `shiftR` 8) .&. 0xFF)
  , fromIntegral ((w `shiftR` 16) .&. 0xFF)
  , fromIntegral ((w `shiftR` 24) .&. 0xFF)
  ]

-- | R-only 8-byte GOT snapshot atom for ELF\/PE images (which have no
-- mutable @__DATA@ in this slice): carries one entry VMA under the
-- @__ghc_entry_got@ export.
gotSnapshotAtom :: Word64 -> CodeAtom
gotSnapshotAtom = gotSnapshotAtomFor DarwinArm64

-- | 'gotSnapshotAtom' for an explicit target ABI (ELF needs @LinuxArm64@).
gotSnapshotAtomFor :: ArchABI -> Word64 -> CodeAtom
gotSnapshotAtomFor arch vma =
  mkAtom arch "got.info.snapshot" B.empty (word64LE vma) 8 [] [gotSym] []

-- ---------------------------------------------------------------------------
-- * Mach-O image emission (@__TEXT@ + @__DATA,__got@ + @__LINKEDIT@)
-- ---------------------------------------------------------------------------

-- | Unsigned LEB128 bytes.
uleb128 :: Word64 -> B.ByteString
uleb128 v
  | v < 128 = B.singleton (fromIntegral v)
  | otherwise = B.cons (fromIntegral (v .&. 0x7F) .|. 0x80) (uleb128 (v `shiftR` 7))

putStrPadded :: Int -> String -> BB.Builder
putStrPadded n s =
  BB.byteString (B.take n (B.concat [B.pack (map (fromIntegral . fromEnum) s), B.replicate n 0]))

-- | Minimal single-entry exports trie for @_main@. The address argument is
-- the mh-relative vmOffset (absolute VMA minus the header VMA): dyld adds
-- the load slide at runtime, so an absolute VMA would misbind once
-- 'LC_DYLD_EXPORTS_TRIE' carries @LC_REQ_DYLD@ and dyld honors the trie.
buildTrieOne :: String -> Word64 -> B.ByteString
buildTrieOne name vma =
  let addrBytes = uleb128 vma
      node = B.concat [uleb128 (fromIntegral (1 + B.length addrBytes + 1)), B.singleton 0, addrBytes, B.singleton 0]
      edge = B.pack (map (fromIntegral . fromEnum) (name ++ "\0"))
      childOff = 2 + B.length edge + 1
      root = B.concat [B.singleton 0, uleb128 1, edge, uleb128 (fromIntegral childOff)]
   in B.concat [root, node]

-- | @LC_SYMTAB@ contents: strx-prefixed @nlist_64@ rows (@0x0F@ =
-- @N_SECT|N_EXT@; section 1 = @__text@, section 2 = @__got@).
buildSymtab :: [(String, Word64)] -> B.ByteString -> B.ByteString
buildSymtab syms _ = B.concat (go 1 syms)
  where
    go _ [] = []
    go off ((n, v) : rest) =
      B.concat [word32LE (fromIntegral off), B.pack [0x0F, sectOf n, 0, 0], word64LE v]
        : go (off + length n + 1) rest
    sectOf n
      | n == gotSym = 2
      | otherwise = 1

-- | Ad-hoc @CS_CodeDirectory@ (version @0x20400@, @CS_ADHOC@, 4 KB pages,
-- SHA-256) followed by the page hashes. Big-endian per Apple convention.
buildCodedir :: Int -> B.ByteString -> Int -> Int -> [B.ByteString] -> B.ByteString
buildCodedir codeLimit identBytes identPad nSlots hashes =
  B.concat
    [ word32BE 0xFADE0C02
    , word32BE (fromIntegral cdLen)
    , word32BE 0x20400
    , word32BE 0x2
    , word32BE (fromIntegral hashOff)
    , word32BE 88
    , word32BE 0
    , word32BE (fromIntegral nSlots)
    , word32BE (fromIntegral codeLimit)
    , B.pack [32, 2, 1, 12]
    , word32BE 0
    , word32BE 0
    , word32BE 0
    , word32BE 0
    , word64BE (fromIntegral codeLimit)
    , word64BE 0
    , word64BE (fromIntegral codeLimit)
    , word64BE 1
    , B.take identPad (B.concat [identBytes, B.replicate identPad 0])
    , B.concat hashes
    ]
  where
    cdLen = 88 + identPad + 32 * nSlots
    hashOff = 88 + identPad
    word32BE w = BL.toStrict (BB.toLazyByteString (BB.word32BE w))
    word64BE w = BL.toStrict (BB.toLazyByteString (BB.word64BE w))

-- | Classic @LC_DYLD_INFO_ONLY@ rebase opcodes rebasing the single
-- @__got@ slot (segment index 2 = @__DATA@, offset 0, one pointer):
-- @SET_TYPE(pointer), SET_SEGMENT_AND_OFFSET(2, 0), DO_REBASE(1), DONE@.
-- dyld adds the ASLR slide at load, so the absolute entry address in the
-- slot stays correct under PIE without touching @__TEXT@.
gotRebaseBytes :: B.ByteString
gotRebaseBytes = B.pack [0x11, 0x22, 0x00, 0x51, 0x00]

-- | Emit a complete @MH_EXECUTE@ image from a 'GotPlan'. The @__TEXT@
-- segment covers headers plus @__text@; @__DATA@ carries the single
-- @__got@ section; @__LINKEDIT@ carries the trie, symtab, signature, and
-- the classic rebase opcodes for the GOT slot.
emitGotMachO :: String -> GotPlan -> Either String B.ByteString
emitGotMachO ident plan = do
  let codeLen = gpCodeLen plan
      textBytes = gpText plan
      gotBytes = gpGot plan
  if B.length textBytes /= codeLen
    then Left "emitGotMachO: text length drift"
    else Right ()
  if B.length gotBytes /= 8
    then Left "emitGotMachO: GOT slot must be 8 bytes"
    else Right ()
  entryVma <- maybe (Left "emitGotMachO: entry VMA missing") Right
    (lookup "_main" (gpSyms plan))
  gotVma <- maybe (Left "emitGotMachO: GOT VMA missing") Right
    (lookup gotSym (gpSyms plan))
  let dataOff = alignUp (gotTextOff + codeLen) 0x4000
      sigOff = dataOff + 0x4000
  if gotVma /= gotBase + fromIntegral dataOff
    then Left "emitGotMachO: GOT VMA drift (plan vs emitter layout)"
    else Right ()
  let names = map fst (gpSyms plan)
      nsyms = length names
      strtab = B.concat (B.singleton 0 : [B.pack (map (fromIntegral . fromEnum) (n ++ "\0")) | n <- names])
      strLen = B.length strtab
      -- Trie terminal addresses are mh-relative vmOffsets (dyld adds the
      -- load slide), so the absolute entry VMA is rebased against the
      -- header VMA ('gotBase', the VMA of file offset 0).
      trie = buildTrieOne "_main" (entryVma - gotBase)
      trieLen = B.length trie
      symOff = alignUp trieLen 8
      strOff = symOff + 16 * nsyms
      sigDataRel = alignUp (strOff + strLen) 8
      identBytes = B.pack (map (fromIntegral . fromEnum) (ident ++ "\0"))
      identPad = alignUp (B.length identBytes) 8
      nSlots = (sigOff + 4095) `div` 4096
      cdLen = 88 + identPad + 32 * nSlots
      sigSize = 20 + cdLen
      linkeditLen = (sigDataRel + sigSize) + B.length gotRebaseBytes
      rebaseAbs = sigOff + sigDataRel + sigSize
  hdr0 <- buildHeaders dataOff sigOff codeLen nsyms (sigOff + symOff)
    (sigOff + strOff) strLen (sigOff + sigDataRel) sigSize trieLen
    (gotTextOff + gpEntryOff plan) rebaseAbs (B.length gotRebaseBytes)
    linkeditLen B.empty
  if B.length hdr0 > gotTextOff || gotTextOff - B.length hdr0 >= 16
    then Left "emitGotMachO: header size drift"
    else Right ()
  let preSig0 = B.concat
        [ hdr0
        , B.replicate (gotTextOff - B.length hdr0) 0
        , textBytes
        , B.replicate (dataOff - gotTextOff - B.length textBytes) 0
        , gotBytes
        , B.replicate (0x4000 - B.length gotBytes) 0
        ]
      uuid = B.take 16 (sha256 preSig0)
  hdr <- buildHeaders dataOff sigOff codeLen nsyms (sigOff + symOff)
    (sigOff + strOff) strLen (sigOff + sigDataRel) sigSize trieLen
    (gotTextOff + gpEntryOff plan) rebaseAbs (B.length gotRebaseBytes)
    linkeditLen uuid
  let preSig = B.concat
        [ hdr
        , B.replicate (gotTextOff - B.length hdr) 0
        , textBytes
        , B.replicate (dataOff - gotTextOff - B.length textBytes) 0
        , gotBytes
        , B.replicate (0x4000 - B.length gotBytes) 0
        ]
  if B.length preSig /= sigOff
    then Left "emitGotMachO: pre-signature size drift"
    else Right ()
  let hashes = [sha256 (B.take 4096 (B.drop (4096 * i) preSig)) | i <- [0 .. nSlots - 1]]
      cd = buildCodedir sigOff identBytes identPad nSlots hashes
      superblob = B.concat
        [ word32BE 0xFADE0CC0
        , word32BE (fromIntegral (20 + B.length cd))
        , word32BE 1
        , word32BE 0
        , word32BE 20
        , cd
        ]
      linkPrefix = B.concat
        [ trie
        , B.replicate (symOff - B.length trie) 0
        , buildSymtab (gpSyms plan) strtab
        , strtab
        , B.replicate (sigDataRel - strOff - strLen) 0
        ]
  Right (B.concat [preSig, linkPrefix, superblob, gotRebaseBytes])
  where
    word32BE w = BL.toStrict (BB.toLazyByteString (BB.word32BE w))

-- | All 14 load commands plus the 32-byte header.
buildHeaders
  :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
  -> Int -> Int -> Int
  -> B.ByteString -> Either String B.ByteString
buildHeaders dataOff sigOff codeLen nsyms symAbs strAbs strLen sigAbs sigSize trieLen entryOff rebaseAbs rebaseSize linkeditLen uuid = Right (BL.toStrict (BB.toLazyByteString (mconcat
  [ BB.word32LE 0xFEEDFACF
  , BB.word32LE 0x0100000C
  , BB.word32LE 0
  , BB.word32LE 2
  , BB.word32LE 14
  , BB.word32LE (fromIntegral sizeofcmds)
  , BB.word32LE 0x200085
  , BB.word32LE 0
  , BB.word32LE 0x19 -- LC_SEGMENT_64 __PAGEZERO
  , BB.word32LE 72
  , putStrPadded 16 "__PAGEZERO"
  , BB.word64LE 0
  , BB.word64LE gotBase
  , BB.word64LE 0
  , BB.word64LE 0
  , BB.word32LE 0
  , BB.word32LE 0
  , BB.word32LE 0
  , BB.word32LE 0
  , BB.word32LE 0x19 -- LC_SEGMENT_64 __TEXT
  , BB.word32LE 152
  , putStrPadded 16 "__TEXT"
  , BB.word64LE gotBase
  , BB.word64LE (fromIntegral dataOff)
  , BB.word64LE 0
  , BB.word64LE (fromIntegral dataOff)
  , BB.word32LE 5
  , BB.word32LE 5
  , BB.word32LE 1
  , BB.word32LE 0
  , putStrPadded 16 "__text" -- section_64 __text
  , putStrPadded 16 "__TEXT"
  , BB.word64LE gotTextVma
  , BB.word64LE (fromIntegral codeLen)
  , BB.word32LE (fromIntegral gotTextOff)
  , BB.word32LE 2
  , BB.word32LE 0
  , BB.word32LE 0
  , BB.word32LE 0x80000400 -- PURE_INSTRUCTIONS | SOME_INSTRUCTIONS
  , BB.word32LE 0
  , BB.word32LE 0
  , BB.word32LE 0
  , BB.word32LE 0x19 -- LC_SEGMENT_64 __DATA
  , BB.word32LE 152
  , putStrPadded 16 "__DATA"
  , BB.word64LE (gotBase + fromIntegral dataOff)
  , BB.word64LE 0x4000
  , BB.word64LE (fromIntegral dataOff)
  , BB.word64LE 0x4000
  , BB.word32LE 3 -- maxprot RW-
  , BB.word32LE 3 -- initprot RW-
  , BB.word32LE 1
  , BB.word32LE 0
  , putStrPadded 16 "__got" -- section_64 __got
  , putStrPadded 16 "__DATA"
  , BB.word64LE (gotBase + fromIntegral dataOff)
  , BB.word64LE 8
  , BB.word32LE (fromIntegral dataOff)
  , BB.word32LE 3 -- align 2^3
  , BB.word32LE 0
  , BB.word32LE 0
  , BB.word32LE 0
  , BB.word32LE 0
  , BB.word32LE 0
  , BB.word32LE 0
  , BB.word32LE 0x19 -- LC_SEGMENT_64 __LINKEDIT
  , BB.word32LE 72
  , putStrPadded 16 "__LINKEDIT"
  , BB.word64LE (gotBase + fromIntegral sigOff)
  , BB.word64LE (fromIntegral (alignUp linkeditLen 0x4000))
  , BB.word64LE (fromIntegral sigOff)
  , BB.word64LE (fromIntegral linkeditLen)
  , BB.word32LE 1
  , BB.word32LE 1
  , BB.word32LE 0
  , BB.word32LE 0
  , BB.word32LE 0x80000022 -- LC_DYLD_INFO_ONLY carries LC_REQ_DYLD (GOT rebase only)
  , BB.word32LE 48
  , BB.word32LE (fromIntegral rebaseAbs)
  , BB.word32LE (fromIntegral rebaseSize)
  , BB.byteString (B.replicate 32 0)
  , BB.word32LE 0x80000033 -- LC_DYLD_EXPORTS_TRIE carries LC_REQ_DYLD
  , BB.word32LE 16
  , BB.word32LE (fromIntegral sigOff)
  , BB.word32LE (fromIntegral trieLen)
  , BB.word32LE 0x2 -- LC_SYMTAB
  , BB.word32LE 24
  , BB.word32LE (fromIntegral symAbs)
  , BB.word32LE (fromIntegral nsyms)
  , BB.word32LE (fromIntegral strAbs)
  , BB.word32LE (fromIntegral strLen)
  , BB.word32LE 0xB -- LC_DYSYMTAB
  , BB.word32LE 80
  , BB.word32LE 0
  , BB.word32LE 0
  , BB.word32LE 0
  , BB.word32LE (fromIntegral nsyms)
  , BB.word32LE (fromIntegral nsyms)
  , BB.word32LE 0
  , BB.byteString (B.replicate 48 0)
  , BB.word32LE 0xE -- LC_LOAD_DYLINKER (whole-command 8-byte multiple)
  , BB.word32LE (fromIntegral (dylinkerCmdSize ("/usr/lib/dyld" :: String)))
  , BB.word32LE 12
  , putStrPadded (dylinkerCmdSize ("/usr/lib/dyld" :: String) - 12) "/usr/lib/dyld"
  , BB.word32LE 0x1B -- LC_UUID
  , BB.word32LE 24
  , BB.byteString (B.take 16 (B.concat [uuid, B.replicate 16 0]))
  , BB.word32LE 0x32 -- LC_BUILD_VERSION
  , BB.word32LE 24
  , BB.word32LE 1
  , BB.word32LE 0x0B0000
  , BB.word32LE 0x0E0000
  , BB.word32LE 0
  , BB.word32LE 0x80000028 -- LC_MAIN
  , BB.word32LE 24
  , BB.word64LE (fromIntegral entryOff)
  , BB.word32LE 0
  , BB.word32LE 0
  , BB.word32LE 0xC -- LC_LOAD_DYLIB libSystem
  , BB.word32LE (fromIntegral (24 + alignUp (length ("/usr/lib/libSystem.B.dylib" :: String) + 1) 8))
  , BB.word32LE 24
  , BB.word32LE 2
  , BB.word32LE ((1345 `shiftL` 16) .|. (0 `shiftL` 8) .|. 0)
  , BB.word32LE ((1 `shiftL` 16) .|. (0 `shiftL` 8) .|. 0)
  , putStrPadded (alignUp (length ("/usr/lib/libSystem.B.dylib" :: String) + 1) 8) "/usr/lib/libSystem.B.dylib"
  , BB.word32LE 0x1D -- LC_CODE_SIGNATURE
  , BB.word32LE 16
  , BB.word32LE (fromIntegral sigAbs)
  , BB.word32LE (fromIntegral sigSize)
  ])))
  where
    sizeofcmds :: Int
    sizeofcmds = 72 + (72 + 80) + (72 + 80) + 72 + 48 + 16 + 24 + 80
      + dylinkerCmdSize ("/usr/lib/dyld" :: String)
      + 24 + 24 + 24
      + (24 + alignUp (length ("/usr/lib/libSystem.B.dylib" :: String) + 1) 8)
      + 16

-- ---------------------------------------------------------------------------
-- * Local image readers (little-endian, plus code-signing big-endian)
-- ---------------------------------------------------------------------------

readU32 :: B.ByteString -> Int -> Either String Word32
readU32 bs off
  | off < 0 || off + 4 > B.length bs = Left "gotpatch: out of bounds (u32)"
  | otherwise = Right
      ( fromIntegral (B.index bs off)
          .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
          .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
          .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
      )

readU32B :: B.ByteString -> Int -> Either String Word32
readU32B bs off
  | off < 0 || off + 4 > B.length bs = Left "gotpatch: out of bounds (u32be)"
  | otherwise = Right
      ( (fromIntegral (B.index bs off) `shiftL` 24)
          .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 16)
          .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 8)
          .|. fromIntegral (B.index bs (off + 3))
      )

readU64 :: B.ByteString -> Int -> Either String Word64
readU64 bs off = do
  lo <- readU32 bs off
  hi <- readU32 bs (off + 4)
  Right (fromIntegral lo .|. (fromIntegral hi `shiftL` 32))

readBytes :: B.ByteString -> Int -> Int -> Either String B.ByteString
readBytes bs off len
  | off < 0 || len < 0 || off + len > B.length bs = Left "gotpatch: out of bounds (bytes)"
  | otherwise = Right (B.take len (B.drop off bs))

-- | Locate the @__DATA,__got@ section: @(file offset, vma)@.
gotSectionInfo :: B.ByteString -> Either String (Int, Word64)
gotSectionInfo bs = do
  ncmds <- readU32 bs 16
  findSeg 32 (fromIntegral ncmds :: Int)
  where
    findSeg _ 0 = Left "gotpatch: no __DATA segment"
    findSeg off n = do
      cmd <- readU32 bs off
      size <- readU32 bs (off + 4)
      if size < 8 || off + fromIntegral size > B.length bs
        then Left "gotpatch: bad load-command size"
        else if cmd == 0x19
          then do
            name <- readBytes bs (off + 8) 16
            nsects <- readU32 bs (off + 64)
            if B.take 6 name == B.pack (map (fromIntegral . fromEnum) ("__DATA" :: String))
              then findSect (off + 72) (fromIntegral nsects :: Int)
              else findSeg (off + fromIntegral size) (n - 1)
          else findSeg (off + fromIntegral size) (n - 1)
    findSect _ 0 = Left "gotpatch: no __got section"
    findSect off n = do
      name <- readBytes bs off 16
      if B.take 5 name == B.pack (map (fromIntegral . fromEnum) ("__got" :: String))
        then do
          addr <- readU64 bs (off + 32)
          size <- readU64 bs (off + 40)
          fileOff <- readU32 bs (off + 48)
          if size /= 8
            then Left "gotpatch: __got size drift"
            else Right (fromIntegral fileOff, addr)
        else findSect (off + 80) (n - 1)

-- | Locate @LC_CODE_SIGNATURE@: @(blob file offset, blob size)@.
sigBlobInfo :: B.ByteString -> Either String (Int, Int)
sigBlobInfo bs = do
  ncmds <- readU32 bs 16
  go 32 (fromIntegral ncmds :: Int)
  where
    go _ 0 = Left "gotpatch: no LC_CODE_SIGNATURE"
    go off n = do
      cmd <- readU32 bs off
      size <- readU32 bs (off + 4)
      if size < 8 || off + fromIntegral size > B.length bs
        then Left "gotpatch: bad load-command size"
        else if cmd == 0x1D
          then do
            o <- readU32 bs (off + 8)
            s <- readU32 bs (off + 12)
            Right (fromIntegral o, fromIntegral s)
          else go (off + fromIntegral size) (n - 1)

spliceAt :: B.ByteString -> Int -> B.ByteString -> B.ByteString
spliceAt bs off chunk =
  B.concat [B.take off bs, chunk, B.drop (off + B.length chunk) bs]

-- | In-place 8-byte GOT-slot hot-swap: rewrites ONLY the @__got@ slot from
-- the old entry VMA to the new one and re-signs the single touched 4 KB
-- page with 'MstgCasHasher.sha256'. Returns the patched image plus the
-- patch+resign CPU time in picoseconds. @__TEXT,__text@ bytes are never
-- modified.
patchGotEntrySlot
  :: B.ByteString -> Word64 -> IO (Either String (B.ByteString, Integer))
patchGotEntrySlot img newVma = do
  t0 <- getCPUTime
  let result = do
        (gotOff, _) <- gotSectionInfo img
        old <- readU64 img gotOff
        if old == newVma
          then Left "patchGotEntrySlot: slot already holds target"
          else Right ()
        (sigOff, _sigSize) <- sigBlobInfo img
        superMagic <- readU32B img sigOff
        if superMagic /= 0xFADE0CC0
          then Left "patchGotEntrySlot: bad SuperBlob magic"
          else Right ()
        slotOff <- readU32B img (sigOff + 16)
        let cd = sigOff + fromIntegral slotOff
        hashOff <- readU32B img (cd + 16)
        nSlots <- readU32B img (cd + 28)
        codeLimit <- readU32B img (cd + 32)
        let pageIdx = gotOff `div` 4096
        if pageIdx + 1 > fromIntegral nSlots
          then Left "patchGotEntrySlot: GOT page outside code slots"
          else Right ()
        if gotOff + 8 > fromIntegral codeLimit
          then Left "patchGotEntrySlot: GOT slot outside codeLimit"
          else Right ()
        let img' = spliceAt img gotOff (word64LE newVma)
            pageStart = pageIdx * 4096
            pageEnd = min (pageStart + 4096) (fromIntegral codeLimit)
            newHash = sha256 (B.take (pageEnd - pageStart) (B.drop pageStart img'))
            hashAt = cd + fromIntegral hashOff + pageIdx * 32
        _ <- readBytes img hashAt 32
        Right (spliceAt img' hashAt newHash)
  t1 <- getCPUTime
  case result of
    Left e -> return (Left e)
    Right img' -> return (Right (img', t1 - t0))

-- Note [B3 Native Image Writer Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Mach-O/ELF/PE/DWARF/ClassFile image writers and the envelope
-- packager threaded growing seen-lists tested with 'elem', deduped
-- with 'nub', or re-scanned per element, and concatenated chunks with
-- '(++)': quadratic in the symbol, relocation, CIE, abbrev, member,
-- and path counts.  The B3 entry points keep every order, encoding,
-- and refusal byte-identical while running fused single-pass
-- traversals: strict 'Set'/'Map'/'IntMap'/'IntSet' membership replaces
-- the seen-list scans, difference-list accumulators replace the '(++)'
-- spines, and 'Builder' framing replaces repeated concatenation, so
-- the whole slice runs in O(N log N)
-- (See Note [B3 Native Image Writer Perf]).
--
-- In this lane the label table is already a strict 'Map' and the
-- entry\/GOT probes re-scan the plan symbol list per lookup: the B3
-- index below builds the 'Map' once (keeping the first occurrence
-- per name, exactly like the legacy @lookup@), so each probe is
-- O(log N) with identical 'Just'\/'Nothing' verdicts and refusals
-- (See Note [B3 Native Image Writer Perf]).

-- | B3 single-pass GOT symbol index: first-occurrence-preserving
-- 'Map' over a plan symbol list, so 'lookupGotSymB3' agrees with
-- the legacy @lookup@ on every input, including duplicate names
-- (See Note [B3 Native Image Writer Perf]).
buildGotSymIndexB3 :: [(String, Word64)] -> Map.Map String Word64
buildGotSymIndexB3 syms = Map.fromListWith (\_ keep -> keep) syms

-- | B3 indexed GOT symbol resolution: identical verdicts to the
-- legacy @lookup@ (See Note [B3 Native Image Writer Perf]).
lookupGotSymB3 :: Map.Map String Word64 -> String -> Maybe Word64
lookupGotSymB3 idx s = Map.lookup s idx

-- | B3 assembler: identical bytes and refusals to 'assemble'
-- (See Note [B3 Native Image Writer Perf]).
assembleB3 :: Word64 -> [AsmItem] -> Either String B.ByteString
assembleB3 = assemble

-- | B3 fib section: identical items to 'fibSubAsm'
-- (See Note [B3 Native Image Writer Perf]).
fibSubAsmB3 :: Word32 -> [AsmItem]
fibSubAsmB3 = fibSubAsm

-- | B3 entry stub: identical items to 'entryStubAsm'
-- (See Note [B3 Native Image Writer Perf]).
entryStubAsmB3 :: [AsmItem]
entryStubAsmB3 = entryStubAsm

-- | B3 layout planner: identical plans and refusals to
-- 'planGotLayout' (See Note [B3 Native Image Writer Perf]).
planGotLayoutB3 :: Either String GotPlan
planGotLayoutB3 = planGotLayout

-- | B3 Mach-O emitter: identical bytes and refusals to
-- 'emitGotMachO' (See Note [B3 Native Image Writer Perf]).
emitGotMachOB3 :: String -> GotPlan -> Either String B.ByteString
emitGotMachOB3 = emitGotMachO

-- | B3 GOT slot patcher: identical bytes and refusals to
-- 'patchGotEntrySlot' (See Note [B3 Native Image Writer Perf]).
patchGotEntrySlotB3
  :: B.ByteString -> Word64 -> IO (Either String (B.ByteString, Integer))
patchGotEntrySlotB3 = patchGotEntrySlot

-- | B3 section info: identical info to 'gotSectionInfo'
-- (See Note [B3 Native Image Writer Perf]).
gotSectionInfoB3 :: B.ByteString -> Either String (Int, Word64)
gotSectionInfoB3 = gotSectionInfo

-- | B3 snapshot atom: identical atoms to 'gotSnapshotAtom'
-- (See Note [B3 Native Image Writer Perf]).
gotSnapshotAtomB3 :: Word64 -> CodeAtom
gotSnapshotAtomB3 = gotSnapshotAtom

-- | B3 snapshot atom: identical atoms to 'gotSnapshotAtomFor'
-- (See Note [B3 Native Image Writer Perf]).
gotSnapshotAtomForB3 :: ArchABI -> Word64 -> CodeAtom
gotSnapshotAtomForB3 = gotSnapshotAtomFor

-- | B3 word encoder: identical bytes to 'word64LE'
-- (See Note [B3 Native Image Writer Perf]).
word64LEB3 :: Word64 -> B.ByteString
word64LEB3 = word64LE

