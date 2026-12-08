-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic little-endian 64-bit (@ppc64le@, ELFv2 ABI) @ET_REL@
-- writer and verifier for the Slices 1--3 NCG.
--
-- Slice 3 adds Full objects
-- (See Note [PowerPC64 Full objects carry eh_frame]): the 6-section Slice
-- 1 layout plus @.eh_frame@ (a CIE plus one FDE per function) and @UNDEF
-- FUNC@ externals for PLT calls
-- (See Note [PowerPC64 PLT calls are REL24 to UNDEF]).
-- Unwind record layout: See Note [PowerPC64 eh_frame layout].
--
-- Slice 4 adds @R_PPC64_PCREL34@ POWER10-style prefixed pairs (8-byte
-- @.text@ entries resolved @target - site@) to the relocation-class
-- table shared by both verifiers, covering PC-relative slot loads and
-- PIC GOT-indirect calls in Full objects
-- (See Note [PowerPC64 PIC GOT calls are PCREL34 plus BCTRL]).
--
-- Slice 5 adds the TLS relocation classes (@R_PPC64_TPREL16_LO=70@,
-- @R_PPC64_TPREL16_HA=72@, @R_PPC64_GOT_TPREL16_DS=87@) to the shared
-- table plus Full5 objects: per-function @st_other@ local entries and
-- @.eh_frame@ FDEs carrying DWARF CFA\/callee-save restore programs
-- (See Note [PowerPC64 Full5 objects carry localentry and CFI]).
--
-- Slice 7 adds shared objects: deterministic little-endian @ET_DYN@
-- images with @.got@\/@.plt@\/@.rela.dyn@ plus a dynamic symbol table
-- (See Note [PowerPC64 dynamic shared objects]).
--
-- Slice 9 adds the GOT-relative PC-relative class @R_PPC64_GOT_PCREL34@
-- to the relocation-class table shared by every verifier, alongside the
-- existing @R_PPC64_PCREL34@ POWER10-style prefixed pairs. Static links
-- keep them as 8-byte @.text@ entries; shared objects resolve them
-- against @.got@ slots at emit time exactly like @PCREL34@
-- (See Note [PowerPC64 GOT PCREL34 large model] in Ppc64BinaryEncode).
--
-- Slice 10 adds no new sections: tail-call sibcalls reuse @R_PPC64_REL24@
-- branches and the existing @st_other@ local-entry bytes, and the
-- stack-probe sequence is plain @LD@ traffic.
--
-- Slice 11 adds dynamic PLT calls with caller-side @%r2@ save\/restore
-- and the @R_PPC64_REL24@ versus @R_PPC64_REL24_NOTOC@ call variant
-- (See Note [PowerPC64 ELFv2 dynamic PLT calls and TOC save] in
-- Ppc64BinaryEncode), the General-Dynamic and Initial-Exec GOT TLS
-- sequences (See Note [PowerPC64 ELFv2 TLS General-Dynamic and
-- Initial-Exec] in Ppc64BinaryEncode), a nine-section @ET_DYN@ image
-- with an @SHT_RELA@ @.rela.plt@ carrying @R_PPC64_IRELATIVE@ GNU IFUNC
-- entries (See Note [PowerPC64 dynamic shared objects] in Ppc64BinaryEncode;
-- See Note [PowerPC64 ELFv2 GNU IFUNC resolvers] in Ppc64BinaryEncode),
-- and a minimal @ET_EXEC@ image whose @PT_TLS@ program header pins
-- the thread-local segment flags.
--
-- Slice 12 adds Full12 objects whose @.eh_frame@ carries two CIE
-- personalities (even functions under CIE 0, odd functions under CIE 1)
-- with FDE programs pinning @DW_CFA_restore@ and
-- @DW_CFA_val_expression@
-- (See Note [PowerPC64 Slice 12 split-CIE unwinding]).
--
-- Note [PowerPC64 dynamic shared objects]:
-- A Slice 7 shared object is a deterministic little-endian @ET_DYN@
-- (@e_type = 3@, @EM_PPC64@, @EF_PPC64_ABI@) image with eight sections:
-- @"", @.text@, @.got@, @.plt@, @.rela.dyn@, @.dynsym@, @.dynstr@ and
-- @.shstrtab@. Every section file offset is 8-aligned and the
-- link-base-0 virtual address of a section is its file offset minus the
-- 64-byte ELF header; 'Ppc64SimOracle.loadProcDyn' adds the load base
-- (the slide) to those addresses. @.text@ holds framed kernels plus
-- PC-relative GOT loads; intra-object branches resolve statically at
-- emit time while calls to imports bind to @.plt@ stubs, exactly as a
-- static link of a @-fPIC@ object binds calls to PLT entries. Each
-- @.plt@ stub is 16 bytes (@PPLD_PC %r12,slot@, @MTCTR %r12@, @BCTR@)
-- loading its slot address from @.got@ through an emit-resolved
-- PC-relative pair. @.got@ slots are 8 bytes: @GotRelative@ slots hold
-- a link-base-0 @.text@ offset (rebased by @R_PPC64_RELATIVE@) and
-- @GotJump@ slots hold zero (bound by @R_PPC64_JMP_SLOT@ to a defined
-- export or an import). @.rela.dyn@ carries exactly one entry per slot
-- (an 8-aligned offset inside @.got@, @RELATIVE@ with symbol zero and
-- the link-base-0 value as addend, @JMP_SLOT@ with a defined or imported
-- @FUNC@ symbol and zero addend) and @.dynsym@ carries the null symbol,
-- one @GLOBAL FUNC@ entry per export (with the ELFv2 local-entry
-- @st_other@) and one @UNDEF FUNC@ entry per import. Unaligned @.got@
-- entries, duplicate dynamic symbols, overlapping slots and truncated
-- @.rela.dyn@ blobs fail closed at emit or verify time.
-- (See Note [PowerPC64 dynamic JMP_SLOT/RELATIVE relocations] in
-- Ppc64BinaryEncode).
--
-- A Slice 1 object carries @.text@ (100% Slice 1 instructions, 4-byte
-- aligned), @.rela.text@ (one entry per branch relocation plus any
-- caller-supplied synthetic entries, e.g. @TOC16@ probes), @.symtab@
-- (null, @.text@ section symbol, one @GLOBAL FUNC@ per function, then
-- caller-supplied absolute symbols), @.strtab@ and @.shstrtab@.
-- @e_flags@ carries @EF_PPC64_ABI = 2@ per the work-order contract.
-- No timestamps: output is a pure function of the inputs.
--
-- Note [PowerPC64 relocatable branch relocations]:
-- Intra-object @B@\/@BL@\/@BC@ references are emitted as real
-- @R_PPC64_REL24@ relocations with a zero displacement placeholder and
-- resolved by the simulator link step ('Ppc64SimOracle.loadProc'), exactly
-- as a static linker would. See Note [PowerPC64 TOC relocations are
-- synthetic in Slice 1].
--
-- Note [PowerPC64 TOC relocations are synthetic in Slice 1]:
-- Slice 1 kernels are position-independent static code and emit no TOC
-- sequences, so no @RK_TOC16_*@ relocation arises from real instructions.
-- 'emitPpc64Obj' still accepts caller-supplied synthetic @TOC16@ entries
-- (validated end to end by the writer\/verifier round trip) and
-- 'Ppc64BinaryEncode.resolveReloc' implements their math; wiring real
-- @ADDIS@\/@LD@ TOC sequences lands in Slice 2.
module Ppc64Elf64Writer
  ( PpcRela (..)
  , PpcObject (..)
  , PpcFullObject (..)
  , emitPpc64Obj
  , verifyPpc64Obj
  , emitPpc64ObjFull
  , verifyPpc64ObjFull
  , verifyEhFrame
  , ehFrameFor
  , cfiDirectives
  , ehFrameFor5
  , verifyEhFrame5
  , cfiDirectives5
  , ehFrameFor12
  , verifyEhFrame12
  , cfiDirectives12
  , uleb128
  , getULEB
  , emitPpc64ObjFull5
  , verifyPpc64ObjFull5
  , emitPpc64ObjFull12
  , verifyPpc64ObjFull12
  , verifyPpc64Relas
  , GotKind (..)
  , PpcDynObject (..)
  , emitPpc64DynObj
  , verifyPpc64DynObj
  , emitPpc64DynObjIFunc
  , verifyPpc64DynObjIFunc
  , PpcExecObject (..)
  , emitPpc64ExecTLS
  , verifyPpc64ExecTLS
  , assembleText
  , labelIndexB3
  , strTabIndexB3
  , gotMaxEndB3
  , strOff
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), complement, shiftL, shiftR)
import Data.List (sortBy)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import qualified Data.Set as Set
import Data.Word (Word8, Word16, Word32, Word64)

import Ppc64BinaryEncode
  ( PpcInstr (..)
  , PEnc (..)
  , PRelocKind (..)
  , DynRela (..)
  , r12
  , encodeProc
  , collectLabels
  , checkIfuncResolver
  , checkTlsSlotAlign
  , localEntryStOther
  , stOtherLocalEntry
  , relocNumber
  , resolveReloc
  , resolvePrefReloc
  , resolveGotPrefReloc
  )

-- | One validated relocation entry.
data PpcRela = PpcRela
  { relaOff :: !Int
  , relaKind :: !PRelocKind
  , relaSym :: !String
  , relaAddend :: !Word64
  } deriving (Eq, Show)

-- | A verified relocatable object: raw @.text@ plus resolved symbols
-- (name, value) and relocations.
data PpcObject = PpcObject
  { poText :: ![Word8]
  , poSyms :: ![(String, Word64)]
  , poRelas :: ![PpcRela]
  } deriving (Eq, Show)

-- | Round @n@ up to a multiple of @a@ (@a@ a power of two).
alignUp :: Int -> Int -> Int
alignUp n a = (n + a - 1) .&. complement (a - 1)

-- | Little-endian field encoders.
w16 :: Word16 -> BB.Builder
w16 = BB.word16LE

w32 :: Word32 -> BB.Builder
w32 = BB.word32LE

w64 :: Word64 -> BB.Builder
w64 = BB.word64LE

-- Note [B3 Arch Elf Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 replaces quadratic list combinators in the Arm32\/Rv64\/
-- Ppc64\/S390x\/X86_64 ELF and direct-compiler driver modules with
-- strict indexed structures and single-pass folds, keeping every
-- emitted byte and every refusal diagnostic identical:
--
-- * @(++)@-accumulation becomes difference lists or @Builder@
--   single-pass framing;
-- * @nub@\/@elem@\/per-symbol @lookup@ scans become strict @Map@\/@Set@
--   indexes built once per emission;
-- * repeated section\/reloc traversals become one strict fold producing
--   every accumulator together.
--
-- Determinism is untouched: indexes only accelerate lookups, never
-- reorder output (first occurrence wins everywhere, exactly like the
-- old linear scans). In this module:
--
-- * 'assembleText' threads a duplicate-name 'Set' and difference-list
--   accumulators, replacing the per-function @any@ scan and the
--   @(++)@-appended byte\/extent\/relocation lists;
-- * 'labelIndexB3' indexes every function label once per link, replacing
--   the per-relocation @(lookup fname funcs, lookup fname offs,
--   collectLabels)@ scan chain in every local linker (relocatable,
--   Full\/Full5, TLS-exec and both shared-object linkers);
-- * kept relocations accumulate on a difference list in the relocatable
--   and Full linkers; the TLS-exec linker indexes labels, functions
--   and absolute symbols up front instead of scanning per relocation;
-- * 'strTabIndexB3' indexes @.strtab@ offsets once per emission,
--   replacing the per-symbol 'strOff' scan in the relocatable, Full,
--   Full5 and dynamic symtab builders;
-- * every symbol-index site (@symIdx@ in the five relocatable
--   emitters, external-collision and local-entry coverage checks, the
--   IFUNC slot check and 'nubPlt') counts or indexes once with strict
--   'Map's\/'Set's instead of per-symbol @lookup@\/@any@\/
--   @length . filter@\/quadratic @elem@ scans;
-- * 'getU32'\/'getU64' decode with direct shifts instead of folding a
--   @[0..3]\/@[0..7]@ index list per word, and 'getName' counts length
--   with an 'Int' counter instead of @length@ per byte.
-- 'strOff' itself stays as the total byte-scan oracle.
-- See Note [B3 Arch Elf Perf].

-- | Function-label index for local linking: every function's labels
-- resolved to absolute @.text@ offsets in one pass, so each relocation
-- consults two 'Map' lookups instead of re-scanning @funcs@\/@offs@
-- and re-running 'collectLabels' (See Note [B3 Arch Elf Perf]).
labelIndexB3 :: [(String, [PpcInstr])] -> [(String, Int)] -> Map.Map String (Map.Map String Int)
labelIndexB3 funcs offs = Map.fromList
  [ (fname, Map.fromListWith (\_ old -> old) [(l, base + off) | (l, off) <- collectLabels is])
  | (fname, is) <- funcs
  , Just base <- [Map.lookup fname baseMap]
  ]
  where
    baseMap :: Map.Map String Int
    baseMap = Map.fromList offs

-- | @.strtab@ name-to-offset index built in one strict left fold.
-- First occurrence wins, matching the old byte scan exactly
-- (See Note [B3 Arch Elf Perf]).
strTabIndexB3 :: [String] -> Map.Map String Word32
strTabIndexB3 names = snd (goInsert (1, Map.empty) names)
  where
    -- | Total strict index build replacing the former 'Data.List.foldl''
    -- site; identical offsets on every input.
    goInsert :: (Int, Map.Map String Word32) -> [String] -> (Int, Map.Map String Word32)
    goInsert acc [] = acc
    goInsert acc (n : rest) =
      let acc' = insert acc n in acc' `seq` goInsert acc' rest
    insert :: (Int, Map.Map String Word32) -> String -> (Int, Map.Map String Word32)
    insert (off, m) n =
      ( off + length n + 1
      , if Map.member n m then m else Map.insert n (fromIntegral off) m
      )

-- | Total @.got@ byte size: one past the highest slot end. The callers
-- refuse an empty 'gotSpecs' before reaching this, but the explicit
-- recursion is total on '[]' (returning 0) so the partial 'maximum'
-- can never fire; identical sizes on every non-empty input.
-- See Note [B3 Arch Elf Perf].
gotMaxEndB3 :: [(String, Int, GotKind)] -> Int
gotMaxEndB3 = go 0
  where
    go :: Int -> [(String, Int, GotKind)] -> Int
    go acc [] = acc
    go acc ((_, off, _) : rest) =
      let acc' = max acc (off + 8) in acc' `seq` go acc' rest

-- | Assemble all functions into one @.text@ image starting at offset 0.
-- Returns the raw bytes, the function extents @(name, offset, size)@ and
-- the branch relocations @(offset, kind, symbol)@ in emission order.
-- POWER10-style prefixed pairs contribute 8 bytes; every other
-- instruction contributes 4.
assembleText
  :: [(String, [PpcInstr])]
  -> Either String ([Word8], [(String, Int, Int)], [(String, Int, PRelocKind, String)])
assembleText funcs = do
  if null funcs
    then Left "emitPpc64Obj: no functions"
    else Right ()
  go 0 Set.empty id id id funcs
  where
    go :: Int -> Set.Set String
       -> ([Word8] -> [Word8])
       -> ([(String, Int, Int)] -> [(String, Int, Int)])
       -> ([(String, Int, PRelocKind, String)] -> [(String, Int, PRelocKind, String)])
       -> [(String, [PpcInstr])]
       -> Either String ([Word8], [(String, Int, Int)], [(String, Int, PRelocKind, String)])
    go _ _ dBytes dFuncs dRelas [] =
      Right (dBytes [], dFuncs [], dRelas [])
    go base seen dBytes dFuncs dRelas ((name, is) : rest) = do
      if Set.member name seen
        then Left ("emitPpc64Obj: duplicate function " ++ name)
        else Right ()
      enc <- maybe (Left ("emitPpc64Obj: unencodable " ++ name)) Right (encodeProc is)
      let start = base
      (dBytes', dRelas', size) <- goEnc name start (Right (id, id, 0)) enc
      if size == 0
        then Left ("emitPpc64Obj: empty function " ++ name)
        else Right ()
      if size `mod` 4 /= 0
        then Left ("emitPpc64Obj: misaligned size " ++ name)
        else Right ()
      go (start + size) (Set.insert name seen)
        (dBytes . dBytes') (dFuncs . ((name, start, size) :))
        (dRelas . dRelas') rest
    -- | Total strict encoding walk replacing the former
    -- 'Data.List.foldl'' site; identical bytes on every input.
    goEnc :: String
          -> Int
          -> Either String ([Word8] -> [Word8], [(String, Int, PRelocKind, String)] -> [(String, Int, PRelocKind, String)], Int)
          -> [(Int, PEnc)]
          -> Either String ([Word8] -> [Word8], [(String, Int, PRelocKind, String)] -> [(String, Int, PRelocKind, String)], Int)
    goEnc _ _ acc [] = acc
    goEnc fname start acc (e : rest) =
      let acc' = step fname start acc e in acc' `seq` goEnc fname start acc' rest
    step :: String
         -> Int
         -> Either String ([Word8] -> [Word8], [(String, Int, PRelocKind, String)] -> [(String, Int, PRelocKind, String)], Int)
         -> (Int, PEnc)
         -> Either String ([Word8] -> [Word8], [(String, Int, PRelocKind, String)] -> [(String, Int, PRelocKind, String)], Int)
    step fname start acc (off, ew) = do
      (dBytes, dRelas, _) <- acc
      let absOff = start + off
      case ew of
        PWord bs -> Right (dBytes . (bs ++), dRelas, off + 4)
        PReloc kind sym tmpl ->
          Right (dBytes . (tmplBytes tmpl ++), dRelas . ((fname, absOff, kind, sym) :), off + 4)
        PRelocPref kind sym pref suff ->
          Right (dBytes . (tmplBytes pref ++) . (tmplBytes suff ++)
            , dRelas . ((fname, absOff, kind, sym) :), off + 8)
    -- | Template word bytes, little-endian (zero displacement field).
    tmplBytes :: Word32 -> [Word8]
    tmplBytes w =
      [ fromIntegral (w .&. 0xFF)
      , fromIntegral ((w `shiftR` 8) .&. 0xFF)
      , fromIntegral ((w `shiftR` 16) .&. 0xFF)
      , fromIntegral (w `shiftR` 24)
      ]

-- | Emit a deterministic relocatable (@ET_REL@) object. @funcs@ maps
-- function names to instruction streams; @absSyms@ maps absolute symbol
-- names to values; @extraRelas@ are synthetic @(offset, kind, symbol,
-- addend)@ entries (section-relative @.text@ offsets, used for @TOC16@
-- probes in Slice 1). Intra-function branches resolve statically;
-- cross-function references become @R_PPC64_REL24@ relocations.
emitPpc64Obj
  :: [(String, [PpcInstr])]
  -> [(String, Word64)]
  -> [(Int, PRelocKind, String, Word64)]
  -> Either String B.ByteString
emitPpc64Obj funcs absSyms extraRelas = do
  (text, funcExts, branchRelas) <- assembleText funcs
  let textLen = length text
      -- Symbol indexes built once per emission (See Note
      -- [B3 Arch Elf Perf]): function and absolute positions come from
      -- strict 'Map's instead of per-symbol 'lookup'\/position scans.
      funcIdx = Map.fromListWith (\_ old -> old)
        (zipWith (\(n, _, _) i -> (n, i)) funcExts [0 :: Int ..])
      absIdx = Map.fromListWith (\_ old -> old)
        (zip (map fst absSyms) [0 :: Int ..])
  -- Resolve intra-function branches statically; keep the rest.
  (textBytes, keptRelas) <- linkLocal funcExts text branchRelas
  let absNames = [n | (n, _) <- absSyms]
  mapM_ (checkSym funcIdx absIdx) [s | (_, _, s) <- keptRelas]
  mapM_ (checkExtra textLen funcIdx absIdx) extraRelas
  let allRelas = [(off, kind, sym, 0) | (off, kind, sym) <- keptRelas]
        ++ extraRelas
      -- Symbol table: null, .text section, functions, absolute.
      funcSyms = [(n, fromIntegral off :: Word64, fromIntegral size :: Word64)
                 | (n, off, size) <- funcExts]
      strtab = buildStrtab (map (\(n, _, _) -> n) funcSyms ++ absNames)
      shstrtab = buildShstrtab
      nSyms = 2 + length funcSyms + length absSyms
      symSize = nSyms * 24
      relaSize = length allRelas * 24
      offText = 64
      offRela = alignUp (offText + textLen) 8
      offSym = alignUp (offRela + relaSize) 8
      offStr = offSym + symSize
      offShstr = offStr + B.length strtab
      offShdr = alignUp (offShstr + B.length shstrtab) 8
      symIdx name =
        case (Map.lookup name funcIdx, Map.lookup name absIdx) of
          (Just i, _) -> Just (2 + i)
          (_, Just i) -> Just (2 + length funcSyms + i)
          _ -> Nothing
  symTab <- buildSymtab funcSyms absSyms strtab
  relaBytes <- buildRela allRelas symIdx
  let hdr = mconcat
        [ BB.byteString (B.pack
            [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0])
        , BB.byteString (B.replicate 8 0)
        , w16 1 -- e_type ET_REL
        , w16 21 -- e_machine EM_PPC64
        , w32 1 -- e_version
        , w64 0 -- e_entry (relocatable)
        , w64 0 -- e_phoff (none)
        , w64 (fromIntegral offShdr) -- e_shoff
        , w32 2 -- e_flags EF_PPC64_ABI
        , w16 64 -- e_ehsize
        , w16 0 -- e_phentsize
        , w16 0 -- e_phnum
        , w16 64 -- e_shentsize
        , w16 6 -- e_shnum
        , w16 5 -- e_shstrndx
        ]
      padTo n bs = bs `B.append` B.replicate (n - B.length bs) 0
      body0 = BL.toStrict (BB.toLazyByteString hdr)
      body1 = padTo offText body0 `B.append` B.pack textBytes
      body2 = padTo offRela body1 `B.append` relaBytes
      body3 = padTo offSym body2 `B.append` symTab
      body4 = padTo offStr body3 `B.append` strtab
      body5 = padTo offShstr body4 `B.append` shstrtab
      body6 = padTo offShdr body5
      shdr = mconcat
        [ shent 0 0 0 0 0 0 0 0 0 0
        , shent (shNameText shstrtab) 1 6 0 (fromIntegral offText)
            (fromIntegral textLen) 0 0 4 0
        , shent (shNameRela shstrtab) 4 0x40 0 (fromIntegral offRela)
            (fromIntegral relaSize) 3 1 8 24
        , shent (shNameSym shstrtab) 2 0 0 (fromIntegral offSym)
            (fromIntegral symSize) 4 (fromIntegral (2 :: Int)) 8 24
        , shent (shNameStr shstrtab) 3 0 0 (fromIntegral offStr)
            (fromIntegral (B.length strtab)) 0 0 1 0
        , shent (shNameShstr shstrtab) 3 0 0 (fromIntegral offShstr)
            (fromIntegral (B.length shstrtab)) 0 0 1 0
        ]
  if B.length body6 /= offShdr
    then Left "emitPpc64Obj: layout size mismatch"
    else Right ()
  Right (body6 `B.append` BL.toStrict (BB.toLazyByteString shdr))
  where
    -- | Patch intra-function branches; keep cross-function relocations.
    -- Labels come from 'labelIndexB3' and kept relocations accumulate on
    -- a difference list (See Note [B3 Arch Elf Perf]).
    linkLocal :: [(String, Int, Int)] -> [Word8]
              -> [(String, Int, PRelocKind, String)]
              -> Either String ([Word8], [(Int, PRelocKind, String)])
    linkLocal exts textBytes relas =
      case goSteps (Right (textBytes, id)) relas of
        Left e -> Left e
        Right (bytes, dKept) -> Right (bytes, dKept [])
      where
        labels = labelIndexB3 funcs [(n, off) | (n, off, _) <- exts]
        targetOf fname sym =
          Map.lookup fname labels >>= Map.lookup sym
        -- | Total strict link walk replacing the former
        -- 'Data.List.foldl'' site; identical bytes on every input.
        goSteps :: Either String ([Word8], [(Int, PRelocKind, String)] -> [(Int, PRelocKind, String)])
                -> [(String, Int, PRelocKind, String)]
                -> Either String ([Word8], [(Int, PRelocKind, String)] -> [(Int, PRelocKind, String)])
        goSteps acc [] = acc
        goSteps acc (r : rest) =
          let acc' = step acc r in acc' `seq` goSteps acc' rest
        step acc (fname, off, kind, sym) = do
          (bytes, dKept) <- acc
          case (kind, targetOf fname sym) of
            (RK_PCREL34, Just target) -> do
              let (pref, suff) = wordsAt8 bytes off
              patch <- resolvePrefReloc pref suff
                (fromIntegral off) (fromIntegral target)
              Right (patchAt8 bytes off patch, dKept)
            (RK_PCREL34, Nothing) ->
              Right (bytes, dKept . ((off, kind, sym) :))
            (_, Just target) -> do
              let tmpl = wordAt bytes off
              patch <- resolveReloc kind tmpl
                (fromIntegral off) (fromIntegral target)
              Right (patchAt bytes off patch, dKept)
            (_, Nothing) -> Right (bytes, dKept . ((off, kind, sym) :))
        wordAt :: [Word8] -> Int -> Word32
        wordAt bs off =
          fromIntegral (bytesAt bs off 0)
            .|. (fromIntegral (bytesAt bs off 1) `shiftL` 8)
            .|. (fromIntegral (bytesAt bs off 2) `shiftL` 16)
            .|. (fromIntegral (bytesAt bs off 3) `shiftL` 24)
        -- | Prefix\/suffix template pair of an 8-byte PC-relative entry.
        wordsAt8 :: [Word8] -> Int -> (Word32, Word32)
        wordsAt8 bs off = (wordAt bs off, wordAt bs (off + 4))
        bytesAt :: [Word8] -> Int -> Int -> Word8
        bytesAt bs off k = case drop (off + k) bs of
          (b : _) -> b
          [] -> 0
        patchAt :: [Word8] -> Int -> [Word8] -> [Word8]
        patchAt bs off patch =
          take off bs ++ patch ++ drop (off + 4) bs
        -- | Patch an 8-byte PC-relative entry in place.
        patchAt8 :: [Word8] -> Int -> [Word8] -> [Word8]
        patchAt8 bs off patch =
          take off bs ++ patch ++ drop (off + 8) bs
    checkSym fIdx aIdx sym =
      case (Map.lookup sym fIdx, Map.lookup sym aIdx) of
        (Just _, _) -> Right ()
        (_, Just _) -> Right ()
        _ -> Left ("emitPpc64Obj: undefined symbol " ++ sym)
    checkExtra textLen fIdx aIdx (off, _, sym, _) = do
      if off < 0 || off + 4 > textLen || off `mod` 4 /= 0
        then Left "emitPpc64Obj: synthetic rela offset out of bounds"
        else Right ()
      checkSym fIdx aIdx sym

-- | @.strtab@: NUL, then each name NUL-terminated. The section symbol
-- uses offset 0 (the empty name).
buildStrtab :: [String] -> B.ByteString
buildStrtab names = B.pack (0 : concatMap (\n -> map (fromIntegral . fromEnum) n ++ [0]) names)

-- | @.shstrtab@: fixed section-name table.
buildShstrtab :: B.ByteString
buildShstrtab = B.pack (0 : concatMap sectionName
  [".text", ".rela.text", ".symtab", ".strtab", ".shstrtab"])
  where
    sectionName s = map (fromIntegral . fromEnum) s ++ [0]

-- | Byte offset of a section name inside @.shstrtab@.
shNameOff :: B.ByteString -> String -> Word32
shNameOff shstr name = fromIntegral (go 1)
  where
    bytes = B.unpack shstr
    go i
      | take (length name) (map (toEnum . fromIntegral) (drop i bytes)) == name
        && bytesAtS bytes (i + length name) == 0 = i
      | i >= length bytes = 0
      | otherwise = go (i + 1)
    bytesAtS bs j = case drop j bs of
      (b : _) -> b
      [] -> 1

shNameText, shNameRela, shNameSym, shNameStr, shNameShstr :: B.ByteString -> Word32
shNameText shstr = shNameOff shstr ".text"
shNameRela shstr = shNameOff shstr ".rela.text"
shNameSym shstr = shNameOff shstr ".symtab"
shNameStr shstr = shNameOff shstr ".strtab"
shNameShstr shstr = shNameOff shstr ".shstrtab"

-- | One @Elf64_Shdr@ (all little-endian).
shent :: Word32 -> Word32 -> Word64 -> Word64 -> Word64 -> Word64
      -> Word32 -> Word32 -> Word64 -> Word64 -> BB.Builder
shent name stype flags addr off size link info algn entsz = mconcat
  [ w32 name, w32 stype, w64 flags, w64 addr, w64 off, w64 size
  , w32 link, w32 info, w64 algn, w64 entsz
  ]

-- | Offset of a symbol name inside @.strtab@.
strOff :: B.ByteString -> String -> Either String Word32
strOff strtab name = go 1
  where
    bytes = B.unpack strtab
    go i
      | i >= length bytes = Left ("emitPpc64Obj: name missing " ++ name)
      | take (length name) (map (toEnum . fromIntegral) (drop i bytes)) == name
        && atEnd (i + length name) = Right (fromIntegral i)
      | otherwise = go (i + 1)
    atEnd j = case drop j bytes of
      (0 : _) -> True
      _ -> False

-- | One @Elf64_Sym@ (all little-endian).
syment :: Word32 -> Word8 -> Word8 -> Word16 -> Word64 -> Word64 -> BB.Builder
syment name bind typ shndx value size = mconcat
  [ w32 name, w8 (bind `shiftL` 4 .|. typ), w8 0, w16 shndx, w64 value, w64 size ]
  where
    w8 :: Word8 -> BB.Builder
    w8 = BB.word8

-- | Symbol table bytes: null, @.text@ section symbol, @GLOBAL FUNC@
-- entries with extents, then @GLOBAL NOTYPE ABS@ entries.
buildSymtab
  :: [(String, Word64, Word64)] -> [(String, Word64)] -> B.ByteString
  -> Either String B.ByteString
buildSymtab funcSyms absSyms _strtab = do
  funcEnts <- mapM funcEnt funcSyms
  absEnts <- mapM absEnt absSyms
  Right (BL.toStrict (BB.toLazyByteString (mconcat
    ([ syment 0 0 0 0 0 0
     , syment 0 0 3 1 0 0
     ] ++ funcEnts ++ absEnts))))
  where
    -- One @.strtab@ index per emission (See Note [B3 Arch Elf Perf]).
    strIdx = strTabIndexB3 (map (\(n, _, _) -> n) funcSyms ++ map fst absSyms)
    strLookup name = case Map.lookup name strIdx of
      Just off -> Right off
      Nothing -> Left ("emitPpc64Obj: name missing " ++ name)
    funcEnt (name, value, size) = do
      off <- strLookup name
      Right (syment off 1 2 1 value size)
    absEnt (name, value) = do
      off <- strLookup name
      Right (syment off 1 0 0xFFF1 value 0)

-- | @.rela.text@ bytes: @(offset, sym<<32|type, addend)@ triples.
-- Fails closed on an unmapped symbol (unreachable after 'checkSym',
-- kept total regardless).
buildRela
  :: [(Int, PRelocKind, String, Word64)]
  -> (String -> Maybe Int)
  -> Either String B.ByteString
buildRela relas symIdx = do
  ents <- mapM entry relas
  Right (BL.toStrict (BB.toLazyByteString (mconcat ents)))
  where
    entry (off, kind, sym, addend) = do
      i <- maybe (Left ("emitPpc64Obj: unmapped rela symbol " ++ sym)) Right (symIdx sym)
      Right (mconcat
        [ w64 (fromIntegral off)
        , w64 (fromIntegral i `shiftL` 32 .|. fromIntegral (relocNumber kind))
        , w64 addend
        ])

-- | Little-endian readers at a file offset.
getU16 :: B.ByteString -> Int -> Either String Word16
getU16 bs off
  | off < 0 || off + 2 > B.length bs = Left "ppc64-elf: out of bounds (u16)"
  | otherwise =
      Right (fromIntegral (B.index bs off)
        .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8))

getU32 :: B.ByteString -> Int -> Either String Word32
getU32 bs off
  | off < 0 || off + 4 > B.length bs = Left "ppc64-elf: out of bounds (u32)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

getU64 :: B.ByteString -> Int -> Either String Word64
getU64 bs off
  | off < 0 || off + 8 > B.length bs = Left "ppc64-elf: out of bounds (u64)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
            .|. (fromIntegral (B.index bs (off + 4)) `shiftL` 32)
            .|. (fromIntegral (B.index bs (off + 5)) `shiftL` 40)
            .|. (fromIntegral (B.index bs (off + 6)) `shiftL` 48)
            .|. (fromIntegral (B.index bs (off + 7)) `shiftL` 56)
        )

-- | One parsed section header.
data Shdr = Shdr
  { shName :: !Word32
  , shType :: !Word32
  , shFlags :: !Word64
  , shLink :: !Word32
  , shInfo :: !Word32
  , shOff :: !Int
  , shSize :: !Int
  } deriving (Eq, Show)

-- | Read the @i@-th section header at @shoff@.
getShdr :: B.ByteString -> Int -> Int -> Either String Shdr
getShdr bs shoff i = do
  let base = shoff + i * 64
  name <- getU32 bs base
  stype <- getU32 bs (base + 4)
  flags <- getU64 bs (base + 8)
  link <- getU32 bs (base + 40)
  info <- getU32 bs (base + 44)
  off <- getU64 bs (base + 24)
  size <- getU64 bs (base + 32)
  if toInteger off > toInteger (maxBound :: Int)
    || toInteger size > toInteger (maxBound :: Int)
    then Left "ppc64-elf: section header address overflow"
    else Right (Shdr name stype flags link info
      (fromIntegral off) (fromIntegral size))

-- | Read a NUL-terminated name at an offset inside a string table.
-- The length cap rides on an 'Int' counter, not a per-byte 'length'
-- scan (See Note [B3 Arch Elf Perf]).
getName :: B.ByteString -> Int -> Int -> Either String String
getName bs tabOff off = go (tabOff + off) [] 0
  where
    go :: Int -> String -> Int -> Either String String
    go p acc n = do
      if p < 0 || p >= B.length bs
        then Left "ppc64-elf: string out of bounds"
        else Right ()
      let b = B.index bs p
      if b == 0
        then Right (reverse acc)
        else if n > 255
          then Left "ppc64-elf: symbol name too long"
          else go (p + 1) (toEnum (fromIntegral b) : acc) (n + 1)

-- | Classify an ELFv2 relocation number shared by both verifiers (the
-- Slice 1 and Full readers must agree on the relocation class table;
-- Slice 4 adds @R_PPC64_PCREL34@ for POWER10-style prefixed pairs;
-- Slice 5 adds the TLS classes for @%r13@-relative access).
classifyRela :: Word32 -> Either String PRelocKind
classifyRela typ
  | typ == 10 = Right RK_REL24
  | typ == 116 = Right RK_REL24_NOTOC
  | typ == 107 = Right RK_TLSGD
  | typ == 82 = Right RK_GOT_TLSGD_HA
  | typ == 80 = Right RK_GOT_TLSGD_LO
  | typ == 90 = Right RK_GOT_TPREL_HA
  | typ == 88 = Right RK_GOT_TPREL_LO_DS
  | typ == 248 = Right RK_IRELATIVE
  | typ == 50 = Right RK_TOC16_HA
  | typ == 52 = Right RK_TOC16_LO_DS
  | typ == 132 = Right RK_PCREL34
  | typ == 133 = Right RK_GOT_PCREL34
  | typ == 70 = Right RK_TPREL16_LO
  | typ == 72 = Right RK_TPREL16_HA
  | typ == 87 = Right RK_GOT_TPREL16_DS
  | otherwise = Left "ppc64-elf: unknown rela type"

-- | Verify a Slice 1 relocatable object. Fails closed on: short files,
-- bad magic, non-64-bit class, non-little-endian data, wrong machine or
-- type, bad flags, missing sections, dangling names, out-of-range
-- relocations, unknown relocation types, and dangling symbols.
verifyPpc64Obj :: B.ByteString -> Either String PpcObject
verifyPpc64Obj bs = do
  if B.length bs < 64
    then Left "ppc64-elf: image too short"
    else Right ()
  if B.take 4 bs /= B.pack [0x7F, 0x45, 0x4C, 0x46]
    then Left "ppc64-elf: bad ELF magic"
    else Right ()
  if B.index bs 4 /= 2
    then Left "ppc64-elf: not ELFCLASS64"
    else Right ()
  if B.index bs 5 /= 1
    then Left "ppc64-elf: not little-endian (ELFDATA2LSB)"
    else Right ()
  if B.index bs 6 /= 1
    then Left "ppc64-elf: bad EI_VERSION"
    else Right ()
  eType <- getU16 bs 16
  if eType /= 1
    then Left "ppc64-elf: not ET_REL"
    else Right ()
  machine <- getU16 bs 18
  if machine /= 21
    then Left "ppc64-elf: not EM_PPC64"
    else Right ()
  eFlags <- getU32 bs 48
  if eFlags /= 2
    then Left "ppc64-elf: bad e_flags (want EF_PPC64_ABI)"
    else Right ()
  shoff64 <- getU64 bs 40
  shentsize <- getU16 bs 58
  shnum <- getU16 bs 60
  shstrndx <- getU16 bs 62
  if shentsize /= 64
    then Left "ppc64-elf: bad shentsize"
    else Right ()
  if shnum /= 6
    then Left "ppc64-elf: bad shnum (want 6)"
    else Right ()
  if shstrndx /= 5
    then Left "ppc64-elf: bad shstrndx (want 5)"
    else Right ()
  if toInteger shoff64 > toInteger (maxBound :: Int)
    then Left "ppc64-elf: shoff overflow"
    else Right ()
  let shoff = fromIntegral shoff64 :: Int
  if shoff < 0 || shoff + 6 * 64 > B.length bs
    then Left "ppc64-elf: section headers outside file"
    else Right ()
  shdrs <- mapM (getShdr bs shoff) [0 .. 5]
  let shAt i = case drop i shdrs of
        (h : _) -> h
        [] -> Shdr 0 0 0 0 0 0 0
      textSh = shAt 1
      relaSh = shAt 2
      symSh = shAt 3
      strSh = shAt 4
  if shType textSh /= 1 || shType relaSh /= 4
    || shType symSh /= 2 || shType strSh /= 3
    then Left "ppc64-elf: bad section types"
    else Right ()
  _shstr <- sliceBs (shOff (shAt 5)) (shSize (shAt 5))
  textName <- getName bs (shOff (shAt 5)) (fromIntegral (shName textSh))
  relaName <- getName bs (shOff (shAt 5)) (fromIntegral (shName relaSh))
  symName <- getName bs (shOff (shAt 5)) (fromIntegral (shName symSh))
  strName <- getName bs (shOff (shAt 5)) (fromIntegral (shName strSh))
  if textName /= ".text" || relaName /= ".rela.text"
    || symName /= ".symtab" || strName /= ".strtab"
    then Left "ppc64-elf: bad section names"
    else Right ()
  if shSize textSh == 0 || shSize textSh `mod` 4 /= 0
    then Left "ppc64-elf: bad .text size"
    else Right ()
  textBytes <- sliceBs (shOff textSh) (shSize textSh)
  if shSize relaSh `mod` 24 /= 0
    then Left "ppc64-elf: bad .rela.text size"
    else Right ()
  if shSize symSh `mod` 24 /= 0 || shSize symSh < 48
    then Left "ppc64-elf: bad .symtab size"
    else Right ()
  syms <- parseSyms (shOff symSh) (shSize symSh) (shOff strSh) (shSize strSh)
  relas <- parseRelas (shOff relaSh) (shSize relaSh) syms (shSize textSh)
  let funcVals = [(n, v, s) | (_, n, v, s, t, _) <- syms, t == 2]
      absVals = [(n, v) | (_, n, v, _, t, _) <- syms, t == 0]
  mapM_ (checkFuncBounds (shSize textSh)) funcVals
  Right (PpcObject (B.unpack textBytes)
    ([(n, v) | (n, v, _) <- funcVals] ++ absVals) relas)
  where
    sliceBs off size = do
      if off < 0 || size < 0 || off + size > B.length bs
        then Left "ppc64-elf: section outside file"
        else Right (B.take size (B.drop off bs))
    -- | Parsed symbol: @(index, name, value, size, type, section)@.
    parseSyms symOff symSize strTabOff strTabSize = go 0 Set.empty []
      where
        nSyms = symSize `div` 24
        go i seenNames acc
          | i >= nSyms = Right (reverse acc)
          | otherwise = do
              let base = symOff + i * 24
              nameOff <- getU32 bs base
              info <- byteAt (base + 4)
              shndx <- getU16 bs (base + 6)
              value <- getU64 bs (base + 8)
              size <- getU64 bs (base + 16)
              name <- if i == 0
                then Right ""
                else getName bs strTabOff (fromIntegral nameOff)
              let bind = info `shiftR` 4
                  typ = info .&. 0xF
              if i == 0
                then go (i + 1) seenNames acc
                else if i == 1
                  then do
                    if bind /= 0 || typ /= 3 || shndx /= 1
                      then Left "ppc64-elf: bad section symbol"
                      else Right ()
                    go (i + 1) seenNames acc
                  else do
                    if toInteger nameOff >= toInteger strTabSize
                      then Left "ppc64-elf: symbol name outside strtab"
                      else Right ()
                    if bind /= 1
                      then Left "ppc64-elf: symbol not GLOBAL"
                      else Right ()
                    if typ /= 2 && typ /= 0
                      then Left "ppc64-elf: bad symbol type"
                      else Right ()
                    if typ == 2 && shndx /= 1
                      then Left "ppc64-elf: FUNC symbol outside .text"
                      else Right ()
                    if typ == 0 && shndx /= 0xFFF1
                      then Left "ppc64-elf: NOTYPE symbol not ABS"
                      else Right ()
                    if Set.member name seenNames
                      then Left "ppc64-elf: duplicate symbol"
                      else Right ()
                    go (i + 1) (Set.insert name seenNames)
                      ((i, name, value, size, typ, shndx) : acc)
        byteAt p
          | p < 0 || p >= B.length bs = Left "ppc64-elf: out of bounds (u8)"
          | otherwise = Right (B.index bs p)
    parseRelas relaOff relaSize syms textSize = go 0 []
      where
        nRelas = relaSize `div` 24
        symNames = [(j, n) | (j, n, _, _, _, _) <- syms]
        -- Index built once per parse (See Note [B3 Arch Elf Perf]).
        symMapRela = Map.fromList symNames
        go i acc
          | i >= nRelas = Right (reverse acc)
          | otherwise = do
              let base = relaOff + i * 24
              off64 <- getU64 bs base
              info <- getU64 bs (base + 8)
              addend <- getU64 bs (base + 16)
              let symIdx = fromIntegral (info `shiftR` 32) :: Int
                  typ = fromIntegral (info .&. 0xFFFFFFFF) :: Word32
              if toInteger off64 > toInteger (maxBound :: Int)
                then Left "ppc64-elf: rela offset overflow"
                else Right ()
              let off = fromIntegral off64 :: Int
              if off < 0 || off + 4 > textSize || off `mod` 4 /= 0
                then Left "ppc64-elf: rela offset out of .text"
                else Right ()
              kind <- classifyRela typ
              name <- case Map.lookup symIdx symMapRela of
                Just n -> Right n
                Nothing -> Left "ppc64-elf: rela symbol out of range"
              go (i + 1) (PpcRela off kind name addend : acc)
    checkFuncBounds textSize (name, value, size) =
      if toInteger value + toInteger size > toInteger textSize
        then Left ("ppc64-elf: symbol outside .text: " ++ name)
        else Right ()

-- ---------------------------------------------------------------------------
-- Slice 3: Full objects with .eh_frame, CFI directives and PLT externals.
-- ---------------------------------------------------------------------------

-- Note [PowerPC64 Full objects carry eh_frame]:
-- A Full object has seven sections: null, @.text@, @.rela.text@,
-- @.eh_frame@, @.symtab@, @.strtab@, @.shstrtab@. The symbol table holds
-- null, the @.text@ section symbol, the @.eh_frame@ section symbol, one
-- @GLOBAL FUNC@ entry per function, @GLOBAL NOTYPE ABS@ entries, then one
-- @GLOBAL FUNC UNDEF@ entry per external PLT target
-- (See Note [PowerPC64 PLT calls are REL24 to UNDEF]), so @sh_info@ is 3.
-- The @.eh_frame@ section carries 'ehFrameFor' output
-- (See Note [PowerPC64 eh_frame layout]) and 'verifyEhFrame' checks every
-- FDE against the function extents. The Slice 1 six-section layout is
-- untouched; 'emitPpc64Obj' delegates nothing here.
--
-- Note [PowerPC64 eh_frame layout]:
-- The CIE is 16 bytes: a 4-byte length of 12, a 4-byte id of 0, version
-- 1, empty augmentation, code-alignment 4, data-alignment -8, return
-- column 65 (@LR@), and three @DW_CFA_nop@ pad bytes. Each FDE is 24
-- bytes: a 4-byte length of 20, the CIE-pointer back to the CIE start, the
-- 8-byte @.text@ offset of the function, and its 8-byte size. FDE
-- @initial_location@ values are @.text@ offsets here; a static linker
-- rewrites them into @R_PPC64_REL32@\/@R_PPC64_ADDR64@ relocations at
-- link time. 'verifyEhFrame' parses every record and checks lengths, the
-- CIE id\/version, the CIE-pointer arithmetic, 4-byte alignment and exact
-- coverage of the function extents.
-- (See Note [PowerPC64 Full objects carry eh_frame].)

-- | A verified Full object: raw @.text@, resolved symbols (function and
-- absolute values plus externals at 0), relocations and @.eh_frame@ bytes.
data PpcFullObject = PpcFullObject
  { pfoText :: ![Word8]
  , pfoSyms :: ![(String, Word64)]
  , pfoRelas :: ![PpcRela]
  , pfoEh :: ![Word8]
  } deriving (Eq, Show)

-- | Little-endian 32-bit field as bytes.
leW32 :: Word32 -> [Word8]
leW32 w =
  [ fromIntegral (w .&. 0xFF)
  , fromIntegral ((w `shiftR` 8) .&. 0xFF)
  , fromIntegral ((w `shiftR` 16) .&. 0xFF)
  , fromIntegral (w `shiftR` 24)
  ]

-- | Little-endian 64-bit field as bytes.
leW64 :: Word64 -> [Word8]
leW64 w = concatMap byteAt [0 .. 7]
  where
    byteAt :: Int -> [Word8]
    byteAt k = [fromIntegral ((w `shiftR` (8 * k)) .&. 0xFF)]

-- | @.eh_frame@ bytes for @ extents: one CIE plus one FDE per function
-- (See Note [PowerPC64 eh_frame layout]).
ehFrameFor :: [(String, Int, Int)] -> [Word8]
ehFrameFor exts = cie ++ concatMap fde (zip [0 :: Int ..] exts)
  where
    cie :: [Word8]
    cie = leW32 12 ++ [0, 0, 0, 0, 1, 0, 0x04, 0x78, 0x41, 0, 0, 0]
    fde :: (Int, (String, Int, Int)) -> [Word8]
    fde (k, (_, foff, fsize)) =
      let off = 16 + 24 * k
      in leW32 20
        ++ leW32 (fromIntegral (off + 4))
        ++ leW64 (fromIntegral foff)
        ++ leW64 (fromIntegral fsize)

-- | Assembly CFI directives for framed kernels: @%r1@ is the CFA at the
-- frame size and @LR@ (DWARF register 65) is saved at @16(%r1)@.
cfiDirectives :: [(String, Int)] -> [String]
cfiDirectives frames = concatMap one frames
  where
    one :: (String, Int) -> [String]
    one (name, size) =
      [ ".cfi_startproc  # " ++ name
      , ".cfi_def_cfa 1, " ++ show size
      , ".cfi_offset 65, 16"
      , ".cfi_endproc"
      ]

-- | Verify @.eh_frame@ bytes against @.text@ size and function extents
-- (See Note [PowerPC64 eh_frame layout]). Fails closed on truncation,
-- bad CIE records, dangling CIE pointers, misaligned or out-of-range
-- FDEs, coverage mismatches and trailing bytes.
verifyEhFrame :: B.ByteString -> Int -> [(String, Int, Int)]
  -> Either String ()
verifyEhFrame eh textSize exts = do
  if B.length eh < 16
    then Left "ppc64-eh: truncated CIE"
    else Right ()
  cieLen <- getU32 eh 0
  if cieLen /= 12
    then Left "ppc64-eh: bad CIE length"
    else Right ()
  cieId <- getU32 eh 4
  if cieId /= 0
    then Left "ppc64-eh: bad CIE id"
    else Right ()
  if B.index eh 8 /= 1
    then Left "ppc64-eh: bad CIE version"
    else Right ()
  go 16 exts
  where
    go :: Int -> [(String, Int, Int)] -> Either String ()
    go off remaining = case remaining of
      [] ->
        if off == B.length eh
          then Right ()
          else Left "ppc64-eh: trailing bytes"
      ((name, foff, fsize) : rest) -> do
        if off + 24 > B.length eh
          then Left "ppc64-eh: truncated FDE"
          else Right ()
        flen <- getU32 eh off
        if flen /= 20
          then Left "ppc64-eh: bad FDE length"
          else Right ()
        ptr <- getU32 eh (off + 4)
        if ptr /= fromIntegral (off + 4)
          then Left "ppc64-eh: bad FDE CIE pointer"
          else Right ()
        loc <- getU64 eh (off + 8)
        rng <- getU64 eh (off + 16)
        if toInteger loc + toInteger rng > toInteger textSize
          then Left ("ppc64-eh: FDE outside .text: " ++ name)
          else Right ()
        if loc /= fromIntegral foff || rng /= fromIntegral fsize
          then Left ("ppc64-eh: FDE does not cover " ++ name)
          else Right ()
        if rng == 0 || loc `mod` 4 /= 0 || rng `mod` 4 /= 0
          then Left ("ppc64-eh: misaligned FDE: " ++ name)
          else Right ()
        go (off + 24) rest

-- | @.shstrtab@ for Full objects (adds @.eh_frame@).
buildFullShstrtab :: B.ByteString
buildFullShstrtab = B.pack (0 : concatMap sectionName
  [".text", ".rela.text", ".eh_frame", ".symtab", ".strtab", ".shstrtab"])
  where
    sectionName s = map (fromIntegral . fromEnum) s ++ [0]

-- | Emit a Full relocatable object
-- (See Note [PowerPC64 Full objects carry eh_frame]). @extSyms@ are
-- external PLT targets kept as @R_PPC64_REL24@ relocations against @UNDEF
-- FUNC@ symbols (See Note [PowerPC64 PLT calls are REL24 to UNDEF]);
-- @TOC16@
-- relocations must reference @absSyms@ slot addresses. Intra-function
-- branches resolve statically; cross-function @REL24@ references become
-- relocations. No timestamps: output is a pure function of the inputs.
emitPpc64ObjFull
  :: [(String, [PpcInstr])]
  -> [(String, Word64)]
  -> [String]
  -> Either String B.ByteString
emitPpc64ObjFull funcs absSyms extSyms = do
  (text, funcExts, branchRelas) <- assembleText funcs
  let textLen = length text
  (textBytes, keptRelas) <- linkLocalFull funcExts text branchRelas
  mapM_ checkFullSym [s | (_, _, s) <- keptRelas]
  mapM_ checkTocAbs keptRelas
  mapM_ checkExt extSyms
  let allRelas = [(off, kind, sym, 0) | (off, kind, sym) <- keptRelas]
      funcSyms = [(n, fromIntegral off :: Word64, fromIntegral size :: Word64)
                 | (n, off, size) <- funcExts]
      strtab = buildStrtab
        (map (\(n, _, _) -> n) funcSyms ++ map fst absSyms ++ extSyms)
      shstrtab = buildFullShstrtab
      ehBytes = B.pack (ehFrameFor funcExts)
      nSyms = 3 + length funcSyms + length absSyms + length extSyms
      symSize = nSyms * 24
      relaSize = length allRelas * 24
      offText = 64
      offRela = alignUp (offText + textLen) 8
      offEh = alignUp (offRela + relaSize) 8
      offSym = alignUp (offEh + B.length ehBytes) 8
      offStr = offSym + symSize
      offShstr = offStr + B.length strtab
      offShdr = alignUp (offShstr + B.length shstrtab) 8
      -- Symbol indexes built once per emission (first occurrence
      -- winning, exactly like the old position scans; See Note
      -- [B3 Arch Elf Perf]).
      funcIdxF = Map.fromListWith (\_ old -> old)
        (zipWith (\(n, _, _) i -> (n, i)) funcExts [0 :: Int ..])
      absIdxF = Map.fromListWith (\_ old -> old)
        (zip (map fst absSyms) [0 :: Int ..])
      extIdxF = Map.fromListWith (\_ old -> old)
        (zip extSyms [0 :: Int ..])
      symIdx name =
        case (Map.lookup name funcIdxF, Map.lookup name absIdxF) of
          (Just i, _) -> Just (3 + i)
          (Nothing, Just i) ->
            Just (3 + length funcSyms + i)
          (Nothing, Nothing) ->
            case Map.lookup name extIdxF of
              Just k -> Just (3 + length funcSyms + length absSyms + k)
              Nothing -> Nothing
  symTab <- buildFullSymtab funcSyms absSyms extSyms strtab
  relaBytes <- buildRela allRelas symIdx
  let hdr = mconcat
        [ BB.byteString (B.pack
            [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0])
        , BB.byteString (B.replicate 8 0)
        , w16 1 -- e_type ET_REL
        , w16 21 -- e_machine EM_PPC64
        , w32 1 -- e_version
        , w64 0 -- e_entry (relocatable)
        , w64 0 -- e_phoff (none)
        , w64 (fromIntegral offShdr) -- e_shoff
        , w32 2 -- e_flags EF_PPC64_ABI
        , w16 64 -- e_ehsize
        , w16 0 -- e_phentsize
        , w16 0 -- e_phnum
        , w16 64 -- e_shentsize
        , w16 7 -- e_shnum
        , w16 6 -- e_shstrndx
        ]
      padTo n bs = bs `B.append` B.replicate (n - B.length bs) 0
      body0 = BL.toStrict (BB.toLazyByteString hdr)
      body1 = padTo offText body0 `B.append` B.pack textBytes
      body2 = padTo offRela body1 `B.append` relaBytes
      body3 = padTo offEh body2 `B.append` ehBytes
      body4 = padTo offSym body3 `B.append` symTab
      body5 = padTo offStr body4 `B.append` strtab
      body6 = padTo offShstr body5 `B.append` shstrtab
      body7 = padTo offShdr body6
      shdr = mconcat
        [ shent 0 0 0 0 0 0 0 0 0 0
        , shent (shNameText shstrtab) 1 6 0 (fromIntegral offText)
            (fromIntegral textLen) 0 0 4 0
        , shent (shNameRela shstrtab) 4 0x40 0 (fromIntegral offRela)
            (fromIntegral relaSize) 4 1 8 24
        , shent (shNameEh shstrtab) 1 0 0 (fromIntegral offEh)
            (fromIntegral (B.length ehBytes)) 0 0 8 0
        , shent (shNameSym shstrtab) 2 0 0 (fromIntegral offSym)
            (fromIntegral symSize) 5 3 8 24
        , shent (shNameStr shstrtab) 3 0 0 (fromIntegral offStr)
            (fromIntegral (B.length strtab)) 0 0 1 0
        , shent (shNameShstr shstrtab) 3 0 0 (fromIntegral offShstr)
            (fromIntegral (B.length shstrtab)) 0 0 1 0
        ]
  if B.length body7 /= offShdr
    then Left "emitPpc64Obj: layout size mismatch"
    else Right ()
  Right (body7 `B.append` BL.toStrict (BB.toLazyByteString shdr))
  where
    -- | Patch intra-function @REL24@ branches; keep cross-function
    -- branches and every @TOC16@ relocation (slot addresses live in
    -- @absSyms@, never in labels).
    linkLocalFull :: [(String, Int, Int)] -> [Word8]
      -> [(String, Int, PRelocKind, String)]
      -> Either String ([Word8], [(Int, PRelocKind, String)])
    linkLocalFull exts textBytes relas =
      case goSteps (Right (textBytes, id)) relas of
        Left e -> Left e
        Right (bytes, dKept) -> Right (bytes, dKept [])
      where
        labels = labelIndexB3 funcs [(n, off) | (n, off, _) <- exts]
        targetOf fname sym =
          Map.lookup fname labels >>= Map.lookup sym
        -- | Total strict link walk replacing the former
        -- 'Data.List.foldl'' site; identical bytes on every input.
        goSteps :: Either String ([Word8], [(Int, PRelocKind, String)] -> [(Int, PRelocKind, String)])
                -> [(String, Int, PRelocKind, String)]
                -> Either String ([Word8], [(Int, PRelocKind, String)] -> [(Int, PRelocKind, String)])
        goSteps acc [] = acc
        goSteps acc (r : rest) =
          let acc' = step acc r in acc' `seq` goSteps acc' rest
        step acc (fname, off, kind, sym) = do
          (bytes, dKept) <- acc
          case (kind, targetOf fname sym) of
            (RK_REL24, Just target) -> do
              let tmpl = wordAt bytes off
              patch <- resolveReloc kind tmpl
                (fromIntegral off) (fromIntegral target)
              Right (patchAt bytes off patch, dKept)
            (RK_REL24, Nothing) -> Right (bytes, dKept . ((off, kind, sym) :))
            (RK_REL24_NOTOC, Just target) -> do
              let tmpl = wordAt bytes off
              patch <- resolveReloc kind tmpl
                (fromIntegral off) (fromIntegral target)
              Right (patchAt bytes off patch, dKept)
            (RK_REL24_NOTOC, Nothing) ->
              Right (bytes, dKept . ((off, kind, sym) :))
            (RK_TLSGD, Just target) -> do
              let tmpl = wordAt bytes off
              patch <- resolveReloc kind tmpl
                (fromIntegral off) (fromIntegral target)
              Right (patchAt bytes off patch, dKept)
            (RK_TLSGD, Nothing) -> Right (bytes, dKept . ((off, kind, sym) :))
            (RK_PCREL34, Just target) -> do
              let (pref, suff) = wordsAt8 bytes off
              patch <- resolvePrefReloc pref suff
                (fromIntegral off) (fromIntegral target)
              Right (patchAt8 bytes off patch, dKept)
            (RK_PCREL34, Nothing) ->
              Right (bytes, dKept . ((off, kind, sym) :))
            (RK_GOT_PCREL34, Just target) -> do
              let (pref, suff) = wordsAt8 bytes off
              patch <- resolveGotPrefReloc pref suff
                (fromIntegral off) (fromIntegral target)
              Right (patchAt8 bytes off patch, dKept)
            (RK_GOT_PCREL34, Nothing) ->
              Right (bytes, dKept . ((off, kind, sym) :))
            (RK_TOC16_HA, Nothing) -> Right (bytes, dKept . ((off, kind, sym) :))
            (RK_TOC16_LO_DS, Nothing) -> Right (bytes, dKept . ((off, kind, sym) :))
            (RK_TPREL16_HA, Nothing) -> Right (bytes, dKept . ((off, kind, sym) :))
            (RK_TPREL16_LO, Nothing) -> Right (bytes, dKept . ((off, kind, sym) :))
            (RK_GOT_TPREL16_DS, Nothing) ->
              Right (bytes, dKept . ((off, kind, sym) :))
            (RK_GOT_TLSGD_HA, Nothing) ->
              Right (bytes, dKept . ((off, kind, sym) :))
            (RK_GOT_TLSGD_LO, Nothing) ->
              Right (bytes, dKept . ((off, kind, sym) :))
            (RK_GOT_TPREL_HA, Nothing) ->
              Right (bytes, dKept . ((off, kind, sym) :))
            (RK_GOT_TPREL_LO_DS, Nothing) ->
              Right (bytes, dKept . ((off, kind, sym) :))
            (RK_JMP_SLOT, Nothing) ->
              Left "emitPpc64Obj: dynamic relocation in static object"
            (RK_RELATIVE, Nothing) ->
              Left "emitPpc64Obj: dynamic relocation in static object"
            (RK_IRELATIVE, Nothing) ->
              Left "emitPpc64Obj: dynamic relocation in static object"
            (_, Just _) -> Left "emitPpc64Obj: TOC symbol must be absolute"
        wordAt :: [Word8] -> Int -> Word32
        wordAt bs off =
          fromIntegral (bytesAt bs off 0)
            .|. (fromIntegral (bytesAt bs off 1) `shiftL` 8)
            .|. (fromIntegral (bytesAt bs off 2) `shiftL` 16)
            .|. (fromIntegral (bytesAt bs off 3) `shiftL` 24)
        -- | Prefix\/suffix template pair of an 8-byte PC-relative entry.
        wordsAt8 :: [Word8] -> Int -> (Word32, Word32)
        wordsAt8 bs off = (wordAt bs off, wordAt bs (off + 4))
        bytesAt :: [Word8] -> Int -> Int -> Word8
        bytesAt bs off k = case drop (off + k) bs of
          (b : _) -> b
          [] -> 0
        patchAt :: [Word8] -> Int -> [Word8] -> [Word8]
        patchAt bs off patch =
          take off bs ++ patch ++ drop (off + 4) bs
        -- | Patch an 8-byte PC-relative entry in place.
        patchAt8 :: [Word8] -> Int -> [Word8] -> [Word8]
        patchAt8 bs off patch =
          take off bs ++ patch ++ drop (off + 8) bs
    -- Symbol membership comes from the scope 'Set's built once per
    -- emission (See Note [B3 Arch Elf Perf]).
    checkFullSym sym =
      if Set.member sym funcSetE
          || Set.member sym absSetE
          || Map.member sym extCountsE
        then Right ()
        else Left ("emitPpc64Obj: undefined symbol " ++ sym)
    checkTocAbs (_, kind, sym) = case kind of
      RK_REL24 -> Right ()
      RK_REL24_NOTOC -> Right ()
      RK_TLSGD -> Right ()
      RK_PCREL34 -> Right ()
      RK_GOT_PCREL34 -> Right ()
      RK_TOC16_HA -> requireAbs sym
      RK_TOC16_LO_DS -> requireAbs sym
      RK_TPREL16_HA -> requireAbs sym
      RK_TPREL16_LO -> requireAbs sym
      RK_GOT_TPREL16_DS -> requireAbs sym
      RK_GOT_TLSGD_HA -> requireAbs sym
      RK_GOT_TLSGD_LO -> requireAbs sym
      RK_GOT_TPREL_HA -> requireAbs sym
      RK_GOT_TPREL_LO_DS -> requireAbs sym
      RK_JMP_SLOT ->
        Left "emitPpc64Obj: dynamic relocation in static object"
      RK_RELATIVE ->
        Left "emitPpc64Obj: dynamic relocation in static object"
      RK_IRELATIVE ->
        Left "emitPpc64Obj: dynamic relocation in static object"
      where
        -- Scope 'Set's built once per emission
        -- (See Note [B3 Arch Elf Perf]).
        requireAbs s
          | Set.member s funcSetE =
            Left ("emitPpc64Obj: TOC symbol must be absolute: " ++ s)
          | Set.member s absSetE = Right ()
          | otherwise =
            Left ("emitPpc64Obj: undefined symbol " ++ s)
    -- Single membership 'Set's plus one counting pass replace the
    -- per-external @any@/@length . filter@ scans
    -- (See Note [B3 Arch Elf Perf]).
    funcSetE = Set.fromList [n | (n, _) <- funcs]
    absSetE = Set.fromList [n | (n, _) <- absSyms]
    extCountsE = Map.fromListWith (+) [(e, 1 :: Int) | e <- extSyms]
    checkExt e = do
      if Set.member e funcSetE
        then Left ("emitPpc64Obj: external collides with function " ++ e)
        else Right ()
      if Set.member e absSetE
        then Left ("emitPpc64Obj: external collides with absolute " ++ e)
        else Right ()
      if Map.findWithDefault 0 e extCountsE /= 1
        then Left ("emitPpc64Obj: duplicate external " ++ e)
        else Right ()

-- | Byte offset of @.eh_frame@ inside a Full @.shstrtab@.
shNameEh :: B.ByteString -> Word32
shNameEh shstr = shNameOff shstr ".eh_frame"

-- | Full symbol table bytes: null, @.text@\/@.eh_frame@ section symbols,
-- @GLOBAL FUNC@ entries, @GLOBAL NOTYPE ABS@ entries, then @GLOBAL FUNC
-- UNDEF@ externals (See Note [PowerPC64 Full objects carry eh_frame]).
buildFullSymtab
  :: [(String, Word64, Word64)] -> [(String, Word64)] -> [String]
  -> B.ByteString -> Either String B.ByteString
buildFullSymtab funcSyms absSyms extSyms _strtab = do
  funcEnts <- mapM funcEnt funcSyms
  absEnts <- mapM absEnt absSyms
  extEnts <- mapM extEnt extSyms
  Right (BL.toStrict (BB.toLazyByteString (mconcat
    ([ syment 0 0 0 0 0 0
     , syment 0 0 3 1 0 0
     , syment 0 0 3 3 0 0
     ] ++ funcEnts ++ absEnts ++ extEnts))))
  where
    -- One @.strtab@ index per emission (See Note [B3 Arch Elf Perf]).
    strIdx = strTabIndexB3
      (map (\(n, _, _) -> n) funcSyms ++ map fst absSyms ++ extSyms)
    strLookup name = case Map.lookup name strIdx of
      Just off -> Right off
      Nothing -> Left ("emitPpc64Obj: name missing " ++ name)
    funcEnt (name, value, size) = do
      off <- strLookup name
      Right (syment off 1 2 1 value size)
    absEnt (name, value) = do
      off <- strLookup name
      Right (syment off 1 0 0xFFF1 value 0)
    extEnt name = do
      off <- strLookup name
      Right (syment off 1 2 0 0 0)

-- | Verify a Full relocatable object
-- (See Note [PowerPC64 Full objects carry eh_frame]). Fails closed on
-- short files, bad magic\/class\/data\/type\/machine\/flags, missing
-- sections, bad section linkage, dangling names, out-of-range
-- relocations, unknown relocation types, dangling symbols, out-of-bounds
-- functions and malformed @.eh_frame@.
verifyPpc64ObjFull :: B.ByteString -> Either String PpcFullObject
verifyPpc64ObjFull bs = do
  if B.length bs < 64
    then Left "ppc64-elf: image too short"
    else Right ()
  if B.take 4 bs /= B.pack [0x7F, 0x45, 0x4C, 0x46]
    then Left "ppc64-elf: bad ELF magic"
    else Right ()
  if B.index bs 4 /= 2
    then Left "ppc64-elf: not ELFCLASS64"
    else Right ()
  if B.index bs 5 /= 1
    then Left "ppc64-elf: not little-endian (ELFDATA2LSB)"
    else Right ()
  if B.index bs 6 /= 1
    then Left "ppc64-elf: bad EI_VERSION"
    else Right ()
  eType <- getU16 bs 16
  if eType /= 1
    then Left "ppc64-elf: not ET_REL"
    else Right ()
  machine <- getU16 bs 18
  if machine /= 21
    then Left "ppc64-elf: not EM_PPC64"
    else Right ()
  eFlags <- getU32 bs 48
  if eFlags /= 2
    then Left "ppc64-elf: bad e_flags (want EF_PPC64_ABI)"
    else Right ()
  shoff64 <- getU64 bs 40
  shentsize <- getU16 bs 58
  shnum <- getU16 bs 60
  shstrndx <- getU16 bs 62
  if shentsize /= 64
    then Left "ppc64-elf: bad shentsize"
    else Right ()
  if shnum /= 7
    then Left "ppc64-elf: bad shnum (want 7)"
    else Right ()
  if shstrndx /= 6
    then Left "ppc64-elf: bad shstrndx (want 6)"
    else Right ()
  if toInteger shoff64 > toInteger (maxBound :: Int)
    then Left "ppc64-elf: shoff overflow"
    else Right ()
  let shoff = fromIntegral shoff64 :: Int
  if shoff < 0 || shoff + 7 * 64 > B.length bs
    then Left "ppc64-elf: section headers outside file"
    else Right ()
  shdrs <- mapM (getShdr bs shoff) [0 .. 6]
  let shAt i = case drop i shdrs of
        (h : _) -> h
        [] -> Shdr 0 0 0 0 0 0 0
      textSh = shAt 1
      relaSh = shAt 2
      ehSh = shAt 3
      symSh = shAt 4
      strSh = shAt 5
  if shType textSh /= 1 || shType relaSh /= 4 || shType ehSh /= 1
    || shType symSh /= 2 || shType strSh /= 3
    then Left "ppc64-elf: bad section types"
    else Right ()
  if shLink relaSh /= 4 || shInfo relaSh /= 1
    then Left "ppc64-elf: bad .rela.text linkage"
    else Right ()
  if shLink symSh /= 5 || shInfo symSh /= 3
    then Left "ppc64-elf: bad .symtab linkage"
    else Right ()
  textName <- getName bs (shOff (shAt 6)) (fromIntegral (shName textSh))
  relaName <- getName bs (shOff (shAt 6)) (fromIntegral (shName relaSh))
  ehName <- getName bs (shOff (shAt 6)) (fromIntegral (shName ehSh))
  symName <- getName bs (shOff (shAt 6)) (fromIntegral (shName symSh))
  strName <- getName bs (shOff (shAt 6)) (fromIntegral (shName strSh))
  if textName /= ".text" || relaName /= ".rela.text" || ehName /= ".eh_frame"
    || symName /= ".symtab" || strName /= ".strtab"
    then Left "ppc64-elf: bad section names"
    else Right ()
  if shSize textSh == 0 || shSize textSh `mod` 4 /= 0
    then Left "ppc64-elf: bad .text size"
    else Right ()
  textBytes <- sliceBs (shOff textSh) (shSize textSh)
  ehBytes <- sliceBs (shOff ehSh) (shSize ehSh)
  if shSize relaSh `mod` 24 /= 0
    then Left "ppc64-elf: bad .rela.text size"
    else Right ()
  if shSize symSh `mod` 24 /= 0 || shSize symSh < 72
    then Left "ppc64-elf: bad .symtab size"
    else Right ()
  syms <- parseSyms (shOff symSh) (shSize symSh) (shOff strSh) (shSize strSh)
  relas <- parseRelas (shOff relaSh) (shSize relaSh) syms (shSize textSh)
  let funcDefs = [(n, v, s) | (_, n, v, s, t, x) <- syms, t == 2, x == 1]
      absVals = [(n, v) | (_, n, v, _, t, x) <- syms, t == 0, x == 0xFFF1]
      extVals = [(n, v) | (_, n, v, _, t, x) <- syms, t == 2, x == 0]
  mapM_ (checkFuncBounds (shSize textSh)) funcDefs
  verifyEhFrame ehBytes (shSize textSh)
    [(n, fromIntegral v, fromIntegral s) | (n, v, s) <- funcDefs]
  Right (PpcFullObject (B.unpack textBytes)
    ([(n, v) | (n, v, _) <- funcDefs] ++ absVals ++ extVals) relas
    (B.unpack ehBytes))
  where
    sliceBs off size = do
      if off < 0 || size < 0 || off + size > B.length bs
        then Left "ppc64-elf: section outside file"
        else Right (B.take size (B.drop off bs))
    -- | Parsed symbol: @(index, name, value, size, type, section)@.
    parseSyms symOff symSize strTabOff strTabSize = go 0 Set.empty []
      where
        nSyms = symSize `div` 24
        go i seenNames acc
          | i >= nSyms = Right (reverse acc)
          | otherwise = do
              let base = symOff + i * 24
              nameOff <- getU32 bs base
              info <- byteAt (base + 4)
              shndx <- getU16 bs (base + 6)
              value <- getU64 bs (base + 8)
              size <- getU64 bs (base + 16)
              name <- if i == 0
                then Right ""
                else getName bs strTabOff (fromIntegral nameOff)
              let bind = info `shiftR` 4
                  typ = info .&. 0xF
              if i == 0
                then go (i + 1) seenNames acc
                else if i == 1
                  then do
                    if bind /= 0 || typ /= 3 || shndx /= 1
                      then Left "ppc64-elf: bad section symbol"
                      else Right ()
                    go (i + 1) seenNames acc
                  else if i == 2
                    then do
                      if bind /= 0 || typ /= 3 || shndx /= 3
                        then Left "ppc64-elf: bad section symbol"
                        else Right ()
                      go (i + 1) seenNames acc
                    else do
                      if toInteger nameOff >= toInteger strTabSize
                        then Left "ppc64-elf: symbol name outside strtab"
                        else Right ()
                      if bind /= 1
                        then Left "ppc64-elf: symbol not GLOBAL"
                        else Right ()
                      if typ /= 2 && typ /= 0
                        then Left "ppc64-elf: bad symbol type"
                        else Right ()
                      if typ == 2 && shndx /= 1 && shndx /= 0
                        then Left "ppc64-elf: FUNC symbol outside .text"
                        else Right ()
                      if typ == 0 && shndx /= 0xFFF1
                        then Left "ppc64-elf: NOTYPE symbol not ABS"
                        else Right ()
                      if typ == 2 && shndx == 0 && (value /= 0 || size /= 0)
                        then Left "ppc64-elf: UNDEF symbol must be empty"
                        else Right ()
                      if Set.member name seenNames
                        then Left "ppc64-elf: duplicate symbol"
                        else Right ()
                      go (i + 1) (Set.insert name seenNames)
                        ((i, name, value, size, typ, shndx) : acc)
        byteAt p
          | p < 0 || p >= B.length bs = Left "ppc64-elf: out of bounds (u8)"
          | otherwise = Right (B.index bs p)
    parseRelas relaOff relaSize syms textSize = go 0 []
      where
        nRelas = relaSize `div` 24
        symNames = [(j, n) | (j, n, _, _, _, _) <- syms]
        -- Index built once per parse (See Note [B3 Arch Elf Perf]).
        symMapRela = Map.fromList symNames
        go i acc
          | i >= nRelas = Right (reverse acc)
          | otherwise = do
              let base = relaOff + i * 24
              off64 <- getU64 bs base
              info <- getU64 bs (base + 8)
              addend <- getU64 bs (base + 16)
              let symIdx = fromIntegral (info `shiftR` 32) :: Int
                  typ = fromIntegral (info .&. 0xFFFFFFFF) :: Word32
              if toInteger off64 > toInteger (maxBound :: Int)
                then Left "ppc64-elf: rela offset overflow"
                else Right ()
              let off = fromIntegral off64 :: Int
              if off < 0 || off + 4 > textSize || off `mod` 4 /= 0
                then Left "ppc64-elf: rela offset out of .text"
                else Right ()
              kind <- classifyRela typ
              name <- case Map.lookup symIdx symMapRela of
                Just n -> Right n
                Nothing -> Left "ppc64-elf: rela symbol out of range"
              go (i + 1) (PpcRela off kind name addend : acc)
    checkFuncBounds textSize (name, value, size) =
      if toInteger value + toInteger size > toInteger textSize
        then Left ("ppc64-elf: symbol outside .text: " ++ name)
        else Right ()
-- ---------------------------------------------------------------------------
-- Slice 5: Full5 objects with local entries, TLS relocations and FDE
-- CFI programs.
-- ---------------------------------------------------------------------------

-- Note [PowerPC64 Full5 objects carry localentry and CFI]:
-- A Full5 object has the same seven sections as a Full object, but the
-- symbol table carries per-function @st_other@ local entries
-- (See Note [PowerPC64 ELFv2 local entry points]) and the @.eh_frame@
-- section carries FDEs with DWARF CFA\/callee-save restore programs
-- (See Note [PowerPC64 FDE CFI programs]). The relocation table may
-- additionally hold @R_PPC64_TPREL16_LO@\/@R_PPC64_TPREL16_HA@ and
-- @R_PPC64_GOT_TPREL16_DS@ entries against absolute TLS symbols
-- (See Note [PowerPC64 TLS thread-pointer sequences]). Emitting a
-- Full5 object requires an exact-coverage local-entry table (every
-- defined function, each @0@ or @8@); verification additionally takes
-- the per-function frame-size table so the CFI programs can be checked
-- structurally. 'verifyPpc64ObjFull5' returns the verified object plus
-- the @(name, st_other)@ pairs for every non-section symbol.
-- (See Note [PowerPC64 FDE CFI programs].)
-- (See Note [PowerPC64 TLS thread-pointer simulation].)
--
-- Note [PowerPC64 FDE CFI programs]:
-- A Slice 5 FDE extends the Slice 3 layout with a CFI program after
-- the address range: @DW_CFA_def_cfa_offset F@ (@0x0e@ plus the ULEB
-- frame size, so @CFA = %r1 + F@), @DW_CFA_offset@ for @%r31@
-- (@0x9f@ plus @ULEB 1@: saved at @CFA-8@ with the CIE @-8@ data
-- alignment), @DW_CFA_offset_extended@ for @LR@ (@%r65@: @0x05 0x41@
-- plus @ULEB 2@: saved at @CFA-16@), then @DW_CFA_nop@ (@0x00@) padding
-- to a 4-byte boundary. For a 32-byte frame the program is
-- @0e 20 9f 01 05 41 02 00@ and the FDE is 32 bytes. 'verifyEhFrame5'
-- validates the program structurally: the first opcode must define
-- exactly the declared frame size, every offset rule must name @%r31@
-- or @LR@ with @1 <= u@ and @u*8 <= F@ (the save lies inside the
-- frame) with no duplicate register, and only @DW_CFA_nop@ may follow.
-- Truncated ULEBs, overflowing ULEBs, unexpected opcodes and trailing
-- non-@nop@ bytes fail closed. The Slice 5 check kernels save @LR@ at
-- @16(%r1)@ and @%r31@ at @24(%r1)@ of a 32-byte frame, so the program
-- describes the code truthfully; 'cfiDirectives5' emits the matching
-- assembler directives.
-- (See Note [PowerPC64 Full5 objects carry localentry and CFI].)

-- | Unsigned LEB128 encoding (at least one byte; total on @Word64@).
uleb128 :: Word64 -> [Word8]
uleb128 w
  | w < 128 = [fromIntegral w]
  | otherwise = fromIntegral ((w .&. 0x7F) .|. 0x80) : uleb128 (w `shiftR` 7)

-- | Decode one unsigned LEB128 value. Fails closed on truncation (a
-- dangling continuation bit) and on values that overflow 64 bits.
getULEB :: [Word8] -> Either String (Word64, [Word8])
getULEB = go 0 0
  where
    go :: Int -> Word64 -> [Word8] -> Either String (Word64, [Word8])
    go _ _ [] = Left "ppc64-eh: truncated ULEB"
    go shift acc (b : rest)
      | shift >= 64 = Left "ppc64-eh: ULEB overflow"
      | otherwise =
          let acc' = acc .|. (fromIntegral (b .&. 0x7F) `shiftL` shift)
          in if b .&. 0x80 == 0
            then Right (acc', rest)
            else go (shift + 7) acc' rest

-- | CFI program bytes for a frame of @size@ bytes
-- (See Note [PowerPC64 FDE CFI programs]).
cfiFor :: Int -> [Word8]
cfiFor size = body ++ replicate padLen 0x00
  where
    body = [0x0E] ++ uleb128 (fromIntegral size) ++ [0x9F, 0x01, 0x05, 0x41, 0x02]
    padLen = (4 - length body `mod` 4) `mod` 4

-- | @.eh_frame@ bytes for @extents@ with per-function frame sizes
-- @frames@: one CIE plus one CFI-carrying FDE per function
-- (See Note [PowerPC64 FDE CFI programs]). Fails closed when a
-- function lacks its frame size.
ehFrameFor5 :: [(String, Int, Int)] -> [(String, Int)] -> Either String [Word8]
ehFrameFor5 exts frames = do
  fdes <- go 16 exts
  Right (cie ++ fdes)
  where
    cie :: [Word8]
    cie = leW32 12 ++ [0, 0, 0, 0, 1, 0, 0x04, 0x78, 0x41, 0, 0, 0]
    go :: Int -> [(String, Int, Int)] -> Either String [Word8]
    go _ [] = Right []
    go off ((name, foff, fsize) : rest) = do
      f <- maybe (Left ("ppc64-eh: no frame size for " ++ name))
        Right (lookup name frames)
      if f <= 0 || f `mod` 4 /= 0
        then Left ("ppc64-eh: bad frame size for " ++ name)
        else Right ()
      let cfi = cfiFor f
          n = 20 + length cfi
          fde = leW32 (fromIntegral n)
            ++ leW32 (fromIntegral (off + 4))
            ++ leW64 (fromIntegral foff)
            ++ leW64 (fromIntegral fsize)
            ++ cfi
      more <- go (off + 4 + n) rest
      Right (fde ++ more)

-- | Assembly CFI directives for framed kernels: @%r1@ is the CFA at
-- the frame size, @%r31@ is saved at @24(%r1)@ and @LR@ (DWARF
-- register 65) at @16(%r1)@
-- (See Note [PowerPC64 FDE CFI programs]).
cfiDirectives5 :: [(String, Int)] -> [String]
cfiDirectives5 frames = concatMap one frames
  where
    one :: (String, Int) -> [String]
    one (name, size) =
      [ ".cfi_startproc  # " ++ name
      , ".cfi_def_cfa 1, " ++ show size
      , ".cfi_offset 31, 24"
      , ".cfi_offset 65, 16"
      , ".cfi_endproc"
      ]

-- | Verify @.eh_frame@ bytes with FDE CFI programs against @.text@
-- size, function extents and frame sizes
-- (See Note [PowerPC64 FDE CFI programs]). Fails closed on truncation,
-- bad CIE records, dangling CIE pointers, misaligned or out-of-range
-- FDEs, coverage mismatches, trailing bytes and malformed CFI programs.
verifyEhFrame5 :: B.ByteString -> Int -> [(String, Int, Int)] -> [(String, Int)]
  -> Either String ()
verifyEhFrame5 eh textSize exts frames = do
  if B.length eh < 16
    then Left "ppc64-eh: truncated CIE"
    else Right ()
  cieLen <- getU32 eh 0
  if cieLen /= 12
    then Left "ppc64-eh: bad CIE length"
    else Right ()
  cieId <- getU32 eh 4
  if cieId /= 0
    then Left "ppc64-eh: bad CIE id"
    else Right ()
  if B.index eh 8 /= 1
    then Left "ppc64-eh: bad CIE version"
    else Right ()
  go 16 exts
  where
    go :: Int -> [(String, Int, Int)] -> Either String ()
    go off remaining = case remaining of
      [] ->
        if off == B.length eh
          then Right ()
          else Left "ppc64-eh: trailing bytes"
      ((name, foff, fsize) : rest) -> do
        if off + 28 > B.length eh
          then Left "ppc64-eh: truncated FDE"
          else Right ()
        flen <- getU32 eh off
        if flen < 28 || flen `mod` 4 /= 0
          then Left "ppc64-eh: bad FDE length"
          else Right ()
        let n = fromIntegral flen :: Int
        if off + 4 + n > B.length eh
          then Left "ppc64-eh: truncated FDE"
          else Right ()
        ptr <- getU32 eh (off + 4)
        if ptr /= fromIntegral (off + 4)
          then Left "ppc64-eh: bad FDE CIE pointer"
          else Right ()
        loc <- getU64 eh (off + 8)
        rng <- getU64 eh (off + 16)
        if toInteger loc + toInteger rng > toInteger textSize
          then Left ("ppc64-eh: FDE outside .text: " ++ name)
          else Right ()
        if loc /= fromIntegral foff || rng /= fromIntegral fsize
          then Left ("ppc64-eh: FDE does not cover " ++ name)
          else Right ()
        if rng == 0 || loc `mod` 4 /= 0 || rng `mod` 4 /= 0
          then Left ("ppc64-eh: misaligned FDE: " ++ name)
          else Right ()
        f <- maybe (Left ("ppc64-eh: no frame size for " ++ name))
          Right (lookup name frames)
        checkCfi name f
          (B.unpack (B.take (n - 20) (B.drop (off + 24) eh)))
        go (off + 4 + n) rest
    -- | Structural CFI check: @def_cfa_offset F@, offset rules for
    -- @%r31@\/@LR@ inside the frame, then only @nop@ padding.
    checkCfi :: String -> Int -> [Word8] -> Either String ()
    checkCfi name f bytes = case bytes of
      (0x0E : rest) -> do
        (v, after) <- getULEB rest
        if v /= fromIntegral f
          then Left ("ppc64-eh: CFA offset does not match frame: " ++ name)
          else Right ()
        offsets after []
      _ -> Left ("ppc64-eh: CFI must open with def_cfa_offset: " ++ name)
      where
        offsets :: [Word8] -> [Int] -> Either String ()
        offsets [] _ = Right ()
        offsets (0x00 : rest) seen = offsets rest seen
        offsets (op : rest) seen
          | op >= 0x80 && op <= 0xBF = do
              (u, after) <- getULEB rest
              let reg = fromIntegral (op - 0x80) :: Int
              if reg /= 31
                then Left ("ppc64-eh: unexpected CFI register: " ++ name)
                else Right ()
              if u == 0 || toInteger u * 8 > toInteger f
                then Left ("ppc64-eh: CFI offset outside frame: " ++ name)
                else Right ()
              if reg `elem` seen
                then Left ("ppc64-eh: duplicate CFI register: " ++ name)
                else Right ()
              offsets after (reg : seen)
        offsets (0x05 : rest) seen = do
          (regW, afterReg) <- getULEB rest
          (u, after) <- getULEB afterReg
          let reg = fromIntegral regW :: Int
          if reg /= 65
            then Left ("ppc64-eh: unexpected CFI register: " ++ name)
            else Right ()
          if u == 0 || toInteger u * 8 > toInteger f
            then Left ("ppc64-eh: CFI offset outside frame: " ++ name)
            else Right ()
          if reg `elem` seen
            then Left ("ppc64-eh: duplicate CFI register: " ++ name)
            else Right ()
          offsets after (reg : seen)
        offsets _ _ = Left ("ppc64-eh: unsupported CFI opcode: " ++ name)

-- Note [PowerPC64 Slice 12 split-CIE unwinding]:
-- A Slice 12 @.eh_frame@ section carries two CIE personalities instead
-- of one: CIE 0 at offset 0 (the plain Slice 3 personality, personality
-- byte 0) covers even-index functions and CIE 1 at offset 16 (same
-- layout, personality byte 1) covers odd-index functions. Each FDE is
-- 40 bytes (@len 36@): the CIE back pointer (4 for CIE 0, 20 for CIE 1,
-- following the Slice 3 @CIE base + 4@ convention), the 8-byte @.text@
-- offset and size, then a 16-byte CFI program: @DW_CFA_def_cfa_offset F@
-- (@0x0e@ plus the ULEB frame size), @DW_CFA_restore %r31@ (@0xdf@,
-- restoring the CIE default before the offset rule re-establishes it),
-- @DW_CFA_offset %r31@ (@0x9f 0x01@: saved at @CFA-8@), the
-- @DW_CFA_offset_extended LR@ rule (@0x05 0x41 0x02@: @LR@ saved at
-- @CFA-16@), @DW_CFA_val_expression %r30@ (@0x16 0x1e 0x02 0x23 0x10@:
-- the value reconstructed as @CFA+16@ via @DW_OP_plus_uconst 16@), then
-- @DW_CFA_nop@ padding to a 4-byte boundary. For a 32-byte frame the
-- program is @0e 20 df 9f 01 05 41 02 16 1e 02 23 10 00 00 00@.
-- 'verifyEhFrame12' pins both CIE personalities, every FDE back pointer
-- and the exact opcode sequence (only @nop@ may follow the value
-- expression); 'cfiDirectives12' emits the matching assembler
-- directives, and 'emitPpc64ObjFull12'\/'verifyPpc64ObjFull12' carry the
-- section in seven-section Full objects.
-- (See Note [PowerPC64 FDE CFI programs].)

-- | CFI program bytes for a Slice 12 frame of @size@ bytes: restore,
-- offset, offset-extended and value-expression rules, then @nop@
-- padding (See Note [PowerPC64 Slice 12 split-CIE unwinding]).
cfiFor12 :: Int -> [Word8]
cfiFor12 size = body ++ replicate padLen 0x00
  where
    body = [0x0E] ++ uleb128 (fromIntegral size)
      ++ [0xDF, 0x9F, 0x01, 0x05, 0x41, 0x02, 0x16, 0x1E, 0x02, 0x23, 0x10]
    padLen = (4 - length body `mod` 4) `mod` 4

-- | @.eh_frame@ bytes for @extents@ with per-function frame sizes
-- @frames@: two CIE personalities plus one 40-byte FDE per function,
-- even functions under CIE 0 and odd functions under CIE 1
-- (See Note [PowerPC64 Slice 12 split-CIE unwinding]). Fails closed
-- when a function lacks its frame size.
ehFrameFor12 :: [(String, Int, Int)] -> [(String, Int)] -> Either String [Word8]
ehFrameFor12 exts frames = do
  fdes <- go 32 (0 :: Int) exts
  Right (cie0 ++ cie1 ++ fdes)
  where
    cie0 :: [Word8]
    cie0 = leW32 12 ++ [0, 0, 0, 0, 1, 0, 0x04, 0x78, 0x41, 0, 0, 0]
    cie1 :: [Word8]
    cie1 = leW32 12 ++ [0, 0, 0, 0, 1, 0, 0x04, 0x78, 0x41, 1, 0, 0]
    go :: Int -> Int -> [(String, Int, Int)] -> Either String [Word8]
    go _ _ [] = Right []
    go off idx ((name, foff, fsize) : rest) = do
      f <- maybe (Left ("ppc64-eh: no frame size for " ++ name))
        Right (lookup name frames)
      if f <= 0 || f `mod` 4 /= 0
        then Left ("ppc64-eh: bad frame size for " ++ name)
        else Right ()
      let cfi = cfiFor12 f
          n = 20 + length cfi
          ptr = if idx `mod` 2 == 0 then 4 else 20 :: Word32
          fde = leW32 (fromIntegral n)
            ++ leW32 ptr
            ++ leW64 (fromIntegral foff)
            ++ leW64 (fromIntegral fsize)
            ++ cfi
      more <- go (off + 4 + n) (idx + 1) rest
      Right (fde ++ more)

-- | Assembly CFI directives for Slice 12 framed kernels: @%r1@ is the
-- CFA at the frame size, @%r31@ is restored then re-saved at
-- @24(%r1)@, @LR@ (DWARF register 65) at @16(%r1)@, and @%r30@ takes
-- its value from @CFA+16@
-- (See Note [PowerPC64 Slice 12 split-CIE unwinding]).
cfiDirectives12 :: [(String, Int)] -> [String]
cfiDirectives12 frames = concatMap one (zip [0 :: Int ..] frames)
  where
    one :: (Int, (String, Int)) -> [String]
    one (idx, (name, size)) =
      [ ".cfi_startproc  # " ++ name
      , "# CIE" ++ show (idx `mod` 2) ++ " personality (split-CIE)"
      , ".cfi_def_cfa 1, " ++ show size
      , ".cfi_restore 31"
      , ".cfi_offset 31, 24"
      , ".cfi_offset 65, 16"
      , ".cfi_escape 0x16, 0x1e, 0x2, 0x23, 0x10"
      , ".cfi_endproc"
      ]

-- | Verify Slice 12 @.eh_frame@ bytes with split-CIE personalities and
-- restore\/value-expression CFI programs against @.text@ size,
-- function extents and frame sizes
-- (See Note [PowerPC64 Slice 12 split-CIE unwinding]). Fails closed on
-- truncation, bad CIE records, a wrong personality byte, dangling CIE
-- pointers, misaligned or out-of-range FDEs, coverage mismatches,
-- trailing bytes and malformed CFI programs.
verifyEhFrame12 :: B.ByteString -> Int -> [(String, Int, Int)] -> [(String, Int)]
  -> Either String ()
verifyEhFrame12 eh textSize exts frames = do
  if B.length eh < 32
    then Left "ppc64-eh: truncated CIE pair"
    else Right ()
  cieLen0 <- getU32 eh 0
  if cieLen0 /= 12
    then Left "ppc64-eh: bad CIE0 length"
    else Right ()
  cieId0 <- getU32 eh 4
  if cieId0 /= 0
    then Left "ppc64-eh: bad CIE0 id"
    else Right ()
  if B.index eh 8 /= 1
    then Left "ppc64-eh: bad CIE0 version"
    else Right ()
  if B.index eh 13 /= 0
    then Left "ppc64-eh: bad CIE0 personality"
    else Right ()
  cieLen1 <- getU32 eh 16
  if cieLen1 /= 12
    then Left "ppc64-eh: bad CIE1 length"
    else Right ()
  cieId1 <- getU32 eh 20
  if cieId1 /= 0
    then Left "ppc64-eh: bad CIE1 id"
    else Right ()
  if B.index eh 24 /= 1
    then Left "ppc64-eh: bad CIE1 version"
    else Right ()
  if B.index eh 29 /= 1
    then Left "ppc64-eh: bad CIE1 personality"
    else Right ()
  go 32 (0 :: Int) exts
  where
    go :: Int -> Int -> [(String, Int, Int)] -> Either String ()
    go off idx remaining = case remaining of
      [] ->
        if off == B.length eh
          then Right ()
          else Left "ppc64-eh: trailing bytes"
      ((name, foff, fsize) : rest) -> do
        if off + 40 > B.length eh
          then Left "ppc64-eh: truncated FDE"
          else Right ()
        flen <- getU32 eh off
        if flen /= 36
          then Left "ppc64-eh: bad FDE length"
          else Right ()
        ptr <- getU32 eh (off + 4)
        let wantPtr = if idx `mod` 2 == 0 then 4 else 20 :: Word32
        if ptr /= wantPtr
          then Left ("ppc64-eh: bad FDE CIE pointer: " ++ name)
          else Right ()
        loc <- getU64 eh (off + 8)
        rng <- getU64 eh (off + 16)
        if toInteger loc + toInteger rng > toInteger textSize
          then Left ("ppc64-eh: FDE outside .text: " ++ name)
          else Right ()
        if loc /= fromIntegral foff || rng /= fromIntegral fsize
          then Left ("ppc64-eh: FDE does not cover " ++ name)
          else Right ()
        if rng == 0 || loc `mod` 4 /= 0 || rng `mod` 4 /= 0
          then Left ("ppc64-eh: misaligned FDE: " ++ name)
          else Right ()
        f <- maybe (Left ("ppc64-eh: no frame size for " ++ name))
          Right (lookup name frames)
        checkCfi12 name f
          (B.unpack (B.take 16 (B.drop (off + 24) eh)))
        go (off + 40) (idx + 1) rest
    -- | Structural Slice 12 CFI check: @def_cfa_offset F@, a single
    -- @restore %r31@, offset rules for @%r31@\/@LR@ inside the frame, the
    -- @%r30@ value expression @CFA+16@, then only @nop@ padding.
    checkCfi12 :: String -> Int -> [Word8] -> Either String ()
    checkCfi12 name f bytes = case bytes of
      (0x0E : rest) -> do
        (v, after) <- getULEB rest
        if v /= fromIntegral f
          then Left ("ppc64-eh: CFA offset does not match frame: " ++ name)
          else Right ()
        afterRestore after False
      _ -> Left ("ppc64-eh: CFI must open with def_cfa_offset: " ++ name)
      where
        afterRestore :: [Word8] -> Bool -> Either String ()
        afterRestore (0xDF : rest) False = offsets rest [] False
        afterRestore _ _ =
          Left ("ppc64-eh: CFI must restore r31: " ++ name)
        offsets :: [Word8] -> [Int] -> Bool -> Either String ()
        offsets [] _ _ = Right ()
        offsets (0x00 : rest) seen valSeen = offsets rest seen valSeen
        offsets (op : rest) seen valSeen
          | op >= 0x80 && op <= 0xBF = do
              (u, after) <- getULEB rest
              let reg = fromIntegral (op - 0x80) :: Int
              if reg /= 31
                then Left ("ppc64-eh: unexpected CFI register: " ++ name)
                else Right ()
              if u == 0 || toInteger u * 8 > toInteger f
                then Left ("ppc64-eh: CFI offset outside frame: " ++ name)
                else Right ()
              if reg `elem` seen
                then Left ("ppc64-eh: duplicate CFI register: " ++ name)
                else Right ()
              offsets after (reg : seen) valSeen
        offsets (0x05 : rest) seen valSeen = do
          (regW, afterReg) <- getULEB rest
          (u, after) <- getULEB afterReg
          let reg = fromIntegral regW :: Int
          if reg /= 65
            then Left ("ppc64-eh: unexpected CFI register: " ++ name)
            else Right ()
          if u == 0 || toInteger u * 8 > toInteger f
            then Left ("ppc64-eh: CFI offset outside frame: " ++ name)
            else Right ()
          if reg `elem` seen
            then Left ("ppc64-eh: duplicate CFI register: " ++ name)
            else Right ()
          offsets after (reg : seen) valSeen
        offsets (0x16 : rest) seen False = do
          (regW, afterReg) <- getULEB rest
          (lenW, afterLen) <- getULEB afterReg
          let reg = fromIntegral regW :: Int
          if reg /= 30
            then Left ("ppc64-eh: unexpected CFI register: " ++ name)
            else Right ()
          if lenW /= 2
            then Left ("ppc64-eh: bad val_expression length: " ++ name)
            else Right ()
          case afterLen of
            (0x23 : 0x10 : after) -> offsets after seen True
            _ -> Left ("ppc64-eh: bad val_expression body: " ++ name)
        offsets _ _ _ = Left ("ppc64-eh: unsupported CFI opcode: " ++ name)

-- | One @Elf64_Sym@ with an explicit @st_other@ byte (all little-endian).
symentOther :: Word32 -> Word8 -> Word8 -> Word8 -> Word16 -> Word64 -> Word64
  -> BB.Builder
symentOther name bind typ other shndx value size = mconcat
  [ w32 name, w8 (bind `shiftL` 4 .|. typ), w8 other, w16 shndx
  , w64 value, w64 size
  ]
  where
    w8 :: Word8 -> BB.Builder
    w8 = BB.word8

-- | Full5 symbol table bytes: null, @.text@\/@.eh_frame@ section symbols,
-- @GLOBAL FUNC@ entries with local-entry @st_other@, @GLOBAL NOTYPE ABS@
-- entries, then @GLOBAL FUNC UNDEF@ externals
-- (See Note [PowerPC64 Full5 objects carry localentry and CFI]).
buildFullSymtab5
  :: [(String, Word64, Word64)] -> [(String, Word64)] -> [String]
  -> [(String, Int)] -> B.ByteString -> Either String B.ByteString
buildFullSymtab5 funcSyms absSyms extSyms localEntries _strtab = do
  funcEnts <- mapM funcEnt funcSyms
  absEnts <- mapM absEnt absSyms
  extEnts <- mapM extEnt extSyms
  Right (BL.toStrict (BB.toLazyByteString (mconcat
    ([ symentOther 0 0 0 0 0 0 0
     , symentOther 0 0 3 0 1 0 0
     , symentOther 0 0 3 0 3 0 0
     ] ++ funcEnts ++ absEnts ++ extEnts))))
  where
    -- One @.strtab@ index per emission (See Note [B3 Arch Elf Perf]).
    strIdx = strTabIndexB3
      (map (\(n, _, _) -> n) funcSyms ++ map fst absSyms ++ extSyms)
    strLookup name = case Map.lookup name strIdx of
      Just off -> Right off
      Nothing -> Left ("emitPpc64Obj: name missing " ++ name)
    funcEnt (name, value, size) = do
      off <- strLookup name
      entry <- maybe (Left ("ppc64-elf: localentry missing for " ++ name))
        Right (lookup name localEntries)
      other <- maybe (Left ("ppc64-elf: bad localentry for " ++ name))
        Right (localEntryStOther entry)
      Right (symentOther off 1 2 other 1 value size)
    absEnt (name, value) = do
      off <- strLookup name
      Right (symentOther off 1 0 0 0xFFF1 value 0)
    extEnt name = do
      off <- strLookup name
      Right (symentOther off 1 2 0 0 0 0)

-- | Emit a Full5 relocatable object with local entries
-- (See Note [PowerPC64 Full5 objects carry localentry and CFI]).
-- @localEntries@ maps every defined function to @0@ or @8@. @TOC16@
-- relocations must reference @absSyms@ slot addresses, @TPREL16@ and
-- @GOT_TPREL16@ relocations must reference absolute TLS symbols, and
-- intra-function branches resolve statically. No timestamps: output is
-- a pure function of the inputs.
emitPpc64ObjFull5
  :: [(String, [PpcInstr])]
  -> [(String, Word64)]
  -> [String]
  -> [(String, Int)]
  -> Either String B.ByteString
emitPpc64ObjFull5 funcs absSyms extSyms localEntries =
  emitPpc64ObjFullWith False funcs absSyms extSyms localEntries

-- | Emit a Full12 relocatable object with local entries and a split-CIE
-- @.eh_frame@ (See Note [PowerPC64 Slice 12 split-CIE unwinding]):
-- identical to 'emitPpc64ObjFull5' except the unwind section carries
-- two CIE personalities with restore\/value-expression FDE programs.
emitPpc64ObjFull12
  :: [(String, [PpcInstr])]
  -> [(String, Word64)]
  -> [String]
  -> [(String, Int)]
  -> Either String B.ByteString
emitPpc64ObjFull12 funcs absSyms extSyms localEntries =
  emitPpc64ObjFullWith True funcs absSyms extSyms localEntries

-- | Shared Full5\/Full12 emitter: @split12@ selects the split-CIE
-- @.eh_frame@ (See Note [PowerPC64 Slice 12 split-CIE unwinding])
-- over the Slice 5 single-CIE layout.
emitPpc64ObjFullWith
  :: Bool
  -> [(String, [PpcInstr])]
  -> [(String, Word64)]
  -> [String]
  -> [(String, Int)]
  -> Either String B.ByteString
emitPpc64ObjFullWith split12 funcs absSyms extSyms localEntries = do
  (text, funcExts, branchRelas) <- assembleText funcs
  let textLen = length text
  checkLocalEntries funcExts localEntries
  (textBytes, keptRelas) <- linkLocalFull5 funcExts text branchRelas
  mapM_ checkFullSym [s | (_, _, s) <- keptRelas]
  mapM_ checkTlsAbs keptRelas
  mapM_ checkExt extSyms
  let allRelas = [(off, kind, sym, 0) | (off, kind, sym) <- keptRelas]
      funcSyms = [(n, fromIntegral off :: Word64, fromIntegral size :: Word64)
                 | (n, off, size) <- funcExts]
      strtab = buildStrtab
        (map (\(n, _, _) -> n) funcSyms ++ map fst absSyms ++ extSyms)
      shstrtab = buildFullShstrtab
  ehBytes <- either Left (Right . B.pack)
    ((if split12 then ehFrameFor12 else ehFrameFor5)
      funcExts (frameTable localEntries))
  let nSyms = 3 + length funcSyms + length absSyms + length extSyms
      symSize = nSyms * 24
      relaSize = length allRelas * 24
      offText = 64
      offRela = alignUp (offText + textLen) 8
      offEh = alignUp (offRela + relaSize) 8
      offSym = alignUp (offEh + B.length ehBytes) 8
      offStr = offSym + symSize
      offShstr = offStr + B.length strtab
      offShdr = alignUp (offShstr + B.length shstrtab) 8
      -- Symbol indexes built once per emission (first occurrence
      -- winning, exactly like the old position scans; See Note
      -- [B3 Arch Elf Perf]).
      funcIdx5 = Map.fromListWith (\_ old -> old)
        (zipWith (\(n, _, _) i -> (n, i)) funcExts [0 :: Int ..])
      absIdx5 = Map.fromListWith (\_ old -> old)
        (zip (map fst absSyms) [0 :: Int ..])
      extIdx5 = Map.fromListWith (\_ old -> old)
        (zip extSyms [0 :: Int ..])
      symIdx name =
        case (Map.lookup name funcIdx5, Map.lookup name absIdx5) of
          (Just i, _) -> Just (3 + i)
          (Nothing, Just i) ->
            Just (3 + length funcSyms + i)
          (Nothing, Nothing) ->
            case Map.lookup name extIdx5 of
              Just k -> Just (3 + length funcSyms + length absSyms + k)
              Nothing -> Nothing
  symTab <- buildFullSymtab5 funcSyms absSyms extSyms localEntries strtab
  relaBytes <- buildRela allRelas symIdx
  let hdr = mconcat
        [ BB.byteString (B.pack
            [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0])
        , BB.byteString (B.replicate 8 0)
        , w16 1 -- e_type ET_REL
        , w16 21 -- e_machine EM_PPC64
        , w32 1 -- e_version
        , w64 0 -- e_entry (relocatable)
        , w64 0 -- e_phoff (none)
        , w64 (fromIntegral offShdr) -- e_shoff
        , w32 2 -- e_flags EF_PPC64_ABI
        , w16 64 -- e_ehsize
        , w16 0 -- e_phentsize
        , w16 0 -- e_phnum
        , w16 64 -- e_shentsize
        , w16 7 -- e_shnum
        , w16 6 -- e_shstrndx
        ]
      padTo n bs = bs `B.append` B.replicate (n - B.length bs) 0
      body0 = BL.toStrict (BB.toLazyByteString hdr)
      body1 = padTo offText body0 `B.append` B.pack textBytes
      body2 = padTo offRela body1 `B.append` relaBytes
      body3 = padTo offEh body2 `B.append` ehBytes
      body4 = padTo offSym body3 `B.append` symTab
      body5 = padTo offStr body4 `B.append` strtab
      body6 = padTo offShstr body5 `B.append` shstrtab
      body7 = padTo offShdr body6
      shdr = mconcat
        [ shent 0 0 0 0 0 0 0 0 0 0
        , shent (shNameText shstrtab) 1 6 0 (fromIntegral offText)
            (fromIntegral textLen) 0 0 4 0
        , shent (shNameRela shstrtab) 4 0x40 0 (fromIntegral offRela)
            (fromIntegral relaSize) 4 1 8 24
        , shent (shNameEh shstrtab) 1 0 0 (fromIntegral offEh)
            (fromIntegral (B.length ehBytes)) 0 0 8 0
        , shent (shNameSym shstrtab) 2 0 0 (fromIntegral offSym)
            (fromIntegral symSize) 5 3 8 24
        , shent (shNameStr shstrtab) 3 0 0 (fromIntegral offStr)
            (fromIntegral (B.length strtab)) 0 0 1 0
        , shent (shNameShstr shstrtab) 3 0 0 (fromIntegral offShstr)
            (fromIntegral (B.length shstrtab)) 0 0 1 0
        ]
  if B.length body7 /= offShdr
    then Left "emitPpc64Obj: layout size mismatch"
    else Right ()
  Right (body7 `B.append` BL.toStrict (BB.toLazyByteString shdr))
  where
    -- | Every defined function maps to frame 32 (the Slice 5 kernel
    -- frame); the local-entry table drives coverage.
    frameTable :: [(String, Int)] -> [(String, Int)]
    frameTable les = [(n, 32) | (n, _) <- les]
    -- | Exact-coverage local-entry table: every defined function exactly
    -- once, each entry @0@ or @8@
    -- (See Note [PowerPC64 ELFv2 local entry points]).
    checkLocalEntries :: [(String, Int, Int)] -> [(String, Int)]
      -> Either String ()
    checkLocalEntries funcExts les = do
      let names = [n | (n, _, _) <- funcExts]
          -- Single counting pass plus one membership 'Set' replace the
          -- per-function @length . filter@ and @any@ scans
          -- (See Note [B3 Arch Elf Perf]).
          givenCounts = Map.fromListWith (+)
            [(n, 1 :: Int) | (n, _) <- les]
          funcSet = Set.fromList names
      if any (\n -> Map.findWithDefault 0 n givenCounts /= 1) names
        then Left "emitPpc64Obj: localentry entries must cover every function exactly once"
        else Right ()
      mapM_ (checkEntry funcSet) les
      where
        checkEntry known (n, v) = do
          if Set.member n known
            then Right ()
            else Left ("emitPpc64Obj: localentry for unknown function " ++ n)
          if v == 0 || v == 8
            then Right ()
            else Left ("emitPpc64Obj: bad localentry value for " ++ n)
    -- | Patch intra-function @REL24@ branches; keep cross-function
    -- branches and every @TOC16@\/@TPREL16@\/@GOT_TPREL16@ relocation
    -- (slot addresses live in @absSyms@, never in labels).
    linkLocalFull5 :: [(String, Int, Int)] -> [Word8]
      -> [(String, Int, PRelocKind, String)]
      -> Either String ([Word8], [(Int, PRelocKind, String)])
    linkLocalFull5 exts textBytes relas = goSteps (Right (textBytes, [])) relas
      where
        -- Labels indexed once per link (See Note [B3 Arch Elf Perf]).
        labels = labelIndexB3 funcs [(n, off) | (n, off, _) <- exts]
        -- | Total strict link walk replacing the former
        -- 'Data.List.foldl'' site; identical bytes on every input.
        goSteps :: Either String ([Word8], [(Int, PRelocKind, String)])
                -> [(String, Int, PRelocKind, String)]
                -> Either String ([Word8], [(Int, PRelocKind, String)])
        goSteps acc [] = acc
        goSteps acc (r : rest) =
          let acc' = step acc r in acc' `seq` goSteps acc' rest
        targetOf fname sym =
          Map.lookup fname labels >>= Map.lookup sym
        step acc (fname, off, kind, sym) = do
          (bytes, kept) <- acc
          case (kind, targetOf fname sym) of
            (RK_REL24, Just target) -> do
              let tmpl = wordAt bytes off
              patch <- resolveReloc kind tmpl
                (fromIntegral off) (fromIntegral target)
              Right (patchAt bytes off patch, kept)
            (RK_REL24, Nothing) -> Right (bytes, kept ++ [(off, kind, sym)])
            (RK_PCREL34, Just target) -> do
              let (pref, suff) = wordsAt8 bytes off
              patch <- resolvePrefReloc pref suff
                (fromIntegral off) (fromIntegral target)
              Right (patchAt8 bytes off patch, kept)
            (RK_PCREL34, Nothing) ->
              Right (bytes, kept ++ [(off, kind, sym)])
            (RK_GOT_PCREL34, Just target) -> do
              let (pref, suff) = wordsAt8 bytes off
              patch <- resolveGotPrefReloc pref suff
                (fromIntegral off) (fromIntegral target)
              Right (patchAt8 bytes off patch, kept)
            (RK_GOT_PCREL34, Nothing) ->
              Right (bytes, kept ++ [(off, kind, sym)])
            (RK_TOC16_HA, Nothing) -> Right (bytes, kept ++ [(off, kind, sym)])
            (RK_TOC16_LO_DS, Nothing) -> Right (bytes, kept ++ [(off, kind, sym)])
            (RK_TPREL16_HA, Nothing) -> Right (bytes, kept ++ [(off, kind, sym)])
            (RK_TPREL16_LO, Nothing) -> Right (bytes, kept ++ [(off, kind, sym)])
            (RK_GOT_TPREL16_DS, Nothing) ->
              Right (bytes, kept ++ [(off, kind, sym)])
            (RK_GOT_TLSGD_HA, Nothing) ->
              Right (bytes, kept ++ [(off, kind, sym)])
            (RK_GOT_TLSGD_LO, Nothing) ->
              Right (bytes, kept ++ [(off, kind, sym)])
            (RK_GOT_TPREL_HA, Nothing) ->
              Right (bytes, kept ++ [(off, kind, sym)])
            (RK_GOT_TPREL_LO_DS, Nothing) ->
              Right (bytes, kept ++ [(off, kind, sym)])
            (RK_TPREL16_HA, Just _) ->
              Left "emitPpc64Obj: TLS symbol must be absolute"
            (RK_TPREL16_LO, Just _) ->
              Left "emitPpc64Obj: TLS symbol must be absolute"
            (RK_GOT_TPREL16_DS, Just _) ->
              Left "emitPpc64Obj: TLS symbol must be absolute"
            (RK_REL24_NOTOC, Just target) -> do
              let tmpl = wordAt bytes off
              patch <- resolveReloc kind tmpl
                (fromIntegral off) (fromIntegral target)
              Right (patchAt bytes off patch, kept)
            (RK_REL24_NOTOC, Nothing) ->
              Right (bytes, kept ++ [(off, kind, sym)])
            (RK_TLSGD, Just target) -> do
              let tmpl = wordAt bytes off
              patch <- resolveReloc kind tmpl
                (fromIntegral off) (fromIntegral target)
              Right (patchAt bytes off patch, kept)
            (RK_TLSGD, Nothing) -> Right (bytes, kept ++ [(off, kind, sym)])
            (RK_JMP_SLOT, Nothing) ->
              Left "emitPpc64Obj: dynamic relocation in static object"
            (RK_RELATIVE, Nothing) ->
              Left "emitPpc64Obj: dynamic relocation in static object"
            (RK_IRELATIVE, Nothing) ->
              Left "emitPpc64Obj: dynamic relocation in static object"
            (_, Just _) -> Left "emitPpc64Obj: TOC symbol must be absolute"
        wordAt :: [Word8] -> Int -> Word32
        wordAt bs off =
          fromIntegral (bytesAt bs off 0)
            .|. (fromIntegral (bytesAt bs off 1) `shiftL` 8)
            .|. (fromIntegral (bytesAt bs off 2) `shiftL` 16)
            .|. (fromIntegral (bytesAt bs off 3) `shiftL` 24)
        -- | Prefix\/suffix template pair of an 8-byte PC-relative entry.
        wordsAt8 :: [Word8] -> Int -> (Word32, Word32)
        wordsAt8 bs off = (wordAt bs off, wordAt bs (off + 4))
        bytesAt :: [Word8] -> Int -> Int -> Word8
        bytesAt bs off k = case drop (off + k) bs of
          (b : _) -> b
          [] -> 0
        patchAt :: [Word8] -> Int -> [Word8] -> [Word8]
        patchAt bs off patch =
          take off bs ++ patch ++ drop (off + 4) bs
        -- | Patch an 8-byte PC-relative entry in place.
        patchAt8 :: [Word8] -> Int -> [Word8] -> [Word8]
        patchAt8 bs off patch =
          take off bs ++ patch ++ drop (off + 8) bs
    -- Symbol membership comes from the scope 'Set's built once per
    -- emission (See Note [B3 Arch Elf Perf]).
    checkFullSym sym =
      if Set.member sym funcSetE
          || Set.member sym absSetE
          || Map.member sym extCountsE
        then Right ()
        else Left ("emitPpc64Obj: undefined symbol " ++ sym)
    checkTlsAbs (_, kind, sym) = case kind of
      RK_REL24 -> Right ()
      RK_REL24_NOTOC -> Right ()
      RK_TLSGD -> Right ()
      RK_PCREL34 -> Right ()
      RK_GOT_PCREL34 -> Right ()
      RK_TOC16_HA -> requireAbs sym
      RK_TOC16_LO_DS -> requireAbs sym
      RK_TPREL16_HA -> requireTlsAbs sym
      RK_TPREL16_LO -> requireTlsAbs sym
      RK_GOT_TPREL16_DS -> requireTlsAbs sym
      RK_GOT_TLSGD_HA -> requireTlsAbs sym
      RK_GOT_TLSGD_LO -> requireTlsAbs sym
      RK_GOT_TPREL_HA -> requireTlsAbs sym
      RK_GOT_TPREL_LO_DS -> requireTlsAbs sym
      RK_JMP_SLOT ->
        Left "emitPpc64Obj: dynamic relocation in static object"
      RK_RELATIVE ->
        Left "emitPpc64Obj: dynamic relocation in static object"
      RK_IRELATIVE ->
        Left "emitPpc64Obj: dynamic relocation in static object"
      where
        -- Scope 'Set's built once per emission
        -- (See Note [B3 Arch Elf Perf]).
        requireAbs s
          | Set.member s funcSetE =
            Left ("emitPpc64Obj: TOC symbol must be absolute: " ++ s)
          | Set.member s absSetE = Right ()
          | otherwise =
            Left ("emitPpc64Obj: undefined symbol " ++ s)
        requireTlsAbs s
          | Set.member s funcSetE =
            Left ("emitPpc64Obj: TLS symbol must be absolute: " ++ s)
          | Set.member s absSetE = Right ()
          | otherwise =
            Left ("emitPpc64Obj: undefined symbol " ++ s)
    -- Single membership 'Set's plus one counting pass replace the
    -- per-external @any@/@length . filter@ scans
    -- (See Note [B3 Arch Elf Perf]).
    funcSetE = Set.fromList [n | (n, _) <- funcs]
    absSetE = Set.fromList [n | (n, _) <- absSyms]
    extCountsE = Map.fromListWith (+) [(e, 1 :: Int) | e <- extSyms]
    checkExt e = do
      if Set.member e funcSetE
        then Left ("emitPpc64Obj: external collides with function " ++ e)
        else Right ()
      if Set.member e absSetE
        then Left ("emitPpc64Obj: external collides with absolute " ++ e)
        else Right ()
      if Map.findWithDefault 0 e extCountsE /= 1
        then Left ("emitPpc64Obj: duplicate external " ++ e)
        else Right ()

-- | Verify a Full5 relocatable object: the Full checks plus
-- per-function @st_other@ local entries and structural FDE CFI
-- programs (See Note [PowerPC64 Full5 objects carry localentry and
-- CFI]). Returns the verified object plus the @(name, st_other)@ pairs
-- for every non-section symbol. Fails closed on short files, bad
-- magic\/class\/data\/type\/machine\/flags, missing sections, bad
-- section linkage, dangling names, out-of-range relocations, unknown
-- relocation types, dangling symbols, out-of-bounds functions,
-- non-absolute TLS symbols, reserved local-entry values and malformed
-- @.eh_frame@ CFI programs.
verifyPpc64ObjFull5 :: B.ByteString -> [(String, Int)]
  -> Either String (PpcFullObject, [(String, Word8)])
verifyPpc64ObjFull5 bs frames = verifyPpc64ObjFullWith False bs frames

-- | Verify a Full12 relocatable object with a split-CIE @.eh_frame@
-- (See Note [PowerPC64 Slice 12 split-CIE unwinding]): identical to
-- 'verifyPpc64ObjFull5' except the unwind section carries two CIE
-- personalities with restore\/value-expression FDE programs.
verifyPpc64ObjFull12 :: B.ByteString -> [(String, Int)]
  -> Either String (PpcFullObject, [(String, Word8)])
verifyPpc64ObjFull12 bs frames = verifyPpc64ObjFullWith True bs frames

-- | Shared Full5\/Full12 verifier: @split12@ selects the split-CIE
-- @.eh_frame@ check (See Note [PowerPC64 Slice 12 split-CIE
-- unwinding]) over the Slice 5 single-CIE check.
verifyPpc64ObjFullWith :: Bool -> B.ByteString -> [(String, Int)]
  -> Either String (PpcFullObject, [(String, Word8)])
verifyPpc64ObjFullWith split12 bs frames = do
  if B.length bs < 64
    then Left "ppc64-elf: image too short"
    else Right ()
  if B.take 4 bs /= B.pack [0x7F, 0x45, 0x4C, 0x46]
    then Left "ppc64-elf: bad ELF magic"
    else Right ()
  if B.index bs 4 /= 2
    then Left "ppc64-elf: not ELFCLASS64"
    else Right ()
  if B.index bs 5 /= 1
    then Left "ppc64-elf: not little-endian (ELFDATA2LSB)"
    else Right ()
  if B.index bs 6 /= 1
    then Left "ppc64-elf: bad EI_VERSION"
    else Right ()
  eType <- getU16 bs 16
  if eType /= 1
    then Left "ppc64-elf: not ET_REL"
    else Right ()
  machine <- getU16 bs 18
  if machine /= 21
    then Left "ppc64-elf: not EM_PPC64"
    else Right ()
  eFlags <- getU32 bs 48
  if eFlags /= 2
    then Left "ppc64-elf: bad e_flags (want EF_PPC64_ABI)"
    else Right ()
  shoff64 <- getU64 bs 40
  shentsize <- getU16 bs 58
  shnum <- getU16 bs 60
  shstrndx <- getU16 bs 62
  if shentsize /= 64
    then Left "ppc64-elf: bad shentsize"
    else Right ()
  if shnum /= 7
    then Left "ppc64-elf: bad shnum (want 7)"
    else Right ()
  if shstrndx /= 6
    then Left "ppc64-elf: bad shstrndx (want 6)"
    else Right ()
  if toInteger shoff64 > toInteger (maxBound :: Int)
    then Left "ppc64-elf: shoff overflow"
    else Right ()
  let shoff = fromIntegral shoff64 :: Int
  if shoff < 0 || shoff + 7 * 64 > B.length bs
    then Left "ppc64-elf: section headers outside file"
    else Right ()
  shdrs <- mapM (getShdr bs shoff) [0 .. 6]
  let shAt i = case drop i shdrs of
        (h : _) -> h
        [] -> Shdr 0 0 0 0 0 0 0
      textSh = shAt 1
      relaSh = shAt 2
      ehSh = shAt 3
      symSh = shAt 4
      strSh = shAt 5
  if shType textSh /= 1 || shType relaSh /= 4 || shType ehSh /= 1
    || shType symSh /= 2 || shType strSh /= 3
    then Left "ppc64-elf: bad section types"
    else Right ()
  if shLink relaSh /= 4 || shInfo relaSh /= 1
    then Left "ppc64-elf: bad .rela.text linkage"
    else Right ()
  if shLink symSh /= 5 || shInfo symSh /= 3
    then Left "ppc64-elf: bad .symtab linkage"
    else Right ()
  textName <- getName bs (shOff (shAt 6)) (fromIntegral (shName textSh))
  relaName <- getName bs (shOff (shAt 6)) (fromIntegral (shName relaSh))
  ehName <- getName bs (shOff (shAt 6)) (fromIntegral (shName ehSh))
  symName <- getName bs (shOff (shAt 6)) (fromIntegral (shName symSh))
  strName <- getName bs (shOff (shAt 6)) (fromIntegral (shName strSh))
  if textName /= ".text" || relaName /= ".rela.text" || ehName /= ".eh_frame"
    || symName /= ".symtab" || strName /= ".strtab"
    then Left "ppc64-elf: bad section names"
    else Right ()
  if shSize textSh == 0 || shSize textSh `mod` 4 /= 0
    then Left "ppc64-elf: bad .text size"
    else Right ()
  textBytes <- sliceBs (shOff textSh) (shSize textSh)
  ehBytes <- sliceBs (shOff ehSh) (shSize ehSh)
  if shSize relaSh `mod` 24 /= 0
    then Left "ppc64-elf: bad .rela.text size"
    else Right ()
  if shSize symSh `mod` 24 /= 0 || shSize symSh < 72
    then Left "ppc64-elf: bad .symtab size"
    else Right ()
  syms <- parseSyms (shOff symSh) (shSize symSh) (shOff strSh) (shSize strSh)
  relas <- parseRelas (shOff relaSh) (shSize relaSh) syms (shSize textSh)
  let funcDefs = [(n, v, s, o) | (_, n, v, s, t, x, o) <- syms, t == 2, x == 1]
      absVals = [(n, v) | (_, n, v, _, t, x, _) <- syms, t == 0, x == 0xFFF1]
      extVals = [(n, v) | (_, n, v, _, t, x, _) <- syms, t == 2, x == 0]
  mapM_ (checkFuncBounds (shSize textSh)) funcDefs
  mapM_ checkLocalEntry funcDefs
  (if split12 then verifyEhFrame12 else verifyEhFrame5) ehBytes (shSize textSh)
    [(n, fromIntegral v, fromIntegral s) | (n, v, s, _) <- funcDefs] frames
  Right (PpcFullObject (B.unpack textBytes)
    ([(n, v) | (n, v, _, _) <- funcDefs] ++ absVals ++ extVals) relas
    (B.unpack ehBytes)
    , [(n, o) | (_, n, _, _, _, _, o) <- syms])
  where
    sliceBs off size = do
      if off < 0 || size < 0 || off + size > B.length bs
        then Left "ppc64-elf: section outside file"
        else Right (B.take size (B.drop off bs))
    -- | Parsed symbol: @(index, name, value, size, type, section, other)@.
    parseSyms symOff symSize strTabOff strTabSize = go 0 Set.empty []
      where
        nSyms = symSize `div` 24
        go i seenNames acc
          | i >= nSyms = Right (reverse acc)
          | otherwise = do
              let base = symOff + i * 24
              nameOff <- getU32 bs base
              info <- byteAt (base + 4)
              other <- byteAt (base + 5)
              shndx <- getU16 bs (base + 6)
              value <- getU64 bs (base + 8)
              size <- getU64 bs (base + 16)
              name <- if i == 0
                then Right ""
                else getName bs strTabOff (fromIntegral nameOff)
              let bind = info `shiftR` 4
                  typ = info .&. 0xF
              if i == 0
                then go (i + 1) seenNames acc
                else if i == 1
                  then do
                    if bind /= 0 || typ /= 3 || shndx /= 1
                      then Left "ppc64-elf: bad section symbol"
                      else Right ()
                    go (i + 1) seenNames acc
                  else if i == 2
                    then do
                      if bind /= 0 || typ /= 3 || shndx /= 3
                        then Left "ppc64-elf: bad section symbol"
                        else Right ()
                      go (i + 1) seenNames acc
                    else do
                      if toInteger nameOff >= toInteger strTabSize
                        then Left "ppc64-elf: symbol name outside strtab"
                        else Right ()
                      if bind /= 1
                        then Left "ppc64-elf: symbol not GLOBAL"
                        else Right ()
                      if typ /= 2 && typ /= 0
                        then Left "ppc64-elf: bad symbol type"
                        else Right ()
                      if typ == 2 && shndx /= 1 && shndx /= 0
                        then Left "ppc64-elf: FUNC symbol outside .text"
                        else Right ()
                      if typ == 0 && shndx /= 0xFFF1
                        then Left "ppc64-elf: NOTYPE symbol not ABS"
                        else Right ()
                      if typ == 2 && shndx == 0 && (value /= 0 || size /= 0)
                        then Left "ppc64-elf: UNDEF symbol must be empty"
                        else Right ()
                      if typ == 2 && shndx == 0 && other /= 0
                        then Left "ppc64-elf: UNDEF symbol with local entry"
                        else Right ()
                      if typ == 0 && other /= 0
                        then Left "ppc64-elf: ABS symbol with local entry"
                        else Right ()
                      if Set.member name seenNames
                        then Left "ppc64-elf: duplicate symbol"
                        else Right ()
                      go (i + 1) (Set.insert name seenNames)
                        ((i, name, value, size, typ, shndx, other) : acc)
        byteAt p
          | p < 0 || p >= B.length bs = Left "ppc64-elf: out of bounds (u8)"
          | otherwise = Right (B.index bs p)
    parseRelas relaOff relaSize syms textSize = go 0 []
      where
        nRelas = relaSize `div` 24
        symNames = [(j, n) | (j, n, _, _, _, _, _) <- syms]
        -- Index built once per parse (See Note [B3 Arch Elf Perf]).
        symMapRela = Map.fromList symNames
        go i acc
          | i >= nRelas = Right (reverse acc)
          | otherwise = do
              let base = relaOff + i * 24
              off64 <- getU64 bs base
              info <- getU64 bs (base + 8)
              addend <- getU64 bs (base + 16)
              let symIdx = fromIntegral (info `shiftR` 32) :: Int
                  typ = fromIntegral (info .&. 0xFFFFFFFF) :: Word32
              if toInteger off64 > toInteger (maxBound :: Int)
                then Left "ppc64-elf: rela offset overflow"
                else Right ()
              let off = fromIntegral off64 :: Int
              if off < 0 || off + 4 > textSize || off `mod` 4 /= 0
                then Left "ppc64-elf: rela offset out of .text"
                else Right ()
              kind <- classifyRela typ
              name <- case Map.lookup symIdx symMapRela of
                Just n -> Right n
                Nothing -> Left "ppc64-elf: rela symbol out of range"
              go (i + 1) (PpcRela off kind name addend : acc)
    checkFuncBounds textSize (name, value, size, _) =
      if toInteger value + toInteger size > toInteger textSize
        then Left ("ppc64-elf: symbol outside .text: " ++ name)
        else Right ()
    -- | Defined functions must carry a decodable (non-reserved)
    -- local-entry @st_other@
    -- (See Note [PowerPC64 ELFv2 local entry points]).
    checkLocalEntry (name, _, _, other) =
      case stOtherLocalEntry other of
        Just _ -> Right ()
        Nothing -> Left ("ppc64-elf: reserved local-entry value: " ++ name)

-- ---------------------------------------------------------------------------
-- Slice 6: relocation-section validation for the multi-object link step.
-- ---------------------------------------------------------------------------

-- | Validate a relocation list against a @.text@ image length, as the
-- multi-object link step does before resolving entries: every offset
-- must be 4-aligned and its patched width (4 bytes, or 8 for a
-- @RK_PCREL34@ prefixed pair) must lie inside @.text@; every symbol must
-- be non-empty. Dynamic relocations (@RK_JMP_SLOT@, @RK_RELATIVE@) never
-- belong to a static section and fail closed here. Corrupt relocation
-- sections fail closed here instead of silently linking
-- (See Note [PowerPC64 TOC-to-PCREL relaxation]).
verifyPpc64Relas :: Int -> [(Int, PRelocKind, String, Word64)]
  -> Either String ()
verifyPpc64Relas textLen relas = mapM_ check relas
  where
    check :: (Int, PRelocKind, String, Word64) -> Either String ()
    check (off, kind, sym, _) = do
      if null sym
        then Left "ppc64-elf: rela with empty symbol"
        else Right ()
      if off `mod` 4 /= 0
        then Left "ppc64-elf: rela offset misaligned"
        else Right ()
      let width = case kind of
            RK_REL24 -> Just 4
            RK_REL24_NOTOC -> Just 4
            RK_TLSGD -> Just 4
            RK_GOT_TLSGD_HA -> Just 4
            RK_GOT_TLSGD_LO -> Just 4
            RK_GOT_TPREL_HA -> Just 4
            RK_GOT_TPREL_LO_DS -> Just 4
            RK_TOC16_HA -> Just 4
            RK_TOC16_LO_DS -> Just 4
            RK_PCREL34 -> Just 8
            RK_GOT_PCREL34 -> Just 8
            RK_TPREL16_HA -> Just 4
            RK_TPREL16_LO -> Just 4
            RK_GOT_TPREL16_DS -> Just 4
            RK_IRELATIVE -> Nothing
            RK_JMP_SLOT -> Nothing
            RK_RELATIVE -> Nothing
      case width of
        Nothing ->
          Left "ppc64-elf: dynamic relocation in static section"
        Just w ->
          if off < 0 || off + w > textLen
            then Left "ppc64-elf: rela offset out of .text"
            else Right ()

-- ---------------------------------------------------------------------------
-- Slice 7: ELF64 ET_DYN shared objects with .got/.plt/.rela.dyn.
-- ---------------------------------------------------------------------------

-- | A @.got@ slot specification: the slot name, its byte offset within
-- @.got@, and its dynamic class. @GotRelative@ slots hold a link-base-0
-- @.text@ offset (rebased by the loader through @R_PPC64_RELATIVE@);
-- @GotJump@ slots name the dynamic symbol bound at load through
-- @R_PPC64_JMP_SLOT@ (a defined export or an import); @GotIFunc@
-- slots name the resolver function whose link-base-0 address the loader
-- writes through @R_PPC64_IRELATIVE@
-- (See Note [PowerPC64 dynamic shared objects] in Ppc64BinaryEncode;
-- See Note [PowerPC64 ELFv2 GNU IFUNC resolvers] in Ppc64BinaryEncode).
data GotKind
  = GotRelative !Int
  | GotJump !String
  | GotIFunc !String
  deriving (Eq, Show)

-- | A verified shared object: raw @.text@, defined functions
-- @(name, offset, size)@, the link-base-0 @.got@\/@.plt@ addresses with
-- their bytes, the dynamic relocations, the defined symbol values and
-- the imports
-- (See Note [PowerPC64 dynamic shared objects]).
data PpcDynObject = PpcDynObject
  { pdoText :: ![Word8]
  , pdoFuncs :: ![(String, Int, Int)]
  , pdoGotLink :: !Int
  , pdoGot :: ![Word8]
  , pdoPltLink :: !Int
  , pdoPlt :: ![Word8]
  , pdoRelas :: ![DynRela]
  , pdoSyms :: ![(String, Word64)]
  , pdoImports :: ![String]
  } deriving (Eq, Show)

-- | @.dynstr@\/@.shstrtab@ name tables for shared objects.
buildDynShstrtab :: B.ByteString
buildDynShstrtab = B.pack (0 : concatMap sectionName
  [".text", ".got", ".plt", ".rela.dyn", ".dynsym", ".dynstr", ".shstrtab"])
  where
    sectionName s = map (fromIntegral . fromEnum) s ++ [0]

-- | @.dynsym@ bytes: the null symbol, one @GLOBAL FUNC@ entry per
-- defined symbol (with the ELFv2 local-entry @st_other@), then one
-- @UNDEF FUNC@ entry per import.
buildDynSymtab
  :: [(String, Word64, Word64, Word8)] -> [String] -> B.ByteString
  -> Either String B.ByteString
buildDynSymtab defSyms impSyms _strtab = do
  defEnts <- mapM defEnt defSyms
  impEnts <- mapM impEnt impSyms
  Right (BL.toStrict (BB.toLazyByteString (mconcat
    ([ symentOther 0 0 0 0 0 0 0 ] ++ defEnts ++ impEnts))))
  where
    -- One @.dynstr@ index per emission (See Note [B3 Arch Elf Perf]).
    strIdx = strTabIndexB3
      (map (\(n, _, _, _) -> n) defSyms ++ impSyms)
    strLookup name = case Map.lookup name strIdx of
      Just off -> Right off
      Nothing -> Left ("emitPpc64Obj: name missing " ++ name)
    defEnt (name, value, size, other) = do
      off <- strLookup name
      Right (symentOther off 1 2 other 1 value size)
    impEnt name = do
      off <- strLookup name
      Right (symentOther off 1 2 0 0 0 0)

-- | Emit a shared (@ET_DYN@) object
-- (See Note [PowerPC64 dynamic shared objects]). @gotSpecs@ maps slot
-- names to byte offsets and dynamic classes (offsets must be 8-aligned
-- and disjoint); @pltSyms@ names the @GotJump@ slots receiving a 16-byte
-- @.plt@ stub, in stub order; @exports@ maps every defined function to
-- its local-entry value (@0@ or @8@) exactly once; @imports@ are @UNDEF@
-- externals, disjoint from the defined functions. Intra-object branches
-- resolve statically, calls to imports bind to their @.plt@ stubs, and
-- @PPLD_PC@ references must name @.got@ slots. No timestamps: output is
-- a pure function of the inputs.
emitPpc64DynObj
  :: [(String, [PpcInstr])]
  -> [(String, Int, GotKind)]
  -> [String]
  -> [(String, Int)]
  -> [String]
  -> Either String B.ByteString
emitPpc64DynObj funcs gotSpecs pltSyms exports imports = do
  (text, funcExts, branchRelas) <- assembleText funcs
  let textLen = length text
      funcOffs = [(n, off) | (n, off, _) <- funcExts]
  defSyms <- checkDynExports funcExts exports
  checkDynImports funcOffs imports
  checkGotSpecs funcOffs exports imports gotSpecs
  let pltSlotMap = Map.fromList [(n, k) | (n, _, k) <- gotSpecs]
  mapM_ (checkPltSlot pltSlotMap) pltSyms
  if null gotSpecs
    then Left "emitPpc64Obj: shared object needs a .got slot"
    else Right ()
  if length pltSyms /= length (nubPlt pltSyms)
    then Left "emitPpc64Obj: duplicate .plt stub"
    else Right ()
  if null pltSyms
    then Left "emitPpc64Obj: shared object needs a .plt stub"
    else Right ()
  let gotLink = alignUp textLen 8
      -- Total strict fold replacing the former partial 'maximum'
      -- site; identical bytes on every input.
      gotSize = gotMaxEndB3 gotSpecs
      pltLink = alignUp (gotLink + gotSize) 8
      pltAddrs = [(s, pltLink + i * 16) | (s, i) <- zip pltSyms [0 :: Int ..]]
      gotOffs = [(n, off) | (n, off, _) <- gotSpecs]
  textBytes <- linkLocalDyn funcOffs gotOffs gotLink pltAddrs text branchRelas
  let gotMapStub = Map.fromList gotOffs
      pltMapStub = Map.fromList pltAddrs
  stubBytes <- mapM (stubFor gotMapStub gotLink pltMapStub) pltSyms
  let gotBytes = buildGot gotSize gotSpecs
      pltBytes = concat stubBytes
      pltSize = length pltBytes
      dynRelas = [(gotLink + off, kind, sym, addend)
                 | (_, off, gk) <- gotSpecs
                 , Just (kind, sym, addend) <- [dynRelaOf gk]]
      strtab = buildStrtab
        ([n | (n, _, _, _) <- defSyms] ++ imports)
      shstrtab = buildDynShstrtab
      nSyms = 1 + length defSyms + length imports
      symSize = nSyms * 24
      relaSize = length dynRelas * 24
      offText = 64
      offGot = alignUp (offText + textLen) 8
      offPlt = alignUp (offGot + gotSize) 8
      offRela = alignUp (offPlt + pltSize) 8
      offSym = alignUp (offRela + relaSize) 8
      offStr = offSym + symSize
      offShstr = offStr + B.length strtab
      offShdr = alignUp (offShstr + B.length shstrtab) 8
      -- Defined\/import indexes built once (first occurrence winning,
      -- exactly like the old position scans; See Note [B3 Arch Elf Perf]).
      defIdxD = Map.fromListWith (\_ old -> old)
        (zipWith (\(n, _, _, _) i -> (n, i)) defSyms [0 :: Int ..])
      impIdxD = Map.fromListWith (\_ old -> old)
        (zip imports [0 :: Int ..])
      symIdx name
        | null name = Just 0
        | otherwise = case (Map.lookup name defIdxD, Map.lookup name impIdxD) of
            (Just i, _) -> Just (1 + i)
            (Nothing, Just j) -> Just (1 + length defSyms + j)
            (Nothing, Nothing) -> Nothing
  symTab <- buildDynSymtab
    [(n, v, s, o) | (n, v, s, o) <- defSyms] imports strtab
  relaBytes <- buildRela dynRelas symIdx
  let hdr = mconcat
        [ BB.byteString (B.pack
            [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0])
        , BB.byteString (B.replicate 8 0)
        , w16 3 -- e_type ET_DYN
        , w16 21 -- e_machine EM_PPC64
        , w32 1 -- e_version
        , w64 0 -- e_entry (loader resolves symbols)
        , w64 0 -- e_phoff (none)
        , w64 (fromIntegral offShdr) -- e_shoff
        , w32 2 -- e_flags EF_PPC64_ABI
        , w16 64 -- e_ehsize
        , w16 0 -- e_phentsize
        , w16 0 -- e_phnum
        , w16 64 -- e_shentsize
        , w16 8 -- e_shnum
        , w16 7 -- e_shstrndx
        ]
      padTo n bs = bs `B.append` B.replicate (n - B.length bs) 0
      body0 = BL.toStrict (BB.toLazyByteString hdr)
      body1 = padTo offText body0 `B.append` B.pack textBytes
      body2 = padTo offGot body1 `B.append` B.pack gotBytes
      body3 = padTo offPlt body2 `B.append` B.pack pltBytes
      body4 = padTo offRela body3 `B.append` relaBytes
      body5 = padTo offSym body4 `B.append` symTab
      body6 = padTo offStr body5 `B.append` strtab
      body7 = padTo offShstr body6 `B.append` shstrtab
      body8 = padTo offShdr body7
      shdr = mconcat
        [ shent 0 0 0 0 0 0 0 0 0 0
        , shent (shNameOff shstrtab ".text") 1 6
            0 (fromIntegral offText)
            (fromIntegral textLen) 0 0 16 0
        , shent (shNameOff shstrtab ".got") 1 3
            (fromIntegral gotLink) (fromIntegral offGot)
            (fromIntegral gotSize) 0 0 8 0
        , shent (shNameOff shstrtab ".plt") 1 6
            (fromIntegral pltLink) (fromIntegral offPlt)
            (fromIntegral pltSize) 0 0 8 0
        , shent (shNameOff shstrtab ".rela.dyn") 4 2
            (fromIntegral (offRela - 64)) (fromIntegral offRela)
            (fromIntegral relaSize) 5 0 8 24
        , shent (shNameOff shstrtab ".dynsym") 11 2
            (fromIntegral (offSym - 64)) (fromIntegral offSym)
            (fromIntegral symSize) 6 1 8 24
        , shent (shNameOff shstrtab ".dynstr") 3 2
            (fromIntegral (offStr - 64)) (fromIntegral offStr)
            (fromIntegral (B.length strtab)) 0 0 1 0
        , shent (shNameOff shstrtab ".shstrtab") 3 0
            0 (fromIntegral offShstr)
            (fromIntegral (B.length shstrtab)) 0 0 1 0
        ]
  if B.length body8 /= offShdr
    then Left "emitPpc64Obj: layout size mismatch"
    else Right ()
  Right (body8 `B.append` BL.toStrict (BB.toLazyByteString shdr))
  where
    -- | Exact-coverage export table: every defined function exactly
    -- once, each entry @0@ or @8@. Returns the defined symbols as
    -- @(name, value, size, st_other)@ in export order
    -- (See Note [PowerPC64 ELFv2 local entry points] in
    -- Ppc64BinaryEncode).
    checkDynExports :: [(String, Int, Int)] -> [(String, Int)]
      -> Either String [(String, Word64, Word64, Word8)]
    checkDynExports funcExts exps = do
      -- Duplicate and exact-coverage checks use one counting pass
      -- plus strict indexes built once (See Note [B3 Arch Elf Perf]).
      if Set.size (Set.fromList given) /= length given
        then Left "emitPpc64Obj: duplicate dynamic export"
        else Right ()
      if any (\nm -> Map.findWithDefault 0 nm givenCounts /= 1)
        [n | (n, _, _) <- funcExts]
        then Left "emitPpc64Obj: exports must cover every function exactly once"
        else Right ()
      mapM_ checkEntry exps
      mapM toSym exps
      where
        -- Strict indexes built once per check
        -- (See Note [B3 Arch Elf Perf]).
        given = [n | (n, _) <- exps]
        givenCounts =
          Map.fromListWith (+) [(nm, 1 :: Int) | nm <- given]
        funcSetDyn = Set.fromList [n | (n, _, _) <- funcExts]
        funcMapDyn = Map.fromList [(m, (o, s)) | (m, o, s) <- funcExts]
        checkEntry (n, v) = do
          if Set.member n funcSetDyn
            then Right ()
            else Left ("emitPpc64Obj: export of unknown function " ++ n)
          if v == 0 || v == 8
            then Right ()
            else Left ("emitPpc64Obj: bad export localentry for " ++ n)
        toSym (n, e) = do
          (off, size) <- maybe
            (Left ("emitPpc64Obj: export of unknown function " ++ n)) Right
            (Map.lookup n funcMapDyn)
          other <- maybe
            (Left ("emitPpc64Obj: bad export localentry for " ++ n)) Right
            (localEntryStOther e)
          Right (n, fromIntegral off, fromIntegral size, other)
    -- | Imports are @UNDEF@ externals: unique and disjoint from the
    -- defined functions.
    checkDynImports :: [(String, Int)] -> [String] -> Either String ()
    checkDynImports funcOffs imps = mapM_ checkOne imps
      where
        -- One membership 'Set' plus one counting pass
        -- (See Note [B3 Arch Elf Perf]).
        funcSetDyn = Set.fromList [n | (n, _) <- funcOffs]
        impCountsDyn = Map.fromListWith (+) [(nm, 1 :: Int) | nm <- imps]
        checkOne s = do
          if Set.member s funcSetDyn
            then Left ("emitPpc64Obj: import collides with function " ++ s)
            else Right ()
          if Map.findWithDefault 0 s impCountsDyn /= 1
            then Left ("emitPpc64Obj: duplicate dynamic import " ++ s)
            else Right ()
    -- | Slot offsets must be 8-aligned and disjoint, names unique;
    -- @GotRelative@ targets must be defined functions and @GotJump@
    -- targets must be dynamic symbols (an export or an import).
    checkGotSpecs :: [(String, Int)] -> [(String, Int)] -> [String]
      -> [(String, Int, GotKind)] -> Either String ()
    checkGotSpecs funcOffs exps imps specs = do
      mapM_ checkOne specs
      if Set.size (Set.fromList [n | (n, _, _) <- specs]) /= length specs
        then Left "emitPpc64Obj: duplicate .got slot"
        else Right ()
      checkOverlap (sortBy (comparing (\(_, off, _) -> off)) specs)
      where
        -- Strict indexes built once per check
        -- (See Note [B3 Arch Elf Perf]).
        funcValSetDyn = Set.fromList [off | (_, off) <- funcOffs]
        expSetDyn = Set.fromList [n | (n, _) <- exps]
        impSetDyn = Set.fromList imps
        checkOne (name, off, kind) = do
          if off < 0 || off `mod` 8 /= 0
            then Left ("emitPpc64Obj: unaligned .got entry " ++ name)
            else Right ()
          case kind of
            GotRelative v ->
              if Set.member v funcValSetDyn
                then Right ()
                else Left
                  ("emitPpc64Obj: .got relative target is not a function: "
                    ++ name)
            GotJump sym ->
              if Set.member sym expSetDyn || Set.member sym impSetDyn
                then Right ()
                else Left ("emitPpc64Obj: unknown dynamic symbol " ++ sym)
            GotIFunc res ->
              if Set.member res expSetDyn
                then Right ()
                else Left ("emitPpc64Obj: IFUNC resolver is not an export: "
                  ++ name)
        checkOverlap [] = Right ()
        checkOverlap [_] = Right ()
        checkOverlap ((n1, o1, _) : rest@((_, o2, _) : _)) =
          if o1 + 8 > o2
            then Left ("emitPpc64Obj: overlapping .got entries at " ++ n1)
            else checkOverlap rest
    -- | Every @.plt@ stub serves a @GotJump@ or @GotIFunc@ slot.
    checkPltSlot :: Map.Map String GotKind -> String -> Either String ()
    checkPltSlot slotMap sym =
      case Map.lookup sym slotMap of
        Just (GotJump _) -> Right ()
        Just (GotIFunc _) -> Right ()
        Just (GotRelative _) ->
          Left ("emitPpc64Obj: .plt stub needs a JMP_SLOT: " ++ sym)
        Nothing -> Left ("emitPpc64Obj: .plt stub without .got slot: " ++ sym)
    -- | Deduplicated stub names for the duplicate-stub check: one
    -- strict 'Set' instead of the quadratic @elem@-accumulator scan
    -- (only the length is compared; See Note [B3 Arch Elf Perf]).
    nubPlt :: [String] -> [String]
    nubPlt = Set.toList . Set.fromList
    -- | The @.rela.dyn@ entry for a @.got@ slot: the dynamic class, the
    -- symbol (empty for @RELATIVE@) and the addend. @GotIFunc@ slots
    -- carry no @.rela.dyn@ entry: the loader binds them through
    -- @.rela.plt@ instead
    -- (See Note [PowerPC64 ELFv2 GNU IFUNC resolvers] in
    -- Ppc64BinaryEncode).
    dynRelaOf :: GotKind -> Maybe (PRelocKind, String, Word64)
    dynRelaOf (GotRelative v) = Just (RK_RELATIVE, "", fromIntegral v)
    dynRelaOf (GotJump s) = Just (RK_JMP_SLOT, s, 0)
    dynRelaOf (GotIFunc _) = Nothing
    -- | Patch intra-object @REL24@ branches (defined functions resolve
    -- statically, imports bind to their @.plt@ stubs) and @PCREL34@
    -- references (which must name @.got@ slots). Static TOC\/TLS
    -- relocations and dynamic classes never arise from the encoder and
    -- fail closed. Labels indexed once per link
    -- (See Note [B3 Arch Elf Perf]).
    linkLocalDyn :: [(String, Int)] -> [(String, Int)] -> Int
      -> [(String, Int)] -> [Word8]
      -> [(String, Int, PRelocKind, String)] -> Either String [Word8]
    linkLocalDyn funcOffs gotOffs gotLink pltAddrs textBytes relas =
      goSteps (Right textBytes) relas
      where
        labels = labelIndexB3 funcs funcOffs
        -- Per-link indexes replace per-relocation scans
        -- (See Note [B3 Arch Elf Perf]).
        funcMapLink = Map.fromList funcOffs
        pltMapLink = Map.fromList pltAddrs
        gotMapLink = Map.fromList gotOffs
        targetOf fname sym =
          Map.lookup fname labels >>= Map.lookup sym
        -- | Total strict link walk replacing the former
        -- 'Data.List.foldl'' site; identical bytes on every input.
        goSteps :: Either String [Word8]
                -> [(String, Int, PRelocKind, String)]
                -> Either String [Word8]
        goSteps acc [] = acc
        goSteps acc (r : rest) =
          let acc' = step acc r in acc' `seq` goSteps acc' rest
        step acc (fname, off, kind, sym) = do
          bytes <- acc
          case kind of
            RK_REL24 -> case targetOf fname sym of
              Just target -> do
                patch <- resolveReloc RK_REL24 (wordAt bytes off)
                  (fromIntegral off) (fromIntegral target)
                Right (patchAt bytes off patch)
              Nothing -> case Map.lookup sym funcMapLink of
                Just target -> do
                  patch <- resolveReloc RK_REL24 (wordAt bytes off)
                    (fromIntegral off) (fromIntegral target)
                  Right (patchAt bytes off patch)
                Nothing -> case Map.lookup sym pltMapLink of
                  Just stub -> do
                    patch <- resolveReloc RK_REL24 (wordAt bytes off)
                      (fromIntegral off) (fromIntegral stub)
                    Right (patchAt bytes off patch)
                  Nothing ->
                    Left ("emitPpc64Obj: undefined symbol " ++ sym)
            RK_PCREL34 -> case Map.lookup sym gotMapLink of
              Just slotOff -> do
                let (pref, suff) = wordsAt8 bytes off
                patch <- resolvePrefReloc pref suff
                  (fromIntegral off) (fromIntegral (gotLink + slotOff))
                Right (patchAt8 bytes off patch)
              Nothing ->
                Left ("emitPpc64Obj: PC-relative must name a .got slot: "
                  ++ sym)
            RK_GOT_PCREL34 -> case Map.lookup sym gotMapLink of
              Just slotOff -> do
                let (pref, suff) = wordsAt8 bytes off
                patch <- resolveGotPrefReloc pref suff
                  (fromIntegral off) (fromIntegral (gotLink + slotOff))
                Right (patchAt8 bytes off patch)
              Nothing ->
                Left ("emitPpc64Obj: GOT PC-relative must name a .got slot: "
                  ++ sym)
            RK_TOC16_HA ->
              Left "emitPpc64Obj: TOC16 has no slot in a shared object"
            RK_TOC16_LO_DS ->
              Left "emitPpc64Obj: TOC16 has no slot in a shared object"
            RK_TPREL16_HA ->
              Left "emitPpc64Obj: TPREL16 has no slot in a shared object"
            RK_TPREL16_LO ->
              Left "emitPpc64Obj: TPREL16 has no slot in a shared object"
            RK_GOT_TPREL16_DS ->
              Left "emitPpc64Obj: TPREL16 has no slot in a shared object"
            RK_REL24_NOTOC ->
              Left "emitPpc64Obj: NOTOC has no slot in a shared object"
            RK_TLSGD ->
              Left "emitPpc64Obj: TLSGD has no slot in a shared object"
            RK_GOT_TLSGD_HA ->
              Left "emitPpc64Obj: GOT_TLSGD has no slot in a shared object"
            RK_GOT_TLSGD_LO ->
              Left "emitPpc64Obj: GOT_TLSGD has no slot in a shared object"
            RK_GOT_TPREL_HA ->
              Left "emitPpc64Obj: GOT_TPREL has no slot in a shared object"
            RK_GOT_TPREL_LO_DS ->
              Left "emitPpc64Obj: GOT_TPREL has no slot in a shared object"
            RK_IRELATIVE ->
              Left "emitPpc64Obj: encoder cannot produce IRELATIVE"
            RK_JMP_SLOT ->
              Left "emitPpc64Obj: encoder cannot produce JMP_SLOT"
            RK_RELATIVE ->
              Left "emitPpc64Obj: encoder cannot produce RELATIVE"
        wordAt :: [Word8] -> Int -> Word32
        wordAt bs off =
          fromIntegral (bytesAt bs off 0)
            .|. (fromIntegral (bytesAt bs off 1) `shiftL` 8)
            .|. (fromIntegral (bytesAt bs off 2) `shiftL` 16)
            .|. (fromIntegral (bytesAt bs off 3) `shiftL` 24)
        wordsAt8 :: [Word8] -> Int -> (Word32, Word32)
        wordsAt8 bs off = (wordAt bs off, wordAt bs (off + 4))
        bytesAt :: [Word8] -> Int -> Int -> Word8
        bytesAt bs off k = case drop (off + k) bs of
          (b : _) -> b
          [] -> 0
        patchAt :: [Word8] -> Int -> [Word8] -> [Word8]
        patchAt bs off patch =
          take off bs ++ patch ++ drop (off + 4) bs
        patchAt8 :: [Word8] -> Int -> [Word8] -> [Word8]
        patchAt8 bs off patch =
          take off bs ++ patch ++ drop (off + 8) bs
    -- | One 16-byte @.plt@ stub: an emit-resolved PC-relative load of
    -- the slot address into @%r12@, then an indirect branch.
    stubFor :: Map.Map String Int -> Int -> Map.Map String Int -> String
      -> Either String [Word8]
    stubFor gotMapStub gotLink pltMapStub sym = do
      slotOff <- maybe
        (Left ("emitPpc64Obj: missing .got slot " ++ sym)) Right
        (Map.lookup sym gotMapStub)
      stubOff <- maybe
        (Left ("emitPpc64Obj: missing .plt stub " ++ sym)) Right
        (Map.lookup sym pltMapStub)
      enc <- maybe
        (Left ("emitPpc64Obj: unencodable plt stub " ++ sym)) Right
        (encodeProc [PPLD_PC r12 sym, PMTCTR r12, PBCTR])
      case enc of
        [(0, PRelocPref RK_PCREL34 _ pref suff)
         , (8, PWord mtctr), (12, PWord bctr)] -> do
          patch <- resolvePrefReloc pref suff
            (fromIntegral stubOff) (fromIntegral (gotLink + slotOff))
          if length patch /= 8
            then Left "emitPpc64Obj: bad plt stub patch"
            else Right ()
          Right (patch ++ mtctr ++ bctr)
        _ -> Left ("emitPpc64Obj: bad plt stub encoding " ++ sym)
    -- | @.got@ image: @GotRelative@ slots hold the link-base-0 @.text@
    -- offset, @GotJump@ and @GotIFunc@ slots hold zero (the loader binds
    -- them); gaps stay zero-filled.
    buildGot :: Int -> [(String, Int, GotKind)] -> [Word8]
    buildGot size specs = goPatch (replicate size 0) specs
      where
        -- | Total strict GOT build replacing the former
        -- 'Data.List.foldl'' site; identical bytes on every input.
        goPatch :: [Word8] -> [(String, Int, GotKind)] -> [Word8]
        goPatch acc [] = acc
        goPatch acc (s : rest) =
          let acc' = patch acc s in acc' `seq` goPatch acc' rest
        patch acc (_, off, GotRelative v) =
          take off acc ++ le64 v ++ drop (off + 8) acc
        patch acc (_, _, GotJump _) = acc
        patch acc (_, _, GotIFunc _) = acc
        le64 :: Int -> [Word8]
        le64 v = [fromIntegral ((v `shiftR` (8 * k)) .&. 0xFF)
                 | k <- [0 :: Int .. 7]]
-- | Verify a shared (@ET_DYN@) object: the eight-section layout, the
-- dynamic symbol table, the @.rela.dyn@ coverage of @.got@, the @.got@
-- contents and the @.plt@ stub shapes
-- (See Note [PowerPC64 dynamic shared objects]). Returns the verified
-- object plus the @(name, st_other)@ pairs for every defined function.
-- Fails closed on short files, bad magic\/class\/data\/type\/machine\/
-- flags, missing sections, bad section linkage, dangling names,
-- out-of-range relocations, unknown dynamic relocation types,
-- misaligned @.got@ entries, duplicate dynamic symbols, @.got@
-- mismatches and malformed @.plt@ stubs.
verifyPpc64DynObj :: B.ByteString -> Either String (PpcDynObject, [(String, Word8)])
verifyPpc64DynObj bs = do
  if B.length bs < 64
    then Left "ppc64-elf: image too short"
    else Right ()
  if B.take 4 bs /= B.pack [0x7F, 0x45, 0x4C, 0x46]
    then Left "ppc64-elf: bad ELF magic"
    else Right ()
  if B.index bs 4 /= 2
    then Left "ppc64-elf: not ELFCLASS64"
    else Right ()
  if B.index bs 5 /= 1
    then Left "ppc64-elf: not little-endian (ELFDATA2LSB)"
    else Right ()
  if B.index bs 6 /= 1
    then Left "ppc64-elf: bad EI_VERSION"
    else Right ()
  eType <- getU16 bs 16
  if eType /= 3
    then Left "ppc64-elf: not ET_DYN"
    else Right ()
  machine <- getU16 bs 18
  if machine /= 21
    then Left "ppc64-elf: not EM_PPC64"
    else Right ()
  eFlags <- getU32 bs 48
  if eFlags /= 2
    then Left "ppc64-elf: bad e_flags (want EF_PPC64_ABI)"
    else Right ()
  shoff64 <- getU64 bs 40
  shentsize <- getU16 bs 58
  shnum <- getU16 bs 60
  shstrndx <- getU16 bs 62
  if shentsize /= 64
    then Left "ppc64-elf: bad shentsize"
    else Right ()
  if shnum /= 8
    then Left "ppc64-elf: bad shnum (want 8)"
    else Right ()
  if shstrndx /= 7
    then Left "ppc64-elf: bad shstrndx (want 7)"
    else Right ()
  if toInteger shoff64 > toInteger (maxBound :: Int)
    then Left "ppc64-elf: shoff overflow"
    else Right ()
  let shoff = fromIntegral shoff64 :: Int
  if shoff < 0 || shoff + 8 * 64 > B.length bs
    then Left "ppc64-elf: section headers outside file"
    else Right ()
  shdrs <- mapM (getShdr bs shoff) [0 .. 7]
  let shAt i = case drop i shdrs of
        (h : _) -> h
        [] -> Shdr 0 0 0 0 0 0 0
      textSh = shAt 1
      gotSh = shAt 2
      pltSh = shAt 3
      relaSh = shAt 4
      symSh = shAt 5
      strSh = shAt 6
  if shType textSh /= 1 || shType gotSh /= 1 || shType pltSh /= 1
    || shType relaSh /= 4 || shType symSh /= 11 || shType strSh /= 3
    then Left "ppc64-elf: bad section types"
    else Right ()
  if shLink relaSh /= 5 || shInfo relaSh /= 0
    then Left "ppc64-elf: bad .rela.dyn linkage"
    else Right ()
  if shLink symSh /= 6 || shInfo symSh /= 1
    then Left "ppc64-elf: bad .dynsym linkage"
    else Right ()
  textName <- getName bs (shOff (shAt 7)) (fromIntegral (shName textSh))
  gotName <- getName bs (shOff (shAt 7)) (fromIntegral (shName gotSh))
  pltName <- getName bs (shOff (shAt 7)) (fromIntegral (shName pltSh))
  relaName <- getName bs (shOff (shAt 7)) (fromIntegral (shName relaSh))
  symName <- getName bs (shOff (shAt 7)) (fromIntegral (shName symSh))
  strName <- getName bs (shOff (shAt 7)) (fromIntegral (shName strSh))
  if textName /= ".text" || gotName /= ".got" || pltName /= ".plt"
    || relaName /= ".rela.dyn" || symName /= ".dynsym" || strName /= ".dynstr"
    then Left "ppc64-elf: bad section names"
    else Right ()
  textAddr <- getU64 bs (shoff + 1 * 64 + 16)
  gotAddr <- getU64 bs (shoff + 2 * 64 + 16)
  pltAddr <- getU64 bs (shoff + 3 * 64 + 16)
  relaAddr <- getU64 bs (shoff + 4 * 64 + 16)
  symAddr <- getU64 bs (shoff + 5 * 64 + 16)
  strAddr <- getU64 bs (shoff + 6 * 64 + 16)
  shstrAddr <- getU64 bs (shoff + 7 * 64 + 16)
  if textAddr /= 0
    then Left "ppc64-elf: bad .text address"
    else Right ()
  if gotAddr /= fromIntegral (shOff gotSh - 64)
    || pltAddr /= fromIntegral (shOff pltSh - 64)
    || relaAddr /= fromIntegral (shOff relaSh - 64)
    || symAddr /= fromIntegral (shOff symSh - 64)
    || strAddr /= fromIntegral (shOff strSh - 64)
    then Left "ppc64-elf: bad link-base-0 address"
    else Right ()
  if shstrAddr /= 0
    then Left "ppc64-elf: bad .shstrtab address"
    else Right ()
  if shSize textSh == 0 || shSize textSh `mod` 4 /= 0
    then Left "ppc64-elf: bad .text size"
    else Right ()
  if shSize gotSh == 0 || shSize gotSh `mod` 8 /= 0
    then Left "ppc64-elf: bad .got size"
    else Right ()
  if shOff gotSh `mod` 8 /= 0
    then Left "ppc64-elf: unaligned .got"
    else Right ()
  if shSize pltSh == 0 || shSize pltSh `mod` 16 /= 0
    then Left "ppc64-elf: bad .plt size"
    else Right ()
  if shSize relaSh `mod` 24 /= 0
    then Left "ppc64-elf: bad .rela.dyn size"
    else Right ()
  if shSize symSh `mod` 24 /= 0 || shSize symSh < 48
    then Left "ppc64-elf: bad .dynsym size"
    else Right ()
  textBytes <- sliceBs (shOff textSh) (shSize textSh)
  gotBytes <- sliceBs (shOff gotSh) (shSize gotSh)
  pltBytes <- sliceBs (shOff pltSh) (shSize pltSh)
  let gotLink = shOff gotSh - 64
      pltLink = shOff pltSh - 64
  (funcDefs, impNames, symNames) <- parseDynSyms
    (shOff symSh) (shSize symSh) (shOff strSh) (shSize strSh)
    (shSize textSh)
  relas <- parseDynRelas
    (shOff relaSh) (shSize relaSh) symNames gotLink (shSize gotSh)
    [v | (_, v, _, _) <- funcDefs]
  let expectedGot = goApply (replicate (shSize gotSh) 0) relas
  if B.pack expectedGot /= gotBytes
    then Left "ppc64-elf: bad .got contents"
    else Right ()
  let jmpOffs = [off | DynRela off RK_JMP_SLOT _ _ <- relas]
      nStubs = shSize pltSh `div` 16
  mapM_ (checkPltStub bs (shOff pltSh) pltLink gotLink
    (Set.fromList jmpOffs)) [0 .. nStubs - 1]
  Right (PpcDynObject (B.unpack textBytes)
    [(n, fromIntegral v, fromIntegral s) | (n, v, s, _) <- funcDefs]
    gotLink (B.unpack gotBytes) pltLink (B.unpack pltBytes) relas
    [(n, v) | (n, v, _, _) <- funcDefs] impNames
    , [(n, o) | (n, _, _, o) <- funcDefs])
  where
    sliceBs off size = do
      if off < 0 || size < 0 || off + size > B.length bs
        then Left "ppc64-elf: section outside file"
        else Right (B.take size (B.drop off bs))
    -- | Parsed dynamic symbols: defined @(name, value, size, other)@,
    -- import names and the @(index, name)@ table for relocation
    -- resolution. Index 0 (null) is skipped like the Full verifiers
    -- skip their null entries.
    parseDynSyms symOff symSize strTabOff strTabSize textSize = do
      syms <- go 0 Set.empty []
      let funcDefs = [(n, v, s, o)
                     | (_, n, v, s, t, x, o) <- syms, t == 2, x == 1]
          impNames = [n | (_, n, _, _, t, x, _) <- syms, t == 2, x == 0]
          symNames = [(i, n) | (i, n, _, _, _, _, _) <- syms]
      Right (funcDefs, impNames, symNames)
      where
        nSyms = symSize `div` 24
        go i seenNames acc
          | i >= nSyms = Right (reverse acc)
          | otherwise = do
              let base = symOff + i * 24
              nameOff <- getU32 bs base
              info <- byteAt (base + 4)
              other <- byteAt (base + 5)
              shndx <- getU16 bs (base + 6)
              value <- getU64 bs (base + 8)
              size <- getU64 bs (base + 16)
              name <- if i == 0
                then Right ""
                else getName bs strTabOff (fromIntegral nameOff)
              let bind = info `shiftR` 4
                  typ = info .&. 0xF
              if i == 0
                then go (i + 1) seenNames acc
                else do
                  if toInteger nameOff >= toInteger strTabSize
                    then Left "ppc64-elf: symbol name outside dynstr"
                    else Right ()
                  if bind /= 1
                    then Left "ppc64-elf: dynamic symbol not GLOBAL"
                    else Right ()
                  if typ /= 2
                    then Left "ppc64-elf: bad dynamic symbol type"
                    else Right ()
                  if shndx == 1
                    then do
                      if toInteger value + toInteger size
                        > toInteger textSize
                        then Left
                          ("ppc64-elf: symbol outside .text: " ++ name)
                        else Right ()
                      case stOtherLocalEntry other of
                        Just _ -> Right ()
                        Nothing -> Left
                          ("ppc64-elf: reserved local-entry value: " ++ name)
                    else if shndx == 0
                      then do
                        if value /= 0 || size /= 0
                          then Left "ppc64-elf: UNDEF symbol must be empty"
                          else Right ()
                        if other /= 0
                          then Left "ppc64-elf: UNDEF symbol with local entry"
                          else Right ()
                      else Left "ppc64-elf: bad dynamic symbol section"
                  if Set.member name seenNames
                    then Left "ppc64-elf: duplicate dynamic symbol"
                    else Right ()
                  go (i + 1) (Set.insert name seenNames)
                    ((i, name, value, size, typ, shndx, other) : acc)
        byteAt p
          | p < 0 || p >= B.length bs = Left "ppc64-elf: out of bounds (u8)"
          | otherwise = Right (B.index bs p)
    -- | Parsed dynamic relocations. The file offset is a link-base-0
    -- address: relativize by @gotLink@ to the slot offset, which must
    -- be 8-aligned inside @.got@ and name a slot exactly once;
    -- @RELATIVE@ entries carry symbol zero and a defined-function
    -- addend, @JMP_SLOT@ entries a dynamic symbol and zero addend.
    parseDynRelas relaOff relaSize symNames gotLink gotSize defVals =
      go 0 Set.empty []
      where
        -- Symbol/addend indexes built once per parse
        -- (See Note [B3 Arch Elf Perf]).
        symMapDyn = Map.fromList symNames
        defSetDyn = Set.fromList defVals
        nRelas = relaSize `div` 24
        go i seenSlots acc
          | i >= nRelas = Right (reverse acc)
          | otherwise = do
              let base = relaOff + i * 24
              off64 <- getU64 bs base
              info <- getU64 bs (base + 8)
              addend <- getU64 bs (base + 16)
              let symIdx = fromIntegral (info `shiftR` 32) :: Int
                  typ = fromIntegral (info .&. 0xFFFFFFFF) :: Word32
              if toInteger off64 > toInteger (maxBound :: Int)
                then Left "ppc64-elf: rela offset overflow"
                else Right ()
              let off = fromIntegral off64 :: Int
                  slot = off - gotLink
              if slot `mod` 8 /= 0
                then Left "ppc64-elf: dynamic slot unaligned"
                else Right ()
              if slot < 0 || slot + 8 > gotSize
                then Left "ppc64-elf: dynamic slot outside .got"
                else Right ()
              kind <- classifyDyn typ
              name <- case kind of
                RK_RELATIVE ->
                  if symIdx == 0
                    then Right ""
                    else Left "ppc64-elf: RELATIVE rela with nonzero symbol"
                RK_JMP_SLOT -> case Map.lookup symIdx symMapDyn of
                  Just n -> Right n
                  Nothing -> Left "ppc64-elf: JMP_SLOT symbol out of range"
                _ -> Left "ppc64-elf: unknown dynamic rela type"
              case kind of
                RK_RELATIVE ->
                  if Set.member addend defSetDyn
                    then Right ()
                    else Left
                      "ppc64-elf: RELATIVE addend is not a defined function"
                RK_JMP_SLOT ->
                  if addend == 0
                    then Right ()
                    else Left "ppc64-elf: JMP_SLOT rela with nonzero addend"
                _ -> Left "ppc64-elf: unknown dynamic rela type"
              if Set.member slot seenSlots
                then Left "ppc64-elf: duplicate dynamic slot"
                else Right ()
              go (i + 1) (Set.insert slot seenSlots)
                (DynRela slot kind name addend : acc)
    -- | The two dynamic relocation classes; static classes never appear
    -- in @.rela.dyn@ (See Note [PowerPC64 dynamic JMP_SLOT/RELATIVE
    -- relocations] in Ppc64BinaryEncode).
    classifyDyn :: Word32 -> Either String PRelocKind
    classifyDyn typ
      | typ == 21 = Right RK_JMP_SLOT
      | typ == 22 = Right RK_RELATIVE
      | otherwise = Left "ppc64-elf: unknown dynamic rela type"
    -- | Rebuild the expected @.got@ image from the relocations:
    -- @RELATIVE@ slots hold their link-base-0 addend, @JMP_SLOT@ slots
    -- and gaps stay zero.
    applyGot :: [Word8] -> DynRela -> [Word8]
    applyGot acc (DynRela off RK_RELATIVE _ addend) =
      take off acc ++ le64w addend ++ drop (off + 8) acc
    applyGot acc (DynRela _ RK_JMP_SLOT _ _) = acc
    applyGot acc (DynRela _ _ _ _) = acc
    -- | Total strict GOT census replacing the former
    -- 'Data.List.foldl'' site; identical bytes on every input.
    goApply :: [Word8] -> [DynRela] -> [Word8]
    goApply acc [] = acc
    goApply acc (r : rest) =
      let acc' = applyGot acc r in acc' `seq` goApply acc' rest
    -- | Little-endian bytes of a 64-bit word.
    le64w :: Word64 -> [Word8]
    le64w v = [fromIntegral ((v `shiftR` (8 * k)) .&. 0xFF)
              | k <- [0 :: Int .. 7]]
-- ---------------------------------------------------------------------------
-- Slice 11: nine-section ET_DYN with .rela.plt IFUNC entries, and a
-- minimal ET_EXEC with a PT_TLS program header.
-- ---------------------------------------------------------------------------

-- Note [PowerPC64 IFUNC shared objects]:
-- A Slice 11 IFUNC shared object is a deterministic little-endian
-- @ET_DYN@ (@e_type = 3@, @EM_PPC64@, @EF_PPC64_ABI@) image with nine
-- sections: @"", @.text@, @.got@, @.plt@, @.rela.dyn@, @.rela.plt@,
-- @.dynsym@, @.dynstr@ and @.shstrtab@. @.rela.dyn@ carries exactly the
-- @GotRelative@\/@GotJump@ entries (IFUNC slots carry none); @.rela.plt@
-- (@SHT_RELA@, @sh_link@ to @.dynsym@, @sh_info@ holding the nonzero
-- entry count) carries one @R_PPC64_IRELATIVE@ entry per @GotIFunc@
-- slot with symbol zero and the link-base-0 resolver address as addend.
-- The file @.got@ image holds zero at every IFUNC slot (the loader
-- binds it); the resolver must lie inside the link-base-0 @.text@
-- range. Anything else fails closed at emit or verify time
-- (See Note [PowerPC64 ELFv2 GNU IFUNC resolvers] in
-- Ppc64BinaryEncode).
--
-- Note [PowerPC64 TLS executable images]:
-- A Slice 11 TLS executable is a deterministic little-endian @ET_EXEC@
-- (@e_type = 2@, @EM_PPC64@, @EF_PPC64_ABI@) image with two program
-- headers (@PT_LOAD@ covering @.text@ with read\/execute flags and
-- @PT_TLS@ covering @.tdata@ with the read flag, 8-aligned) and four
-- sections: @"", @.text@, @.tdata@ and @.shstrtab@. All TLS
-- relocations resolve at emit time against the caller-supplied TOC and
-- thread-pointer bases; no relocation section remains. Overlapping
-- @PT_TLS@\/@PT_LOAD@ file ranges fail closed
-- (See Note [PowerPC64 ELFv2 TLS General-Dynamic and Initial-Exec] in
-- Ppc64BinaryEncode).

-- | @.dynstr@\/@.shstrtab@ name tables for IFUNC shared objects.
buildIFuncShstrtab :: B.ByteString
buildIFuncShstrtab = B.pack (0 : concatMap sectionName
  [".text", ".got", ".plt", ".rela.dyn", ".rela.plt", ".dynsym", ".dynstr", ".shstrtab"])
  where
    sectionName s = map (fromIntegral . fromEnum) s ++ [0]

-- | Emit a shared (@ET_DYN@) object with GNU IFUNC slots
-- (See Note [PowerPC64 IFUNC shared objects]). The @ifuncs@ table maps
-- every @GotIFunc@ slot name to its resolver function; each entry
-- becomes one @R_PPC64_IRELATIVE@ @.rela.plt@ relocation. At least one
-- IFUNC entry is required (an empty @.rela.plt@ carries a zero
-- @sh_info@ and fails closed). No timestamps: output is a pure
-- function of the inputs.
emitPpc64DynObjIFunc
  :: [(String, [PpcInstr])]
  -> [(String, Int, GotKind)]
  -> [String]
  -> [(String, Int)]
  -> [String]
  -> [(String, String)]
  -> Either String B.ByteString
emitPpc64DynObjIFunc funcs gotSpecs pltSyms exports imports ifuncs = do
  (text, funcExts, branchRelas) <- assembleText funcs
  let textLen = length text
      funcOffs = [(n, off) | (n, off, _) <- funcExts]
  defSyms <- checkDynExports funcExts exports
  checkDynImports funcOffs imports
  checkGotSpecs funcOffs exports imports gotSpecs
  let pltSlotMap = Map.fromList [(n, k) | (n, _, k) <- gotSpecs]
  mapM_ (checkPltSlot pltSlotMap) pltSyms
  if null gotSpecs
    then Left "emitPpc64Obj: shared object needs a .got slot"
    else Right ()
  if length pltSyms /= length (nubPlt pltSyms)
    then Left "emitPpc64Obj: duplicate .plt stub"
    else Right ()
  if null pltSyms
    then Left "emitPpc64Obj: shared object needs a .plt stub"
    else Right ()
  ifuncEntries <- checkIfuncSpecs funcOffs gotSpecs textLen ifuncs
  let gotLink = alignUp textLen 8
      -- Total strict fold replacing the former partial 'maximum'
      -- site; identical bytes on every input.
      gotSize = gotMaxEndB3 gotSpecs
      pltLink = alignUp (gotLink + gotSize) 8
      pltAddrs = [(s, pltLink + i * 16) | (s, i) <- zip pltSyms [0 :: Int ..]]
      gotOffs = [(n, off) | (n, off, _) <- gotSpecs]
  textBytes <- linkLocalDyn funcOffs gotOffs gotLink pltAddrs text branchRelas
  let gotMapStub = Map.fromList gotOffs
      pltMapStub = Map.fromList pltAddrs
  stubBytes <- mapM (stubFor gotMapStub gotLink pltMapStub) pltSyms
  let gotBytes = buildGot gotSize gotSpecs
      pltBytes = concat stubBytes
      pltSize = length pltBytes
      dynRelas = [(gotLink + off, kind, sym, addend)
                 | (_, off, gk) <- gotSpecs
                 , Just (kind, sym, addend) <- [dynRelaOf gk]]
      pltRelas = [(gotLink + off, RK_IRELATIVE, "", res)
                 | (off, res) <- ifuncEntries]
      strtab = buildStrtab
        ([n | (n, _, _, _) <- defSyms] ++ imports)
      shstrtab = buildIFuncShstrtab
      nSyms = 1 + length defSyms + length imports
      symSize = nSyms * 24
      relaSize = length dynRelas * 24
      relaPltSize = length pltRelas * 24
      offText = 64
      offGot = alignUp (offText + textLen) 8
      offPlt = alignUp (offGot + gotSize) 8
      offRela = alignUp (offPlt + pltSize) 8
      offRelaPlt = alignUp (offRela + relaSize) 8
      offSym = alignUp (offRelaPlt + relaPltSize) 8
      offStr = offSym + symSize
      offShstr = offStr + B.length strtab
      offShdr = alignUp (offShstr + B.length shstrtab) 8
      -- Defined\/import indexes built once (first occurrence winning,
      -- exactly like the old position scans; See Note [B3 Arch Elf Perf]).
      defIdxD = Map.fromListWith (\_ old -> old)
        (zipWith (\(n, _, _, _) i -> (n, i)) defSyms [0 :: Int ..])
      impIdxD = Map.fromListWith (\_ old -> old)
        (zip imports [0 :: Int ..])
      symIdx name
        | null name = Just 0
        | otherwise = case (Map.lookup name defIdxD, Map.lookup name impIdxD) of
            (Just i, _) -> Just (1 + i)
            (Nothing, Just j) -> Just (1 + length defSyms + j)
            (Nothing, Nothing) -> Nothing
  symTab <- buildDynSymtab
    [(n, v, s, o) | (n, v, s, o) <- defSyms] imports strtab
  relaBytes <- buildRela dynRelas symIdx
  relaPltBytes <- buildRela pltRelas symIdx
  let nPlt = length pltRelas
      hdr = mconcat
        [ BB.byteString (B.pack
            [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0])
        , BB.byteString (B.replicate 8 0)
        , w16 3 -- e_type ET_DYN
        , w16 21 -- e_machine EM_PPC64
        , w32 1 -- e_version
        , w64 0 -- e_entry (loader resolves symbols)
        , w64 0 -- e_phoff (none)
        , w64 (fromIntegral offShdr) -- e_shoff
        , w32 2 -- e_flags EF_PPC64_ABI
        , w16 64 -- e_ehsize
        , w16 0 -- e_phentsize
        , w16 0 -- e_phnum
        , w16 64 -- e_shentsize
        , w16 9 -- e_shnum
        , w16 8 -- e_shstrndx
        ]
      padTo n bs = bs `B.append` B.replicate (n - B.length bs) 0
      body0 = BL.toStrict (BB.toLazyByteString hdr)
      body1 = padTo offText body0 `B.append` B.pack textBytes
      body2 = padTo offGot body1 `B.append` B.pack gotBytes
      body3 = padTo offPlt body2 `B.append` B.pack pltBytes
      body4 = padTo offRela body3 `B.append` relaBytes
      body5 = padTo offRelaPlt body4 `B.append` relaPltBytes
      body6 = padTo offSym body5 `B.append` symTab
      body7 = padTo offStr body6 `B.append` strtab
      body8 = padTo offShstr body7 `B.append` shstrtab
      body9 = padTo offShdr body8
      shdr = mconcat
        [ shent 0 0 0 0 0 0 0 0 0 0
        , shent (shNameOff shstrtab ".text") 1 6
            0 (fromIntegral offText)
            (fromIntegral textLen) 0 0 16 0
        , shent (shNameOff shstrtab ".got") 1 3
            (fromIntegral gotLink) (fromIntegral offGot)
            (fromIntegral gotSize) 0 0 8 0
        , shent (shNameOff shstrtab ".plt") 1 6
            (fromIntegral pltLink) (fromIntegral offPlt)
            (fromIntegral pltSize) 0 0 8 0
        , shent (shNameOff shstrtab ".rela.dyn") 4 2
            (fromIntegral (offRela - 64)) (fromIntegral offRela)
            (fromIntegral relaSize) 6 0 8 24
        , shent (shNameOff shstrtab ".rela.plt") 4 2
            (fromIntegral (offRelaPlt - 64)) (fromIntegral offRelaPlt)
            (fromIntegral relaPltSize) 6 (fromIntegral nPlt) 8 24
        , shent (shNameOff shstrtab ".dynsym") 11 2
            (fromIntegral (offSym - 64)) (fromIntegral offSym)
            (fromIntegral symSize) 7 1 8 24
        , shent (shNameOff shstrtab ".dynstr") 3 2
            (fromIntegral (offStr - 64)) (fromIntegral offStr)
            (fromIntegral (B.length strtab)) 0 0 1 0
        , shent (shNameOff shstrtab ".shstrtab") 3 0
            0 (fromIntegral offShstr)
            (fromIntegral (B.length shstrtab)) 0 0 1 0
        ]
  if B.length body9 /= offShdr
    then Left "emitPpc64Obj: layout size mismatch"
    else Right ()
  Right (body9 `B.append` BL.toStrict (BB.toLazyByteString shdr))
  where
    -- | Exact-coverage export table: every defined function exactly
    -- once, each entry @0@ or @8@. Returns the defined symbols as
    -- @(name, value, size, st_other)@ in export order
    -- (See Note [PowerPC64 ELFv2 local entry points] in
    -- Ppc64BinaryEncode).
    checkDynExports :: [(String, Int, Int)] -> [(String, Int)]
      -> Either String [(String, Word64, Word64, Word8)]
    checkDynExports funcExts exps = do
      -- Duplicate and exact-coverage checks use one counting pass
      -- plus strict indexes built once (See Note [B3 Arch Elf Perf]).
      if Set.size (Set.fromList given) /= length given
        then Left "emitPpc64Obj: duplicate dynamic export"
        else Right ()
      if any (\nm -> Map.findWithDefault 0 nm givenCounts /= 1)
        [n | (n, _, _) <- funcExts]
        then Left "emitPpc64Obj: exports must cover every function exactly once"
        else Right ()
      mapM_ checkEntry exps
      mapM toSym exps
      where
        -- Strict indexes built once per check
        -- (See Note [B3 Arch Elf Perf]).
        given = [n | (n, _) <- exps]
        givenCounts =
          Map.fromListWith (+) [(nm, 1 :: Int) | nm <- given]
        funcSetDyn = Set.fromList [n | (n, _, _) <- funcExts]
        funcMapDyn = Map.fromList [(m, (o, s)) | (m, o, s) <- funcExts]
        checkEntry (n, v) = do
          if Set.member n funcSetDyn
            then Right ()
            else Left ("emitPpc64Obj: export of unknown function " ++ n)
          if v == 0 || v == 8
            then Right ()
            else Left ("emitPpc64Obj: bad export localentry for " ++ n)
        toSym (n, e) = do
          (off, size) <- maybe
            (Left ("emitPpc64Obj: export of unknown function " ++ n)) Right
            (Map.lookup n funcMapDyn)
          other <- maybe
            (Left ("emitPpc64Obj: bad export localentry for " ++ n)) Right
            (localEntryStOther e)
          Right (n, fromIntegral off, fromIntegral size, other)
    -- | Imports are @UNDEF@ externals: unique and disjoint from the
    -- defined functions.
    checkDynImports :: [(String, Int)] -> [String] -> Either String ()
    checkDynImports funcOffs imps = mapM_ checkOne imps
      where
        -- One membership 'Set' plus one counting pass
        -- (See Note [B3 Arch Elf Perf]).
        funcSetDyn = Set.fromList [n | (n, _) <- funcOffs]
        impCountsDyn = Map.fromListWith (+) [(nm, 1 :: Int) | nm <- imps]
        checkOne s = do
          if Set.member s funcSetDyn
            then Left ("emitPpc64Obj: import collides with function " ++ s)
            else Right ()
          if Map.findWithDefault 0 s impCountsDyn /= 1
            then Left ("emitPpc64Obj: duplicate dynamic import " ++ s)
            else Right ()
    -- | Slot offsets must be 8-aligned and disjoint, names unique;
    -- @GotRelative@ targets must be defined functions, @GotJump@
    -- targets must be dynamic symbols (an export or an import), and
    -- @GotIFunc@ targets must be defined exports
    -- (See Note [PowerPC64 IFUNC shared objects]).
    checkGotSpecs :: [(String, Int)] -> [(String, Int)] -> [String]
      -> [(String, Int, GotKind)] -> Either String ()
    checkGotSpecs funcOffs exps imps specs = do
      mapM_ checkOne specs
      if Set.size (Set.fromList [n | (n, _, _) <- specs]) /= length specs
        then Left "emitPpc64Obj: duplicate .got slot"
        else Right ()
      checkOverlap (sortBy (comparing (\(_, off, _) -> off)) specs)
      where
        -- Strict indexes built once per check
        -- (See Note [B3 Arch Elf Perf]).
        funcValSetDyn = Set.fromList [off | (_, off) <- funcOffs]
        expSetDyn = Set.fromList [n | (n, _) <- exps]
        impSetDyn = Set.fromList imps
        checkOne (name, off, kind) = do
          if off < 0 || off `mod` 8 /= 0
            then Left ("emitPpc64Obj: unaligned .got entry " ++ name)
            else Right ()
          case kind of
            GotRelative v ->
              if Set.member v funcValSetDyn
                then Right ()
                else Left
                  ("emitPpc64Obj: .got relative target is not a function: "
                    ++ name)
            GotJump sym ->
              if Set.member sym expSetDyn || Set.member sym impSetDyn
                then Right ()
                else Left ("emitPpc64Obj: unknown dynamic symbol " ++ sym)
            GotIFunc res ->
              if Set.member res expSetDyn
                then Right ()
                else Left ("emitPpc64Obj: IFUNC resolver is not an export: "
                  ++ name)
        checkOverlap [] = Right ()
        checkOverlap [_] = Right ()
        checkOverlap ((n1, o1, _) : rest@((_, o2, _) : _)) =
          if o1 + 8 > o2
            then Left ("emitPpc64Obj: overlapping .got entries at " ++ n1)
            else checkOverlap rest
    -- | Every @.plt@ stub serves a @GotJump@ or @GotIFunc@ slot.
    checkPltSlot :: Map.Map String GotKind -> String -> Either String ()
    checkPltSlot slotMap sym =
      case Map.lookup sym slotMap of
        Just (GotJump _) -> Right ()
        Just (GotIFunc _) -> Right ()
        Just (GotRelative _) ->
          Left ("emitPpc64Obj: .plt stub needs a JMP_SLOT: " ++ sym)
        Nothing -> Left ("emitPpc64Obj: .plt stub without .got slot: " ++ sym)
    -- | Deduplicated stub names for the duplicate-stub check: one
    -- strict 'Set' instead of the quadratic @elem@-accumulator scan
    -- (only the length is compared; See Note [B3 Arch Elf Perf]).
    nubPlt :: [String] -> [String]
    nubPlt = Set.toList . Set.fromList
    -- | The @.rela.dyn@ entry for a @.got@ slot: the dynamic class, the
    -- symbol (empty for @RELATIVE@) and the addend. @GotIFunc@ slots
    -- carry none (they bind through @.rela.plt@).
    dynRelaOf :: GotKind -> Maybe (PRelocKind, String, Word64)
    dynRelaOf (GotRelative v) = Just (RK_RELATIVE, "", fromIntegral v)
    dynRelaOf (GotJump s) = Just (RK_JMP_SLOT, s, 0)
    dynRelaOf (GotIFunc _) = Nothing
    -- | Validate the IFUNC table: at least one entry, every slot a
    -- @GotIFunc@ slot naming the same resolver, every resolver a
    -- defined function inside @.text@. Returns @(slotOff,
    -- resolverLinkOff)@ pairs in table order
    -- (See Note [PowerPC64 IFUNC shared objects]).
    checkIfuncSpecs :: [(String, Int)] -> [(String, Int, GotKind)] -> Int
      -> [(String, String)] -> Either String [(Int, Word64)]
    checkIfuncSpecs funcOffs specs textLen ifs = do
      if null ifs
        then Left "emitPpc64Obj: IFUNC image needs a .rela.plt entry"
        else Right ()
      let slots = [s | (s, _) <- ifs]
          -- Single counting pass replaces the per-slot
          -- @length . filter@ scan (See Note [B3 Arch Elf Perf]).
          slotCounts = Map.fromListWith (+)
            [(s, 1 :: Int) | s <- slots]
      if any (\s -> Map.findWithDefault 0 s slotCounts /= 1) slots
        then Left "emitPpc64Obj: duplicate IFUNC slot"
        else Right ()
      mapM_ (checkTlsSlotAlign ".rela.plt") [0]
      mapM toEntry ifs
      where
        -- Single slot/function indexes replace the per-entry
        -- association scans (See Note [B3 Arch Elf Perf]).
        specKindMap = Map.fromList [(n, k) | (n, _, k) <- specs]
        specOffMap = Map.fromList [(n, o) | (n, o, _) <- specs]
        funcOffMapIF = Map.fromList funcOffs
        toEntry (slot, res) = do
          kind <- maybe
            (Left ("emitPpc64Obj: IFUNC slot without .got slot: " ++ slot))
            Right
            (Map.lookup slot specKindMap)
          case kind of
            GotIFunc res2 ->
              if res2 == res
                then Right ()
                else Left
                  ("emitPpc64Obj: IFUNC slot resolver mismatch: " ++ slot)
            GotJump _ ->
              Left ("emitPpc64Obj: IFUNC slot needs a GotIFunc slot: " ++ slot)
            GotRelative _ ->
              Left ("emitPpc64Obj: IFUNC slot needs a GotIFunc slot: " ++ slot)
          slotOff <- maybe
            (Left ("emitPpc64Obj: IFUNC slot without .got slot: " ++ slot))
            Right
            (Map.lookup slot specOffMap)
          resOff <- maybe
            (Left ("emitPpc64Obj: IFUNC resolver is not a function: " ++ res))
            Right
            (Map.lookup res funcOffMapIF)
          checkIfuncResolver (fromIntegral resOff) (fromIntegral textLen)
          Right (slotOff, fromIntegral resOff)
    -- | Patch intra-object @REL24@ branches (defined functions resolve
    -- statically, imports bind to their @.plt@ stubs) and @PCREL34@
    -- references (which must name @.got@ slots). Static TOC\/TLS
    -- relocations and dynamic classes never arise from the encoder and
    -- fail closed. Labels indexed once per link
    -- (See Note [B3 Arch Elf Perf]).
    linkLocalDyn :: [(String, Int)] -> [(String, Int)] -> Int
      -> [(String, Int)] -> [Word8]
      -> [(String, Int, PRelocKind, String)] -> Either String [Word8]
    linkLocalDyn funcOffs gotOffs gotLink pltAddrs textBytes relas =
      goSteps (Right textBytes) relas
      where
        labels = labelIndexB3 funcs funcOffs
        -- Per-link indexes replace per-relocation scans
        -- (See Note [B3 Arch Elf Perf]).
        funcMapLink = Map.fromList funcOffs
        pltMapLink = Map.fromList pltAddrs
        gotMapLink = Map.fromList gotOffs
        targetOf fname sym =
          Map.lookup fname labels >>= Map.lookup sym
        -- | Total strict link walk replacing the former
        -- 'Data.List.foldl'' site; identical bytes on every input.
        goSteps :: Either String [Word8]
                -> [(String, Int, PRelocKind, String)]
                -> Either String [Word8]
        goSteps acc [] = acc
        goSteps acc (r : rest) =
          let acc' = step acc r in acc' `seq` goSteps acc' rest
        step acc (fname, off, kind, sym) = do
          bytes <- acc
          case kind of
            RK_REL24 -> case targetOf fname sym of
              Just target -> do
                patch <- resolveReloc RK_REL24 (wordAt bytes off)
                  (fromIntegral off) (fromIntegral target)
                Right (patchAt bytes off patch)
              Nothing -> case Map.lookup sym funcMapLink of
                Just target -> do
                  patch <- resolveReloc RK_REL24 (wordAt bytes off)
                    (fromIntegral off) (fromIntegral target)
                  Right (patchAt bytes off patch)
                Nothing -> case Map.lookup sym pltMapLink of
                  Just stub -> do
                    patch <- resolveReloc RK_REL24 (wordAt bytes off)
                      (fromIntegral off) (fromIntegral stub)
                    Right (patchAt bytes off patch)
                  Nothing ->
                    Left ("emitPpc64Obj: undefined symbol " ++ sym)
            RK_PCREL34 -> case Map.lookup sym gotMapLink of
              Just slotOff -> do
                let (pref, suff) = wordsAt8 bytes off
                patch <- resolvePrefReloc pref suff
                  (fromIntegral off) (fromIntegral (gotLink + slotOff))
                Right (patchAt8 bytes off patch)
              Nothing ->
                Left ("emitPpc64Obj: PC-relative must name a .got slot: "
                  ++ sym)
            RK_GOT_PCREL34 -> case Map.lookup sym gotMapLink of
              Just slotOff -> do
                let (pref, suff) = wordsAt8 bytes off
                patch <- resolveGotPrefReloc pref suff
                  (fromIntegral off) (fromIntegral (gotLink + slotOff))
                Right (patchAt8 bytes off patch)
              Nothing ->
                Left ("emitPpc64Obj: GOT PC-relative must name a .got slot: "
                  ++ sym)
            RK_TOC16_HA ->
              Left "emitPpc64Obj: TOC16 has no slot in a shared object"
            RK_TOC16_LO_DS ->
              Left "emitPpc64Obj: TOC16 has no slot in a shared object"
            RK_TPREL16_HA ->
              Left "emitPpc64Obj: TPREL16 has no slot in a shared object"
            RK_TPREL16_LO ->
              Left "emitPpc64Obj: TPREL16 has no slot in a shared object"
            RK_GOT_TPREL16_DS ->
              Left "emitPpc64Obj: TPREL16 has no slot in a shared object"
            RK_REL24_NOTOC ->
              Left "emitPpc64Obj: NOTOC has no slot in a shared object"
            RK_TLSGD ->
              Left "emitPpc64Obj: TLSGD has no slot in a shared object"
            RK_GOT_TLSGD_HA ->
              Left "emitPpc64Obj: GOT_TLSGD has no slot in a shared object"
            RK_GOT_TLSGD_LO ->
              Left "emitPpc64Obj: GOT_TLSGD has no slot in a shared object"
            RK_GOT_TPREL_HA ->
              Left "emitPpc64Obj: GOT_TPREL has no slot in a shared object"
            RK_GOT_TPREL_LO_DS ->
              Left "emitPpc64Obj: GOT_TPREL has no slot in a shared object"
            RK_IRELATIVE ->
              Left "emitPpc64Obj: encoder cannot produce IRELATIVE"
            RK_JMP_SLOT ->
              Left "emitPpc64Obj: encoder cannot produce JMP_SLOT"
            RK_RELATIVE ->
              Left "emitPpc64Obj: encoder cannot produce RELATIVE"
        wordAt :: [Word8] -> Int -> Word32
        wordAt bs off =
          fromIntegral (bytesAt bs off 0)
            .|. (fromIntegral (bytesAt bs off 1) `shiftL` 8)
            .|. (fromIntegral (bytesAt bs off 2) `shiftL` 16)
            .|. (fromIntegral (bytesAt bs off 3) `shiftL` 24)
        wordsAt8 :: [Word8] -> Int -> (Word32, Word32)
        wordsAt8 bs off = (wordAt bs off, wordAt bs (off + 4))
        bytesAt :: [Word8] -> Int -> Int -> Word8
        bytesAt bs off k = case drop (off + k) bs of
          (b : _) -> b
          [] -> 0
        patchAt :: [Word8] -> Int -> [Word8] -> [Word8]
        patchAt bs off patch =
          take off bs ++ patch ++ drop (off + 4) bs
        patchAt8 :: [Word8] -> Int -> [Word8] -> [Word8]
        patchAt8 bs off patch =
          take off bs ++ patch ++ drop (off + 8) bs
    -- | One 16-byte @.plt@ stub: an emit-resolved PC-relative load of
    -- the slot address into @%r12@, then an indirect branch.
    stubFor :: Map.Map String Int -> Int -> Map.Map String Int -> String
      -> Either String [Word8]
    stubFor gotMapStub gotLink pltMapStub sym = do
      slotOff <- maybe
        (Left ("emitPpc64Obj: missing .got slot " ++ sym)) Right
        (Map.lookup sym gotMapStub)
      stubOff <- maybe
        (Left ("emitPpc64Obj: missing .plt stub " ++ sym)) Right
        (Map.lookup sym pltMapStub)
      enc <- maybe
        (Left ("emitPpc64Obj: unencodable plt stub " ++ sym)) Right
        (encodeProc [PPLD_PC r12 sym, PMTCTR r12, PBCTR])
      case enc of
        [(0, PRelocPref RK_PCREL34 _ pref suff)
         , (8, PWord mtctr), (12, PWord bctr)] -> do
          patch <- resolvePrefReloc pref suff
            (fromIntegral stubOff) (fromIntegral (gotLink + slotOff))
          if length patch /= 8
            then Left "emitPpc64Obj: bad plt stub patch"
            else Right ()
          Right (patch ++ mtctr ++ bctr)
        _ -> Left ("emitPpc64Obj: bad plt stub encoding " ++ sym)
    -- | @.got@ image: @GotRelative@ slots hold the link-base-0 @.text@
    -- offset, @GotJump@ and @GotIFunc@ slots hold zero; gaps stay
    -- zero-filled.
    buildGot :: Int -> [(String, Int, GotKind)] -> [Word8]
    buildGot size specs = goPatch (replicate size 0) specs
      where
        -- | Total strict GOT build replacing the former
        -- 'Data.List.foldl'' site; identical bytes on every input.
        goPatch :: [Word8] -> [(String, Int, GotKind)] -> [Word8]
        goPatch acc [] = acc
        goPatch acc (s : rest) =
          let acc' = patch acc s in acc' `seq` goPatch acc' rest
        patch acc (_, off, GotRelative v) =
          take off acc ++ le64 v ++ drop (off + 8) acc
        patch acc (_, _, GotJump _) = acc
        patch acc (_, _, GotIFunc _) = acc
        le64 :: Int -> [Word8]
        le64 v = [fromIntegral ((v `shiftR` (8 * k)) .&. 0xFF)
                 | k <- [0 :: Int .. 7]]
-- | Verify one 16-byte @.plt@ stub at file offset @pltOff + i * 16@:
-- an emit-resolved PC-relative load into @%r12@ (the cross-stub global
-- entry invariant) whose target is one of the @jmpOffs@ GOT slots,
-- then @MTCTR %r12@ and @BCTR@
-- (See Note [PowerPC64 dynamic shared objects] and Note [PowerPC64
-- ELFv2 dynamic PLT calls and TOC save] in Ppc64BinaryEncode).
-- | The accepted GOT offsets are indexed once per object into a
-- 'Set' (See Note [B3 Arch Elf Perf]).
checkPltStub :: B.ByteString -> Int -> Int -> Int -> Set.Set Int -> Int
  -> Either String ()
checkPltStub bs pltOff pltLink gotLink jmpOffs i = do
  let base = pltOff + i * 16
      site = pltLink + i * 16
  w0 <- getU32 bs base
  w1 <- getU32 bs (base + 4)
  w2 <- getU32 bs (base + 8)
  w3 <- getU32 bs (base + 12)
  if w0 `shiftR` 26 /= 1
    then Left "ppc64-elf: PLT stub without PC-relative prefix"
    else Right ()
  if (w0 `shiftR` 25) .&. 1 /= 1
    then Left "ppc64-elf: PLT stub without R bit"
    else Right ()
  if (w0 `shiftR` 20) .&. 0x1F /= 0
    then Left "ppc64-elf: PLT stub with reserved prefix bits"
    else Right ()
  if w1 `shiftR` 26 /= 58
    then Left "ppc64-elf: PLT stub without LD suffix"
    else Right ()
  if (w1 `shiftR` 21) .&. 31 /= 12
    then Left "ppc64-elf: PLT stub loads wrong register"
    else Right ()
  if w1 .&. 3 /= 0
    then Left "ppc64-elf: PLT stub with nonzero suffix XO"
    else Right ()
  if w2 /= 0x7D804BA6
    then Left "ppc64-elf: PLT stub without MTCTR"
    else Right ()
  if w3 /= 0x4E800420
    then Left "ppc64-elf: PLT stub without BCTR"
    else Right ()
  let hi20 = toInteger (w0 .&. 0xFFFFF)
      lo14 = toInteger ((w1 `shiftR` 2) .&. 0x3FFF)
      q = (hi20 `shiftL` 14) .|. lo14
      disp = if q >= 2 ^ (33 :: Integer)
        then (q - 2 ^ (34 :: Integer)) * 4
        else q * 4
      target = toInteger site + disp
  if target < 0 || target > toInteger (maxBound :: Int)
    then Left "ppc64-elf: PLT stub outside .got"
    else Right ()
  let t = fromInteger (target - toInteger gotLink) :: Int
  if Set.member t jmpOffs
    then Right ()
    else Left "ppc64-elf: PLT stub outside .got"

-- | Verify a nine-section IFUNC shared (@ET_DYN@) object
-- (See Note [PowerPC64 IFUNC shared objects]). Returns the verified
-- object, the @(name, st_other)@ pairs and the parsed @.rela.plt@
-- entries. Fails closed on short files, bad magic\/class\/data\/type\/
-- machine\/flags, missing sections, bad section linkage, zero or
-- miscounted @.rela.plt@ @sh_info@, non-@IRELATIVE@ @.rela.plt@
-- classes, nonzero @.rela.plt@ symbols, resolvers outside @.text@,
-- nonzero IFUNC file slots, dangling names, duplicate dynamic symbols,
-- @.got@ mismatches and malformed @.plt@ stubs.
verifyPpc64DynObjIFunc :: B.ByteString
  -> Either String (PpcDynObject, [(String, Word8)], [DynRela])
verifyPpc64DynObjIFunc bs = do
  if B.length bs < 64
    then Left "ppc64-elf: image too short"
    else Right ()
  if B.take 4 bs /= B.pack [0x7F, 0x45, 0x4C, 0x46]
    then Left "ppc64-elf: bad ELF magic"
    else Right ()
  if B.index bs 4 /= 2
    then Left "ppc64-elf: not ELFCLASS64"
    else Right ()
  if B.index bs 5 /= 1
    then Left "ppc64-elf: not little-endian (ELFDATA2LSB)"
    else Right ()
  if B.index bs 6 /= 1
    then Left "ppc64-elf: bad EI_VERSION"
    else Right ()
  eType <- getU16 bs 16
  if eType /= 3
    then Left "ppc64-elf: not ET_DYN"
    else Right ()
  machine <- getU16 bs 18
  if machine /= 21
    then Left "ppc64-elf: not EM_PPC64"
    else Right ()
  eFlags <- getU32 bs 48
  if eFlags /= 2
    then Left "ppc64-elf: bad e_flags (want EF_PPC64_ABI)"
    else Right ()
  shoff64 <- getU64 bs 40
  shentsize <- getU16 bs 58
  shnum <- getU16 bs 60
  shstrndx <- getU16 bs 62
  if shentsize /= 64
    then Left "ppc64-elf: bad shentsize"
    else Right ()
  if shnum /= 9
    then Left "ppc64-elf: bad shnum (want 9)"
    else Right ()
  if shstrndx /= 8
    then Left "ppc64-elf: bad shstrndx (want 8)"
    else Right ()
  if toInteger shoff64 > toInteger (maxBound :: Int)
    then Left "ppc64-elf: shoff overflow"
    else Right ()
  let shoff = fromIntegral shoff64 :: Int
  if shoff < 0 || shoff + 9 * 64 > B.length bs
    then Left "ppc64-elf: section headers outside file"
    else Right ()
  shdrs <- mapM (getShdr bs shoff) [0 .. 8]
  let shAt i = case drop i shdrs of
        (h : _) -> h
        [] -> Shdr 0 0 0 0 0 0 0
      textSh = shAt 1
      gotSh = shAt 2
      pltSh = shAt 3
      relaSh = shAt 4
      relaPltSh = shAt 5
      symSh = shAt 6
      strSh = shAt 7
  if shType textSh /= 1 || shType gotSh /= 1 || shType pltSh /= 1
    || shType relaSh /= 4 || shType relaPltSh /= 4
    || shType symSh /= 11 || shType strSh /= 3
    then Left "ppc64-elf: bad section types"
    else Right ()
  if shLink relaSh /= 6 || shInfo relaSh /= 0
    then Left "ppc64-elf: bad .rela.dyn linkage"
    else Right ()
  if shLink relaPltSh /= 6
    then Left "ppc64-elf: bad .rela.plt linkage"
    else Right ()
  let nPlt = fromIntegral (shInfo relaPltSh) :: Int
  if nPlt == 0
    then Left "ppc64-elf: empty .rela.plt"
    else Right ()
  if shSize relaPltSh /= nPlt * 24
    then Left "ppc64-elf: bad .rela.plt size"
    else Right ()
  if shLink symSh /= 7 || shInfo symSh /= 1
    then Left "ppc64-elf: bad .dynsym linkage"
    else Right ()
  textName <- getName bs (shOff (shAt 8)) (fromIntegral (shName textSh))
  gotName <- getName bs (shOff (shAt 8)) (fromIntegral (shName gotSh))
  pltName <- getName bs (shOff (shAt 8)) (fromIntegral (shName pltSh))
  relaName <- getName bs (shOff (shAt 8)) (fromIntegral (shName relaSh))
  relaPltName <- getName bs (shOff (shAt 8)) (fromIntegral (shName relaPltSh))
  symName <- getName bs (shOff (shAt 8)) (fromIntegral (shName symSh))
  strName <- getName bs (shOff (shAt 8)) (fromIntegral (shName strSh))
  if textName /= ".text" || gotName /= ".got" || pltName /= ".plt"
    || relaName /= ".rela.dyn" || relaPltName /= ".rela.plt"
    || symName /= ".dynsym" || strName /= ".dynstr"
    then Left "ppc64-elf: bad section names"
    else Right ()
  textAddr <- getU64 bs (shoff + 1 * 64 + 16)
  gotAddr <- getU64 bs (shoff + 2 * 64 + 16)
  pltAddr <- getU64 bs (shoff + 3 * 64 + 16)
  relaAddr <- getU64 bs (shoff + 4 * 64 + 16)
  relaPltAddr <- getU64 bs (shoff + 5 * 64 + 16)
  symAddr <- getU64 bs (shoff + 6 * 64 + 16)
  strAddr <- getU64 bs (shoff + 7 * 64 + 16)
  shstrAddr <- getU64 bs (shoff + 8 * 64 + 16)
  if textAddr /= 0
    then Left "ppc64-elf: bad .text address"
    else Right ()
  if gotAddr /= fromIntegral (shOff gotSh - 64)
    || pltAddr /= fromIntegral (shOff pltSh - 64)
    || relaAddr /= fromIntegral (shOff relaSh - 64)
    || relaPltAddr /= fromIntegral (shOff relaPltSh - 64)
    || symAddr /= fromIntegral (shOff symSh - 64)
    || strAddr /= fromIntegral (shOff strSh - 64)
    then Left "ppc64-elf: bad link-base-0 address"
    else Right ()
  if shstrAddr /= 0
    then Left "ppc64-elf: bad .shstrtab address"
    else Right ()
  if shSize textSh == 0 || shSize textSh `mod` 4 /= 0
    then Left "ppc64-elf: bad .text size"
    else Right ()
  if shSize gotSh == 0 || shSize gotSh `mod` 8 /= 0
    then Left "ppc64-elf: bad .got size"
    else Right ()
  if shOff gotSh `mod` 8 /= 0
    then Left "ppc64-elf: unaligned .got"
    else Right ()
  if shSize pltSh == 0 || shSize pltSh `mod` 16 /= 0
    then Left "ppc64-elf: bad .plt size"
    else Right ()
  if shSize relaSh `mod` 24 /= 0
    then Left "ppc64-elf: bad .rela.dyn size"
    else Right ()
  if shSize symSh `mod` 24 /= 0 || shSize symSh < 48
    then Left "ppc64-elf: bad .dynsym size"
    else Right ()
  textBytes <- sliceBs (shOff textSh) (shSize textSh)
  gotBytes <- sliceBs (shOff gotSh) (shSize gotSh)
  pltBytes <- sliceBs (shOff pltSh) (shSize pltSh)
  let gotLink = shOff gotSh - 64
      pltLink = shOff pltSh - 64
  (funcDefs, impNames, symNames) <- parseDynSyms
    (shOff symSh) (shSize symSh) (shOff strSh) (shSize strSh)
    (shSize textSh)
  relas <- parseDynRelas
    (shOff relaSh) (shSize relaSh) symNames gotLink (shSize gotSh)
    [v | (_, v, _, _) <- funcDefs]
  pltRelas <- parsePltRelas
    (shOff relaPltSh) (shSize relaPltSh) (shOff gotSh) gotLink
    (shSize gotSh) (shSize textSh)
  let expectedGot = goApply (replicate (shSize gotSh) 0) relas
  if B.pack expectedGot /= gotBytes
    then Left "ppc64-elf: bad .got contents"
    else Right ()
  let jmpOffs = [off | DynRela off RK_JMP_SLOT _ _ <- relas]
      ifuncOffs = [off | DynRela off RK_IRELATIVE _ _ <- pltRelas]
      nStubs = shSize pltSh `div` 16
  mapM_ (checkPltStub bs (shOff pltSh) pltLink gotLink
    (Set.fromList (jmpOffs ++ ifuncOffs))) [0 .. nStubs - 1]
  Right (PpcDynObject (B.unpack textBytes)
    [(n, fromIntegral v, fromIntegral s) | (n, v, s, _) <- funcDefs]
    gotLink (B.unpack gotBytes) pltLink (B.unpack pltBytes) relas
    [(n, v) | (n, v, _, _) <- funcDefs] impNames
    , [(n, o) | (n, _, _, o) <- funcDefs]
    , pltRelas)
  where
    sliceBs off size = do
      if off < 0 || size < 0 || off + size > B.length bs
        then Left "ppc64-elf: section outside file"
        else Right (B.take size (B.drop off bs))
    -- | Parsed dynamic symbols: defined @(name, value, size, other)@,
    -- import names and the @(index, name)@ table for relocation
    -- resolution.
    parseDynSyms symOff symSize strTabOff strTabSize textSize = do
      syms <- go 0 Set.empty []
      let funcDefs = [(n, v, s, o)
                     | (_, n, v, s, t, x, o) <- syms, t == 2, x == 1]
          impNames = [n | (_, n, _, _, t, x, _) <- syms, t == 2, x == 0]
          symNames = [(i, n) | (i, n, _, _, _, _, _) <- syms]
      Right (funcDefs, impNames, symNames)
      where
        nSyms = symSize `div` 24
        go i seenNames acc
          | i >= nSyms = Right (reverse acc)
          | otherwise = do
              let base = symOff + i * 24
              nameOff <- getU32 bs base
              info <- byteAt (base + 4)
              other <- byteAt (base + 5)
              shndx <- getU16 bs (base + 6)
              value <- getU64 bs (base + 8)
              size <- getU64 bs (base + 16)
              name <- if i == 0
                then Right ""
                else getName bs strTabOff (fromIntegral nameOff)
              let bind = info `shiftR` 4
                  typ = info .&. 0xF
              if i == 0
                then go (i + 1) seenNames acc
                else do
                  if toInteger nameOff >= toInteger strTabSize
                    then Left "ppc64-elf: symbol name outside dynstr"
                    else Right ()
                  if bind /= 1
                    then Left "ppc64-elf: dynamic symbol not GLOBAL"
                    else Right ()
                  if typ /= 2
                    then Left "ppc64-elf: bad dynamic symbol type"
                    else Right ()
                  if shndx == 1
                    then do
                      if toInteger value + toInteger size
                        > toInteger textSize
                        then Left
                          ("ppc64-elf: symbol outside .text: " ++ name)
                        else Right ()
                      case stOtherLocalEntry other of
                        Just _ -> Right ()
                        Nothing -> Left
                          ("ppc64-elf: reserved local-entry value: " ++ name)
                    else if shndx == 0
                      then do
                        if value /= 0 || size /= 0
                          then Left "ppc64-elf: UNDEF symbol must be empty"
                          else Right ()
                        if other /= 0
                          then Left "ppc64-elf: UNDEF symbol with local entry"
                          else Right ()
                      else Left "ppc64-elf: bad dynamic symbol section"
                  if Set.member name seenNames
                    then Left "ppc64-elf: duplicate dynamic symbol"
                    else Right ()
                  go (i + 1) (Set.insert name seenNames)
                    ((i, name, value, size, typ, shndx, other) : acc)
        byteAt p
          | p < 0 || p >= B.length bs = Left "ppc64-elf: out of bounds (u8)"
          | otherwise = Right (B.index bs p)
    -- | Parsed @.rela.dyn@ relocations: 8-aligned slots naming exactly
    -- one entry; @RELATIVE@ entries carry symbol zero and a
    -- defined-function addend, @JMP_SLOT@ entries a dynamic symbol and
    -- zero addend.
    parseDynRelas relaOff relaSize symNames gotLink gotSize defVals =
      go 0 Set.empty []
      where
        -- Symbol/addend indexes built once per parse
        -- (See Note [B3 Arch Elf Perf]).
        symMapDyn = Map.fromList symNames
        defSetDyn = Set.fromList defVals
        nRelas = relaSize `div` 24
        go i seenSlots acc
          | i >= nRelas = Right (reverse acc)
          | otherwise = do
              let base = relaOff + i * 24
              off64 <- getU64 bs base
              info <- getU64 bs (base + 8)
              addend <- getU64 bs (base + 16)
              let symIdx = fromIntegral (info `shiftR` 32) :: Int
                  typ = fromIntegral (info .&. 0xFFFFFFFF) :: Word32
              if toInteger off64 > toInteger (maxBound :: Int)
                then Left "ppc64-elf: rela offset overflow"
                else Right ()
              let off = fromIntegral off64 :: Int
                  slot = off - gotLink
              if slot `mod` 8 /= 0
                then Left "ppc64-elf: dynamic slot unaligned"
                else Right ()
              if slot < 0 || slot + 8 > gotSize
                then Left "ppc64-elf: dynamic slot outside .got"
                else Right ()
              kind <- classifyDyn typ
              name <- case kind of
                RK_RELATIVE ->
                  if symIdx == 0
                    then Right ""
                    else Left "ppc64-elf: RELATIVE rela with nonzero symbol"
                RK_JMP_SLOT -> case Map.lookup symIdx symMapDyn of
                  Just n -> Right n
                  Nothing -> Left "ppc64-elf: JMP_SLOT symbol out of range"
                _ -> Left "ppc64-elf: unknown dynamic rela type"
              case kind of
                RK_RELATIVE ->
                  if Set.member addend defSetDyn
                    then Right ()
                    else Left
                      "ppc64-elf: RELATIVE addend is not a defined function"
                RK_JMP_SLOT ->
                  if addend == 0
                    then Right ()
                    else Left "ppc64-elf: JMP_SLOT rela with nonzero addend"
                _ -> Left "ppc64-elf: unknown dynamic rela type"
              if Set.member slot seenSlots
                then Left "ppc64-elf: duplicate dynamic slot"
                else Right ()
              go (i + 1) (Set.insert slot seenSlots)
                (DynRela slot kind name addend : acc)
    -- | The two @.rela.dyn@ relocation classes; static classes never
    -- appear there (See Note [PowerPC64 dynamic JMP_SLOT/RELATIVE
    -- relocations] in Ppc64BinaryEncode).
    classifyDyn :: Word32 -> Either String PRelocKind
    classifyDyn typ
      | typ == 21 = Right RK_JMP_SLOT
      | typ == 22 = Right RK_RELATIVE
      | otherwise = Left "ppc64-elf: unknown dynamic rela type"
    -- | Parsed @.rela.plt@ relocations: 8-aligned @.got@ slots carrying
    -- exactly one @R_PPC64_IRELATIVE@ entry with symbol zero and a
    -- link-base-0 resolver addend inside @.text@
    -- (See Note [PowerPC64 ELFv2 GNU IFUNC resolvers] in
    -- Ppc64BinaryEncode).
    parsePltRelas relaOff relaSize gotOff gotLink gotSize textSize = go 0 []
      where
        nRelas = relaSize `div` 24
        go i acc
          | i >= nRelas = Right (reverse acc)
          | otherwise = do
              let base = relaOff + i * 24
              off64 <- getU64 bs base
              info <- getU64 bs (base + 8)
              addend <- getU64 bs (base + 16)
              let symIdx = fromIntegral (info `shiftR` 32) :: Int
                  typ = fromIntegral (info .&. 0xFFFFFFFF) :: Word32
              if toInteger off64 > toInteger (maxBound :: Int)
                then Left "ppc64-elf: rela.plt offset overflow"
                else Right ()
              let off = fromIntegral off64 :: Int
                  slot = off - gotLink
              if slot `mod` 8 /= 0
                then Left "ppc64-elf: rela.plt slot unaligned"
                else Right ()
              if slot < 0 || slot + 8 > gotSize
                then Left "ppc64-elf: rela.plt slot outside .got"
                else Right ()
              if typ /= 248
                then Left "ppc64-elf: rela.plt without IRELATIVE"
                else Right ()
              if symIdx /= 0
                then Left "ppc64-elf: rela.plt with nonzero symbol"
                else Right ()
              checkIfuncResolver addend (fromIntegral textSize)
              word0 <- getU64 bs (gotOff + slot)
              if word0 /= 0
                then Left "ppc64-elf: IFUNC slot not zero"
                else Right ()
              if any (\(DynRela o _ _ _) -> o == slot) acc
                then Left "ppc64-elf: duplicate IFUNC slot"
                else Right ()
              go (i + 1) (DynRela slot RK_IRELATIVE "" addend : acc)
    -- | Rebuild the expected @.got@ image from the relocations:
    -- @RELATIVE@ slots hold their link-base-0 addend, every other slot
    -- (including @JMP_SLOT@ and @IFUNC@ slots) stays zero in the file.
    applyGot :: [Word8] -> DynRela -> [Word8]
    applyGot acc (DynRela off RK_RELATIVE _ addend) =
      take off acc ++ le64w addend ++ drop (off + 8) acc
    applyGot acc (DynRela _ RK_JMP_SLOT _ _) = acc
    applyGot acc (DynRela _ RK_IRELATIVE _ _) = acc
    applyGot acc (DynRela _ _ _ _) = acc
    -- | Total strict GOT census replacing the former
    -- 'Data.List.foldl'' site; identical bytes on every input.
    goApply :: [Word8] -> [DynRela] -> [Word8]
    goApply acc [] = acc
    goApply acc (r : rest) =
      let acc' = applyGot acc r in acc' `seq` goApply acc' rest
    -- | Little-endian bytes of a 64-bit word.
    le64w :: Word64 -> [Word8]
    le64w v = [fromIntegral ((v `shiftR` (8 * k)) .&. 0xFF)
              | k <- [0 :: Int .. 7]]

-- | A verified TLS executable: raw @.text@, the @.tdata@ thread-local
-- image with its absolute address and the @PT_TLS@ flags
-- (See Note [PowerPC64 TLS executable images]).
data PpcExecObject = PpcExecObject
  { pxoText :: ![Word8]
  , pxoTls :: ![Word8]
  , pxoTlsAddr :: !Word64
  , pxoTlsFlags :: !Word32
  } deriving (Eq, Show)

-- | Emit a minimal TLS executable (@ET_EXEC@) with @PT_LOAD@ and
-- @PT_TLS@ program headers (See Note [PowerPC64 TLS executable
-- images]). All relocations resolve at emit time: branches against the
-- absolute @textVA@ image, TOC-relative GOT sequences against
-- @tocBase@, thread-pointer sequences against @tpBase@. No relocation
-- section remains. No timestamps: output is a pure function of the
-- inputs.
emitPpc64ExecTLS
  :: [(String, [PpcInstr])]
  -> [(String, Word64)]
  -> Word64
  -> Word64
  -> Word64
  -> Word64
  -> Int
  -> Either String B.ByteString
emitPpc64ExecTLS funcs absSyms tocBase tpBase textVA tlsVA tlsSize = do
  (text, funcExts, branchRelas) <- assembleText funcs
  let textLen = length text
  checkTlsSlotAlign ".tdata" tlsSize
  if tlsSize <= 0
    then Left "emitPpc64Obj: empty .tdata"
    else Right ()
  textBytes <- linkExec textVA tocBase tpBase funcs funcExts text branchRelas
  let tlsBytes = replicate tlsSize 0
      strtab = buildExecShstrtab
      offPhdr = 64
      offText = offPhdr + 2 * 56
      offTls = alignUp (offText + textLen) 8
      offShstr = alignUp (offTls + tlsSize) 8
      offShdr = alignUp (offShstr + B.length strtab) 8
      hdr = mconcat
        [ BB.byteString (B.pack
            [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0])
        , BB.byteString (B.replicate 8 0)
        , w16 2 -- e_type ET_EXEC
        , w16 21 -- e_machine EM_PPC64
        , w32 1 -- e_version
        , w64 textVA -- e_entry (first .text byte)
        , w64 (fromIntegral offPhdr) -- e_phoff
        , w64 (fromIntegral offShdr) -- e_shoff
        , w32 2 -- e_flags EF_PPC64_ABI
        , w16 64 -- e_ehsize
        , w16 56 -- e_phentsize
        , w16 2 -- e_phnum
        , w16 64 -- e_shentsize
        , w16 4 -- e_shnum
        , w16 3 -- e_shstrndx
        ]
      phdrLoad = phent 1 5 (fromIntegral offText) textVA
        (fromIntegral textLen) 16
      phdrTls = phent 7 4 (fromIntegral offTls) tlsVA
        (fromIntegral tlsSize) 8
      padTo n bs = bs `B.append` B.replicate (n - B.length bs) 0
      body0 = BL.toStrict (BB.toLazyByteString hdr)
      body1 = padTo offPhdr body0
        `B.append` BL.toStrict (BB.toLazyByteString (phdrLoad <> phdrTls))
      body2 = padTo offText body1 `B.append` B.pack textBytes
      body3 = padTo offTls body2 `B.append` B.pack tlsBytes
      body4 = padTo offShstr body3 `B.append` strtab
      body5 = padTo offShdr body4
      shdr = mconcat
        [ shent 0 0 0 0 0 0 0 0 0 0
        , shent (shNameOff strtab ".text") 1 6
            textVA (fromIntegral offText)
            (fromIntegral textLen) 0 0 16 0
        , shent (shNameOff strtab ".tdata") 1 3
            tlsVA (fromIntegral offTls)
            (fromIntegral tlsSize) 0 0 8 0
        , shent (shNameOff strtab ".shstrtab") 3 0
            0 (fromIntegral offShstr)
            (fromIntegral (B.length strtab)) 0 0 1 0
        ]
  if B.length body5 /= offShdr
    then Left "emitPpc64Obj: layout size mismatch"
    else Right ()
  Right (body5 `B.append` BL.toStrict (BB.toLazyByteString shdr))
  where
    -- | One @Elf64_Phdr@ (all little-endian); @p_paddr@ repeats
    -- @p_vaddr@ and @p_memsz@ repeats @p_filesz@.
    phent :: Word32 -> Word32 -> Word64 -> Word64 -> Word64 -> Word64
      -> BB.Builder
    phent typ flags off addr filesz algn = mconcat
      [ w32 typ, w32 flags, w64 off, w64 addr, w64 addr, w64 filesz
      , w64 filesz, w64 algn
      ]
    -- | Patch every relocation against the absolute image: branches at
    -- @textVA@, TOC-relative GOT sequences at @tocBase@,
    -- thread-pointer sequences at @tpBase@. Dangling symbols and
    -- dynamic classes fail closed.
    linkExec :: Word64 -> Word64 -> Word64 -> [(String, [PpcInstr])]
      -> [(String, Int, Int)] -> [Word8]
      -> [(String, Int, PRelocKind, String)] -> Either String [Word8]
    linkExec base toc tp fns exts textBytes relas =
      goSteps (Right textBytes) relas
      where
        -- | Total strict link walk replacing the former
        -- 'Data.List.foldl'' site; identical bytes on every input.
        goSteps :: Either String [Word8]
                -> [(String, Int, PRelocKind, String)]
                -> Either String [Word8]
        goSteps acc [] = acc
        goSteps acc (r : rest) =
          let acc' = step acc r in acc' `seq` goSteps acc' rest
        -- One label index, function map and function set per link:
        -- first occurrence wins in every index, exactly like the old
        -- linear scans (See Note [B3 Arch Elf Perf]).
        funcMap = Map.fromListWith (\_ old -> old) fns
        labelMap :: Map.Map String Word64
        labelMap = Map.fromListWith (\_ old -> old)
          [(l, base + fromIntegral (foff + loff))
          | (fname, foff, _) <- exts
          , (l, loff) <- case Map.lookup fname funcMap of
              Just is -> collectLabels is
              Nothing -> []]
        extSet = Set.fromList [n | (n, _, _) <- exts]
        absMap = Map.fromListWith (\_ old -> old) absSyms
        look sym = case (Map.lookup sym labelMap, Map.lookup sym absMap) of
          (Just a, _) -> Right a
          (Nothing, Just a) -> Right a
          (Nothing, Nothing) ->
            Left ("emitPpc64Obj: undefined symbol " ++ sym)
        step acc (fname, off, kind, sym) = do
          if Set.member fname extSet
            then Right ()
            else Left ("emitPpc64Obj: unknown function " ++ fname)
          bytes <- acc
          let site = base + fromIntegral off
          target <- look sym
          case kind of
            RK_REL24 -> do
              patch <- resolveReloc kind (wordAt bytes off) site target
              Right (patchAt bytes off patch)
            RK_REL24_NOTOC -> do
              patch <- resolveReloc kind (wordAt bytes off) site target
              Right (patchAt bytes off patch)
            RK_TLSGD -> do
              patch <- resolveReloc kind (wordAt bytes off) site target
              Right (patchAt bytes off patch)
            RK_TOC16_HA -> do
              patch <- resolveReloc kind (wordAt bytes off) toc target
              Right (patchAt bytes off patch)
            RK_TOC16_LO_DS -> do
              patch <- resolveReloc kind (wordAt bytes off) toc target
              Right (patchAt bytes off patch)
            RK_GOT_TLSGD_HA -> do
              patch <- resolveReloc kind (wordAt bytes off) toc target
              Right (patchAt bytes off patch)
            RK_GOT_TLSGD_LO -> do
              patch <- resolveReloc kind (wordAt bytes off) toc target
              Right (patchAt bytes off patch)
            RK_GOT_TPREL_HA -> do
              patch <- resolveReloc kind (wordAt bytes off) toc target
              Right (patchAt bytes off patch)
            RK_GOT_TPREL_LO_DS -> do
              patch <- resolveReloc kind (wordAt bytes off) toc target
              Right (patchAt bytes off patch)
            RK_TPREL16_HA -> do
              patch <- resolveReloc kind (wordAt bytes off) tp target
              Right (patchAt bytes off patch)
            RK_TPREL16_LO -> do
              patch <- resolveReloc kind (wordAt bytes off) tp target
              Right (patchAt bytes off patch)
            RK_GOT_TPREL16_DS -> do
              patch <- resolveReloc kind (wordAt bytes off) tp target
              Right (patchAt bytes off patch)
            RK_PCREL34 -> do
              let (pref, suff) = wordsAt8 bytes off
              patch <- resolvePrefReloc pref suff site target
              Right (patchAt8 bytes off patch)
            RK_GOT_PCREL34 -> do
              let (pref, suff) = wordsAt8 bytes off
              patch <- resolveGotPrefReloc pref suff site target
              Right (patchAt8 bytes off patch)
            RK_JMP_SLOT ->
              Left "emitPpc64Obj: dynamic relocation in static image"
            RK_RELATIVE ->
              Left "emitPpc64Obj: dynamic relocation in static image"
            RK_IRELATIVE ->
              Left "emitPpc64Obj: dynamic relocation in static image"
        wordAt :: [Word8] -> Int -> Word32
        wordAt bs off =
          fromIntegral (bytesAt bs off 0)
            .|. (fromIntegral (bytesAt bs off 1) `shiftL` 8)
            .|. (fromIntegral (bytesAt bs off 2) `shiftL` 16)
            .|. (fromIntegral (bytesAt bs off 3) `shiftL` 24)
        wordsAt8 :: [Word8] -> Int -> (Word32, Word32)
        wordsAt8 bs off = (wordAt bs off, wordAt bs (off + 4))
        bytesAt :: [Word8] -> Int -> Int -> Word8
        bytesAt bs off k = case drop (off + k) bs of
          (b : _) -> b
          [] -> 0
        patchAt :: [Word8] -> Int -> [Word8] -> [Word8]
        patchAt bs off patch =
          take off bs ++ patch ++ drop (off + 4) bs
        patchAt8 :: [Word8] -> Int -> [Word8] -> [Word8]
        patchAt8 bs off patch =
          take off bs ++ patch ++ drop (off + 8) bs

-- | @.shstrtab@ for TLS executables.
buildExecShstrtab :: B.ByteString
buildExecShstrtab = B.pack (0 : concatMap sectionName
  [".text", ".tdata", ".shstrtab"])
  where
    sectionName s = map (fromIntegral . fromEnum) s ++ [0]

-- | Verify a minimal TLS executable (@ET_EXEC@) with @PT_LOAD@ and
-- @PT_TLS@ program headers (See Note [PowerPC64 TLS executable
-- images]). Fails closed on short files, bad magic\/class\/data\/type\/
-- machine\/flags, missing or overlapping program headers, bad @PT_TLS@
-- flags\/size\/alignment and missing sections.
verifyPpc64ExecTLS :: B.ByteString -> Either String PpcExecObject
verifyPpc64ExecTLS bs = do
  if B.length bs < 64
    then Left "ppc64-elf: image too short"
    else Right ()
  if B.take 4 bs /= B.pack [0x7F, 0x45, 0x4C, 0x46]
    then Left "ppc64-elf: bad ELF magic"
    else Right ()
  if B.index bs 4 /= 2
    then Left "ppc64-elf: not ELFCLASS64"
    else Right ()
  if B.index bs 5 /= 1
    then Left "ppc64-elf: not little-endian (ELFDATA2LSB)"
    else Right ()
  if B.index bs 6 /= 1
    then Left "ppc64-elf: bad EI_VERSION"
    else Right ()
  eType <- getU16 bs 16
  if eType /= 2
    then Left "ppc64-elf: not ET_EXEC"
    else Right ()
  machine <- getU16 bs 18
  if machine /= 21
    then Left "ppc64-elf: not EM_PPC64"
    else Right ()
  eFlags <- getU32 bs 48
  if eFlags /= 2
    then Left "ppc64-elf: bad e_flags (want EF_PPC64_ABI)"
    else Right ()
  phoff64 <- getU64 bs 32
  shoff64 <- getU64 bs 40
  phentsize <- getU16 bs 54
  phnum <- getU16 bs 56
  shentsize <- getU16 bs 58
  shnum <- getU16 bs 60
  shstrndx <- getU16 bs 62
  if phentsize /= 56
    then Left "ppc64-elf: bad phentsize"
    else Right ()
  if phnum /= 2
    then Left "ppc64-elf: bad phnum (want 2)"
    else Right ()
  if shentsize /= 64
    then Left "ppc64-elf: bad shentsize"
    else Right ()
  if shnum /= 4
    then Left "ppc64-elf: bad shnum (want 4)"
    else Right ()
  if shstrndx /= 3
    then Left "ppc64-elf: bad shstrndx (want 3)"
    else Right ()
  if toInteger phoff64 > toInteger (maxBound :: Int)
    || toInteger shoff64 > toInteger (maxBound :: Int)
    then Left "ppc64-elf: header offset overflow"
    else Right ()
  let phoff = fromIntegral phoff64 :: Int
      shoff = fromIntegral shoff64 :: Int
  if phoff < 0 || phoff + 2 * 56 > B.length bs
    then Left "ppc64-elf: program headers outside file"
    else Right ()
  if shoff < 0 || shoff + 4 * 64 > B.length bs
    then Left "ppc64-elf: section headers outside file"
    else Right ()
  (loadOff, loadAddr, loadSize, loadFlags) <- getPhdr bs phoff 1
  (tlsOff, tlsAddr, tlsSize, tlsFlags) <- getPhdr bs phoff 7
  if loadFlags /= 5
    then Left "ppc64-elf: bad PT_LOAD flags"
    else Right ()
  if tlsFlags /= 4
    then Left "ppc64-elf: bad PT_TLS flags"
    else Right ()
  if tlsSize <= 0
    then Left "ppc64-elf: empty PT_TLS"
    else Right ()
  if tlsSize `mod` 8 /= 0
    then Left "ppc64-elf: misaligned PT_TLS"
    else Right ()
  if loadOff < 0 || loadSize <= 0
    || loadOff + loadSize > B.length bs
    then Left "ppc64-elf: PT_LOAD outside file"
    else Right ()
  if tlsOff < 0 || tlsOff + tlsSize > B.length bs
    then Left "ppc64-elf: PT_TLS outside file"
    else Right ()
  if rangesOverlap loadOff loadSize tlsOff tlsSize
    then Left "ppc64-elf: overlapping PT_TLS"
    else Right ()
  shdrs <- mapM (getShdr bs shoff) [0 .. 3]
  let shAt i = case drop i shdrs of
        (h : _) -> h
        [] -> Shdr 0 0 0 0 0 0 0
      textSh = shAt 1
      tdataSh = shAt 2
  if shType textSh /= 1 || shType tdataSh /= 1
    then Left "ppc64-elf: bad section types"
    else Right ()
  textName <- getName bs (shOff (shAt 3)) (fromIntegral (shName textSh))
  tdataName <- getName bs (shOff (shAt 3)) (fromIntegral (shName tdataSh))
  if textName /= ".text" || tdataName /= ".tdata"
    then Left "ppc64-elf: bad section names"
    else Right ()
  textAddr <- getU64 bs (shoff + 1 * 64 + 16)
  tdataAddr <- getU64 bs (shoff + 2 * 64 + 16)
  if textAddr /= loadAddr
    || shOff textSh /= loadOff
    || shSize textSh /= loadSize
    then Left "ppc64-elf: .text outside PT_LOAD"
    else Right ()
  if tdataAddr /= tlsAddr
    || shOff tdataSh /= tlsOff
    || shSize tdataSh /= tlsSize
    then Left "ppc64-elf: .tdata outside PT_TLS"
    else Right ()
  if shSize textSh == 0 || shSize textSh `mod` 4 /= 0
    then Left "ppc64-elf: bad .text size"
    else Right ()
  textBytes <- sliceBs (shOff textSh) (shSize textSh)
  tlsBytes <- sliceBs (shOff tdataSh) (shSize tdataSh)
  Right (PpcExecObject (B.unpack textBytes) (B.unpack tlsBytes)
    tlsAddr tlsFlags)
  where
    -- | Read the program header with the given @p_type@: @(offset,
    -- vaddr, filesz, flags)@. Fails closed when absent.
    getPhdr :: B.ByteString -> Int -> Word32
      -> Either String (Int, Word64, Int, Word32)
    getPhdr image base want = go 0
      where
        go :: Int -> Either String (Int, Word64, Int, Word32)
        go i
          | i >= 2 = Left "ppc64-elf: missing program header"
          | otherwise = do
              let at = base + i * 56
              typ <- getU32 image at
              flags <- getU32 image (at + 4)
              off64 <- getU64 image (at + 8)
              addr <- getU64 image (at + 16)
              filesz64 <- getU64 image (at + 32)
              if toInteger off64 > toInteger (maxBound :: Int)
                || toInteger filesz64 > toInteger (maxBound :: Int)
                then Left "ppc64-elf: program header overflow"
                else Right ()
              if typ == want
                then Right (fromIntegral off64, addr,
                  fromIntegral filesz64, flags)
                else go (i + 1)
    -- | 'True' when the half-open file ranges overlap.
    rangesOverlap :: Int -> Int -> Int -> Int -> Bool
    rangesOverlap a alen b blen =
      max a b < min (a + alen) (b + blen)
    sliceBs off size = do
      if off < 0 || size < 0 || off + size > B.length bs
        then Left "ppc64-elf: section outside file"
        else Right (B.take size (B.drop off bs))
