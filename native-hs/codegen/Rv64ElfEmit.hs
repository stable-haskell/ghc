-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic ELF64 PIE (@ET_DYN@, @EM_RISCV@) emitter for linked Rv64 atoms.
--
-- Layout (no timestamps): ELF header plus four program headers (@PT_LOAD@ RX
-- @.text@, @PT_LOAD@ R covering @.rodata@ through @.dynamic@, @PT_LOAD@ RW
-- covering @.got@, @PT_DYNAMIC@), then @.text@, @.rodata@ (empty),
-- @.rodata.ghc_info@ (cold bytes verbatim), @.got@, @.rela.dyn@, @.dynamic@,
-- @.symtab@, @.strtab@, @.shstrtab@. @Rv64Jal@ sites take the J-type byte
-- distance (range-checked against @+/-\1 MB@); @Rv64GotAuipc@\/@Rv64GotLd@
-- pairs load through the addressed GOT slot, while
-- @Rv64GotAuipc@\/@Rv64GotAddi@ pairs materialize the addressed slot
-- VMA itself, both with the RISC-V @%hi@\/@%lo@ split.
-- Self-contained: only @base@, @bytestring@, @containers@ plus the
-- assumed 'MstgToRv64Atoms' interface.
module Rv64ElfEmit
  ( elfLinkBase
  , emitRv64Elf
  , elfTextRange
  , elfGotSlot
  , rv64GotBase
  ) where

import MstgToRv64Atoms (CompiledRv64 (..), Rv64Atom (..), Rv64Fixup (..), Rv64FixupKind (..), rv64LinkReachable)
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Control.Monad (foldM, unless)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word32, Word64)

-- Note [B3 Arch Elf Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 replaces quadratic list scans in the Arm32\/Rv64\/Ppc64\/
-- S390x\/X86_64 ELF and direct-compiler driver modules with strict
-- indexed structures and single-pass folds, keeping every emitted byte
-- and every refusal diagnostic identical:
--
-- * @(++)@-accumulation becomes difference lists or @Builder@
--   single-pass framing;
-- * @nub@\/@elem@\/per-symbol @lookup@ scans become strict @Map@\/@Set@
--   indexes built once per emission;
-- * repeated section\/reloc traversals become one strict fold producing
--   every accumulator together.
--
-- Determinism is untouched: indexes only accelerate lookups, never
-- reorder output. In this module GOT slots resolve through one indexed
-- slot 'Map' per image (replacing the linear 'lookupIndex' scan per
-- fixup), LO12 pairing consults one per-atom AUIPC-offset index
-- (replacing the per-LO12 scan over all fixups), registry-fixup
-- coverage uses a strict offset 'Set', and 'buildBlob' frames with one
-- 'BB.Builder' pass. See Note [B3 Arch Elf Perf].

-- | Canonical link base (the kernel slides @ET_DYN@ images).
elfLinkBase :: Word64
elfLinkBase = 0x400000

-- | RISC-V ELF machine code.
emRiscv :: Word32
emRiscv = 243

-- | @R_RISCV_RELATIVE@ relocation type.
rRiscvRelative :: Word64
rRiscvRelative = 3

-- | Round @n@ up to a multiple of @a@ (@a@ must be positive).
alignUp :: Int -> Int -> Int
alignUp n a = ((n + a - 1) `div` a) * a

-- ------------------------------------------------------------ byte readers

getU16 :: B.ByteString -> Int -> Either String Word32
getU16 bs off
  | off < 0 || off + 2 > B.length bs = Left "rv64elf: out of bounds (u16)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
        )

getU32 :: B.ByteString -> Int -> Either String Word32
getU32 bs off
  | off < 0 || off + 4 > B.length bs = Left "rv64elf: out of bounds (u32)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

getU64 :: B.ByteString -> Int -> Either String Word64
getU64 bs off
  | off < 0 || off + 8 > B.length bs = Left "rv64elf: out of bounds (u64)"
  | otherwise = do
      lo <- getU32 bs off
      hi <- getU32 bs (off + 4)
      Right (fromIntegral lo .|. (fromIntegral hi `shiftL` 32))

getBytes :: B.ByteString -> Int -> Int -> Either String B.ByteString
getBytes bs off len
  | off < 0 || len < 0 || off + len > B.length bs = Left "rv64elf: out of bounds (bytes)"
  | otherwise = Right (B.take len (B.drop off bs))

getCString :: B.ByteString -> Int -> Either String String
getCString bs off = go off []
  where
    go i acc
      | i >= B.length bs = Left "rv64elf: unterminated string"
      | B.index bs i == 0 = Right (reverse acc)
      | length acc > 512 = Left "rv64elf: string too long"
      | otherwise = go (i + 1) (toEnum (fromIntegral (B.index bs i)) : acc)

-- ------------------------------------------------------------ byte writers

readWord32LE :: B.ByteString -> Int -> Either String Word32
readWord32LE = getU32

writeWord32LE :: B.ByteString -> Int -> Word32 -> Either String B.ByteString
writeWord32LE bs off w
  | off < 0 || off + 4 > B.length bs = Left "emitRv64Elf: word write out of bounds"
  | otherwise =
      let nb =
            B.pack
              [ fromIntegral (w .&. 0xFF)
              , fromIntegral ((w `shiftR` 8) .&. 0xFF)
              , fromIntegral ((w `shiftR` 16) .&. 0xFF)
              , fromIntegral ((w `shiftR` 24) .&. 0xFF)
              ]
       in Right (B.concat [B.take off bs, nb, B.drop (off + 4) bs])

word64LE :: Word64 -> B.ByteString
word64LE v = B.pack [fromIntegral ((v `shiftR` (8 * i)) .&. 0xFF) | i <- [0 .. 7 :: Int]]

encodeName :: String -> B.ByteString
encodeName n = B.pack (map (fromIntegral . fromEnum) (n ++ "\0"))

encodeRela :: Word64 -> Word64 -> Word64 -> B.ByteString
encodeRela rOffset rInfo rAddend =
  BL.toStrict
    ( BB.toLazyByteString
        (mconcat [BB.word64LE rOffset, BB.word64LE rInfo, BB.word64LE rAddend])
    )

encodeDyn :: Word64 -> Word64 -> B.ByteString
encodeDyn tag val =
  BL.toStrict
    ( BB.toLazyByteString
        (mconcat [BB.word64LE tag, BB.word64LE val])
    )

encodeSym :: Int -> Word64 -> B.ByteString
encodeSym nameOff vma =
  BL.toStrict
    ( BB.toLazyByteString
        ( mconcat
            [ BB.word32LE (fromIntegral nameOff) -- st_name
            , BB.word8 0x12 -- STB_GLOBAL + STT_FUNC
            , BB.word8 0 -- st_other
            , BB.word16LE 1 -- st_shndx (.text)
            , BB.word64LE vma -- st_value
            , BB.word64LE 0 -- st_size
            ]
        )
    )

-- ------------------------------------------------------------ layout helpers

-- | Assign ascending file offsets with alignment @al@; returns offsets and total.
layoutOffs :: Int -> [Int] -> ([Int], Int)
layoutOffs al lens = go 0 lens
  where
    go :: Int -> [Int] -> ([Int], Int)
    go pos [] = ([], pos)
    go pos (l : ls) =
      let o = alignUp pos al
          (os, end) = go (o + l) ls
       in (o : os, end)

-- | Concatenate pieces at ascending offsets, zero-filling alignment
-- gaps, in one 'BB.Builder' pass (See Note [B3 Arch Elf Perf]).
buildBlob :: Int -> [(Int, B.ByteString)] -> B.ByteString
buildBlob total pieces =
  BL.toStrict (BB.toLazyByteString (go 0 pieces))
  where
    go :: Int -> [(Int, B.ByteString)] -> BB.Builder
    go pos [] = BB.byteString (B.replicate (total - pos) 0)
    go pos ((o, bs) : rest) =
      BB.byteString (B.replicate (o - pos) 0)
        <> BB.byteString bs
        <> go (o + B.length bs) rest

-- ------------------------------------------------------------ fixup patching

-- | Second half of a PC-relative GOT pair: the @ld@ that loads
-- through the addressed slot, or the @addi@ that materializes the
-- addressed slot VMA itself. Both read the already-patched partner
-- @AUIPC@ word, so callers apply them after all other fixups.
isGotLo12 :: Rv64Fixup -> Bool
isGotLo12 f = case rxfKind f of
  Rv64GotLd -> True
  Rv64GotAddi -> True
  _ -> False

isGotAuipc :: Rv64Fixup -> Bool
isGotAuipc f = case rxfKind f of
  Rv64GotAuipc -> True
  _ -> False

-- | Absolute target VMA of a fixup: linked symbol plus byte addend.
resolveTarget :: Map.Map String Word64 -> Rv64Fixup -> Either String Word64
resolveTarget symMap f =
  case Map.lookup (rxfTarget f) symMap of
    Nothing -> Left ("emitRv64Elf: unresolved fixup target: " ++ rxfTarget f)
    Just v -> Right (v + fromIntegral (rxfAddend f))

-- | Address a GOT pair must reference: the fixup target's slot VMA
-- plus addend, through one indexed slot 'Map' per image instead of a
-- linear scan per fixup (See Note [B3 Arch Elf Perf]).
gotSlotFor :: Map.Map String Word64 -> Word64 -> Rv64Fixup -> Either String Word64
gotSlotFor slotMap gotVma f
  | rxfTarget f == "__ghc_entry_got" =
      Right (gotVma + fromIntegral (rxfAddend f))
  | otherwise =
      case Map.lookup (rxfTarget f) slotMap of
        Nothing -> Left ("emitRv64Elf: GOT fixup target is not a GOT symbol: " ++ rxfTarget f)
        Just v -> Right (v + fromIntegral (rxfAddend f))

-- | Total strict maximum over AUIPC partner offsets (INV-QUAL-004: no
-- partial 'maximum'): the caller refuses the empty list before this
-- helper runs, so the empty arm is unreachable; identical to
-- 'maximum' on every non-empty input (See Note [B3 Arch Elf Perf]).
strictMaxOff :: [Int] -> Int
strictMaxOff [] = 0
strictMaxOff (o : os) = go o os
  where
    go acc [] = acc
    go acc (x : xs) =
      let acc2 = if x > acc then x else acc
       in acc2 `seq` go acc2 xs

-- | J-type immediate field for a signed byte @delta@ (bit 0 implicit).
jalImm :: Word32 -> Word32
jalImm u =
  let i20 = (u `shiftR` 20) .&. 1 -- imm[20] -> bit 31
      i10_1 = (u `shiftR` 1) .&. 0x3FF -- imm[10:1] -> bits 30:21
      i11 = (u `shiftR` 11) .&. 1 -- imm[11] -> bit 20
      i19_12 = (u `shiftR` 12) .&. 0xFF -- imm[19:12] -> bits 19:12
   in (i20 `shiftL` 31) .|. (i10_1 `shiftL` 21) .|. (i11 `shiftL` 20) .|. (i19_12 `shiftL` 12)

-- | Patch one fixup word. Opcode\/register bits are preserved; only the
-- immediate field is rewritten. The @LO12@ halves (@Rv64GotLd@,
-- @Rv64GotAddi@) read the already-patched partner @AUIPC@ word, so
-- callers apply them after all other fixups. AUIPC partner offsets
-- arrive pre-indexed per target (See Note [B3 Arch Elf Perf]).
applyRv64Fixup :: Map.Map String Word64 -> Map.Map String Word64 -> Map.Map String [Int] -> Word64 -> Word64 -> B.ByteString -> Rv64Fixup -> Either String B.ByteString
applyRv64Fixup symMap slotMap auipcMap gotVma atomBase code f = do
  let off = rxfOffset f
  unless (off >= 0 && off + 4 <= B.length code)
    (Left ("emitRv64Elf: fixup out of bounds at offset " ++ show off))
  old <- readWord32LE code off
  let site = atomBase + fromIntegral off
      -- Shared @LO12@-half patching: @ld@ and @addi@ carry their
      -- offset in the same immediate field (bits 31:20), computed
      -- against the already-patched partner @AUIPC@ word.
      patchLo12 = do
        slot <- gotSlotFor slotMap gotVma f
        auipcOff <- case [o | o <- Map.findWithDefault [] (rxfTarget f) auipcMap, o < off] of
          [] -> Left ("emitRv64Elf: unpaired GOT LO12 fixup at offset " ++ show off)
          os -> Right (strictMaxOff os)
        auipcWord <- readWord32LE code auipcOff
        let hi20 = (auipcWord `shiftR` 12) .&. 0xFFFFF
            hiSext = if hi20 .&. 0x80000 /= 0 then toInteger hi20 - 0x100000 else toInteger hi20
            auipcBase = toInteger atomBase + toInteger auipcOff + hiSext `shiftL` 12
            lo = toInteger slot - auipcBase
        unless (lo >= -2048 && lo <= 2047)
          (Left ("emitRv64Elf: GOT LO12 range overflow (+/-2KB) at offset " ++ show off))
        writeWord32LE code off ((old .&. 0xFFFFF) .|. (fromIntegral (lo .&. 0xFFF) `shiftL` 20))
  case rxfKind f of
    Rv64Jal -> do
      tv <- resolveTarget symMap f
      let delta = toInteger tv - toInteger site
      unless (delta >= -1048576 && delta <= 1048575)
        (Left ("emitRv64Elf: Rv64Jal range overflow (+/-1MB) at offset " ++ show off))
      unless (delta `mod` 2 == 0)
        (Left ("emitRv64Elf: Rv64Jal target not 2-byte aligned at offset " ++ show off))
      writeWord32LE code off ((old .&. 0xFFF) .|. jalImm (fromIntegral delta))
    Rv64GotAuipc -> do
      slot <- gotSlotFor slotMap gotVma f
      let delta = toInteger slot - toInteger site
          hi = fromIntegral ((delta + 0x800) `shiftR` 12) .&. 0xFFFFF :: Word32
      writeWord32LE code off ((old .&. 0xFFF) .|. (hi `shiftL` 12))
    Rv64GotLd -> patchLo12
    Rv64GotAddi -> patchLo12

-- | Patch every fixup of one atom. Registry fixups for the atom name apply
-- only at offsets the atom's own list does not cover. Offset coverage
-- is a strict 'Set' and AUIPC partners are indexed once per atom
-- (See Note [B3 Arch Elf Perf]).
patchAtom :: Map.Map String Word64 -> Map.Map String Word64 -> Word64 -> Map.Map String [Rv64Fixup] -> Word64 -> (Rv64Atom, Int) -> Either String B.ByteString
patchAtom symMap slotMap gotVma fixupMap textVma (atom, coff) = do
  let base = textVma + fromIntegral coff
      listed = ratomFixups atom
      seenSet = Set.fromList (map rxfOffset listed)
      extra = filter (\g -> not (Set.member (rxfOffset g) seenSet)) (Map.findWithDefault [] (ratomName atom) fixupMap)
      fixes = listed ++ extra
      auipcMap = Map.fromListWith (++) [(rxfTarget g, [rxfOffset g]) | g <- fixes, isGotAuipc g]
      code0 = ratomCode atom
  code1 <- foldM (applyRv64Fixup symMap slotMap auipcMap gotVma base) code0 [f | f <- fixes, not (isGotLo12 f)]
  foldM (applyRv64Fixup symMap slotMap auipcMap gotVma base) code1 [f | f <- fixes, isGotLo12 f]

-- ------------------------------------------------------------ emission

-- | Emit a complete ELF64 PIE for the reachable atoms of a compiled module.
emitRv64Elf :: CompiledRv64 -> Either String B.ByteString
emitRv64Elf comp = do
  atoms <- rv64LinkReachable comp
  unless (not (null atoms)) (Left "emitRv64Elf: no reachable atoms")
  let names = map ratomName atoms
      lens = map (B.length . ratomCode) atoms
      (offs, codeLen) = layoutOffs 4 lens
      ehSize = 64
      nph = 4
      phSize = nph * 56
      textOff = alignUp (ehSize + phSize) 16
      textVma = elfLinkBase + fromIntegral textOff
      symMap = Map.fromList (zipWith (\n o -> (n, textVma + fromIntegral o)) names offs)
  entryVma <- case Map.lookup (crvEntry comp) symMap of
    Nothing -> Left ("emitRv64Elf: unknown entry: " ++ crvEntry comp)
    Just v -> Right v
  let coldBytes = crvColdBytes comp
      coldLen = B.length coldBytes
      gotSyms = crvGotSyms comp
      nGot = length gotSyms
      gotLen = nGot * 8
      relaLen = nGot * 24
      dynLen = 4 * 16 -- DT_RELA, DT_RELASZ, DT_RELAENT, DT_NULL
      rodataOff = alignUp (textOff + codeLen) 8
      rodataVma = elfLinkBase + fromIntegral rodataOff
      coldOff = alignUp rodataOff 8
      coldVma = elfLinkBase + fromIntegral coldOff
      gotOff = alignUp (coldOff + coldLen) 8
      gotVma = elfLinkBase + fromIntegral gotOff
      relaOff = alignUp (gotOff + gotLen) 8
      relaVma = elfLinkBase + fromIntegral relaOff
      dynOff = alignUp (relaOff + relaLen) 8
      dynVma = elfLinkBase + fromIntegral dynOff
      strtab = B.concat (B.singleton 0 : map encodeName names)
      strLen = B.length strtab
      nsyms = 1 + length names -- null + globals
      symLen = nsyms * 24
      symOff = alignUp (dynOff + dynLen) 8
      strOff = symOff + symLen
      shstrContent = B.pack (map (fromIntegral . fromEnum) "\0.text\0.rodata\0.rodata.ghc_info\0.got\0.rela.dyn\0.dynamic\0.symtab\0.strtab\0.shstrtab\0")
      shstrLen = B.length shstrContent
      shstrOff = alignUp (strOff + strLen) 8
      shOff = alignUp (shstrOff + shstrLen) 8
      shNum = 10 :: Int
      fileLen = shOff + shNum * 64
      vmas = [textVma + fromIntegral o | o <- offs]
      nameOffs = take (length names) (scanl (+) 1 (map (\n -> length n + 1) names))
      resolveGot s = case Map.lookup s symMap of
        Nothing -> Left ("emitRv64Elf: unresolvable GOT symbol: " ++ s)
        Just v -> Right v
      -- Positional slot VMAs indexed once per image: slot @i@ lives at
      -- @gotVma + 8*i@, first occurrence winning exactly like the old
      -- linear scan (See Note [B3 Arch Elf Perf]).
      slotMap = Map.fromListWith (\_ old -> old)
        (zip gotSyms [gotVma + fromIntegral (8 * i) | i <- [0 :: Int ..]])
  patched <- mapM (patchAtom symMap slotMap gotVma (crvFixups comp) textVma) (zip atoms offs)
  let codeBlob = buildBlob codeLen (zip offs patched)
  slotVmas <- mapM resolveGot gotSyms
  let gotBlob = B.concat (map word64LE slotVmas)
      relaBlob =
        B.concat
          [ encodeRela (gotVma + fromIntegral (8 * i)) rRiscvRelative v
          | (i, v) <- zip ([0 ..] :: [Int]) slotVmas
          ]
      symBlob = B.concat (B.replicate 24 0 : zipWith encodeSym nameOffs vmas)
      dynBlob =
        B.concat
          [ encodeDyn 7 relaVma -- DT_RELA
          , encodeDyn 8 (fromIntegral relaLen) -- DT_RELASZ
          , encodeDyn 9 24 -- DT_RELAENT
          , encodeDyn 0 0 -- DT_NULL
          ]
      hdr =
        BL.toStrict
          ( BB.toLazyByteString
              ( mconcat
                  [ BB.byteString (B.pack [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0])
                  , BB.byteString (B.replicate 8 0) -- e_ident pad
                  , BB.word16LE 3 -- e_type ET_DYN
                  , BB.word16LE (fromIntegral emRiscv) -- e_machine EM_RISCV
                  , BB.word32LE 1 -- e_version
                  , BB.word64LE entryVma -- e_entry
                  , BB.word64LE (fromIntegral ehSize) -- e_phoff
                  , BB.word64LE (fromIntegral shOff) -- e_shoff
                  , BB.word32LE 0 -- e_flags
                  , BB.word16LE (fromIntegral ehSize) -- e_ehsize
                  , BB.word16LE 56 -- e_phentsize
                  , BB.word16LE (fromIntegral nph) -- e_phnum
                  , BB.word16LE 64 -- e_shentsize
                  , BB.word16LE (fromIntegral shNum) -- e_shnum
                  , BB.word16LE 9 -- e_shstrndx
                  -- PT_LOAD RX (.text)
                  , BB.word32LE 1 -- p_type PT_LOAD
                  , BB.word32LE 5 -- p_flags R-X
                  , BB.word64LE (fromIntegral textOff) -- p_offset
                  , BB.word64LE textVma -- p_vaddr
                  , BB.word64LE textVma -- p_paddr
                  , BB.word64LE (fromIntegral codeLen) -- p_filesz
                  , BB.word64LE (fromIntegral codeLen) -- p_memsz
                  , BB.word64LE 0x1000 -- p_align
                  -- PT_LOAD R (.rodata through .dynamic)
                  , BB.word32LE 1 -- p_type PT_LOAD
                  , BB.word32LE 4 -- p_flags R--
                  , BB.word64LE (fromIntegral rodataOff) -- p_offset
                  , BB.word64LE rodataVma -- p_vaddr
                  , BB.word64LE rodataVma -- p_paddr
                  , BB.word64LE (fromIntegral ((dynOff + dynLen) - rodataOff)) -- p_filesz
                  , BB.word64LE (fromIntegral ((dynOff + dynLen) - rodataOff)) -- p_memsz
                  , BB.word64LE 0x1000 -- p_align
                  -- PT_LOAD RW (.got)
                  , BB.word32LE 1 -- p_type PT_LOAD
                  , BB.word32LE 6 -- p_flags RW-
                  , BB.word64LE (fromIntegral gotOff) -- p_offset
                  , BB.word64LE gotVma -- p_vaddr
                  , BB.word64LE gotVma -- p_paddr
                  , BB.word64LE (fromIntegral gotLen) -- p_filesz
                  , BB.word64LE (fromIntegral gotLen) -- p_memsz
                  , BB.word64LE 8 -- p_align
                  -- PT_DYNAMIC (.dynamic)
                  , BB.word32LE 2 -- p_type PT_DYNAMIC
                  , BB.word32LE 4 -- p_flags R--
                  , BB.word64LE (fromIntegral dynOff) -- p_offset
                  , BB.word64LE dynVma -- p_vaddr
                  , BB.word64LE dynVma -- p_paddr
                  , BB.word64LE (fromIntegral dynLen) -- p_filesz
                  , BB.word64LE (fromIntegral dynLen) -- p_memsz
                  , BB.word64LE 8 -- p_align
                  ]
              )
          )
      shSection :: String -> Word32 -> Word64 -> Word64 -> Int -> Int -> Int -> Int -> Int -> Int -> BB.Builder
      shSection name stype sflags addr off size link info sAlign sEntsize =
        mconcat
          [ BB.word32LE (fromIntegral (shNameOff name)) -- sh_name
          , BB.word32LE stype -- sh_type
          , BB.word64LE sflags -- sh_flags
          , BB.word64LE addr -- sh_addr
          , BB.word64LE (fromIntegral off) -- sh_offset
          , BB.word64LE (fromIntegral size) -- sh_size
          , BB.word32LE (fromIntegral link) -- sh_link
          , BB.word32LE (fromIntegral info) -- sh_info
          , BB.word64LE (fromIntegral sAlign) -- sh_addralign
          , BB.word64LE (fromIntegral sEntsize) -- sh_entsize
          ]
      shNameOff :: String -> Int
      shNameOff n = case n of
        ".text" -> 1
        ".rodata" -> 7
        ".rodata.ghc_info" -> 15
        ".got" -> 32
        ".rela.dyn" -> 37
        ".dynamic" -> 47
        ".symtab" -> 56
        ".strtab" -> 64
        ".shstrtab" -> 72
        _ -> 0
      shdrs =
        BL.toStrict
          ( BB.toLazyByteString
              ( mconcat
                  [ shSection "" 0 0 0 0 0 0 0 0 0 -- 0: null
                  , shSection ".text" 1 6 textVma textOff codeLen 0 0 16 0
                  , shSection ".rodata" 1 2 rodataVma rodataOff 0 0 0 1 0
                  , shSection ".rodata.ghc_info" 1 2 coldVma coldOff coldLen 0 0 (if coldLen > 0 then 8 else 1) 0
                  , shSection ".got" 1 3 gotVma gotOff gotLen 0 0 8 8
                  , shSection ".rela.dyn" 4 2 relaVma relaOff relaLen 7 0 8 24
                  , shSection ".dynamic" 6 3 dynVma dynOff dynLen 8 0 8 16
                  , shSection ".symtab" 2 0 0 symOff symLen 8 1 8 24
                  , shSection ".strtab" 3 0 0 strOff strLen 0 0 1 0
                  , shSection ".shstrtab" 3 0 0 shstrOff shstrLen 0 0 1 0
                  ]
              )
          )
      gap n = B.replicate n 0
      body =
        B.concat
          [ hdr
          , gap (textOff - B.length hdr)
          , codeBlob
          , gap (rodataOff - textOff - B.length codeBlob)
          , coldBytes
          , gap (gotOff - coldOff - coldLen)
          , gotBlob
          , gap (relaOff - gotOff - B.length gotBlob)
          , relaBlob
          , gap (dynOff - relaOff - B.length relaBlob)
          , dynBlob
          , gap (symOff - dynOff - B.length dynBlob)
          , symBlob
          , strtab
          , gap (shstrOff - strOff - strLen)
          , shstrContent
          , gap (shOff - shstrOff - shstrLen)
          , shdrs
          ]
  unless (B.length hdr == ehSize + phSize) (Left "emitRv64Elf: header size mismatch")
  unless (B.length body == fileLen) (Left "emitRv64Elf: file size mismatch")
  Right body

-- ------------------------------------------------------------ image readers

-- | Validate the ELF64 header and return @(shoff, shnum, shstrndx)@.
checkRv64Header :: B.ByteString -> Either String (Int, Int, Int)
checkRv64Header bs = do
  unless (B.length bs >= 64) (Left "rv64elf: file too short")
  magic <- getBytes bs 0 4
  unless (magic == B.pack [0x7F, 0x45, 0x4C, 0x46]) (Left "rv64elf: bad magic")
  unless (B.index bs 4 == 2) (Left "rv64elf: not ELF64")
  unless (B.index bs 5 == 1) (Left "rv64elf: not little-endian")
  unless (B.index bs 6 == 1) (Left "rv64elf: bad version")
  eType <- getU16 bs 16
  unless (eType == 3) (Left "rv64elf: not ET_DYN")
  eMachine <- getU16 bs 18
  unless (eMachine == emRiscv) (Left "rv64elf: not EM_RISCV")
  eShoff <- getU64 bs 40
  eShnum <- getU16 bs 60
  eShstrndx <- getU16 bs 62
  Right (fromIntegral eShoff, fromIntegral eShnum, fromIntegral eShstrndx)

-- | Find a section by name; returns @(sh_addr, sh_offset, sh_size)@.
findRv64Section :: B.ByteString -> String -> Either String (Word64, Word64, Word64)
findRv64Section bs want = do
  (shoff, shnum, shstrndx) <- checkRv64Header bs
  unless (shstrndx >= 0 && shstrndx < shnum) (Left "rv64elf: bad e_shstrndx")
  unless (shoff + shnum * 64 <= B.length bs) (Left "rv64elf: shdrs out of bounds")
  shstrOff <- getU64 bs (shoff + shstrndx * 64 + 24)
  go shoff shnum (fromIntegral shstrOff) 0
  where
    go :: Int -> Int -> Int -> Int -> Either String (Word64, Word64, Word64)
    go shoffI shnumI shstrOffI i
      | i >= shnumI = Left ("rv64elf: section not found: " ++ want)
      | otherwise = do
          nameOff <- getU32 bs (shoffI + i * 64)
          nm <- getCString bs (shstrOffI + fromIntegral nameOff)
          if nm == want
            then do
              addr <- getU64 bs (shoffI + i * 64 + 16)
              off <- getU64 bs (shoffI + i * 64 + 24)
              size <- getU64 bs (shoffI + i * 64 + 32)
              Right (addr, off, size)
            else go shoffI shnumI shstrOffI (i + 1)

-- | @.text@ file range as @(offset, size)@.
elfTextRange :: B.ByteString -> Either String (Int, Int)
elfTextRange bs = do
  (_, off, size) <- findRv64Section bs ".text"
  Right (fromIntegral off, fromIntegral size)

-- | Read one 8-byte @.got@ slot value.
elfGotSlot :: B.ByteString -> Int -> Either String Word64
elfGotSlot bs i = do
  (_, off, size) <- findRv64Section bs ".got"
  unless (size `mod` 8 == 0) (Left "elfGotSlot: bad .got size")
  let n = fromIntegral (size `div` 8) :: Int
  unless (i >= 0 && i < n) (Left "elfGotSlot: slot out of range")
  getU64 bs (fromIntegral off + i * 8)

-- | Link-time base VMA of @.got@ (@sh_addr@).
rv64GotBase :: B.ByteString -> Either String Word64
rv64GotBase bs = do
  (addr, _, _) <- findRv64Section bs ".got"
  Right addr
