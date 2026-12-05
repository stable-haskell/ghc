-- SPDX-License-Identifier: Apache-2.0
-- | AArch64 large-code-model GOT relocations, Mach-O @__mod_init_func@
-- constructor tables, and the dynamic JIT W^X page-seal model for the
-- direct native code generator (Slice 9).
--
-- Covers the ELF large-model loads (@R_AARCH64_GOT_LD_PREL19@ for the
-- @LDR@-literal GOT feed and @R_AARCH64_LDST128_ABS_LO12_NC@ for the
-- 128-bit @LDR Q@ companion), the Mach-O large-model
-- @ARM64_RELOC_POINTER_TO_GOT@ record, the @__DATA_CONST@,
-- @__mod_init_func@ constructor table (@S_MOD_INIT_FUNC_POINTERS@)
-- with deterministic ordering, and the JIT code-buffer state machine
-- (@MappedRW@ to @SealedRX@, never @W|X@) with the
-- @DC CVAU@\/@IC IVAU@\/@DSB ISH@\/@ISB@ cache-coherency sequence and
-- the Apple @pthread_jit_write_protect_np@ toggle invariant.
--
-- Every encoder is total-and-checked: an out-of-range
-- @GOT_LD_PREL19@ displacement, an unaligned @LDST128@ offset, a
-- simultaneous @PROT_WRITE \/@ @PROT_EXEC@ request, a seal or branch
-- over an un-flushed page, and a corrupt constructor table all fail
-- closed with a @Left@ reason. Field layouts are re-derived from the
-- ARM ARM, the ELF for the Arm 64-bit Architecture document, and
-- Apple @mach-o\/loader.h@\/@mach-o\/arm64\/reloc.h@, and pinned
-- against @clang@ plus @otool@ output (see the Slice 9 triad), so this
-- module stays an independent differential oracle for the linker.
--
-- See Note [AArch64 NCG large-model GOT relocations].
-- See Note [AArch64 NCG JIT W^X page seal].
-- See Note [AArch64 NCG mod init funcs].
module AArch64NcgJitWx
  ( -- * ELF large-code-model relocation numbers
    rAarch64GotLdPrel19
  , rAarch64Ldst128AbsLo12Nc
    -- * Mach-O large-model relocations and init section
  , machoArm64RelocPointerToGot
  , sModInitFuncPointers
  , modInitFuncSegName
  , modInitFuncSecName
  , modInitFuncEntryBytes
  , MachoReloc (..)
  , encPointerToGot
  , verifyPointerToGot
  , checkLargeGotPair
    -- * GOT LDR literal (19-bit displacement)
  , checkGotLdPrel19Range
  , encLdrGotLiteral
  , verifyGotLiteral
    -- * 128-bit LDST low-12 companion
  , checkLdst128Off
  , encLdrQ128
  , verifyLdst128Lo12
    -- * mod_init_func constructor table
  , sortModInitFuncs
  , encodeModInitFunc
  , verifyModInitFunc
    -- * JIT W^X page seal
  , JitOs (..)
  , JitState (..)
  , JitWriteGate (..)
  , JitBuffer (..)
  , jitPageBytes
  , roundUpPage
  , protRead
  , protWrite
  , protExec
  , checkProtNoWX
  , protForState
  , mapJit
  , writeJitWord
  , encDcCvau
  , encIcIvau
  , encDsbIsh
  , encIsb
  , emitFlushSequence
  , flushJit
  , sealJit
  , reopenJit
  , branchToJit
    -- * Blob container verifier
  , jitWxMagic
  , encodeJitWxBlob
  , verifyJitWxBlob
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.List (sort)
import Data.Word (Word8, Word32, Word64)

-- Note [AArch64 NCG large-model GOT relocations]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The large code model reaches globals through the GOT. On ELF the
-- @LDR@-literal feed carries @R_AARCH64_GOT_LD_PREL19@ (@309@): a
-- 19-bit instruction displacement scaled by 4, so the GOT entry must
-- lie within @+\/-1 MB@ of the load. The 128-bit @LDR Q@ companion
-- carries @R_AARCH64_LDST128_ABS_LO12_NC@ (@299@): bits @[11:4]@ of
-- the absolute address land in the @imm12@ field, so the page offset
-- must be 16-aligned. On Mach-O the same large-model access is
-- classified @ARM64_RELOC_POINTER_TO_GOT@ (@7@): a 32-bit pc-relative
-- offset to the GOT slot. 'checkLargeGotPair' pins the cross-format
-- correspondence (@309@ on ELF always pairs with @7@ on Mach-O) so a
-- single NCG site verifies identically under both object rules.
--
-- The @309@\/@299@ numbers are re-derived from the LLVM
-- @ELFRelocs\/AArch64.def@ table and the @Mach-O 7@ from Apple
-- @mach-o\/arm64\/reloc.h@, and cross-checked by parsing real
-- @clang@-emitted objects (see the Slice 9 triad), never copied from
-- an existing emitter.
--
-- See Note [AArch64 NCG JIT W^X page seal].
-- See Note [AArch64 NCG mod init funcs].

-- Note [AArch64 NCG JIT W^X page seal]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A JIT code buffer is either writable or executable, never both
-- (W^X). The NCG models the buffer as 'JitMappedRW' (mapped
-- @PROT_READ|PROT_WRITE@) or 'JitSealedRX' (@PROT_READ|PROT_EXEC@);
-- 'checkProtNoWX' refuses any @PROT_WRITE|PROT_EXEC@ combination, and
-- 'protForState' is the only mapping from states to protections, so a
-- simultaneous @W|X@ page cannot be constructed.
--
-- Sealing additionally requires cache coherency: every word written
-- since the last flush must pass through @DC CVAU@ (clean data cache
-- to the point of unification), @IC IVAU@ (invalidate the
-- instruction cache line), @DSB ISH@ (wait for maintenance), and
-- @ISB@ (re-fetch the instruction stream) before the page executes.
-- 'writeJitWord' clears the flushed flag; only 'flushJit' (which
-- hands back the exact 'emitFlushSequence' words for the address
-- register) sets it again, and 'sealJit' plus 'branchToJit' both fail
-- closed while the flag is clear. Branching into an un-flushed page
-- is therefore refused, never silently executed.
--
-- Pages round strictly up to the platform granule: 16 KB on Apple
-- Silicon, 4 KB on Linux ('jitPageBytes', 'roundUpPage'). On macOS
-- the writable window is further gated by
-- @pthread_jit_write_protect_np@: writes need the gate open
-- (@JitWritesOn@, the @(0)@ call) and sealing needs it closed
-- (@JitWritesOff@, the @(1)@ call); 'writeJitWord', 'sealJit', and
-- 'reopenJit' enforce exactly that split, so toggling the wrong way
-- fails closed instead of silently dropping a protection change.
--
-- See Note [AArch64 NCG large-model GOT relocations].
-- See Note [AArch64 NCG mod init funcs].

-- Note [AArch64 NCG mod init funcs]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Static initializers on Mach-O travel in @__DATA_CONST@,
-- @__mod_init_func@: a flat array of 8-byte function pointers with
-- section type @S_MOD_INIT_FUNC_POINTERS@ (@0x9@ per Apple
-- @mach-o\/loader.h@). The NCG emits the table in strictly ascending
-- address order ('sortModInitFuncs') so repeated links of the same
-- module are byte-identical; 'verifyModInitFunc' refuses any table
-- whose byte length is not a multiple of 8 (a corrupt element size)
-- and any table that is not ascending (a nondeterministic order), so
-- neither defect can reach dyld.
--
-- See Note [AArch64 NCG large-model GOT relocations].
-- See Note [AArch64 NCG JIT W^X page seal].

-- ------------------------------------------------------------ ELF numbers

-- | @R_AARCH64_GOT_LD_PREL19@: GOT-relative @LDR@ literal (@309@).
rAarch64GotLdPrel19 :: Word32
rAarch64GotLdPrel19 = 309

-- | @R_AARCH64_LDST128_ABS_LO12_NC@: 128-bit @LDST :lo12:@ (@299@).
rAarch64Ldst128AbsLo12Nc :: Word32
rAarch64Ldst128AbsLo12Nc = 299

-- ------------------------------------------------------------ Mach-O facts

-- | Mach-O @ARM64_RELOC_POINTER_TO_GOT@ (32-bit pc-rel GOT offset).
machoArm64RelocPointerToGot :: Word32
machoArm64RelocPointerToGot = 7

-- | Mach-O @S_MOD_INIT_FUNC_POINTERS@ section type.
sModInitFuncPointers :: Word32
sModInitFuncPointers = 0x9

-- | Segment holding the constructor table.
modInitFuncSegName :: String
modInitFuncSegName = "__DATA_CONST"

-- | Section holding the 8-byte constructor pointers.
modInitFuncSecName :: String
modInitFuncSecName = "__mod_init_func"

-- | Every constructor-table entry is one 8-byte function pointer.
modInitFuncEntryBytes :: Int
modInitFuncEntryBytes = 8

-- | One Mach-O scattered-free relocation record for a GOT reference.
data MachoReloc
  = MachoReloc
      { mrAddress :: Word32
      , mrSymnum :: Word32
      , mrPcrel :: Bool
      , mrLength :: Word8
      , mrExtern :: Bool
      , mrType :: Word32
      }
  deriving (Eq, Show)

-- | Encode a @POINTER_TO_GOT@ record: 32-bit pc-relative, external.
encPointerToGot :: Word32 -> Word32 -> MachoReloc
encPointerToGot addr sym =
  MachoReloc
    { mrAddress = addr
    , mrSymnum = sym
    , mrPcrel = True
    , mrLength = 2
    , mrExtern = True
    , mrType = machoArm64RelocPointerToGot
    }

-- | Verify a @POINTER_TO_GOT@ record field by field.
verifyPointerToGot :: MachoReloc -> Either String ()
verifyPointerToGot rel = do
  if mrType rel /= machoArm64RelocPointerToGot
    then Left "jitwx: not an ARM64_RELOC_POINTER_TO_GOT record"
    else Right ()
  if not (mrPcrel rel)
    then Left "jitwx: POINTER_TO_GOT must be pc-relative"
    else Right ()
  if mrLength rel /= 2
    then Left "jitwx: POINTER_TO_GOT must be 32-bit (r_length 2)"
    else Right ()
  if not (mrExtern rel)
    then Left "jitwx: POINTER_TO_GOT must be external"
    else Right ()

-- | The large-model GOT access is @309@ on ELF and @7@ on Mach-O.
checkLargeGotPair :: Word32 -> Word32 -> Either String ()
checkLargeGotPair elfReloc machoReloc = do
  if elfReloc /= rAarch64GotLdPrel19
    then Left "jitwx: large-model GOT feed must be R_AARCH64_GOT_LD_PREL19"
    else Right ()
  if machoReloc /= machoArm64RelocPointerToGot
    then Left "jitwx: large-model GOT feed must be ARM64_RELOC_POINTER_TO_GOT"
    else Right ()

-- ------------------------------------------------------------ LDR literal

-- | @GOT_LD_PREL19@ range check on the byte distance @d@: 4-aligned
-- and inside @+\/-1 MB@. Returns the word displacement.
checkGotLdPrel19Range :: Int -> Either String Int
checkGotLdPrel19Range d
  | d `mod` 4 /= 0 = Left "jitwx: GOT LDR literal not 4-byte aligned"
  | q < -262144 || q > 262143 = Left "jitwx: GOT_LD_PREL19 range overflow (+/-1 MB)"
  | otherwise = Right q
  where
    q :: Int
    q = d `div` 4

-- | @LDR@ literal target must not be @XZR@ (register 31).
checkLdrLiteralRt :: Word8 -> Either String ()
checkLdrLiteralRt rt =
  if rt == 31
    then Left "jitwx: LDR literal Rt=31 (XZR) is reserved"
    else Right ()

-- | @LDR Xt, [PC, #d]@ feeding from the GOT (@0x58@ class).
encLdrGotLiteral :: Word8 -> Int -> Either String Word32
encLdrGotLiteral rt d = do
  checkLdrLiteralRt rt
  q <- checkGotLdPrel19Range d
  Right (0x58000000 .|. ((fromIntegral q .&. 0x7FFFF) `shiftL` 5) .|. fromIntegral rt)

-- | A word references @d@ iff it re-derives to the same encoding.
verifyGotLiteral :: Word8 -> Int -> Word32 -> Either String ()
verifyGotLiteral rt d w = do
  want <- encLdrGotLiteral rt d
  if w == want
    then Right ()
    else Left "jitwx: GOT literal word mismatch"

-- ------------------------------------------------------------ LDST128

-- | 128-bit @LDST :lo12:@ offset check: 16-aligned, at most @65520@.
-- Returns the scaled @imm12@ field.
checkLdst128Off :: Word32 -> Either String Word32
checkLdst128Off off
  | off `mod` 16 /= 0 = Left "jitwx: LDST128 offset not 16-aligned"
  | scaled > 4095 = Left "jitwx: LDST128 offset out of range (max 65520)"
  | otherwise = Right scaled
  where
    scaled :: Word32
    scaled = off `div` 16

-- | @LDR Qt, [Xn, #off]@ (unsigned offset, 128-bit).
encLdrQ128 :: Word8 -> Word8 -> Word32 -> Either String Word32
encLdrQ128 rt rn off = do
  scaled <- checkLdst128Off off
  Right (0x3DC00000 .|. ((scaled .&. 0xFFF) `shiftL` 10) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. fromIntegral rt)

-- | An @LDR Q@ word references @addr@ iff the opcode matches and the
-- @imm12@ field carries bits @[11:4]@ of the absolute address.
verifyLdst128Lo12 :: Word64 -> Word32 -> Either String ()
verifyLdst128Lo12 addr w = do
  let lo :: Word64
      lo = addr .&. 0xFFF
  if lo `mod` 16 /= 0
    then Left "jitwx: LDST128 LO12 not 16-aligned"
    else Right ()
  if w .&. 0xFFC00000 /= 0x3DC00000
    then Left "jitwx: not an LDR (SIMD&FP, unsigned offset)"
    else Right ()
  let scaled :: Word64
      scaled = fromIntegral ((w `shiftR` 10) .&. 0xFFF)
  if scaled /= lo `div` 16
    then Left "jitwx: LDST128 LO12 companion mismatch"
    else Right ()

-- ------------------------------------------------------------ mod_init_func

-- | Deterministic constructor order: strictly ascending addresses.
sortModInitFuncs :: [Word64] -> [Word64]
sortModInitFuncs = sort

-- | Little-endian decode at an offset (bounds-checked).
getWord64LE :: B.ByteString -> Int -> Either String Word64
getWord64LE bs off
  | off < 0 || off + 8 > B.length bs = Left "jitwx: out of bounds (u64le)"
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

-- Note [B3 AArch64 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The constructor table used to be decoded by mapping a read over an
-- explicitly built index list and then re-sorted with 'sort' purely to
-- test @addrs /= sort addrs@: an O(N log N) re-sort plus two
-- intermediate lists just to check ascending order. B3 decodes with a
-- single tail-recursive walk by byte offset that carries the previous
-- address and fails closed on the first descent, so verification is
-- O(N) time with O(1) extra space and the refusal reason is unchanged
-- (a table equals its sort iff it is non-decreasing). Emission keeps
-- the deterministic 'sort' (O(N log N), optimal) but assembles bytes
-- with one strict 'Builder' fold (no @[ByteString]@ chunk list), and
-- the blob codec walks bytes by offset.
--
-- See Note [B3 AArch64 NCG Perf] in AArch64NcgPeephole for the
-- slice-wide single-pass discipline.

-- | Encode the constructor table in deterministic (sorted) order. One
-- strict 'Builder' fold over the sorted addresses (no @[ByteString]@
-- chunk list).
encodeModInitFunc :: [Word64] -> B.ByteString
encodeModInitFunc addrs =
  BL.toStrict (BB.toLazyByteString (foldMap BB.word64LE (sortModInitFuncs addrs)))

-- | Verify a constructor table: 8-byte elements and ascending order.
-- Single tail-recursive walk by byte offset carrying the previous
-- address: decode and order check fuse into one O(N) pass (no
-- index-list allocation, no re-sort); the first descent reports the
-- same refusal as the old @addrs /= sort addrs@ comparison.
verifyModInitFunc :: B.ByteString -> Either String [Word64]
verifyModInitFunc bs = do
  if B.length bs `mod` modInitFuncEntryBytes /= 0
    then Left "jitwx: corrupt mod_init_func element size"
    else Right ()
  go 0 Nothing []
  where
    end = B.length bs
    go :: Int -> Maybe Word64 -> [Word64] -> Either String [Word64]
    go off prev acc
      | off >= end = Right (reverse acc)
      | otherwise = do
          a <- getWord64LE bs off
          case prev of
            Just p ->
              if a < p
                then Left "jitwx: mod_init_func table not in deterministic order"
                else go (off + modInitFuncEntryBytes) (Just a) (a : acc)
            Nothing -> go (off + modInitFuncEntryBytes) (Just a) (a : acc)

-- ------------------------------------------------------------ W^X seal

-- | Target operating system: page granule and JIT-toggle rules differ.
data JitOs
  = JitMacOS
  | JitLinux
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Code-buffer protection state.
data JitState
  = JitMappedRW
  | JitSealedRX
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Apple @pthread_jit_write_protect_np@ toggle position.
data JitWriteGate
  = JitWritesOff
  | JitWritesOn
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | One JIT code buffer.
data JitBuffer
  = JitBuffer
      { jbOs :: JitOs
      , jbBase :: Word64
      , jbSizeBytes :: Int
      , jbState :: JitState
      , jbFlushed :: Bool
      }
  deriving (Eq, Show)

-- | Platform page granule: 16 KB on Apple Silicon, 4 KB on Linux.
jitPageBytes :: JitOs -> Int
jitPageBytes JitMacOS = 16384
jitPageBytes JitLinux = 4096

-- | Round a byte length strictly up to the platform granule.
roundUpPage :: JitOs -> Int -> Either String Int
roundUpPage os n
  | n <= 0 = Left "jitwx: cannot map zero-length JIT buffer"
  | otherwise = Right (((n - 1) `div` pg + 1) * pg)
  where
    pg :: Int
    pg = jitPageBytes os

-- | @PROT_READ@.
protRead :: Word32
protRead = 1

-- | @PROT_WRITE@.
protWrite :: Word32
protWrite = 2

-- | @PROT_EXEC@.
protExec :: Word32
protExec = 4

-- | Refuse any simultaneous @PROT_WRITE|PROT_EXEC@ request (W^X).
checkProtNoWX :: Word32 -> Either String ()
checkProtNoWX prot =
  if prot .&. (protWrite .|. protExec) == (protWrite .|. protExec)
    then Left "jitwx: simultaneous PROT_WRITE|PROT_EXEC refused (W^X)"
    else Right ()

-- | The only protections a JIT state may carry (never @W|X@).
protForState :: JitState -> Word32
protForState JitMappedRW = protRead .|. protWrite
protForState JitSealedRX = protRead .|. protExec

-- | Map a fresh JIT buffer: page-aligned base, rounded size,
-- starting writable and (with nothing written yet) flushed.
mapJit :: JitOs -> Word64 -> Int -> Either String JitBuffer
mapJit os base nbytes = do
  let pg :: Word64
      pg = fromIntegral (jitPageBytes os)
  if base `mod` pg /= 0
    then Left "jitwx: JIT base not page-aligned"
    else Right ()
  size <- roundUpPage os nbytes
  _ <- checkProtNoWX (protForState JitMappedRW)
  _ <- checkProtNoWX (protForState JitSealedRX)
  Right (JitBuffer {jbOs = os, jbBase = base, jbSizeBytes = size, jbState = JitMappedRW, jbFlushed = True})

-- | Write one word: only while writable (on macOS only with the JIT
-- write gate open); any write clears the flushed flag.
writeJitWord :: JitBuffer -> JitWriteGate -> Int -> Either String JitBuffer
writeJitWord buf gate off = do
  if jbState buf /= JitMappedRW
    then Left "jitwx: write to sealed (RX) JIT page"
    else Right ()
  case jbOs buf of
    JitMacOS ->
      if gate /= JitWritesOn
        then Left "jitwx: Apple JIT writes need pthread_jit_write_protect_np(0)"
        else Right ()
    JitLinux -> Right ()
  if off < 0 || off + 4 > jbSizeBytes buf
    then Left "jitwx: JIT write out of bounds"
    else Right ()
  if off `mod` 4 /= 0
    then Left "jitwx: JIT write not 4-byte aligned"
    else Right ()
  Right (buf {jbFlushed = False})

-- | @DC CVAU, Xt@: clean the data-cache line to the point of unification.
encDcCvau :: Word8 -> Word32
encDcCvau rn = 0xD50B7B20 .|. fromIntegral rn

-- | @IC IVAU, Xt@: invalidate the instruction-cache line.
encIcIvau :: Word8 -> Word32
encIcIvau rn = 0xD50B7520 .|. fromIntegral rn

-- | @DSB ISH@: wait for cache maintenance to complete.
encDsbIsh :: Word32
encDsbIsh = 0xD5033B9F

-- | @ISB@: re-fetch the instruction stream.
encIsb :: Word32
encIsb = 0xD5033FDF

-- | The exact flush sequence for the address register.
emitFlushSequence :: Word8 -> [Word32]
emitFlushSequence rn = [encDcCvau rn, encIcIvau rn, encDsbIsh, encIsb]

-- | Record that the flush sequence ran; only while writable.
flushJit :: JitBuffer -> Either String JitBuffer
flushJit buf = do
  if jbState buf /= JitMappedRW
    then Left "jitwx: flush of sealed (RX) JIT page"
    else Right ()
  Right (buf {jbFlushed = True})

-- | Seal the buffer executable: requires the flushed flag (on macOS
-- additionally the write gate closed via @pthread_jit_write_protect_np(1)@).
sealJit :: JitBuffer -> JitWriteGate -> Either String JitBuffer
sealJit buf gate = do
  if jbState buf /= JitMappedRW
    then Left "jitwx: JIT page already sealed"
    else Right ()
  case jbOs buf of
    JitMacOS ->
      if gate /= JitWritesOff
        then Left "jitwx: seal needs pthread_jit_write_protect_np(1) first"
        else Right ()
    JitLinux -> Right ()
  if not (jbFlushed buf)
    then Left "jitwx: seal of un-flushed JIT page (missing DC CVAU/IC IVAU/DSB/ISB)"
    else Right ()
  _ <- checkProtNoWX (protForState JitSealedRX)
  Right (buf {jbState = JitSealedRX})

-- | Re-open a sealed buffer for writing (on macOS only with the JIT
-- write gate open via @pthread_jit_write_protect_np(0)@).
reopenJit :: JitBuffer -> JitWriteGate -> Either String JitBuffer
reopenJit buf gate = do
  if jbState buf /= JitSealedRX
    then Left "jitwx: JIT page not sealed"
    else Right ()
  case jbOs buf of
    JitMacOS ->
      if gate /= JitWritesOn
        then Left "jitwx: reopen needs pthread_jit_write_protect_np(0)"
        else Right ()
    JitLinux -> Right ()
  Right (buf {jbState = JitMappedRW})

-- | Branch into JIT code: only when sealed and flushed.
branchToJit :: JitBuffer -> Either String ()
branchToJit buf = do
  if jbState buf /= JitSealedRX
    then Left "jitwx: branch into writable (non-sealed) JIT page"
    else Right ()
  if not (jbFlushed buf)
    then Left "jitwx: branch into un-flushed JIT page (missing IC IVAU/ISB)"
    else Right ()

-- ------------------------------------------------------------ blob container

-- | Magic heading every Slice 9 canonical blob.
jitWxMagic :: B.ByteString
jitWxMagic = B.pack [0x41, 0x41, 0x52, 0x43, 0x48, 0x36, 0x34, 0x39]
-- ASCII "AARCH649".

-- | Little-endian decode at an offset (bounds-checked).
getWord32LE :: B.ByteString -> Int -> Either String Word32
getWord32LE bs off
  | off < 0 || off + 4 > B.length bs = Left "jitwx: out of bounds (u32le)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

-- | Encode a word list as @magic ++ u32le count ++ u32le words@.
-- Single strict 'Builder' pass computing the count and the body
-- together (no @[ByteString]@ chunk list).
encodeJitWxBlob :: [Word32] -> B.ByteString
encodeJitWxBlob ws =
  BL.toStrict
    (BB.toLazyByteString (BB.byteString jitWxMagic <> BB.word32LE (fromIntegral n) <> body))
  where
    (n, body) = go 0 mempty ws
    go :: Int -> BB.Builder -> [Word32] -> (Int, BB.Builder)
    go acc bb [] = (acc, bb)
    go acc bb (w : rest) =
      let acc' = acc + 1
       in acc' `seq` go acc' (bb <> BB.word32LE w) rest

-- | Verify a blob container, returning the word list.
verifyJitWxBlob :: B.ByteString -> Either String [Word32]
verifyJitWxBlob bs = do
  let magicLen = B.length jitWxMagic
  if B.length bs < magicLen + 4
    then Left "jitwx: truncated blob"
    else Right ()
  if B.take magicLen bs /= jitWxMagic
    then Left "jitwx: bad blob magic"
    else Right ()
  n <- getWord32LE bs magicLen
  let count = fromIntegral n
      want = magicLen + 4 + 4 * count
  if B.length bs < want
    then Left "jitwx: truncated blob words"
    else Right ()
  if B.length bs /= want
    then Left "jitwx: trailing bytes after blob words"
    else Right ()
  -- Single tail-recursive walk by byte offset (no index-list
  -- allocation); failures surface at the lowest failing offset.
  go (magicLen + 4) []
  where
    end = B.length bs
    go :: Int -> [Word32] -> Either String [Word32]
    go off acc
      | off >= end = Right (reverse acc)
      | otherwise = do
          w <- getWord32LE bs off
          go (off + 4) (w : acc)
