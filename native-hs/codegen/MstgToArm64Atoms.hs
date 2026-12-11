-- SPDX-License-Identifier: Apache-2.0
-- | General @MSTG 3.0 \/ JSTG -> CAS CodeAtom@ lowerer with 'GotInfoLayout'.
--
-- 'compileMstgModule' lowers an arbitrary 'MstgModule' (0-pass or
-- 'MstgOpt'-optimized: use 'compileMstgModuleWithOpt') into per-binding
-- CAS-keyed 'CodeAtom's plus an 'InfoRegistry' ('__ghc_info_table' cold
-- bytes plus the ordered '__ghc_entry_got' symbol table). 'compileAstDoc'
-- lifts a @JSTG@ 'AstDoc' through 'MstgBridge' first.
--
-- Supported surface (fail-closed with @refuse-@ reasons outside it):
-- unboxed @Int#@\/@Word#@ literals and primops, heap byte arrays
-- (@ByteArray#@\/@MutableByteArray#@; See Note [Heap byte arrays]),
-- top-level and @let@-bound
-- functions with direct @BL@ calls (tail self-recursion becomes a loop),
-- heap data constructors with 'packClosureHeader' headers and 'UBFX' tag
-- dispatch, memoized zero-argument thunks, higher-order @KindFun@ closures
-- applied through @__ghc_entry_got@, and multi-lane unboxed tuples.
module MstgToArm64Atoms
  ( CompiledNative (..)
  , compileMstgModule
  , compileMstgModuleWithEntry
  , compileMstgModuleWithCache
  , compileMstgModuleWithOpt
  , optimizeMstgModule
  , compileAstDoc
  , nativeEntryFor
  , checkArmFrame
  , checkArmSpill
  , checkArmFrameLayout
  , checkArmArgReg
  , checkArmSlotOffsets
  , checkArmArgReload
  , checkArmStagingCount
  , planArmSpillRun
  , wordCmpPrimOps
  , nubOrdB3
  , nubLastB3
  , sortNubB3
  , reachSetB3
  ) where

import qualified Data.ByteString as B
import Arm64MstgCodegen
  ( Cond (..)
  , checkA64AllocatableReg
  , checkA64Frame
  , encAddImm64
  , encAddReg64
  , encAdrp
  , encBl
  , encBlr
  , encBCond
  , encB
  , encCbz64
  , encCbnz64
  , encCmpImm64
  , encCmpReg64
  , encCset64
  , unsignedCond
  , encLdpPost64
  , encLdr64
  , encLdrReg64
  , encLdrb
  , encLsl64
  , encLsr64
  , encMovk
  , encMovz
  , encMul64
  , encOrr64
  , encRet
  , encSdiv64
  , encStpPre64
  , encStr64
  , encStrb
  , encSubImm64
  , encSubReg64
  , encSvc
  , encUbfx64
  )
import CodeAtom
  ( ArchABI (..)
  , CodeAtom (..)
  , RelocFixup (..)
  , RelocKind (..)
  , Store
  , applyCodeReloc
  , mkAtom
  )
import qualified Data.Map.Strict as Map
import AArch64NcgMovOpt (movU64Words)
import AArch64NcgPeephole (encLdpOff64, fuseCmpZeroBranch, isNopMove)
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Word (Word8, Word16, Word32, Word64)
import GHC.Float (castDoubleToWord64, castWord32ToFloat)
import GotImageSection (ghcEntryGotSymbol)
import Control.Monad (foldM)
import Numeric (readHex)
import GotInfoLayout
  ( ClosureKind (..)
  , ColdInfoEntry (..)
  , InfoId
  , InfoRegistry
  , coldTableToBytes
  , emptyRegistry
  , packClosureHeader
  , registerInfo
  , unRegistry
  )
import Jstg.Ast (AstDoc)
import MstgAst
import MstgBridge (fromJstgDoc)
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import MstgLint (LintError (..))
import qualified Data.Set as Set

-- Note [B3 Codegen Atoms Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- O(N log N) slice (@perf/native-codegen-atoms-b3@): the module-assembly
-- passes below used to scan plain association lists once per query.
-- 'sortNubB3' replaces the quadratic insertion sort plus @foldr@-@elem@
-- dedup with one 'Set.fromList'/'Set.toAscList' round trip; 'nubOrdB3'
-- (first occurrence, exactly 'Data.List.nub' for 'Ord' elements) and
-- 'nubLastB3' (last occurrence, exactly the old @foldr@-@elem@ 'nubStr':
-- reverse, dedup, reverse) replace the quadratic dedup walks; and
-- 'reachSetB3' replaces the visited-list graph walk with a
-- visited-'Set.Set' worklist, so repeated membership tests over function
-- names, reachability sets, and thunk keys cost O(log N) each. Slot
-- assignment, emission order, and every refusal diagnostic are
-- unchanged: 'reachOrdered'/'unreachOrdered' still follow 'allSorted'
-- order and 'reachSetB3' is consulted for membership only.
-- See Note [B3 Codegen Atoms Perf].

-- | First-occurrence-wins deduplication: exactly 'Data.List.nub' for
-- 'Ord' elements, in O(N log N) via a membership set.
-- See Note [B3 Codegen Atoms Perf].
nubOrdB3 :: Ord a => [a] -> [a]
nubOrdB3 = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | Last-occurrence-wins deduplication: exactly the old
-- @foldr (\x acc -> if x `elem` acc then acc else x : acc) []@
-- 'nubStr', in O(N log N). Reversing turns last-wins into first-wins
-- and back.
-- See Note [B3 Codegen Atoms Perf].
nubLastB3 :: Ord a => [a] -> [a]
nubLastB3 = reverse . nubOrdB3 . reverse

-- | Ascending unique list: exactly @nubStr (sortStr xs)@ for 'Ord'
-- elements, in one O(N log N) pass.
-- See Note [B3 Codegen Atoms Perf].
sortNubB3 :: Ord a => [a] -> [a]
sortNubB3 = Set.toAscList . Set.fromList

-- | Reachable-name set over an edge map from entry worklist roots:
-- exactly the membership accepted by the old visited-list 'reachFrom',
-- in O((V + E) log V) via a visited set.
-- See Note [B3 Codegen Atoms Perf].
reachSetB3 :: Map.Map String [String] -> [String] -> Set.Set String
reachSetB3 edges = go Set.empty
  where
    go seen [] = seen
    go seen (q : qs)
      | q `Set.member` seen = go seen qs
      | otherwise = go (Set.insert q seen) (Map.findWithDefault [] q edges ++ qs)

-- ------------------------------------------------------------ result

-- | One linked unit: CAS-keyed atoms, the info registry, serialized cold
-- bytes, ordered GOT symbols ('InfoId' order for functions), and the entry
-- symbol the image writers must use.
data CompiledNative = CompiledNative
  { cnAtoms :: [CodeAtom]
  , cnStore :: Store
  , cnRegistry :: InfoRegistry
  , cnColdBytes :: B.ByteString
  , cnGotSyms :: [String]
  , cnEntry :: String
  }
  deriving (Eq, Show)

-- | Linker-visible entry symbol per architecture.
nativeEntryFor :: ArchABI -> String
nativeEntryFor DarwinArm64 = "_main"
nativeEntryFor LinuxArm64 = "main"
nativeEntryFor LinuxX86_64 = "main"

-- | Fail-closed refusal prefix.
refuse :: String -> Either String a
refuse why = Left ("refuse-mstg: " ++ why)

-- | Unsigned comparison primops this lane lowers (single-binary NCG
-- parity surface; "MultiArchNativeCompiler" compares it against the
-- x86-64 lane's list).
-- See Note [Unsigned Word comparisons] in "Arm64MstgCodegen".
wordCmpPrimOps :: [String]
wordCmpPrimOps =
  [ "eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#"
  , "eqWord64#", "neWord64#", "ltWord64#", "leWord64#", "gtWord64#", "geWord64#"
  ]

-- ------------------------------------------------------------ Arch helpers

sysNumbers :: ArchABI -> Either String (Word32, Word32)
sysNumbers DarwinArm64 = Right (4, 1)
sysNumbers LinuxArm64 = Right (64, 93)
sysNumbers LinuxX86_64 = refuse "x86_64 is not an ARM64 target"

mmapNumber :: ArchABI -> Either String Word32
mmapNumber DarwinArm64 = Right 197
mmapNumber LinuxArm64 = Right 222
mmapNumber LinuxX86_64 = refuse "x86_64 is not an ARM64 target"

emitMovSys :: ArchABI -> Word8 -> Word32 -> Asm -> Asm
emitMovSys DarwinArm64 r n b = emitW (encMovk r 0x20 1) (emitW (encMovz r (n .&. 0xFFFF) 0) b)
emitMovSys LinuxArm64 r n b = emitW (encMovz r n 0) b
emitMovSys LinuxX86_64 _ _ b = b

-- ------------------------------------------------------------ mini assembler

-- | Word emitter with cross-atom relocs and intra-atom local labels.
data Asm = Asm
  { aWords :: [Word32]
  , aRelocs :: [RelocFixup]
  , aLocals :: [(Int, RelocKind, Int)]
  , aLabels :: Map.Map Int Int
  , aNext :: Int
  }

emptyAsm :: Asm
emptyAsm = Asm [] [] [] Map.empty 0

-- See Note [AArch64 NCG general peephole selection] in
-- 'AArch64NcgPeephole': redundant @ORR Xd, XZR, Xd@ self-moves never
-- reach the atom (a semantic nop under every machine state).
emitW :: Word32 -> Asm -> Asm
emitW w b
  | isNopMove w = b
  | otherwise = b {aWords = aWords b ++ [w]}

emitRelocW :: Word32 -> RelocKind -> String -> Int -> Asm -> Asm
emitRelocW w k tgt add b =
  b {aWords = aWords b ++ [w], aRelocs = aRelocs b ++ [RelocFixup (4 * length (aWords b)) k tgt add]}

newLabel :: Asm -> (Int, Asm)
newLabel b = (aNext b, b {aNext = aNext b + 1})

defLabel :: Int -> Asm -> Asm
defLabel l b = b {aLabels = Map.insert l (4 * length (aWords b)) (aLabels b)}

branchLocal :: Word32 -> RelocKind -> Int -> Asm -> Asm
branchLocal w k l b =
  b {aWords = aWords b ++ [w], aLocals = aLocals b ++ [(4 * length (aWords b), k, l)]}

finishAsm :: Asm -> Either String (B.ByteString, [RelocFixup])
finishAsm b = do
  patched <- mapM patchLocal (zip [0 ..] (aWords b))
  Right (B.concat (map wordLE patched), aRelocs b)
  where
    wordLE w =
      B.pack
        [ fromIntegral (w .&. 0xFF)
        , fromIntegral ((w `shiftR` 8) .&. 0xFF)
        , fromIntegral ((w `shiftR` 16) .&. 0xFF)
        , fromIntegral ((w `shiftR` 24) .&. 0xFF)
        ]
    patchLocal (idx, w) = do
      let off = 4 * idx
      case [x | x@(o, _, _) <- aLocals b, o == off] of
        [] -> Right w
        [(_, k, l)] -> do
          tgt <- maybe (refuse "undefined local label") Right (Map.lookup l (aLabels b))
          applyCodeReloc (fromIntegral off) k (fromIntegral tgt) w
        _ -> refuse "duplicate local fixup"

-- | @MOVZ@\/@MOVK@ a 32-bit immediate (rejects wider values).
emitMovU32 :: Word8 -> Word32 -> Asm -> Either String Asm
emitMovU32 r n b
  | n <= 0xFFFF = Right (emitW (encMovz r n 0) b)
  | otherwise =
      Right (emitW (encMovk r ((n `shiftR` 16) .&. 0xFFFF) 1) (emitW (encMovz r (n .&. 0xFFFF) 0) b))

-- See Note [AArch64 NCG minimal MOVZ/MOVK materialization] in
-- 'AArch64NcgMovOpt': the word-minimal sequence (dead zero-half-word
-- @MOVK@ writes elided), so small literals cost 1 word, not 4.
emitMovU64 :: Word8 -> Word64 -> Asm -> Asm
emitMovU64 r v b = emitWordList b (movU64Words r v)
  where
    -- Total: explicit strict recursion over emitted words (no bare 'foldl'').
    emitWordList :: Asm -> [Word32] -> Asm
    emitWordList a [] = a
    emitWordList a (w : rest) =
      let a' = emitW w a in a' `seq` emitWordList a' rest

-- ------------------------------------------------------------ extra encoders
-- | @AND Xd, Xn, Xm@ (shifted register, no shift).
encAndReg64 :: Word8 -> Word8 -> Word8 -> Word32
encAndReg64 rd rn rm = 0x8A000000 .|. ((fromIntegral rm .&. 0x1F) `shiftL` 16) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @EOR Xd, Xn, Xm@ (shifted register, no shift).
encEorReg64 :: Word8 -> Word8 -> Word8 -> Word32
encEorReg64 rd rn rm = 0xCA000000 .|. ((fromIntegral rm .&. 0x1F) `shiftL` 16) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @UDIV Xd, Xn, Xm@ (unsigned divide).
encUdiv64 :: Word8 -> Word8 -> Word8 -> Word32
encUdiv64 rd rn rm = 0x9AC00800 .|. ((fromIntegral rm .&. 0x1F) `shiftL` 16) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @MSUB Xd, Xn, Xm, Xa@ (@Xd = Xa - Xn * Xm@).
encMsub64 :: Word8 -> Word8 -> Word8 -> Word8 -> Word32
encMsub64 rd rn rm ra =
  0x9B008000
    .|. ((fromIntegral rm .&. 0x1F) `shiftL` 16)
    .|. ((fromIntegral ra .&. 0x1F) `shiftL` 10)
    .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5)
    .|. (fromIntegral rd .&. 0x1F)

-- | @ASR Xd, Xn, #sh@.
encAsr64 :: Word8 -> Word8 -> Word32 -> Word32
encAsr64 rd rn sh = 0x93400000 .|. ((sh .&. 0x3F) `shiftL` 16) .|. (63 `shiftL` 10) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- Note [General variable shifts]
-- GHC 9.14 emits @uncheckedShiftL#@\/@uncheckedShiftRL#@ (Word#) and
-- @uncheckedIShiftL#@\/@uncheckedIShiftRA#@\/@uncheckedIShiftRL#@ (Int#)
-- with variable counts (e.g. tier2 @bytestring-builder-binary@ word
-- assembly); the legacy @uncheckedIShl#@\/@uncheckedIShr#@ spellings
-- never occur but stay accepted as aliases. Literal counts use
-- immediate shifts; variable counts use @LSLV@\/@LSRV@\/@ASRV@, whose
-- counts are the low 6 bits -- the same mod-64 masking as WasmGC
-- @i64.shl@ (INV-TEST-004 parity).
--
-- | @LSLV Xd, Xn, Xm@ (logical shift left by register).
encLslv64 :: Word8 -> Word8 -> Word8 -> Word32
encLslv64 rd rn rm = 0x9AC02000 .|. ((fromIntegral rm .&. 0x1F) `shiftL` 16) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @LSRV Xd, Xn, Xm@ (logical shift right by register).
encLsrv64 :: Word8 -> Word8 -> Word8 -> Word32
encLsrv64 rd rn rm = 0x9AC02400 .|. ((fromIntegral rm .&. 0x1F) `shiftL` 16) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @ASRV Xd, Xn, Xm@ (arithmetic shift right by register).
encAsrv64 :: Word8 -> Word8 -> Word8 -> Word32
encAsrv64 rd rn rm = 0x9AC02800 .|. ((fromIntegral rm .&. 0x1F) `shiftL` 16) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- Note [Word bit-count and byteswap]
-- GHC 9.14 lowers the @tier2\/word-bitops@ direct primops to
-- @popCnt64#@\/@popCnt#@, @clz64#@\/@clz#@, @ctz64#@\/@ctz#@ and
-- @byteSwap64#@\/@byteSwap#@ (the @Word#@\/@Word64#@ spellings share the
-- 64-bit machine model, INV-COMP-003, so each pair lowers identically).
-- @clz64#@ is one @CLZ Xd, Xn@ (zero maps to 64, the same fail-closed
-- value as WasmGC @i64.clz@ and GHC's lowering); @ctz64#@ is
-- @RBIT Xd, Xn@ followed by @CLZ Xd, Xd@ (reversal turns trailing zeros
-- into leading zeros, and zero maps to 64 on every lane); @byteSwap64#@
-- is one @REV Xd, Xn@. @popCnt64#@ has no scalar GPR form, so it goes
-- through the vector unit: @FMOV D0, Xn@ moves the word into @V0@,
-- @CNT V0.8B, V0.8B@ counts per-byte bits, @ADDV B0, V0.8B@ sums the
-- eight bytes into @B0@, and @UMOV Wd, V0.B[0]@ zero-extends the count
-- to 64 bits. Only @V0@ is clobbered and no vector state lives across
-- primops (the backend is scalar-only), so no save\/restore is needed.
-- All four bases are verified against @clang -target arm64-apple-macos@
-- (@otool -tV@ disassembly) and live-executed on @aarch64-darwin@ by
-- @progBitCount@ in 'MstgDirectNativeCheck'.
--
-- | @CLZ Xd, Xn@ (count leading zeros; zero maps to 64).
encClz64 :: Word8 -> Word8 -> Word32
encClz64 rd rn = 0xDAC01000 .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @RBIT Xd, Xn@ (bit-reverse; pairs with @CLZ@ for @ctz64#@).
encRbit64 :: Word8 -> Word8 -> Word32
encRbit64 rd rn = 0xDAC00000 .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @REV Xd, Xn@ (64-bit byte-reverse for @byteSwap64#@).
encRev64 :: Word8 -> Word8 -> Word32
encRev64 rd rn = 0xDAC00C00 .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @FMOV Dd, Xn@ (move a GPR word into a SIMD register for @CNT@).
encFmovDFromX :: Word8 -> Word8 -> Word32
encFmovDFromX vd rn = 0x9E670000 .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral vd .&. 0x1F)

-- | @CNT Vd.8B, Vn.8B@ (per-byte population count).
encCnt8b :: Word8 -> Word8 -> Word32
encCnt8b vd vn = 0x0E205800 .|. ((fromIntegral vn .&. 0x1F) `shiftL` 5) .|. (fromIntegral vd .&. 0x1F)

-- | @ADDV Bd, Vn.8B@ (sum byte lanes into a scalar byte).
encAddvB :: Word8 -> Word8 -> Word32
encAddvB rd vn = 0x0E31B800 .|. ((fromIntegral vn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @UMOV Wd, Vn.B[0]@ (move byte lane 0 to a GPR, zero-extended).
encUmovWB0 :: Word8 -> Word8 -> Word32
encUmovWB0 rd vn = 0x0E013C00 .|. ((fromIntegral vn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- Note [Double-precision floating point]
-- GHC 9.14 lowers the @tier2@ @Double#@ family to the @##@ primops
-- (@+##@, @-##@, @*##@, @/##@, @negateDouble#@, @sqrtDouble#@,
-- @==##@\/@\/=##@\/@<##@\/@<=##@\/@>##@\/@>=##@, @int2Double#@,
-- @word2Double#@, @double2Int#@), while @MstgToWasmGc@ already accepts
-- the whole family on its @f64@ lane: this is the native lane that
-- agrees with it bit-for-bit (the spectral slice). Values ride GPRs as
-- their @u64@ bit patterns (the 64-bit machine model, INV-COMP-003):
-- @FMOV@ stages bits into @D0@\/@D1@, the scalar-double op runs, and
-- @FMOV@ stages the result bits back. @FMUL@\/@FDIV@\/@FADD@\/@FSUB@
-- are the scalar-double forms (@0x1E600800@\/@0x1E601800@\/
-- @0x1E602800@\/@0x1E603800@, @Rm@\/@Rn@\/@Rd@ in the usual fields),
-- @FNEG@\/@FSQRT@ are @0x1E614000@\/@0x1E61C000@, @FCMP@ is
-- @0x1E602000@, @SCVTF@\/@UCVTF Dd, Xn@ are @0x9E620000@\/
-- @0x9E630000@ (signed\/unsigned 64-bit integer to double) and
-- @FCVTZS Xd, Dn@ is @0x9E780000@ (double truncated to signed 64-bit;
-- out of range yields @0x8000000000000000@ on every lane, out of
-- contract like GHC). Only @D0@\/@D1@ are clobbered and no FP state
-- lives across primops (the backend is scalar), so no save\/restore.
-- Comparisons are @FCMP@ plus @CSET@: @==##@\/@\/=##@\/@>##@\/@>=##@
-- are single @CSET@s (unordered already reads false for @==##@,
-- @>##@, @>=##@ and true for @\/=##@), while @<##@\/@<=##@ and the
-- result with @CSET Xd, VC@ (unordered sets @N=0,V=1@, so a bare @LT@
-- would wrongly read true). Every base is verified against
-- @clang -target arm64-apple-macos@ (@otool -t@ raw words) and
-- live-executed on @aarch64-darwin@ by @progDoubleSpectral@ and
-- @progDoubleStraight@ in 'MstgDirectNativeCheck'. The narrow @Float#@
-- spellings stay refused (the documented next gap).
--
-- | @FADD Dd, Dn, Dm@ (scalar double add).
encFadd64 :: Word8 -> Word8 -> Word8 -> Word32
encFadd64 rd rn rm = 0x1E602800 .|. ((fromIntegral rm .&. 0x1F) `shiftL` 16) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @FSUB Dd, Dn, Dm@ (scalar double subtract).
encFsub64 :: Word8 -> Word8 -> Word8 -> Word32
encFsub64 rd rn rm = 0x1E603800 .|. ((fromIntegral rm .&. 0x1F) `shiftL` 16) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @FMUL Dd, Dn, Dm@ (scalar double multiply).
encFmul64 :: Word8 -> Word8 -> Word8 -> Word32
encFmul64 rd rn rm = 0x1E600800 .|. ((fromIntegral rm .&. 0x1F) `shiftL` 16) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @FDIV Dd, Dn, Dm@ (scalar double divide).
encFdiv64 :: Word8 -> Word8 -> Word8 -> Word32
encFdiv64 rd rn rm = 0x1E601800 .|. ((fromIntegral rm .&. 0x1F) `shiftL` 16) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @FNEG Dd, Dn@ (scalar double negate).
encFneg64 :: Word8 -> Word8 -> Word32
encFneg64 rd rn = 0x1E614000 .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @FSQRT Dd, Dn@ (scalar double square root).
encFsqrt64 :: Word8 -> Word8 -> Word32
encFsqrt64 rd rn = 0x1E61C000 .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @FCMP Dn, Dm@ (scalar double compare, sets @NZCV@; unordered sets
-- @N=0,Z=0,C=1,V=1@).
encFcmp64 :: Word8 -> Word8 -> Word32
encFcmp64 rn rm = 0x1E602000 .|. ((fromIntegral rm .&. 0x1F) `shiftL` 16) .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5)

-- | @SCVTF Dd, Xn@ (signed 64-bit integer to double).
encScvtf64 :: Word8 -> Word8 -> Word32
encScvtf64 rd rn = 0x9E620000 .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @UCVTF Dd, Xn@ (unsigned 64-bit integer to double).
encUcvtf64 :: Word8 -> Word8 -> Word32
encUcvtf64 rd rn = 0x9E630000 .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @FCVTZS Xd, Dn@ (double truncated to signed 64-bit).
encFcvtzs64 :: Word8 -> Word8 -> Word32
encFcvtzs64 rd rn = 0x9E780000 .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @FMOV Xd, Dn@ (move SIMD bits to a GPR).
encFmovXFromD :: Word8 -> Word8 -> Word32
encFmovXFromD rd rn = 0x9E660000 .|. ((fromIntegral rn .&. 0x1F) `shiftL` 5) .|. (fromIntegral rd .&. 0x1F)

-- | @CSET Xd, VC@ (@CSINC Xd, XZR, XZR, VS@: the shared @Cond@ type
-- does not name @VC = 0x7@, whose inverse is @VS = 0x6@). Guards the
-- unordered-sensitive @<##@\/@<=##@ rows (See Note [Double-precision
-- floating point]).
encCsetVC :: Word8 -> Word32
encCsetVC rd =
  0x9A800400
    .|. ((31 :: Word32) `shiftL` 16)
    .|. ((0x6 :: Word32) `shiftL` 12)
    .|. ((31 :: Word32) `shiftL` 5)
    .|. (fromIntegral rd .&. 0x1F)

-- 'encCset64'\/'invCond'\/'unsignedCond' now live in "Arm64MstgCodegen"
-- (See Note [Unsigned Word comparisons] there); they are byte-identical
-- to the local definitions this module used to carry.

-- ------------------------------------------------------------ shared runtime

-- | Entry prelude: @mmap@ a 16 MB bump arena, pin it in @X28@. Mirrors the
-- proven 'Arm64MstgCodegen' prelude byte-for-byte in behavior.
buildMmapPrelude :: ArchABI -> Asm -> Either String Asm
buildMmapPrelude arch b0 = do
  wMmap <- mmapNumber arch
  (_, wExit) <- sysNumbers arch
  b1 <- emitMovU32 1 0x4000000 (emitW (encOrr64 0 31 31) b0)
  let b2 = emitW (encMovz 2 3 0) b1
      b3 = emitW (encMovz 3 0x1002 0) b2
      b4 = emitW (encOrr64 4 31 31) b3
      b5 = emitW (encSubImm64 4 4 1) b4
      b6 = emitW (encOrr64 5 31 31) b5
      b7 = emitMovSys arch 16 wMmap b6
      b8 = emitW (encSvc 0) b7
      b9 = emitW (encOrr64 28 31 0) b8
      b10 = emitW (encAddImm64 1 0 1) b9
      (lOk, b11) = newLabel b10
      b12 = branchLocal (encCbnz64 1) Arm64CondBranch19 lOk b11
      b13 = emitW (encMovz 0 1 0) b12
      b14 = emitMovSys arch 16 wExit b13
      b15 = emitW (encSvc 0) b14
      b16 = defLabel lOk b15
  Right b16

-- | Shared @rt.print_u64@: print @X0@ as unsigned decimal. Same contract as
-- the proven printer (clobbers @X0@-@X6@, @X16@; preserves @X7@+).
-- The quotient is an unsigned @UDIV@: a signed @SDIV@ misprints every
-- value @>= 2^63@ (negative quotient and remainder poison the digit
-- loop), which bit-count\/byteswap outputs routinely reach.
buildPrint :: ArchABI -> Either String Asm
buildPrint arch = do
  (wSys, _) <- sysNumbers arch
  let b0 = emptyAsm
      b1 = emitW (encStpPre64 29 30 31 (-16)) b0
      b2 = emitW (encOrr64 29 31 31) b1
      b3 = emitW (encSubImm64 31 31 64) b2
      b4 = emitW (encAddImm64 1 31 63) b3
      b5 = emitW (encOrr64 2 31 0) b4
      b6 = emitW (encMovz 3 10 0) b5
      (lZero, b7) = newLabel b6
      (lLoop, b8) = newLabel b7
      (lWrite, b9) = newLabel b8
      b10 = branchLocal (encCbz64 2) Arm64CondBranch19 lZero b9
      b11 = defLabel lLoop b10
      b12 = emitW (encUdiv64 4 2 3) b11
      b13 = emitW (encMul64 5 4 3) b12
      b14 = emitW (encSubReg64 6 2 5) b13
      b15 = emitW (encAddImm64 6 6 48) b14
      b16 = emitW (encSubImm64 1 1 1) b15
      b17 = emitW (encStrb 6 1) b16
      b18 = emitW (encOrr64 2 31 4) b17
      b19 = branchLocal (encCbnz64 2) Arm64CondBranch19 lLoop b18
      b20 = branchLocal encB Arm64Branch26 lWrite b19
      b21 = defLabel lZero b20
      b22 = emitW (encMovz 6 48 0) b21
      b23 = emitW (encSubImm64 1 1 1) b22
      b24 = emitW (encStrb 6 1) b23
      b25 = defLabel lWrite b24
      b26 = emitW (encMovz 0 1 0) b25
      b27 = emitW (encAddImm64 2 31 63) b26
      b28 = emitW (encMovz 6 10 0) b27
      b29 = emitW (encStrb 6 2) b28
      b30 = emitW (encAddImm64 2 2 1) b29
      b31 = emitW (encSubReg64 2 2 1) b30
      b32 = emitMovSys arch 16 wSys b31
      b33 = emitW (encSvc 0) b32
      b34 = emitW (encAddImm64 31 31 64) b33
      b35 = emitW (encLdpPost64 29 30 31 16) b34
      b36 = emitW (encRet 30) b35
  Right b36

printSymName :: String
printSymName = "rt.print_u64"

-- | Print @X0@ then @exit(0)@.
emitPrintAndExit :: ArchABI -> Word32 -> Asm -> Either String Asm
emitPrintAndExit arch wExit b = do
  let b1 = emitRelocW encBl Arm64Branch26 printSymName 0 b
      b2 = emitW (encMovz 0 0 0) b1
      b3 = emitMovSys arch 16 wExit b2
  Right (emitW (encSvc 0) b3)

-- | GOT-indirect call of the function at @__ghc_entry_got[slot]@: clobbers
-- @X9@-@X11@, preserves @X0@-@X8@ inputs for the callee.
emitGotCall :: InfoId -> Asm -> Asm
emitGotCall slot b0 =
  let b1 = emitRelocW (encAdrp 9) Arm64Page21 ghcEntryGotSymbol 0 b0
      b2 = emitRelocW (encAddImm64 9 9 0) Arm64PageOff12 ghcEntryGotSymbol 0 b1
      b3 = emitW (encMovz 10 (slot .&. 0xFFFF) 0) b2
      b4 = emitW (encLdrReg64 11 9 10) b3
   in emitW (encBlr 11) b4

-- ------------------------------------------------------------ compile env

-- | Register\/stack environment: function args in @X0@-@X7@, @let@ scalars
-- in frame slots (byte offsets from @SP@ after the fixed frame head).
data Env = Env
  { envRegs :: Map.Map MstgIdent Word8
  , envSlots :: Map.Map MstgIdent Int
  , envThunks :: Map.Map MstgIdent (Int, InfoId)
  , envSelf :: String
  , envInfoIds :: Map.Map String InfoId
  }

emptyEnv :: String -> Map.Map String InfoId -> Env
emptyEnv self slots = Env Map.empty Map.empty Map.empty self slots

lookupVar :: Env -> MstgIdent -> Either String (Either Word8 Int)
lookupVar env ident =
  case Map.lookup ident (envRegs env) of
    Just r -> case checkA64AllocatableReg r of
      Left e -> Left e
      Right _ -> Right (Left r)
    Nothing -> case Map.lookup ident (envSlots env) of
      Just off -> Right (Right off)
      Nothing -> refuse ("unbound variable: " ++ show ident)

-- | Move a variable into a register.
emitVarMove :: Word8 -> Either Word8 Int -> Asm -> Asm
emitVarMove dst (Left src)
  | dst == src = id
  | otherwise = emitW (encOrr64 dst 31 src)
emitVarMove dst (Right off) = emitW (encLdr64 dst 31 (fromIntegral off))

-- | Spill @X0@ into a frame slot.
emitSpill :: Int -> Asm -> Asm
emitSpill off = emitW (encStr64 0 31 (fromIntegral off))

-- | Reload @n@ consecutive argument registers from @[SP, #0]@ upwards,
-- fusing adjacent pairs into single @LDP@s. The offsets stay 8 apart
-- ascending from the same base, so every pair meets the 'fuseLdpPair'
-- contract (in range, distinct registers, @SP@ base untouched).
-- See Note [AArch64 NCG general peephole selection] in
-- 'AArch64NcgPeephole'.
emitArgReloads :: Word8 -> Int -> Asm -> Asm
emitArgReloads base n b0 = go 0 b0
  where
    go i b
      | i + 1 < n =
          go (i + 2) (emitW (encLdpOff64 (base + fromIntegral i) (base + fromIntegral (i + 1)) 31 (8 * i)) b)
      | i < n = emitW (encLdr64 (base + fromIntegral i) 31 (fromIntegral (8 * i))) b
      | otherwise = b

-- | Compare @Rn@ against @v@ and branch to @lNext@ on not-equal: a @0@
-- literal fuses to @CBNZ@, wider values keep @CMP@\/@B.NE@. The decision
-- procedure is 'fuseCmpZeroBranch' (single source of truth); the fused
-- placeholder is patched by the same linker fixup as the @B.NE@ it
-- replaces. See Note [AArch64 NCG general peephole selection] in
-- 'AArch64NcgPeephole'.
emitCmpNeBranch :: Word8 -> Word64 -> Int -> Asm -> Asm
emitCmpNeBranch r v lNext b
  | v == 0 =
      case fuseCmpZeroBranch (encCmpImm64 r 0) (encBCond CondNE) of
        Right fused -> branchLocal fused Arm64CondBranch19 lNext b
        Left _ -> legacy
  | otherwise = legacy
  where
    legacy = branchLocal (encBCond CondNE) Arm64CondBranch19 lNext (emitW (encCmpImm64 r (fromIntegral v)) b)

frameBytes :: Int
frameBytes = 320

argScratch :: Int -> Int
argScratch i = 8 * i

primScratchSlot :: Int
primScratchSlot = 64

slotBase :: Int
slotBase = 80

maxSlots :: Int
maxSlots = 26

-- Note [w188-09 NCG frame and register gates]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'frameBytes', the spill windows built on it, and the argument-register
-- spill plan used to be bare constants: a typo silently emitted a
-- misaligned @SP@, a slot outside the frame, or an argument spilled from
-- the wrong register. 'checkArmFrameLayout' pins the whole layout (frame
-- total 16-aligned; staging window, prim-scratch pair, user window and
-- 'tmpSlot' pairwise disjoint inside @[0, frameBytes)@); 'checkArmSpill'
-- gates every allocated slot; 'checkArmArgReg' gates the spilled argument
-- registers (@x0@--@x7@). 'emitFunction' and 'emitStub' run the layout
-- gate first, so a bad constant fails the whole compile fail-closed
-- instead of emitting a corrupt atom.
-- See Note [w188-09 NCG frame and register gates] in 'AArch64NcgAbiOps'.

-- | Fail unless the module frame total is a positive 16-aligned size
-- whose prologue adjustment is imm12-encodable (delegates to
-- 'checkA64Frame'; See Note [w289-g04 A64 frame totals] in
-- "Arm64MstgCodegen").
checkArmFrame :: Either String Int
checkArmFrame = checkA64Frame frameBytes

-- | Fail unless @off@ is an 8-byte @SP@-relative spill slot of this frame.
checkArmSpill :: String -> Int -> Either String Int
checkArmSpill what off
  | off < 0 = refuse (what ++ ": spill offset is negative")
  | off `mod` 8 /= 0 = refuse (what ++ ": spill offset is not 8-aligned")
  | off + 8 > frameBytes = refuse (what ++ ": spill slot escapes the frame")
  | otherwise = Right off

-- | Pin the whole frame layout: every staging, prim-scratch, user and
-- 'tmpSlot' slot individually inside @[0, frameBytes)@ (not just the
-- window endpoints, so a non-monotone slot formula cannot slip a
-- middle slot out of the frame), and the windows pairwise disjoint.
checkArmFrameLayout :: Either String ()
checkArmFrameLayout = do
  _ <- checkArmFrame
  mapM_ (checkArmSpill "arg-staging") [argScratch i | i <- [0 .. 7]]
  mapM_ (checkArmSpill "prim-scratch") [primScratchSlot, primScratchSlot + 8]
  mapM_ (checkArmSpill "user") [slotBase + 8 * k | k <- [0 .. maxSlots - 1]]
  _ <- checkArmSpill "tmp" tmpSlot
  if argScratch 7 + 8 <= primScratchSlot
    && primScratchSlot + 16 <= slotBase
    && slotBase + 8 * maxSlots <= tmpSlot
    && tmpSlot + 8 <= frameBytes
    then Right ()
    else refuse "frame windows overlap"

-- Note [w289-g04 monotonic slot allocation and reload gates]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'nextSlot' used to derive the next free slot from the @Map@ sizes of
-- @envSlots@\/@envThunks@: inserting a binder that shadows an existing
-- one replaces its entry (size unchanged), so the next allocation
-- reissued a slot still owned by a live variable and silently aliased
-- the two. Allocation is now monotone in the highest allocated offset
-- ('nextSlot'), so a shadow always receives a fresh slot and deep
-- shadow nesting refuses @frame overflow@ instead of aliasing.
-- 'checkArmSlotOffsets' pins the allocation contract (each slot valid,
-- consecutive slots exactly 8 apart ascending, hence distinct);
-- 'checkArmArgReload' pins the fused reload plan (base register and
-- count within @X0@--@X30@ destinations, at most 8 reloads), which the
-- plain @LDP@\/@LDR@ encoders would otherwise mask or alias onto @XZR@.
-- See Note [w289-g04 monotonic slot allocation and reload gates].

-- Note [w290-g04 user-window slot runs]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'checkArmSlotOffsets' used to accept any in-frame 8-stepped run: the
-- single slot @[tmpSlot]@, and runs ending in it such as @[288, 296]@,
-- alias the in-frame scratch cell nested thunk stubs spill their cell
-- pointer into, and a run starting below @slotBase@ aliases the
-- argument-staging \/ prim-scratch windows. The gate now pins every
-- offset to the user window @[slotBase, slotBase + 8*(maxSlots-1)]@
-- ('checkArmSpill' still bounds it inside the frame).
-- See Note [w290-g04 user-window slot runs].

-- | Fail unless @offs@ is a valid ascending run of user-window frame
-- slots, each exactly 8 bytes past its predecessor (hence pairwise
-- distinct and disjoint from staging, prim-scratch and 'tmpSlot').
-- See Note [w290-g04 user-window slot runs].
checkArmSlotOffsets :: String -> [Int] -> Either String ()
checkArmSlotOffsets what offs = do
  mapM_ checkUser offs
  go offs
  where
    checkUser off
      | off < slotBase =
          refuse (what ++ ": user slot aliases the staging/prim-scratch window below slotBase: " ++ show off)
      | off > slotBase + 8 * (maxSlots - 1) =
          refuse (what ++ ": user slot escapes the user window toward tmpSlot: " ++ show off)
      | otherwise = checkArmSpill what off
    go (a : b : rest)
      | b - a == 8 = go (b : rest)
      | otherwise = refuse (what ++ ": slot offsets are not a distinct ascending 8-stepped run")
    go _ = Right ()

-- | Plan a run of @n@ consecutive user slots starting at @base@: the
-- exact offsets 'allocSlots' may hand out, validated as one run before
-- any binder is bound to them (See Note [w290-g04 user-window slot
-- runs]). A negative count, a base inside the staging\/prim-scratch
-- windows, or a run reaching the @tmpSlot@ cell refuses fail-closed.
planArmSpillRun :: Int -> Int -> Either String [Int]
planArmSpillRun base n
  | n < 0 = refuse ("spill run count is negative: " ++ show n)
  | otherwise = do
      let offs = [base + 8 * i | i <- [0 .. n - 1]]
      checkArmSlotOffsets "spill-run" offs
      Right offs

-- | Fail unless a call-staging plan of @n@ lanes fits the 8-slot
-- argument-staging window @argScratch 0..7@: lane 8 would land on
-- @primScratchSlot@ and silently alias live primop staging.
-- 'stageArgs' gates its 'maxArity' through this check.
-- See Note [w290-g04 user-window slot runs].
checkArmStagingCount :: Int -> Either String Int
checkArmStagingCount n
  | n < 0 = refuse ("staging lane count is negative: " ++ show n)
  | n > 8 = refuse "staging lane count exceeds 8 (lane 8 aliases primScratchSlot)"
  | otherwise = Right n

-- | Fail unless reloading @n@ argument registers starting at @base@
-- keeps every destination in @X0@--@X30@ (@X31@ is @XZR@\/@SP@, never a
-- reload destination) and @n@ within the 8-register argument file.
checkArmArgReload :: Word8 -> Int -> Either String ()
checkArmArgReload base n
  | n < 0 || n > 8 = refuse ("argument reload count outside 0..8: " ++ show n)
  | base > 30 = refuse ("argument reload base is not X0--X30: X" ++ show base)
  | fromIntegral base + n > 31 = refuse "argument reload escapes into X31 (XZR/SP)"
  | otherwise = Right ()

-- | Fail unless @r@ is an AAPCS64 argument register (@x0@--@x7@).
checkArmArgReg :: Int -> Either String Int
checkArmArgReg r
  | r >= 0 && r <= 7 = Right r
  | otherwise = refuse ("not an AAPCS64 argument register (want x0--x7): x" ++ show r)

-- ------------------------------------------------------------ literals

parseNumberLit :: String -> Either String Word64
parseNumberLit text =
  case reads text :: [(Integer, String)] of
    [(n, "")] | n >= 0 -> Right (fromIntegral (n :: Integer))
    [(n, "")] -> Right (fromIntegral (fromIntegral n :: Int))
    _ -> refuse ("bad numeric literal: " ++ text)

litWord :: MstgLit -> Either String Word64
litWord (NumberLit _ text) = parseNumberLit text
litWord (CharLit text) = case text of
  [c] -> Right (fromIntegral (fromEnum c))
  _ -> refuse ("bad char literal: " ++ text)
litWord NullAddrLit = Right 0
-- See Note [Double-precision floating point]: @DoubleBits@ holds 16
-- hex digits of the IEEE-754 binary64 pattern; @FloatBits@ holds 8 hex
-- digits of the binary32 pattern, widened exactly like
-- 'MstgToWasmGc.litDouble' (every @f32@ value is exact in @f64@).
litWord (DoubleBits bits) = doubleBits 16 bits
litWord (FloatBits bits) = do
  w <- doubleBits 8 bits
  Right (castDoubleToWord64 (realToFrac (castWord32ToFloat (fromIntegral w :: Word32)) :: Double))
litWord lit = refuse ("unsupported literal: " ++ show lit)

-- | Decode an exact-width hex bit pattern (see 'litWord').
doubleBits :: Int -> String -> Either String Word64
doubleBits width bits = case (length bits == width, readHex bits) of
  (True, [(w, "")]) | w <= limit -> Right w
  _ -> refuse ("bad float bits: " ++ bits)
  where
    limit = if width == 8 then 0xFFFFFFFF else 0xFFFFFFFFFFFFFFFF

-- | Evaluate an argument into a register (forcing thunks).
emitArgInto :: Env -> Ctx -> Word8 -> MstgArg -> Asm -> Either String Asm
emitArgInto _ _ctx dst (MLitArg lit) b = do
  v <- litWord lit
  Right (emitMovU64 dst v b)
emitArgInto env ctx dst (MVarArg ident) b = emitVarInto env ctx dst ident b

-- ------------------------------------------------------------ primops

-- Note [Heap byte arrays]
-- GHC 9.14 lowers the @ByteArray#@\/@MutableByteArray#@ kernel used by
-- the Tier-2 @bytearray-compare-copy@ canonical cell to six single-value
-- spellings (its STG kernel needs @newByteArray#@, @writeWord8Array#@,
-- @unsafeFreezeByteArray#@, @indexWord8Array#@, @copyByteArray#@ and
-- @compareByteArrays#@ alongside the already-supported @Word64#@
-- arithmetic). MSTG carries these state-erased: the @State#@ token is
-- threaded above MSTG by the real pipeline, so @newByteArray#@ takes the
-- size and yields the array pointer, @writeWord8Array#@\/@copyByteArray#@
-- yield @0@, and @unsafeFreezeByteArray#@ is the identity (mirroring the
-- @wasmByteArray*#@ intrinsics in 'MstgToWasmGc', which already erase
-- state the same way).
--
-- Layout on the @X28@ bump arena: one 8-byte length header word followed
-- by the payload rounded up to 8 bytes (@ADD #7@\/@LSR #3@\/@LSL #3@;
-- the arena stays 8-aligned exactly like 'emitAllocCon' cells). The
-- header is descriptive only (no collector scans it); element access
-- adds the 8-byte header bias after the index. @newByteArray#@ leaves the
-- payload uninitialized like GHC (the WasmGC lane zero-fills via
-- @array.new_default@: uninitialized reads are out of contract on every
-- lane, and every image below writes before reading). @compareByteArrays#@
-- returns the first differing byte difference (@a - b@, @memcmp@ order)
-- or @0@, consuming only its sign in tests. Boxed @Array#@\/@SmallArray#@
-- (pointer payloads, card marking) and multi-result carry primops
-- (@plusWord2#@, @addIntC#@, @subIntC#@) stay refused (documented next
-- gaps). Only @LDRB@ is a new encoder (@0x39400000@, verified against
-- @clang -target arm64-apple-macos@: @ldrb w0, [x1]@ is @39400020@);
-- every other word reuses the proven @ADD@\/@SUB@\/@CMP@\/@CBZ@\/@CBNZ@\/
-- @B@\/@B.cond@\/@MOVZ@\/@LDR@\/@STR@ bases, and the copy\/compare loops
-- are live-executed on @aarch64-darwin@ by @progByteArrayCopy@ and
-- @progByteArrayCompare@ in 'MstgDirectNativeCheck'.
--
-- Note [Word-lane arithmetic and conversions]
-- GHC 9.14 lowers @Word#@\/@Word64#@\/@Int64#@ arithmetic to the
-- @*Word#@\/@*Word64#@\/@*Int64#@ primop spellings (real tier1\/tier2
-- STG censuses: @word2Int#@ x17 in @word-bitops@, x38 in
-- @carry-overflow@; @plusWord64#@\/@timesWord64#@\/@subWord64#@,
-- @intToInt64#@\/@int64ToWord64#@, @word64ToWord#@ across @fib@,
-- @nqueens@, @bytestring-builder-binary@), while @MstgToWasmGc@ already
-- accepts the whole family on its @i64@ lane. The 64-bit machine model
-- (INV-COMP-003) makes every conversion below the identity; arithmetic
-- reuses the proven @ADD@\/@SUB@\/@MUL@\/@SDIV@\/@UDIV@ encoders, and
-- @narrow8\/16\/32Word#@ masks mirror @MstgToWasmGc.narrowMask@.
-- Unsigned @Word@ @\/@ @Word64@ comparisons are lowered (See Note
-- [Unsigned Word comparisons] in "Arm64MstgCodegen");
-- the Word bit-count\/byteswap primop family is lowered
-- (See Note [Word bit-count and byteswap]; see also the general
-- variable-shifts note).
--
-- | Lower one @MPrimOp@ into @X0@. Scratch: @X9@-@X13@ within a single
-- primop expansion (no live Haskell state lives in GPRs across the
-- expansion: 'emitArgInto' stages every operand from frame slots first,
-- and no call happens between staging and the result write; @X12@ is
-- already used transiently by 'emitApply'). Result in @X0@.
emitPrimOp :: Env -> Ctx -> String -> [MstgArg] -> Asm -> Either String Asm
emitPrimOp env ctx op args b = case (op, args) of
  ("+#", [a, c]) -> arith encAddReg64 a c b
  ("+#", _) -> refuse "arity: +# wants 2 args"
  ("-#", [a, c]) -> arith encSubReg64 a c b
  ("-#", _) -> refuse "arity: -# wants 2 args"
  ("*#", [a, c]) -> arith encMul64 a c b
  ("*#", _) -> refuse "arity: *# wants 2 args"
  ("quotInt#", [a, c]) -> arith encSdiv64 a c b
  ("quotInt#", _) -> refuse "arity: quotInt# wants 2 args"
  ("quotWord#", [a, c]) -> arith encUdiv64 a c b
  ("quotWord#", _) -> refuse "arity: quotWord# wants 2 args"
  -- Quotient first, then @MSUB@: the remainder needs the quotient in
  -- @X11@ before @X0 = X9 - X11 * X10@ runs (the swapped order read a
  -- stale @X11@ and returned garbage that @progQuotRem@ never observed,
  -- since it returns only the quotient).
  ("remInt#", [a, c]) -> do
    b1 <- evalBinOperands a c b
    Right (emitW (encMsub64 0 11 10 9) (emitW (encSdiv64 11 9 10) b1))
  ("remInt#", _) -> refuse "arity: remInt# wants 2 args"
  ("remWord#", [a, c]) -> do
    b1 <- evalBinOperands a c b
    Right (emitW (encMsub64 0 11 10 9) (emitW (encUdiv64 11 9 10) b1))
  ("remWord#", _) -> refuse "arity: remWord# wants 2 args"
  ("negateInt#", [a]) -> do
    b1 <- emitArgInto env ctx 9 a b
    Right (emitW (encSubReg64 0 31 9) b1)
  ("negateInt#", _) -> refuse "arity: negateInt# wants 1 arg"
  ("==#", [a, c]) -> cmpOp CondEQ a c b
  ("==#", _) -> refuse "arity: ==# wants 2 args"
  ("/=#", [a, c]) -> cmpOp CondNE a c b
  ("/=#", _) -> refuse "arity: /=# wants 2 args"
  ("<#", [a, c]) -> cmpOp CondLT a c b
  ("<#", _) -> refuse "arity: <# wants 2 args"
  ("<=#", [a, c]) -> cmpOp CondLE a c b
  ("<=#", _) -> refuse "arity: <=# wants 2 args"
  (">#", [a, c]) -> cmpOp CondGT a c b
  (">#", _) -> refuse "arity: ># wants 2 args"
  (">=#", [a, c]) -> cmpOp CondGE a c b
  (">=#", _) -> refuse "arity: >=# wants 2 args"
  -- See Note [Unsigned Word comparisons] in "Arm64MstgCodegen": the
  -- same @CMP@\/@CSET@ pair as the signed lane, unsigned condition.
  ("eqWord#", [a, c]) -> wordCmpOp CondEQ a c b
  ("eqWord#", _) -> refuse "arity: eqWord# wants 2 args"
  ("neWord#", [a, c]) -> wordCmpOp CondNE a c b
  ("neWord#", _) -> refuse "arity: neWord# wants 2 args"
  ("ltWord#", [a, c]) -> wordCmpOp CondLT a c b
  ("ltWord#", _) -> refuse "arity: ltWord# wants 2 args"
  ("leWord#", [a, c]) -> wordCmpOp CondLE a c b
  ("leWord#", _) -> refuse "arity: leWord# wants 2 args"
  ("gtWord#", [a, c]) -> wordCmpOp CondGT a c b
  ("gtWord#", _) -> refuse "arity: gtWord# wants 2 args"
  ("geWord#", [a, c]) -> wordCmpOp CondGE a c b
  ("geWord#", _) -> refuse "arity: geWord# wants 2 args"
  ("eqWord64#", [a, c]) -> wordCmpOp CondEQ a c b
  ("eqWord64#", _) -> refuse "arity: eqWord64# wants 2 args"
  ("neWord64#", [a, c]) -> wordCmpOp CondNE a c b
  ("neWord64#", _) -> refuse "arity: neWord64# wants 2 args"
  ("ltWord64#", [a, c]) -> wordCmpOp CondLT a c b
  ("ltWord64#", _) -> refuse "arity: ltWord64# wants 2 args"
  ("leWord64#", [a, c]) -> wordCmpOp CondLE a c b
  ("leWord64#", _) -> refuse "arity: leWord64# wants 2 args"
  ("gtWord64#", [a, c]) -> wordCmpOp CondGT a c b
  ("gtWord64#", _) -> refuse "arity: gtWord64# wants 2 args"
  ("geWord64#", [a, c]) -> wordCmpOp CondGE a c b
  ("geWord64#", _) -> refuse "arity: geWord64# wants 2 args"
  ("andI#", [a, c]) -> arith encAndReg64 a c b
  ("andI#", _) -> refuse "arity: andI# wants 2 args"
  ("and#", [a, c]) -> arith encAndReg64 a c b
  ("and#", _) -> refuse "arity: and# wants 2 args"
  ("orI#", [a, c]) -> arith encOrr64 a c b
  ("orI#", _) -> refuse "arity: orI# wants 2 args"
  ("or#", [a, c]) -> arith encOrr64 a c b
  ("or#", _) -> refuse "arity: or# wants 2 args"
  ("xorI#", [a, c]) -> arith encEorReg64 a c b
  ("xorI#", _) -> refuse "arity: xorI# wants 2 args"
  ("xor#", [a, c]) -> arith encEorReg64 a c b
  ("xor#", _) -> refuse "arity: xor# wants 2 args"
  -- See Note [Word-lane arithmetic and conversions].
  ("int2Word#", [a]) -> identMove a b
  ("int2Word#", _) -> refuse "arity: int2Word# wants 1 arg"
  ("word2Int#", [a]) -> identMove a b
  ("word2Int#", _) -> refuse "arity: word2Int# wants 1 arg"
  ("intToInt64#", [a]) -> identMove a b
  ("intToInt64#", _) -> refuse "arity: intToInt64# wants 1 arg"
  ("int64ToInt#", [a]) -> identMove a b
  ("int64ToInt#", _) -> refuse "arity: int64ToInt# wants 1 arg"
  ("int64ToWord64#", [a]) -> identMove a b
  ("int64ToWord64#", _) -> refuse "arity: int64ToWord64# wants 1 arg"
  ("word64ToInt64#", [a]) -> identMove a b
  ("word64ToInt64#", _) -> refuse "arity: word64ToInt64# wants 1 arg"
  ("word64ToWord#", [a]) -> identMove a b
  ("word64ToWord#", _) -> refuse "arity: word64ToWord# wants 1 arg"
  ("wordToWord64#", [a]) -> identMove a b
  ("wordToWord64#", _) -> refuse "arity: wordToWord64# wants 1 arg"
  ("word8ToWord#", [a]) -> identMove a b
  ("word8ToWord#", _) -> refuse "arity: word8ToWord# wants 1 arg"
  ("word16ToWord#", [a]) -> identMove a b
  ("word16ToWord#", _) -> refuse "arity: word16ToWord# wants 1 arg"
  ("word32ToWord#", [a]) -> identMove a b
  ("word32ToWord#", _) -> refuse "arity: word32ToWord# wants 1 arg"
  ("narrow8Word#", [a]) -> narrowMask 0xFF a b
  ("narrow8Word#", _) -> refuse "arity: narrow8Word# wants 1 arg"
  ("narrow16Word#", [a]) -> narrowMask 0xFFFF a b
  ("narrow16Word#", _) -> refuse "arity: narrow16Word# wants 1 arg"
  ("narrow32Word#", [a]) -> narrowMask 0xFFFFFFFF a b
  ("narrow32Word#", _) -> refuse "arity: narrow32Word# wants 1 arg"
  ("plusWord#", [a, c]) -> arith encAddReg64 a c b
  ("plusWord#", _) -> refuse "arity: plusWord# wants 2 args"
  ("minusWord#", [a, c]) -> arith encSubReg64 a c b
  ("minusWord#", _) -> refuse "arity: minusWord# wants 2 args"
  ("timesWord#", [a, c]) -> arith encMul64 a c b
  ("timesWord#", _) -> refuse "arity: timesWord# wants 2 args"
  ("plusWord64#", [a, c]) -> arith encAddReg64 a c b
  ("plusWord64#", _) -> refuse "arity: plusWord64# wants 2 args"
  ("subWord64#", [a, c]) -> arith encSubReg64 a c b
  ("subWord64#", _) -> refuse "arity: subWord64# wants 2 args"
  ("timesWord64#", [a, c]) -> arith encMul64 a c b
  ("timesWord64#", _) -> refuse "arity: timesWord64# wants 2 args"
  ("quotWord64#", [a, c]) -> arith encUdiv64 a c b
  ("quotWord64#", _) -> refuse "arity: quotWord64# wants 2 args"
  ("remWord64#", [a, c]) -> do
    b1 <- evalBinOperands a c b
    Right (emitW (encMsub64 0 11 10 9) (emitW (encUdiv64 11 9 10) b1))
  ("remWord64#", _) -> refuse "arity: remWord64# wants 2 args"
  ("plusInt64#", [a, c]) -> arith encAddReg64 a c b
  ("plusInt64#", _) -> refuse "arity: plusInt64# wants 2 args"
  ("subInt64#", [a, c]) -> arith encSubReg64 a c b
  ("subInt64#", _) -> refuse "arity: subInt64# wants 2 args"
  ("timesInt64#", [a, c]) -> arith encMul64 a c b
  ("timesInt64#", _) -> refuse "arity: timesInt64# wants 2 args"
  ("quotInt64#", [a, c]) -> arith encSdiv64 a c b
  ("quotInt64#", _) -> refuse "arity: quotInt64# wants 2 args"
  ("remInt64#", [a, c]) -> do
    b1 <- evalBinOperands a c b
    Right (emitW (encMsub64 0 11 10 9) (emitW (encSdiv64 11 9 10) b1))
  ("remInt64#", _) -> refuse "arity: remInt64# wants 2 args"
  ("negateInt64#", [a]) -> do
    b1 <- emitArgInto env ctx 9 a b
    Right (emitW (encSubReg64 0 31 9) b1)
  ("negateInt64#", _) -> refuse "arity: negateInt64# wants 1 arg"
  ("uncheckedIShl#", [a, c]) -> shiftOp encLslv64 encLsl64 a c b
  ("uncheckedIShl#", _) -> refuse "arity: uncheckedIShl# wants 2 args"
  ("uncheckedIShr#", [a, c]) -> shiftOp encAsrv64 encAsr64 a c b
  ("uncheckedIShr#", _) -> refuse "arity: uncheckedIShr# wants 2 args"
  ("uncheckedShiftL#", [a, c]) -> shiftOp encLslv64 encLsl64 a c b
  ("uncheckedShiftL#", _) -> refuse "arity: uncheckedShiftL# wants 2 args"
  ("uncheckedShiftRL#", [a, c]) -> shiftOp encLsrv64 encLsr64 a c b
  ("uncheckedShiftRL#", _) -> refuse "arity: uncheckedShiftRL# wants 2 args"
  ("uncheckedIShiftL#", [a, c]) -> shiftOp encLslv64 encLsl64 a c b
  ("uncheckedIShiftL#", _) -> refuse "arity: uncheckedIShiftL# wants 2 args"
  ("uncheckedIShiftRA#", [a, c]) -> shiftOp encAsrv64 encAsr64 a c b
  ("uncheckedIShiftRA#", _) -> refuse "arity: uncheckedIShiftRA# wants 2 args"
  ("uncheckedIShiftRL#", [a, c]) -> shiftOp encLsrv64 encLsr64 a c b
  ("uncheckedIShiftRL#", _) -> refuse "arity: uncheckedIShiftRL# wants 2 args"
  -- See Note [Word bit-count and byteswap].
  ("popCnt64#", [a]) -> popCountOp a b
  ("popCnt64#", _) -> refuse "arity: popCnt64# wants 1 arg"
  ("popCnt#", [a]) -> popCountOp a b
  ("popCnt#", _) -> refuse "arity: popCnt# wants 1 arg"
  ("clz64#", [a]) -> unOp encClz64 a b
  ("clz64#", _) -> refuse "arity: clz64# wants 1 arg"
  ("clz#", [a]) -> unOp encClz64 a b
  ("clz#", _) -> refuse "arity: clz# wants 1 arg"
  ("ctz64#", [a]) -> do
    b1 <- emitArgInto env ctx 9 a b
    Right (emitW (encClz64 0 0) (emitW (encRbit64 0 9) b1))
  ("ctz64#", _) -> refuse "arity: ctz64# wants 1 arg"
  ("ctz#", [a]) -> do
    b1 <- emitArgInto env ctx 9 a b
    Right (emitW (encClz64 0 0) (emitW (encRbit64 0 9) b1))
  ("ctz#", _) -> refuse "arity: ctz# wants 1 arg"
  ("byteSwap64#", [a]) -> unOp encRev64 a b
  ("byteSwap64#", _) -> refuse "arity: byteSwap64# wants 1 arg"
  ("byteSwap#", [a]) -> unOp encRev64 a b
  ("byteSwap#", _) -> refuse "arity: byteSwap# wants 1 arg"
  -- See Note [Double-precision floating point]: doubles ride GPRs as
  -- their @u64@ bit patterns; @D0@\/@D1@ are scratch.
  ("+##", [a, c]) -> f64bin encFadd64 a c b
  ("+##", _) -> refuse "arity: +## wants 2 args"
  ("-##", [a, c]) -> f64bin encFsub64 a c b
  ("-##", _) -> refuse "arity: -## wants 2 args"
  ("*##", [a, c]) -> f64bin encFmul64 a c b
  ("*##", _) -> refuse "arity: *## wants 2 args"
  ("/##", [a, c]) -> f64bin encFdiv64 a c b
  ("/##", _) -> refuse "arity: /## wants 2 args"
  ("negateDouble#", [a]) -> f64un encFneg64 a b
  ("negateDouble#", _) -> refuse "arity: negateDouble# wants 1 arg"
  ("sqrtDouble#", [a]) -> f64un encFsqrt64 a b
  ("sqrtDouble#", _) -> refuse "arity: sqrtDouble# wants 1 arg"
  ("==##", [a, c]) -> f64cmp CondEQ False a c b
  ("==##", _) -> refuse "arity: ==## wants 2 args"
  ("/=##", [a, c]) -> f64cmp CondNE False a c b
  ("/=##", _) -> refuse "arity: /=## wants 2 args"
  ("<##", [a, c]) -> f64cmp CondLT True a c b
  ("<##", _) -> refuse "arity: <## wants 2 args"
  ("<=##", [a, c]) -> f64cmp CondLE True a c b
  ("<=##", _) -> refuse "arity: <=## wants 2 args"
  (">##", [a, c]) -> f64cmp CondGT False a c b
  (">##", _) -> refuse "arity: >## wants 2 args"
  (">=##", [a, c]) -> f64cmp CondGE False a c b
  (">=##", _) -> refuse "arity: >=## wants 2 args"
  ("int2Double#", [a]) -> f64cvt encScvtf64 a b
  ("int2Double#", _) -> refuse "arity: int2Double# wants 1 arg"
  ("word2Double#", [a]) -> f64cvt encUcvtf64 a b
  ("word2Double#", _) -> refuse "arity: word2Double# wants 1 arg"
  ("double2Int#", [a]) -> do
    b1 <- emitArgInto env ctx 9 a b
    Right (emitW (encFcvtzs64 0 0) (emitW (encFmovDFromX 0 9) b1))
  ("double2Int#", _) -> refuse "arity: double2Int# wants 1 arg"
  ("tagToEnum#", [a]) -> do
    b1 <- emitArgInto env ctx 0 a b
    Right b1
  ("tagToEnum#", _) -> refuse "arity: tagToEnum# wants 1 arg"
  ("dataToTagSmall#", [a]) -> do
    b1 <- emitArgInto env ctx 0 a b
    Right b1
  ("dataToTagSmall#", _) -> refuse "arity: dataToTagSmall# wants 1 arg"
  -- See Note [Heap byte arrays].
  ("newByteArray#", [a]) -> byteNew a b
  ("newByteArray#", _) -> refuse "arity: newByteArray# wants 1 arg"
  ("writeWord8Array#", [a, c, d]) -> byteWrite a c d b
  ("writeWord8Array#", _) -> refuse "arity: writeWord8Array# wants 3 args"
  ("indexWord8Array#", [a, c]) -> byteIndex a c b
  ("indexWord8Array#", _) -> refuse "arity: indexWord8Array# wants 2 args"
  ("copyByteArray#", [a, c, d, e, f]) -> byteCopy a c d e f b
  ("copyByteArray#", _) -> refuse "arity: copyByteArray# wants 5 args"
  ("compareByteArrays#", [a, c, d, e, f]) -> byteCompare a c d e f b
  ("compareByteArrays#", _) -> refuse "arity: compareByteArrays# wants 5 args"
  ("unsafeFreezeByteArray#", [a]) -> identMove a b
  ("unsafeFreezeByteArray#", _) -> refuse "arity: unsafeFreezeByteArray# wants 1 arg"
  (name, _) -> refuse ("unsupported primop: " ++ name)
  where
    evalBinOperands a c b0 = do
      b1 <- emitArgInto env ctx 9 a b0
      let b2 = emitW (encStr64 9 31 (fromIntegral primScratchSlot)) b1
      b3 <- emitArgInto env ctx 10 c b2
      Right (emitW (encLdr64 9 31 (fromIntegral primScratchSlot)) b3)
    arith enc a c b0 = do
      b1 <- evalBinOperands a c b0
      Right (emitW (enc 0 9 10) b1)
    cmpOp cond a c b0 = do
      b1 <- evalBinOperands a c b0
      Right (emitW (encCset64 0 cond) (emitW (encCmpReg64 9 10) b1))
    -- See Note [Unsigned Word comparisons] in "Arm64MstgCodegen".
    wordCmpOp cond a c b0 = cmpOp (unsignedCond cond) a c b0
    -- See Note [Word-lane arithmetic and conversions]: the 64-bit
    -- machine model makes every conversion below the identity move.
    identMove a b0 = emitArgInto env ctx 0 a b0
    -- See Note [Word bit-count and byteswap]: one two-register form.
    unOp enc a b0 = do
      b1 <- emitArgInto env ctx 9 a b0
      Right (emitW (enc 0 9) b1)
    -- See Note [Double-precision floating point]: binary op through
    -- @D0@\/@D1@ (@FADD D0, D0, D1@ shape), result bits back to @X0@.
    f64bin enc a c b0 = do
      b1 <- evalBinOperands a c b0
      let b2 = emitW (encFmovDFromX 0 9) b1
          b3 = emitW (encFmovDFromX 1 10) b2
          b4 = emitW (enc 0 0 1) b3
      Right (emitW (encFmovXFromD 0 0) b4)
    -- See Note [Double-precision floating point]: unary op through
    -- @D0@ (@FNEG D0, D0@ shape), result bits back to @X0@.
    f64un enc a b0 = do
      b1 <- emitArgInto env ctx 9 a b0
      let b2 = emitW (encFmovDFromX 0 9) b1
          b3 = emitW (enc 0 0) b2
      Right (emitW (encFmovXFromD 0 0) b3)
    -- See Note [Double-precision floating point]: @FCMP D0, D1@ then
    -- @CSET@; the unordered-sensitive @<##@\/@<=##@ rows and the result
    -- with @CSET X11, VC@ (via 'encCsetVC').
    f64cmp cond vc a c b0 = do
      b1 <- evalBinOperands a c b0
      let b2 = emitW (encFmovDFromX 0 9) b1
          b3 = emitW (encFmovDFromX 1 10) b2
          b4 = emitW (encFcmp64 0 1) b3
          b5 = emitW (encCset64 0 cond) b4
      if vc
        then Right (emitW (encAndReg64 0 0 11) (emitW (encCsetVC 11) b5))
        else Right b5
    -- See Note [Double-precision floating point]: integer conversion
    -- through @D0@ (@SCVTF D0, X9@ shape), result bits back to @X0@.
    f64cvt enc a b0 = do
      b1 <- emitArgInto env ctx 9 a b0
      let b2 = emitW (enc 0 9) b1
      Right (emitW (encFmovXFromD 0 0) b2)
    -- See Note [Word bit-count and byteswap]: @FMOV@\/@CNT@\/@ADDV@\/
    -- @UMOV@ through @V0@ (scalar-only pipeline: no vector state lives
    -- across primops, so no save\/restore).
    popCountOp a b0 = do
      b1 <- emitArgInto env ctx 9 a b0
      let b2 = emitW (encFmovDFromX 0 9) b1
          b3 = emitW (encCnt8b 0 0) b2
          b4 = emitW (encAddvB 0 0) b3
      Right (emitW (encUmovWB0 0 0) b4)
    narrowMask mask a b0 = do
      b1 <- emitArgInto env ctx 9 a b0
      b2 <- emitMovU32 10 mask b1
      Right (emitW (encAndReg64 0 9 10) b2)
    -- See Note [General variable shifts].
    shiftOp encR encI a c b0 = case c of
      MLitArg lit -> do
        v <- litWord lit
        b1 <- emitArgInto env ctx 9 a b0
        let sh = fromIntegral (v .&. 63) :: Word32
        Right (emitW (encI 0 9 sh) b1)
      MVarArg _ -> do
        b1 <- evalBinOperands a c b0
        Right (emitW (encR 0 9 10) b1)
    -- See Note [Heap byte arrays]: header cell on the @X28@ bump arena.
    byteNew a b0 = do
      b1 <- emitArgInto env ctx 9 a b0
      let b2 = emitW (encStr64 9 28 0) b1
          b3 = emitW (encAddImm64 9 9 7) b2
          b4 = emitW (encLsr64 9 9 3) b3
          b5 = emitW (encLsl64 9 9 3) b4
          b6 = emitW (encAddImm64 9 9 8) b5
          b7 = emitW (encOrr64 0 31 28) b6
      Right (emitW (encAddReg64 28 28 9) b7)
    -- See Note [Heap byte arrays]: store one byte past the header.
    byteWrite a c d b0 = do
      b1 <- emitArgInto env ctx 9 a b0
      let b2 = emitW (encStr64 9 31 (fromIntegral primScratchSlot)) b1
      b3 <- emitArgInto env ctx 10 c b2
      let b4 = emitW (encStr64 10 31 (fromIntegral (primScratchSlot + 8))) b3
      b5 <- emitArgInto env ctx 11 d b4
      let b6 = emitW (encLdr64 9 31 (fromIntegral primScratchSlot)) b5
          b7 = emitW (encLdr64 10 31 (fromIntegral (primScratchSlot + 8))) b6
          b8 = emitW (encAddReg64 9 9 10) b7
          b9 = emitW (encAddImm64 9 9 8) b8
          b10 = emitW (encStrb 11 9) b9
      Right (emitW (encMovz 0 0 0) b10)
    -- See Note [Heap byte arrays]: zero-extended byte load.
    byteIndex a c b0 = do
      b1 <- evalBinOperands a c b0
      let b2 = emitW (encAddReg64 9 9 10) b1
          b3 = emitW (encAddImm64 9 9 8) b2
      Right (emitW (encLdrb 0 9) b3)
    -- See Note [Heap byte arrays]: byte copy loop, result @0@.
    byteCopy a c d e f b0 = do
      (pSrc, pDst, b1) <- bytePtrPair a c d e b0
      b2 <- emitArgInto env ctx 11 f b1
      let (lDone, b3) = newLabel b2
          (lLoop, b4) = newLabel b3
          b5 = branchLocal (encCbz64 11) Arm64CondBranch19 lDone b4
          b6 = defLabel lLoop b5
          b7 = emitW (encLdrb 12 pSrc) b6
          b8 = emitW (encStrb 12 pDst) b7
          b9 = emitW (encAddImm64 pSrc pSrc 1) b8
          b10 = emitW (encAddImm64 pDst pDst 1) b9
          b11 = emitW (encSubImm64 11 11 1) b10
          b12 = branchLocal (encCbnz64 11) Arm64CondBranch19 lLoop b11
          b13 = defLabel lDone b12
      Right (emitW (encMovz 0 0 0) b13)
    -- See Note [Heap byte arrays]: first-difference compare, @memcmp@ order.
    byteCompare a c d e f b0 = do
      (pA, pB, b1) <- bytePtrPair a c d e b0
      b2 <- emitArgInto env ctx 11 f b1
      let (lZero, b3) = newLabel b2
          (lLoop, b4) = newLabel b3
          (lDiff, b5) = newLabel b4
          (lEnd, b6) = newLabel b5
          b7 = branchLocal (encCbz64 11) Arm64CondBranch19 lZero b6
          b8 = defLabel lLoop b7
          b9 = emitW (encLdrb 12 pA) b8
          b10 = emitW (encLdrb 13 pB) b9
          b11 = emitW (encCmpReg64 12 13) b10
          b12 = branchLocal (encBCond CondNE) Arm64CondBranch19 lDiff b11
          b13 = emitW (encAddImm64 pA pA 1) b12
          b14 = emitW (encAddImm64 pB pB 1) b13
          b15 = emitW (encSubImm64 11 11 1) b14
          b16 = branchLocal (encCbnz64 11) Arm64CondBranch19 lLoop b15
          b17 = emitW (encMovz 0 0 0) b16
          b18 = branchLocal encB Arm64Branch26 lEnd b17
          b19 = defLabel lZero b18
          b20 = emitW (encMovz 0 0 0) b19
          b21 = branchLocal encB Arm64Branch26 lEnd b20
          b22 = defLabel lDiff b21
          b23 = emitW (encSubReg64 0 12 13) b22
          b24 = defLabel lEnd b23
      Right b24
    -- | Stage two @(array, index)@ pairs into pointer registers: returns
    -- the two pointer registers (always @X9@ and @X10@) and the 'Asm'
    -- with @X9 = arrA + idxA + 8@ and @X10 = arrB + idxB + 8@.
    bytePtrPair a c d e b0 = do
      b1 <- emitArgInto env ctx 9 a b0
      let b2 = emitW (encStr64 9 31 (fromIntegral primScratchSlot)) b1
      b3 <- emitArgInto env ctx 10 c b2
      let b4 = emitW (encLdr64 9 31 (fromIntegral primScratchSlot)) b3
          b5 = emitW (encAddReg64 9 9 10) b4
          b6 = emitW (encAddImm64 9 9 8) b5
          b7 = emitW (encStr64 9 31 (fromIntegral primScratchSlot)) b6
      b8 <- emitArgInto env ctx 10 d b7
      let b9 = emitW (encStr64 10 31 (fromIntegral (primScratchSlot + 8))) b8
      b10 <- emitArgInto env ctx 11 e b9
      let b11 = emitW (encLdr64 10 31 (fromIntegral (primScratchSlot + 8))) b10
          b12 = emitW (encAddReg64 10 10 11) b11
          b13 = emitW (encAddImm64 10 10 8) b12
          b14 = emitW (encLdr64 9 31 (fromIntegral primScratchSlot)) b13
      Right (9, 10, b14)

-- ------------------------------------------------------------ expressions

-- | Resolve a callee to its GOT slot. Locally-bound values are refused
-- (no shadowing: a local applied as a function is outside the subset).
resolveCall :: Env -> Ctx -> MstgIdent -> Either String InfoId
resolveCall env _ctx ident
  | Map.member ident (envRegs env)
      || Map.member ident (envSlots env)
      || Map.member ident (envThunks env) =
      refuse ("cannot apply a locally-bound value as a function: " ++ show ident)
  | otherwise = case Map.lookup (miName ident) (envInfoIds env) of
      Just iid -> Right iid
      Nothing -> refuse ("unknown call target: " ++ show ident)

-- | Stage an argument vector into caller scratch slots @[SP, #0..#8*(k-1)]@
-- so thunk forcing on later arguments never clobbers earlier register lanes.
stageArgs :: String -> Int -> Env -> Ctx -> [MstgArg] -> Asm -> Either String Asm
stageArgs label maxArity env ctx args b0
  | length args > maxArity = refuse label
  | otherwise = do
      _ <- checkArmStagingCount maxArity
      go (0 :: Int) args b0
  where
    go _ [] b = Right b
    go i (a : rest) b = do
      b1 <- emitArgInto env ctx 0 a b
      go (i + 1) rest (emitW (encStr64 0 31 (fromIntegral (argScratch i))) b1)

emitCallArgs :: Env -> Ctx -> [MstgArg] -> Asm -> Either String Asm
emitCallArgs env ctx args b0 = do
  b1 <- stageArgs "call arity exceeds 8 registers" 8 env ctx args b0
  checkArmArgReload 0 (length args)
  Right (emitArgReloads 0 (length args) b1)

-- | Emit a call through @__ghc_entry_got@; tail self-calls become a loop.
emitCall :: Env -> Ctx -> MstgIdent -> [MstgArg] -> Bool -> Int -> Asm -> Either String Asm
emitCall env ctx fun args isTail loopLabel b
  | isTail && notLocal && ("fn." ++ miName fun) == envSelf env = do
      b1 <- emitCallArgs env ctx args b
      Right (branchLocal encB Arm64Branch26 loopLabel b1)
  | Map.member fun (envThunks env) =
      refuse ("cannot apply a thunk as a function: " ++ show fun)
  | Map.member fun (envRegs env) || Map.member fun (envSlots env) =
      emitApply env ctx fun args b
  | otherwise = do
      slot <- resolveCall env ctx fun
      b1 <- emitCallArgs env ctx args b
      Right (emitGotCall slot b1)
  where
    notLocal =
      not (Map.member fun (envRegs env))
        && not (Map.member fun (envSlots env))
        && not (Map.member fun (envThunks env))

-- | Generic closure application: the callee is a heap @KindFun@ closure
-- pointer in a frame slot. Loads the header, extracts the @InfoId@ with
-- @LSR #32@, dispatches through @__ghc_entry_got@, and calls with the
-- closure in @X0@ and arguments from @X1@.
emitApply :: Env -> Ctx -> MstgIdent -> [MstgArg] -> Asm -> Either String Asm
emitApply env ctx cloIdent args b = do
  loc <- lookupVar env cloIdent
  b1 <- stageArgs "closure application exceeds 7 arguments" 7 env ctx args b
  checkArmArgReload 1 (length args)
  let b1Loaded = emitArgReloads 1 (length args) b1
      b2 = emitW (encOrr64 0 31 12) (emitVarMove 12 loc b1Loaded)
      b3 = emitW (encLdr64 9 12 0) b2
      b4 = emitW (encLsr64 10 9 32) b3
      b5 = emitRelocW (encAdrp 9) Arm64Page21 ghcEntryGotSymbol 0 b4
      b6 = emitRelocW (encAddImm64 9 9 0) Arm64PageOff12 ghcEntryGotSymbol 0 b5
      b7 = emitW (encLdrReg64 11 9 10) b6
  Right (emitW (encBlr 11) b7)

-- | Move a variable (or force a thunk variable) into a register. Forcing
-- a thunk loads its self-contained cell into @X0@ and dispatches through
-- @__ghc_entry_got[stubSlot]@.
emitVarInto :: Env -> Ctx -> Word8 -> MstgIdent -> Asm -> Either String Asm
emitVarInto env _ctx dst ident b =
  case Map.lookup ident (envThunks env) of
    Just (cellOff, stubSlot) -> do
      let b1 = emitW (encLdr64 0 31 (fromIntegral cellOff)) b
          b2 = emitGotCall stubSlot b1
      Right (if dst == 0 then b2 else emitW (encOrr64 dst 31 0) b2)
    Nothing -> do
      loc <- lookupVar env ident
      Right (emitVarMove dst loc b)

-- | Expression lowering. Result lands in @X0@ (tuples: @X0@, @X1@, ...).
-- 'isTail' enables self-tail-call loops to 'loopLabel'.
emitExpr :: Env -> MstgExpr -> Bool -> Int -> Ctx -> Asm -> Either String Asm
emitExpr env expr isTail loopLabel ctx b = case expr of
  MLit lit -> do
    v <- litWord lit
    Right (emitMovU64 0 v b)
  MVar ident -> emitVarInto env ctx 0 ident b
  MApp fun args -> emitCall env ctx fun args isTail loopLabel b
  MDirectCall fun args _ -> emitCall env ctx fun args isTail loopLabel b
  MPureRecCall fun args _ _ -> emitCall env ctx fun args isTail loopLabel b
  MOp (MPrimOp name) args _ _ -> emitPrimOp env ctx name args b
  MOp op _ _ _ -> refuse ("unsupported operation: " ++ show op)
  MUnboxedReturn _ args -> emitTupleArgs env ctx args b
  MLet rec binds body -> emitLet env rec binds body isTail loopLabel ctx b
  MLetNoEscape rec binds body -> emitLet env rec binds body isTail loopLabel ctx b
  MCase scrut bndr altType alts -> emitCase env scrut bndr altType alts isTail loopLabel ctx b
  MCon con args -> emitAllocCon env ctx con args b
  MAllocCon _ con args -> emitAllocCon env ctx con args b
  MTick _ inner -> emitExpr env inner isTail loopLabel ctx b
  MChargeBytes _ inner -> emitExpr env inner isTail loopLabel ctx b
  MSpeculativeEval _ fast _ -> emitExpr env fast isTail loopLabel ctx b
  MAllocSelector n con scrut -> emitSelector env ctx n con scrut b
  MRegionVirtualCon con args -> emitAllocCon env ctx con args b
  MTmcLoop {} -> refuse "MTmcLoop needs --opt-mstg worker-tier desugaring first"
  MManagedSlice {} -> refuse "MManagedSlice is outside the native subset"
  MSimdCountedLoop {} -> refuse "MSimdCountedLoop is outside the native subset"
  MMakeHaskellWeak {} -> refuse "MMakeHaskellWeak is outside the native subset"

emitTupleArgs :: Env -> Ctx -> [MstgArg] -> Asm -> Either String Asm
emitTupleArgs env ctx args b0 = do
  b1 <- stageArgs "unboxed tuple exceeds 4 lanes" 4 env ctx args b0
  checkArmArgReload 0 (length args)
  Right (emitArgReloads 0 (length args) b1)

-- | Single-field selector: @x0 = payload[n]@ of the heap object. Applied
-- to a thunk variable this projects the memo cell itself (never forcing),
-- which is the sanctioned primitive for observing memo state (@done@).
emitSelector :: Env -> Ctx -> Int -> MstgIdent -> MstgArg -> Asm -> Either String Asm
emitSelector env ctx n _con scrut b = case scrut of
  MVarArg ident -> case Map.lookup ident (envThunks env) of
    Just (cellOff, _) ->
      Right
        ( emitW (encLdr64 0 9 (fromIntegral (8 * (n + 1))))
            (emitW (encLdr64 9 31 (fromIntegral cellOff)) b)
        )
    Nothing -> strictPath
  MLitArg _ -> refuse "selector over a literal is outside the native subset"
  where
    strictPath = do
      b1 <- emitArgInto env ctx 9 scrut b
      Right (emitW (encLdr64 0 9 (fromIntegral (8 * (n + 1)))) b1)

-- ------------------------------------------------------------ module context

-- | Per-constructor layout: 'InfoId', tag, closure kind.
data ConInfo = ConInfo
  { ciId :: InfoId
  , ciTag :: Word16
  , ciKind :: ClosureKind
  } deriving (Eq, Show)

-- | A captured variable: the ident plus the stub slot when the capture is
-- itself a (cell-pointer) thunk, 'Nothing' for strict values.
type Capture = (MstgIdent, Maybe InfoId)

-- | Module-level lowering context (everything 'emitExpr' needs beyond 'Env').
data Ctx = Ctx
  { ctxArch :: ArchABI
  , ctxConInfo :: Map.Map String ConInfo
  , ctxFunSlots :: Map.Map String InfoId
  -- | Let-thunk stubs keyed by @show body@:
  -- @(stubSym, InfoId, body, captures)@.
  , ctxThunkMap :: Map.Map String (String, InfoId, MstgExpr, [Capture])
  , ctxSelTargets :: [MstgIdent]
  }

-- | True when a zero-arg @let@ binding needs a heap memo cell: lifted
-- (@ptr@\/@lifted@) bindings or bindings explicitly inspected via a selector.
-- Unlifted scalar (@int@\/@word@) bindings evaluate strictly into frame slots.
needsHeapThunk :: [MstgIdent] -> MstgBinder -> Bool
needsHeapThunk selIds b =
  binderReps b `elem` [[MstgRep "ptr"], [MstgRep "lifted"]]
    || binderIdent b `elem` selIds

-- | Collect variables scrutinized by @MAllocSelector@\/@MSelector@.
collectSelectorTargets :: MstgExpr -> [MstgIdent]
collectSelectorTargets expr = case expr of
  MAllocSelector _ _ (MVarArg i) -> [i]
  MLet _ binds body -> concatMap rhsSels binds ++ collectSelectorTargets body
  MLetNoEscape _ binds body -> concatMap rhsSels binds ++ collectSelectorTargets body
  MCase scrut _ _ alts -> collectSelectorTargets scrut ++ concatMap (\(MstgAlt _ _ rhs) -> collectSelectorTargets rhs) alts
  MTick _ inner -> collectSelectorTargets inner
  MChargeBytes _ inner -> collectSelectorTargets inner
  MSpeculativeEval _ fast fallback -> collectSelectorTargets fast ++ collectSelectorTargets fallback
  _ -> []
  where
    rhsSels (MstgBind _ rhs) = case rhs of
      MSelector _ _ (MVarArg i) -> [i]
      MClosure _ _ _ _ body _ _ -> collectSelectorTargets body
      MThunk inner -> collectSelectorTargets inner
      MSingleEntry inner -> collectSelectorTargets inner
      _ -> []

-- | All top-level function binders in a module (refuses non-function items).
collectFns :: MstgModule -> Either String [(MstgBinder, MstgRhs)]
collectFns mm = concat <$> mapM itemFns (mstgItems mm)
  where
    itemFns (MBindGroup _ binds) = mapM bindFn binds
    itemFns (MStringItem b _) = refuse ("string items are outside the native subset: " ++ miName (binderIdent b))
    bindFn (MstgBind b rhs@(MClosure {})) = Right (b, rhs)
    bindFn (MstgBind b _) = refuse ("top-level non-function binding is outside the native subset: " ++ miName (binderIdent b))

-- | Walk an expression collecting heap let-thunk bodies (@show@-keyed).
collectThunks :: [MstgIdent] -> MstgExpr -> [(String, MstgExpr)]
collectThunks selIds expr = case expr of
  MLet _ binds body -> concatMap rhsThunks binds ++ collectThunks selIds body
  MLetNoEscape _ binds body -> concatMap rhsThunks binds ++ collectThunks selIds body
  MCase scrut _ _ alts -> collectThunks selIds scrut ++ concatMap (\(MstgAlt _ _ rhs) -> collectThunks selIds rhs) alts
  MTick _ inner -> collectThunks selIds inner
  MChargeBytes _ inner -> collectThunks selIds inner
  MSpeculativeEval _ fast fallback -> collectThunks selIds fast ++ collectThunks selIds fallback
  _ -> []
  where
    rhsThunks (MstgBind b rhs) = case rhs of
      MClosure _ _ _ [] body _ _
        | needsHeapThunk selIds b -> (show body, body) : collectThunks selIds body
        | otherwise -> collectThunks selIds body
      MThunk inner
        | needsHeapThunk selIds b -> (show inner, inner) : collectThunks selIds inner
        | otherwise -> collectThunks selIds inner
      MSingleEntry inner
        | needsHeapThunk selIds b -> (show inner, inner) : collectThunks selIds inner
        | otherwise -> collectThunks selIds inner
      MClosure _ _ _ _ body _ _ -> collectThunks selIds body
      _ -> []

-- ------------------------------------------------------------ let / case / con

-- | Exactly one slot, or an internal error.
singleSlot :: [Int] -> Either String Int
singleSlot [off] = Right off
singleSlot _ = refuse "internal: slot allocation mismatch"


-- | Next free user slot: one past the highest slot allocated anywhere
-- in this environment lineage (monotone; See Note [w289-g04 monotonic
-- slot allocation and reload gates]). Deriving it from map sizes let a
-- shadowing insert (which replaces an entry without growing the map)
-- reissue a live slot.
nextSlot :: Env -> Int
nextSlot env = case highest of
  Just m -> m + 8
  Nothing -> slotBase
  where
    highest :: Maybe Int
    highest = foldr max Nothing (map Just (Map.elems (envSlots env) ++ map fst (Map.elems (envThunks env))))

allocSlots :: Env -> Int -> Either String [Int]
allocSlots env n = do
  let base = nextSlot env
  if n < 0 || base + 8 * n > slotBase + 8 * maxSlots
    then refuse "frame overflow: too many live let-bound scalars"
    else planArmSpillRun base n

-- | Lower @let@\/@let-no-escape@. Strict values spill to frame slots;
-- zero-argument closures become memoized GOT-forced thunk cells.
emitLet :: Env -> Bool -> [MstgBind] -> MstgExpr -> Bool -> Int -> Ctx -> Asm -> Either String Asm
emitLet env rec binds body isTail loopLabel ctx b
  | rec = refuse "recursive let is outside the native subset (use top-level recursion)"
  | otherwise = do
      offs <- allocSlots env (length binds)
      (env2, b2) <- bindAll env offs binds b
      emitExpr env2 body isTail loopLabel ctx b2
  where
    bindAll e [] [] acc = Right (e, acc)
    bindAll e (off : rest) (MstgBind binder rhs : more) acc = do
      (e2, acc2) <- bindOne e off binder rhs acc
      bindAll e2 rest more acc2
    bindAll _ _ _ _ = refuse "internal: let slot/bind count mismatch"
    bindOne e off binder rhs acc = case rhs of
      MClosure _ _ _ (_ : _) _ _ _ -> refuse ("local function is outside the native subset: " ++ miName (binderIdent binder))
      MClosure _ _ _ [] fbody _ _ -> bindZeroArg e off binder fbody acc
      MThunk fbody -> bindZeroArg e off binder fbody acc
      MSingleEntry fbody -> bindZeroArg e off binder fbody acc
      MConRhs _ con args _ -> do
        b1 <- emitAllocCon e ctx con args acc
        Right (e {envSlots = Map.insert (binderIdent binder) off (envSlots e)}, emitSpill off b1)
      MSelector n con scrut -> do
        b1 <- emitSelector e ctx n con scrut acc
        Right (e {envSlots = Map.insert (binderIdent binder) off (envSlots e)}, emitSpill off b1)
    bindZeroArg e off binder fbody acc
      | needsHeapThunk (ctxSelTargets ctx) binder = bindThunk e off binder fbody acc
      | otherwise = do
          b1 <- emitExpr e fbody False 0 ctx acc
          Right (e {envSlots = Map.insert (binderIdent binder) off (envSlots e)}, emitSpill off b1)
    bindThunk e off binder fbody acc = do
      let key = show fbody
      (_, stubSlot, _, caps) <- maybe (refuse "internal: thunk stub missing") Right (Map.lookup key (ctxThunkMap ctx))
      let hdr = packClosureHeader stubSlot 0 KindThunk
          b1 = emitMovU64 9 hdr acc
          b2 = emitW (encStr64 9 28 0) b1
          b3 = emitW (encStr64 31 28 8) b2
          b4 = emitW (encStr64 31 28 16) b3
      b4Caps <- storeThunkCaps e (0 :: Int) caps b4
      let cellBytes = 24 + 8 * length caps
          b5 = emitW (encStr64 28 31 (fromIntegral off)) b4Caps
          b6 = emitW (encAddImm64 28 28 (fromIntegral cellBytes)) b5
          e2 = e {envThunks = Map.insert (binderIdent binder) (off, stubSlot) (envThunks e)}
      Right (e2, b6)
    storeThunkCaps _ _ [] acc = Right acc
    storeThunkCaps e2 idx ((ident, mbStub) : rest) acc = do
      acc1 <- case mbStub of
        Just _ -> case Map.lookup ident (envThunks e2) of
          Just (cellOff, _) -> Right (emitW (encLdr64 10 31 (fromIntegral cellOff)) acc)
          Nothing -> refuse ("thunk capture shape mismatch: " ++ show ident)
        Nothing -> do
          loc <- lookupVar e2 ident
          Right (emitVarMove 10 loc acc)
      storeThunkCaps e2 (idx + 1) rest (emitW (encStr64 10 28 (fromIntegral (24 + 8 * idx))) acc1)

-- | Lower @case@: unboxed comparisons, ADT tag dispatch via @UBFX@, tuple
-- lanes, and default fallthrough. Payload binders spill to frame slots.
emitCase :: Env -> MstgExpr -> MstgBinder -> MstgAltType -> [MstgAlt] -> Bool -> Int -> Ctx -> Asm -> Either String Asm
emitCase env scrut bndr altType alts isTail loopLabel ctx b = case altType of
  MMultiAlt _ -> emitTupleCase env scrut bndr alts isTail loopLabel ctx b
  MAlgAlt _ -> emitTagCase env scrut bndr alts isTail loopLabel ctx b
  MPrimAlt _ -> emitPrimCase env scrut bndr alts isTail loopLabel ctx b
  MPolyAlt -> emitPrimCase env scrut bndr alts isTail loopLabel ctx b

emitTupleCase :: Env -> MstgExpr -> MstgBinder -> [MstgAlt] -> Bool -> Int -> Ctx -> Asm -> Either String Asm
emitTupleCase env scrut _bndr alts isTail loopLabel ctx b = case alts of
  [MstgAlt MDefaultAlt binders rhs] -> do
    b1 <- emitExpr env scrut False 0 ctx b
    bindTuple env binders rhs b1
  _ -> refuse "unboxed-tuple case wants a single default alternative"
  where
    bindTuple e binders rhs acc = do
      offs <- allocSlots e (length binders)
      let pairs = [(fromIntegral i :: Word8, off) | (i, off) <- zip [(0 :: Int) ..] offs]
          e2 =
            e
              { envSlots =
                  Map.fromList (zip (map binderIdent binders) offs)
                    `Map.union` envSlots e
              }
          acc1 = storeAll acc pairs
          storeLane a (reg, off) = emitW (encStr64 reg 31 (fromIntegral off)) a
          -- Total: explicit strict recursion over spill lanes (no bare 'foldl'').
          storeAll a [] = a
          storeAll a (pr : rest) =
            let a' = storeLane a pr in a' `seq` storeAll a' rest
      emitExpr e2 rhs isTail loopLabel ctx acc1

-- | Lower @case@ on an unboxed scalar: @MLitAlt@ chains plus an optional
-- trailing @MDefaultAlt@. The scrutinee spills to a frame slot first so
-- every alternative observes the same value.
emitPrimCase :: Env -> MstgExpr -> MstgBinder -> [MstgAlt] -> Bool -> Int -> Ctx -> Asm -> Either String Asm
emitPrimCase env scrut bndr alts isTail loopLabel ctx b = do
  b1 <- emitExpr env scrut False 0 ctx b
  offs0 <- allocSlots env 1
  off <- singleSlot offs0
  let b2 = emitSpill off b1
      e0 = env {envSlots = Map.insert (binderIdent bndr) off (envSlots env)}
      (lEnd, b3) = newLabel b2
  emitAlts e0 off lEnd alts b3
  where
    emitAlts _ _ lEnd [] acc = Right (defLabel lEnd acc)
    emitAlts e off lEnd (MstgAlt MDefaultAlt binders rhs : rest) acc = do
      (e2, acc1) <- bindExtra e binders off acc
      acc2 <- emitExpr e2 rhs isTail loopLabel ctx acc1
      emitAlts e off lEnd rest (branchLocal encB Arm64Branch26 lEnd acc2)
    emitAlts e off lEnd (MstgAlt (MLitAlt lit) binders rhs : rest) acc = do
      v <- litWord lit
      (e2, acc1) <- bindExtra e binders off acc
      let (lNext, acc2) = newLabel acc1
          acc3 = cmpLit off v lNext acc2
      acc4 <- emitExpr e2 rhs isTail loopLabel ctx acc3
      emitAlts e off lEnd rest (defLabel lNext (branchLocal encB Arm64Branch26 lEnd acc4))
    emitAlts _ _ _ (MstgAlt (MDataAlt _) _ _ : _) _ =
      refuse "data alternative in an unboxed case (use MAlgAlt)"
    cmpLit slot v lNext acc
      | v <= 0xFFF = emitCmpNeBranch 9 v lNext (emitW (encLdr64 9 31 (fromIntegral slot)) acc)
      | otherwise =
          branchLocal (encBCond CondNE) Arm64CondBranch19 lNext
            ( emitW (encCmpReg64 9 10)
                (emitW (encLdr64 9 31 (fromIntegral slot)) (emitMovU64 10 v acc))
            )
    bindExtra e [] _ acc = Right (e, acc)
    bindExtra e (binder : _) slot acc = do
      offs2 <- allocSlots e 1
      off2 <- singleSlot offs2
      let acc1 = emitW (encStr64 9 31 (fromIntegral off2)) (emitW (encLdr64 9 31 (fromIntegral slot)) acc)
      Right (e {envSlots = Map.insert (binderIdent binder) off2 (envSlots e)}, acc1)

-- | Lower @case@ on a heap constructor: @LDR@ the header, @UBFX@ the tag,
-- chain @MDataAlt@ comparisons, fall through to @MDefaultAlt@. Payload
-- fields spill to frame slots inside each matched arm.
emitTagCase :: Env -> MstgExpr -> MstgBinder -> [MstgAlt] -> Bool -> Int -> Ctx -> Asm -> Either String Asm
emitTagCase env scrut bndr alts isTail loopLabel ctx b = do
  b1 <- emitExpr env scrut False 0 ctx b
  ptrOffs <- allocSlots env 1
  ptrOff <- singleSlot ptrOffs
  let b2 = emitSpill ptrOff b1
      e0 = env {envSlots = Map.insert (binderIdent bndr) ptrOff (envSlots env)}
      (lEnd, b3) = newLabel b2
  emitAlts e0 ptrOff lEnd alts b3
  where
    emitAlts _ _ lEnd [] acc = Right (defLabel lEnd acc)
    emitAlts e ptrOff lEnd (MstgAlt MDefaultAlt binders rhs : rest) acc = do
      let accPtr = emitW (encLdr64 9 31 (fromIntegral ptrOff)) acc
      (e2, acc1) <- bindPayload e binders accPtr
      acc2 <- emitExpr e2 rhs isTail loopLabel ctx acc1
      emitAlts e ptrOff lEnd rest (branchLocal encB Arm64Branch26 lEnd acc2)
    emitAlts e ptrOff lEnd (MstgAlt (MDataAlt con) binders rhs : rest) acc = do
      ConInfo _ tag _ <- maybe (refuse ("unknown constructor: " ++ miName con)) Right (Map.lookup (miName con) (ctxConInfo ctx))
      let (lNext, acc0) = newLabel acc
          accPtr = emitW (encLdr64 9 31 (fromIntegral ptrOff)) acc0
          accHdr = emitW (encLdr64 10 9 0) accPtr
          accTag = emitW (encUbfx64 10 10 8 16) accHdr
          accCmp = emitCmpNeBranch 10 (fromIntegral tag) lNext accTag
      (e2, acc1) <- bindPayload e binders accCmp
      acc2 <- emitExpr e2 rhs isTail loopLabel ctx acc1
      emitAlts e ptrOff lEnd rest (defLabel lNext (branchLocal encB Arm64Branch26 lEnd acc2))
    emitAlts _ _ _ (MstgAlt (MLitAlt _) _ _ : _) _ =
      refuse "literal alternative in an algebraic case (use MPrimAlt)"
    bindPayload e [] acc = Right (e, acc)
    bindPayload e binders acc = do
      offs <- allocSlots e (length binders)
      let pairs = zip binders offs
          e2 = e {envSlots = foldr (\(bd, off) m -> Map.insert (binderIdent bd) off m) (envSlots e) pairs}
          emitLoad a (bd, off) =
            emitW (encStr64 11 31 (fromIntegral off))
              (emitW (encLdr64 11 9 (fromIntegral (8 * (fieldIndex bd binders + 1)))) a)
          -- Total: explicit strict recursion over payload lanes (no bare 'foldl'').
          loadAll a [] = a
          loadAll a (pr : rest) =
            let a' = emitLoad a pr in a' `seq` loadAll a' rest
      Right (e2, loadAll acc pairs)

-- | Position of a binder in its alternative's binder list.
fieldIndex :: MstgBinder -> [MstgBinder] -> Int
fieldIndex bd = go 0
  where
    go _ [] = 0
    go n (x : xs)
      | binderIdent x == binderIdent bd = n
      | otherwise = go (n + 1) xs

-- ------------------------------------------------------------ functions

-- | Scratch slot inside every frame (below the user slots, above @SP@, so
-- callee frames can never clobber it and nested stubs use their own).
tmpSlot :: Int
tmpSlot = 296

-- | Frame prologue: @STP@ + @MOV X29, SP@ + @SUB SP, SP, #240@.
emitPrologue :: Asm -> Asm
emitPrologue b0 =
  let b1 = emitW (encStpPre64 29 30 31 (-16)) b0
      b2 = emitW (encOrr64 29 31 31) b1
   in emitW (encSubImm64 31 31 (fromIntegral (frameBytes - 16))) b2

-- | Frame epilogue: restore @SP@, @LDP@, @RET X30@.
emitEpilogue :: Asm -> Asm
emitEpilogue b0 =
  let b1 = emitW (encAddImm64 31 31 (fromIntegral (frameBytes - 16))) b0
      b2 = emitW (encLdpPost64 29 30 31 16) b1
   in emitW (encRet 30) b2

funSym :: MstgIdent -> String
funSym ident = "fn." ++ miName ident

-- | Emit one top-level function atom. Entry atoms get the @mmap@ prelude
-- plus print-and-exit; workers get a plain frame and @RET@.
emitFunction :: ArchABI -> Ctx -> Bool -> MstgBinder -> MstgRhs -> Either String CodeAtom
emitFunction arch ctx isEntry binder rhs = case rhs of
  MClosure _ _ _ args body _ _ -> do
    let sym = funSym (binderIdent binder)
        name = miName (binderIdent binder)
    if length args > 8
      then refuse ("function arity exceeds 8 registers: " ++ name)
      else Right ()
    -- The frame layout, then the spilled argument registers, are checked
    -- before any word is emitted (See Note [w188-09 NCG frame and register
    -- gates]).
    _ <- checkArmFrameLayout
    mapM_ checkArmArgReg [0 .. length args - 1]
    -- Arguments arrive in @X0@.. but calls clobber them, so spill to frame
    -- slots first; the tail loop re-spills on every iteration.
    let env0 = emptyEnv sym (ctxFunSlots ctx)
        b0 = emitPrologue emptyAsm
    b1 <- if isEntry then buildMmapPrelude arch b0 else Right b0
    offs <- allocSlots env0 (length args)
    let (lLoop, b1a) = newLabel b1
        b2 = defLabel lLoop b1a
        b4 = spillAll b2 (zip [0 ..] offs)
        spillArg acc (r, off) = emitW (encStr64 (fromIntegral (r :: Int)) 31 (fromIntegral off)) acc
        -- Total: explicit strict recursion over spilled registers (no bare 'foldl'').
        spillAll a [] = a
        spillAll a (pr : rest) =
          let a' = spillArg a pr in a' `seq` spillAll a' rest
        env1 =
          env0
            { envSlots =
                Map.fromList (zip (map binderIdent args) offs)
                  `Map.union` envSlots env0
            }
    b5 <- emitExpr env1 body True lLoop ctx b4
    b6 <-
      if isEntry
        then do
          (_, wExit) <- sysNumbers arch
          emitPrintAndExit arch wExit b5
        else Right (emitEpilogue b5)
    (code, relocs) <- finishAsm b6
    let aid = if isEntry then "prog." ++ name ++ ".entry" else sym
        exports = if isEntry then ["main", "_main", sym] else [sym]
    Right (mkAtom arch aid code B.empty 4 relocs exports [])
  _ -> refuse ("top-level right-hand side is not a function: " ++ miName (binderIdent binder))

-- | Emit one let-thunk force stub: @X0@ carries the cell pointer (with flat
-- captures stored at @[X0, #24 + 8*i]@); the fast path returns @[X0, #8]@
-- immediately when @[X0, #16] != 0@, and the slow path loads captures into
-- frame slots, evaluates the body, and memoizes the result.
emitStub :: ArchABI -> Ctx -> String -> InfoId -> MstgExpr -> [Capture] -> Either String CodeAtom
emitStub arch ctx sym _iid body caps = do
  _ <- checkArmFrameLayout
  let env0 = emptyEnv sym (ctxFunSlots ctx)
      b0 = emitPrologue emptyAsm
      b1Cell = emitW (encOrr64 9 31 0) b0
      b2 = emitW (encLdr64 10 9 16) b1Cell
      (lHit, b3) = newLabel b2
      b4 = branchLocal (encCbnz64 10) Arm64CondBranch19 lHit b3
      -- In-frame cell spill: nested stubs and callees own deeper frames,
      -- so they can never clobber this slot.
      b5 = emitW (encStr64 9 31 (fromIntegral tmpSlot)) b4
  (env1, b5Caps) <- spillCaptures env0 (0 :: Int) caps b5
  b6 <- emitExpr env1 body False 0 ctx b5Caps
  let b7 = emitW (encLdr64 9 31 (fromIntegral tmpSlot)) b6
      b8 = emitW (encStr64 0 9 8) b7
      b9 = emitW (encMovz 10 1 0) b8
      b10 = emitW (encStr64 10 9 16) b9
      b11 = defLabel lHit b10
      b12 = emitW (encLdr64 0 9 8) b11
      b13 = emitEpilogue b12
  (code, relocs) <- finishAsm b13
  Right (mkAtom arch sym code B.empty 4 relocs [sym] [])
  where
    spillCaptures e _ [] acc = Right (e, acc)
    spillCaptures e idx ((ident, mbStub) : rest) acc = do
      offs1 <- allocSlots e 1
      off <- singleSlot offs1
      let accLoad = emitW (encLdr64 10 9 (fromIntegral (24 + 8 * idx))) acc
          acc1 = emitW (encStr64 10 31 (fromIntegral off)) accLoad
          e1 = case mbStub of
            Just slot -> e {envThunks = Map.insert ident (off, slot) (envThunks e)}
            Nothing -> e {envSlots = Map.insert ident off (envSlots e)}
      spillCaptures e1 (idx + 1) rest acc1

-- ------------------------------------------------------------ driver

-- | Check that the target is an ARM64 ABI we can emit.
checkArch :: ArchABI -> Either String ()
checkArch LinuxX86_64 = refuse "x86_64 is not an ARM64 target"
checkArch _ = Right ()

-- | Entry-binder selection: @--entry@ name, else @main@, else the first
-- top-level function.
selectEntry :: String -> [MstgBinder] -> Either String MstgBinder
selectEntry want binders =
  case [b | b <- binders, miName (binderIdent b) == want] of
    (b : _) -> Right b
    []
      | want == "main" -> case binders of
          (b : _) -> Right b
          [] -> refuse "module has no top-level functions"
      | otherwise -> refuse ("entry function not found: " ++ want)

-- | Pointer-position bitmap for a constructor layout: bit @i@ set when field
-- @i@ is a heap reference. Scalar spellings are @int@\/@word@\/@char@\/
-- @bool@\/@float@\/@double@ (sized variants included); everything else is a
-- heap reference.
conBitmap :: MstgConLayout -> Word64
conBitmap layout = case layout of
  UnboxedLayout _ -> 0
  FieldReps reps -> go 0 0 reps
    where
      go _ acc [] = acc
      go i acc (r : rs)
        | isScalarRep (repSpelling r) = go (i + 1) acc rs
        | otherwise = go (i + 1) (acc .|. (1 `shiftL` i)) rs
      isScalarRep s =
        s `elem` ["int", "word", "char", "bool", "float", "double"]
          || s `elem` ["int8", "int16", "int32", "int64", "word8", "word16", "word32", "word64"]

-- | 'KindFun' for function-typed constructors, 'KindCon' otherwise.
conKind :: MstgDataCon -> ClosureKind
conKind (MstgDataCon con tycon _ _ _)
  | miName tycon `elem` ["Fun", "PAP", "Closure"] = KindFun
  | take 5 (miName con) == "MkFun" = KindFun
  | take 5 (miName con) == "MkPap" = KindFun
  | otherwise = KindCon

-- | Compile with an explicit entry-binder name.
compileMstgModuleWithEntry :: ArchABI -> String -> MstgModule -> Either String CompiledNative
compileMstgModuleWithEntry arch entryName mm =
  fmap fst (compileMstgModuleWithCache arch entryName Map.empty mm)

-- | Compile with an explicit entry-binder name and an optional pre-loaded
-- function-atom cache keyed by binder name. Cached functions bypass
-- 'emitFunction' completely; the returned @Int@ counts actual 'emitFunction'
-- invocations executed during this build.
compileMstgModuleWithCache :: ArchABI -> String -> Map.Map String CodeAtom -> MstgModule -> Either String (CompiledNative, Int)
compileMstgModuleWithCache arch entryName cachedFns mm = do
  checkArch arch
  fns <- collectFns mm
  let binders = map fst fns
  entryBinder <- selectEntry entryName binders
  let entryStr = miName (binderIdent entryBinder)
      fnNames = [miName (binderIdent b) | b <- binders]
      allSorted = sortNubB3 fnNames
      allSortedSet = Set.fromList allSorted
      fnEdges =
        Map.fromList
          [ ( miName (binderIdent b)
            , [miName i | i <- freeVarsExpr body, i `notElem` map binderIdent args, miName i `Set.member` allSortedSet]
            )
          | (b, MClosure _ _ _ args body _ _) <- fns
          ]
      hasFunCon = any (\dc -> conKind dc == KindFun) (mstgDataCons mm)
      directlyCalled = concat (Map.elems fnEdges)
      directlyCalledSet = Set.fromList directlyCalled
      funConTargets =
        if not hasFunCon
          then []
          else [miName (binderIdent b) | (b, MClosure _ _ _ (arg0 : _) _ _ _) <- fns, miName (binderIdent b) /= entryStr, miName (binderIdent b) `Set.notMember` directlyCalledSet, binderReps arg0 == [MstgRep "ptr"]]
      reachSet = reachSetB3 fnEdges (entryStr : funConTargets)
      reachOrdered = entryStr : filter (/= entryStr) (filter (`Set.member` reachSet) allSorted)
      reachOrderedSet = Set.fromList reachOrdered
      unreachOrdered = filter (`Set.notMember` reachOrderedSet) allSorted
      bodies = [(b, body) | (b, MClosure _ _ _ _ body _ _) <- fns]
      selIds = concatMap (collectSelectorTargets . snd) bodies
      reachBodies = [(b, body) | (b, body) <- bodies, miName (binderIdent b) `Set.member` reachOrderedSet]
      allThunkPairs = concatMap (collectThunks selIds . snd) bodies
      allThunkKeys = nubLastB3 (map fst allThunkPairs)
      reachThunkKeys = nubLastB3 (concatMap (map fst . collectThunks selIds . snd) reachBodies)
      reachThunkKeySet = Set.fromList reachThunkKeys
      unreachThunkKeys = filter (`Set.notMember` reachThunkKeySet) allThunkKeys
      nReachFns = length reachOrdered
      nReachThunks = length reachThunkKeys
      nUnreachFns = length unreachOrdered
      nAllThunks = length allThunkKeys
      funIds =
        Map.fromList
          ( zip reachOrdered ([0 ..] :: [InfoId])
              ++ zip unreachOrdered ([fromIntegral (nReachFns + nReachThunks) ..] :: [InfoId])
          )
      stubIds =
        Map.fromList
          ( zip reachThunkKeys ([fromIntegral nReachFns ..] :: [InfoId])
              ++ zip unreachThunkKeys ([fromIntegral (nReachFns + nReachThunks + nUnreachFns) ..] :: [InfoId])
          )
      nFns = nReachFns + nUnreachFns
      nThunks = nAllThunks
  -- Flat-closure capture classification: every let-thunk body maps to its
  -- locally-free variables (globals resolve directly and need no passing).
  let conNames = [miName con | MstgDataCon con _ _ _ _ <- mstgDataCons mm]
      globals = fnNames ++ conNames
  capMap <- classifyThunkCaptures selIds globals stubIds fns
  -- Constructor table: declared tags, kinds, bitmaps; ids follow stubs.
  conInfos <- assignCons (fromIntegral (nFns + nThunks)) (mstgDataCons mm)
  let resolveConIid dc defIid
        | conKind dc == KindFun =
            let explicit = drop 6 (miName (case dc of MstgDataCon c _ _ _ _ -> c))
             in case Map.lookup explicit funIds of
                  Just fiid -> fiid
                  Nothing -> case funConTargets of
                    (fn0 : _) -> Map.findWithDefault defIid fn0 funIds
                    [] -> defIid
        | otherwise = defIid
      conMap = Map.fromList [(miName con, ConInfo (resolveConIid dc iid) tag (conKind dc)) | (dc@(MstgDataCon con _ _ _ _), (iid, tag)) <- conInfos]
  thunkSpecs <- mapM (mkThunkSpec stubIds capMap allThunkPairs) (zip [(0 :: Int) ..] (reachThunkKeys ++ unreachThunkKeys))
  let ctx =
        Ctx
          { ctxArch = arch
          , ctxConInfo = conMap
          , ctxFunSlots = funIds
          , ctxThunkMap = Map.fromList thunkSpecs
          , ctxSelTargets = selIds
          }
  -- Registry: functions, then thunk stubs, then constructors.
  reg0 <- buildRegistry fns funIds
  reg1 <- buildThunkRegistry (Map.toList (ctxThunkMap ctx)) reg0
  reg2 <- buildConRegistry conInfos reg1
  let cold = coldTableToBytes (regEntries reg2)
      reachStubSyms = [sym | k <- reachThunkKeys, Just (sym, _, _, _) <- [Map.lookup k (ctxThunkMap ctx)]]
      gotSyms = [funSymByName n | n <- reachOrdered] ++ reachStubSyms
  printAtom <- buildPrintAtom arch
  fnResults <- mapM (emitOrReuseFn ctx entryStr) fns
  let fnAtoms = map fst fnResults
      codegenRuns = sum (map snd fnResults)
  stubAtoms <- mapM (emitStubAtom arch ctx) (Map.toList (ctxThunkMap ctx))
  let gotAtom = buildGotAtom arch gotSyms
      atoms = fnAtoms ++ stubAtoms ++ [printAtom, gotAtom]
      store = Map.fromList [(atomId a, a) | a <- atoms]
  Right
    ( CompiledNative
        { cnAtoms = atoms
        , cnStore = store
        , cnRegistry = reg2
        , cnColdBytes = cold
        , cnGotSyms = gotSyms
        , cnEntry = nativeEntryFor arch
        }
    , codegenRuns
    )
  where
    emitOrReuseFn ctxF entryWanted (binder, rhs) =
      case Map.lookup (miName (binderIdent binder)) cachedFns of
        Just cached -> Right (cached, 0)
        Nothing -> do
          fresh <- emitFunction arch ctxF (miName (binderIdent binder) == entryWanted) binder rhs
          Right (fresh, 1)
    -- See Note [B3 Codegen Atoms Perf]: the old quadratic 'nubStr',
    -- 'reachFrom', and 'sortStr' locals now live as the indexed top-level
    -- 'nubLastB3', 'reachSetB3', and 'sortNubB3'.
    assignCons _ [] = Right []
    assignCons next (dc@(MstgDataCon _ _ tag _ _) : rest) = do
      restAssigned <- assignCons (next + 1) rest
      Right ((dc, (next, fromIntegral tag)) : restAssigned)
    buildRegistry fnsIds funIdsMap = foldM addFn emptyRegistry (map fst fnsIds)
      where
        addFn reg binder = do
          let name = miName (binderIdent binder)
          iid <- maybe (refuse "internal: missing fun slot") Right (Map.lookup name funIdsMap)
          let arity = case lookup name [(miName (binderIdent b), length args) | (b, MClosure _ _ _ args _ _ _) <- fnsIds] of
                Just n -> fromIntegral n
                Nothing -> 0
          registerInfo iid (ColdInfoEntry 0 0 0 0 0 KindFun arity) reg
    buildThunkRegistry stubs reg = foldM addStub reg stubs
      where
        addStub r (_, (_, iid, _, _)) =
          registerInfo iid (ColdInfoEntry 0 2 0 0 0 KindThunk 0) r
    buildConRegistry conInfos reg = foldM addCon reg conInfos
      where
        addCon r (dc@(MstgDataCon _ _ _ arity layout), (iid, _)) = do
          let bitmap = conBitmap layout
              n = fromIntegral arity :: Word16
          registerInfo iid (ColdInfoEntry bitmap n 0 0 0 (conKind dc) n) r
    regEntries reg = Map.toList (unRegistry reg)
    funSymByName n = "fn." ++ n
    emitStubAtom archS ctxS (_, (sym, iid, stubBody, caps)) = emitStub archS ctxS sym iid stubBody caps

-- | Build one stub spec for a let-thunk body key.
mkThunkSpec :: Map.Map String InfoId -> Map.Map String [Capture] -> [(String, MstgExpr)] -> (Int, String) -> Either String (String, (String, InfoId, MstgExpr, [Capture]))
mkThunkSpec stubIds capMap thunkPairs (i, k) = do
  iid <- maybe (refuse "internal: thunk slot missing") Right (Map.lookup k stubIds)
  caps <- maybe (refuse "internal: unclassified thunk") Right (Map.lookup k capMap)
  body <- findBody k thunkPairs
  Right (k, ("thunk.s" ++ show i, iid, body, caps))
  where
    findBody key bs = case [b | (tk, b) <- bs, tk == key] of
      (b : _) -> Right b
      [] -> refuse ("internal: missing thunk body for key " ++ key)

-- | Classify every let-thunk body's locally-free variables to flat-closure
-- captures. Globals resolve directly; unbound idents are refused; the same
-- body key must classify identically at every site.
classifyThunkCaptures :: [MstgIdent] -> [String] -> Map.Map String InfoId -> [(MstgBinder, MstgRhs)] -> Either String (Map.Map String [Capture])
classifyThunkCaptures selIds globals slots fns = foldM walkFn Map.empty fns
  where
    walkFn acc (_, MClosure _ _ _ args body _ _) = walkExpr (argEnv args) body acc
    walkFn acc _ = Right acc
    argEnv args = Map.fromList [(binderIdent a, (False, Nothing)) | a <- args]
    isThunkBind b (MClosure _ _ _ [] _ _ _) = needsHeapThunk selIds b
    isThunkBind b (MThunk _) = needsHeapThunk selIds b
    isThunkBind b (MSingleEntry _) = needsHeapThunk selIds b
    isThunkBind _ _ = False
    keyOf b (MClosure _ _ _ [] bd _ _) | needsHeapThunk selIds b = Just (show bd)
    keyOf b (MThunk bd) | needsHeapThunk selIds b = Just (show bd)
    keyOf b (MSingleEntry bd) | needsHeapThunk selIds b = Just (show bd)
    keyOf _ _ = Nothing
    walkRhs benv b rhs acc = case rhs of
      MClosure _ _ _ [] body _ _
        | needsHeapThunk selIds b -> record benv body acc >>= walkExpr benv body
        | otherwise -> walkExpr benv body acc
      MClosure _ _ _ _ body _ _ -> walkExpr benv body acc
      MThunk body
        | needsHeapThunk selIds b -> record benv body acc >>= walkExpr benv body
        | otherwise -> walkExpr benv body acc
      MSingleEntry body
        | needsHeapThunk selIds b -> record benv body acc >>= walkExpr benv body
        | otherwise -> walkExpr benv body acc
      _ -> Right acc
    walkExpr benv expr acc = case expr of
      MLet _ binds rest -> bindWalk benv binds rest acc
      MLetNoEscape _ binds rest -> bindWalk benv binds rest acc
      MCase scrut bndr _ alts -> do
        acc1 <- walkExpr benv scrut acc
        foldM (walkAlt (extendAlt benv bndr)) acc1 alts
      MTick _ inner -> walkExpr benv inner acc
      MChargeBytes _ inner -> walkExpr benv inner acc
      MSpeculativeEval _ fast fallback -> walkExpr benv fast acc >>= walkExpr benv fallback
      _ -> Right acc
    bindWalk benv binds rest acc = do
      let benv2 = foldr (\(MstgBind b rhs) m -> Map.insert (binderIdent b) (isThunkBind b rhs, keyOf b rhs) m) benv binds
      acc1 <- foldM (\a (MstgBind b rhs) -> walkRhs benv2 b rhs a) acc binds
      walkExpr benv2 rest acc1
    walkAlt benv acc (MstgAlt _ binders rhs) =
      walkExpr (foldr (\b m -> Map.insert (binderIdent b) (False, Nothing) m) benv binders) rhs acc
    extendAlt benv bndr = Map.insert (binderIdent bndr) (False, Nothing) benv
    record benv body acc = do
      caps <- mapM (classCap benv) [i | i <- freeVarsExpr body, miName i `notElem` globals]
      case Map.lookup (show body) acc of
        Nothing -> Right (Map.insert (show body) caps acc)
        Just old
          | old == caps -> Right acc
          | otherwise -> refuse "thunk capture shape mismatch across sites"
    classCap benv ident = case Map.lookup ident benv of
      Just (True, Just k) -> case Map.lookup k slots of
        Just s -> Right (ident, Just s)
        Nothing -> refuse "internal: thunk capture slot missing"
      Just (True, Nothing) -> refuse ("internal: thunk capture without key: " ++ show ident)
      Just (False, _) -> Right (ident, Nothing)
      Nothing -> refuse ("unbound variable in thunk body: " ++ show ident)

-- | Print atom for the shared decimal printer.
buildPrintAtom :: ArchABI -> Either String CodeAtom
buildPrintAtom arch = do
  b <- buildPrint arch
  (code, relocs) <- finishAsm b
  Right (mkAtom arch "rt.print_u64" code B.empty 4 relocs [printSymName] [])

-- | GOT carrier atom: zeroed slots with 'Abs64' fixups per entry symbol.
buildGotAtom :: ArchABI -> [String] -> CodeAtom
buildGotAtom arch syms =
  mkAtom arch "prog.got" B.empty (B.replicate (8 * length syms) 0) 8 relocs [ghcEntryGotSymbol] []
  where
    relocs = [RelocFixup (8 * i) Abs64 sym 0 | (i, sym) <- zip [0 ..] syms]

-- | Compile, defaulting the entry to @main@ (or the first function).
compileMstgModule :: ArchABI -> MstgModule -> Either String CompiledNative
compileMstgModule arch = compileMstgModuleWithEntry arch "main"

-- | Optionally run the 6-pass 'MstgOpt' pipeline over a module.
optimizeMstgModule :: Bool -> MstgModule -> Either String MstgModule
optimizeMstgModule False mm = Right mm
optimizeMstgModule True mm =
  case runMstgPipeline (defaultOptEnv llvmPhaseBProfile) defaultPipeline mm of
    Left errs -> refuse ("mstg-opt failed: " ++ show [lintScope e | e <- errs])
    Right mm2 -> Right mm2

-- | Compile, optionally running the 6-pass 'MstgOpt' pipeline first.
compileMstgModuleWithOpt :: ArchABI -> Bool -> MstgModule -> Either String CompiledNative
compileMstgModuleWithOpt arch doOpt mm = do
  mm2 <- optimizeMstgModule doOpt mm
  compileMstgModule arch mm2

-- | Lift a JSTG document and compile it.
compileAstDoc :: ArchABI -> AstDoc -> Either String CompiledNative
compileAstDoc arch doc = do
  mm <- fromJstgDoc llvmPhaseBProfile doc
  compileMstgModule arch mm

-- | Heap constructor allocation on the @X28@ bump arena. Stages payload
-- arguments before touching @X28@ so thunk allocations inside arguments never
-- overwrite the partially initialized constructor cell.
emitAllocCon :: Env -> Ctx -> MstgIdent -> [MstgArg] -> Asm -> Either String Asm
emitAllocCon env ctx con args b = do
  ConInfo iid tag kind <- maybe (refuse ("unknown constructor: " ++ miName con)) Right (Map.lookup (miName con) (ctxConInfo ctx))
  b1 <- stageArgs "constructor arity exceeds 8 fields" 8 env ctx args b
  let hdr = packClosureHeader iid tag kind
      b2 = emitMovU64 9 hdr b1
      b3 = emitW (encStr64 9 28 0) b2
      b4 = storeFields b3 0
      -- Total: explicit strict recursion over field indices (no bare 'foldl'').
      storeFields :: Asm -> Int -> Asm
      storeFields acc i
        | i >= length args = acc
        | otherwise =
            let acc' = emitW (encStr64 10 28 (fromIntegral (8 * (i + 1)))) (emitW (encLdr64 10 31 (fromIntegral (argScratch i))) acc)
            in acc' `seq` storeFields acc' (i + 1)
      n = 1 + length args
      b5 = emitW (encOrr64 0 31 28) b4
  Right (emitW (encAddImm64 28 28 (fromIntegral (8 * n))) b5)



