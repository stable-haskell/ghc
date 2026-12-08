-- SPDX-License-Identifier: Apache-2.0
-- | Slices 1--3 check suite: @ppc64le@ NCG encoder, little-endian ELF64
-- relocatable writer (Slice 1 six-section plus Slice 3 Full seven-section
-- with @.eh_frame@), differential simulator oracle, canonical kernels.
--
-- Groups:
--
-- * @gEncode@: byte-exact encoder goldens (every word below follows the
--   Power ISA 3.0 field layout; @BLR@\/@MFLR@\/@MTLR@\/@ADDI@ and
--   @FADD@\/@FSUB@\/@FMUL@\/@FDIV %f0,%f0,%f0@ anchor the layout against
--   fixed famous encodings; the length table mirrors @instrLen@ through
--   an independent literal);
-- * @gMatConst@: positive materialisation battery, executed on the
--   oracle against expected values;
-- * @gNeg@: refusal tests (invalid registers, out-of-range
--   immediates\/displacements\/fields, unresolved symbols, misaligned and
--   out-of-range relocations, misaligned bases, corrupt ELF objects,
--   unknown opcodes\/XOs, @FCTIDZ@ domain errors, fuel exhaustion,
--   division by zero);
-- * @gKernels@: differential kernel runs (@fib@, @gcd@, @fact@, @sum@,
--   nested ELFv2 calls, arithmetic, bitwise, shifts, @LD@\/@STD@) and
--   @TOC16@ relocation math;
-- * @gFp@: differential IEEE-754 kernel runs (@FADD@\/@FSUB@\/@FMUL@\/@FDIV@
--   including @Inf@\/@NaN@, @FCMPU@ select, @FCFID@\/@FCTIDZ@ conversion,
--   @LFD@\/@STFD@ memory traffic);
-- * @gAbi@: ELFv2 multi-argument calls (@%r3@..@%r10@ plus spills above
--   the 32-byte save area, @%f1@..@%f13@ plus a spilled double) and the
--   tail-call @B@ after a frame tear-down (result, restored @%r1@);
-- * @gElf@: writer\/verifier round trip plus header pins;
-- * @gReloc3@: Slice 3 positive relocation checks: real @TOC16@
--   @ADDIS@\/@LD@ template goldens, the @tocPair@ shape, TOC slot
--   end-to-end execution against a preloaded data image (result, @%r2@
--   preservation, slot value), and an external PLT call linked across two
--   separately assembled objects (result, restored @%r1@);
-- * @gEhFrame@: Slice 3 @.eh_frame@\/CFI checks: CIE\/FDE byte pins,
--   directive pins, verifier acceptance and fail-closed refusal of
--   truncated, corrupt, misaligned, out-of-range and trailing-garbage
--   unwind records;
-- * @gElfFull@: Slice 3 Full object round trip (functions, absolute TOC
--   slot, @UNDEF@ PLT external, exact relocations, @.eh_frame@ coverage),
--   header pins, determinism, and emission refusals;
-- * @gNeg3@: Slice 3 negative fail-closed checks: out-of-range branch
--   offsets, unaligned relocation targets, unknown register classes and
--   corrupt Full objects;
-- * @gEncode4@: Slice 4 byte-exact encoder goldens (barriers, LL\/SC,
--   VSX scalar moves, single-precision conversions, count-register
--   branches, prefixed templates, @R_PPC64_PCREL34=132@ and the 34-bit
--   split math both directions);
-- * @gAtomic4@: Slice 4 differential atomic checks (word and doubleword
--   CAS success\/failure with memory pins, reservation loss on ordinary
--   stores, width-mismatch failure, barrier pass-through);
-- * @gPic4@: Slice 4 PIC GOT-indirect call execution (result, restored
--   @%r1@, count register) plus the prefixed decode round trip;
-- * @gConv4@: Slice 4 differential conversion checks (@FRSP@ rounding,
--   @FCTIWZ@ truncation, VSX scalar round trip, conversion leaf);
-- * @gNeg4@: Slice 4 negative fail-closed checks: bad registers at
--   encode time, misaligned\/out-of-range PC-relative displacements,
--   occupied placeholders, reserved prefix\/suffix\/record\/SYNC\/VSX
--   fields at decode time, unaligned atomics and conversion domain
--   errors at run time, corrupt Full objects at verify time;
-- * @gElfFull4@: Slice 4 Full seven-section object round trip (atomic,
--   GOT-call, conversion and PLT functions, @PCREL34@ plus @REL24@
--   relocations, @.eh_frame@ coverage), header pins, determinism and
--   emission refusals;
-- * @gRegression@: pinned whole-kernel bytes and image bytes that must
--   never change without a deliberate golden update;
-- * @gRegression3@: Slice 3 regression pins (TOC bytes and execution,
--   PLT execution, @.eh_frame@ head, Full image head);
-- * @gRegression4@: Slice 4 regression pins (CAS bytes and execution,
--   GOT-call execution, conversion execution, Full image head);
-- * @gEncode5@: Slice 5 byte-exact encoder goldens (TLS templates through
--   @%r13@, @R_PPC64_TPREL16_LO=70@\/@HA=72@\/@R_PPC64_GOT_TPREL16_DS=87@,
--   the @.localentry 0\/8@ @st_other@ codec and TPREL resolution math);
-- * @gTls5@: Slice 5 differential TLS checks (Local-Exec and Initial-Exec
--   loads through @%r13@, dual-entry global\/local agreement, register
--   preservation);
-- * @gEhFrame5@: Slice 5 @.eh_frame@\/CFI checks (CIE\/FDE pins with
--   @DW_CFA_def_cfa_offset@\/@DW_CFA_offset@ programs, directive pins,
--   structural acceptance);
-- * @gElfFull5@: Slice 5 Full5 seven-section object round trip (TLS
--   functions with exact extents and @st_other@ bytes, TLS absolute
--   symbols, @UNDEF@ PLT external, exact TLS\/@REL24@ relocations,
--   CFI-carrying @.eh_frame@ coverage), header pins, determinism and
--   emission refusals;
-- * @gNeg5@: Slice 5 negative fail-closed checks: bad registers at
--   encode time, misaligned\/out-of-range TPREL offsets, missing thread
--   pointers, dangling TLS symbols, invalid local entries, reserved
--   @st_other@ values, malformed CFI programs and corrupt Full5
--   objects;
-- * @gRegression5@: Slice 5 regression pins (TLS bytes and execution,
--   dual-entry agreement, IE execution, Full5 image head).
-- * @gEncode6@: Slice 6 byte-exact encoder goldens (VSX DQ-form
--   quadword loads\/stores, lane-wise double arithmetic, 128-bit xor,
--   the 6-bit VSX register codec, TOC-to-PCREL relaxation predicate
--   and work-order local-entry check);
-- * @gVsx6@: Slice 6 differential VSX checks (lane-wise add\/mul\/xor
--   through 16-byte memory traffic, oracle register pins, decode round
--   trip, unaligned-address refusal, callee-save preservation);
-- * @gLink6@: Slice 6 multi-object link checks (cross-module REL24
--   calls and tail calls through 'loadProcMulti', TOC-pair versus
--   relaxed-PCREL agreement, Full6 round trip with TOC\/PLT relocs);
-- * @gNeg6@: Slice 6 negative fail-closed checks: invalid 6-bit VSX
--   registers, unaligned\/out-of-range DQ offsets, reserved decode
--   bits, unknown VSX XOs, record forms, unaligned VSX addresses at
--   run time, illegal @.localentry@ values and corrupt relocation
--   sections;
-- * @gRegression6@: Slice 6 regression pins (VSX kernel bytes and
--   execution, multi-object tail-call execution, Full6 image head).
-- * @gEncode7@: Slice 7 byte-exact encoder goldens (VSX lane permute
--   with the 2-bit @DM@ mask, fused multiply-add, ordered compare,
--   word-and-splat, the dynamic @R_PPC64_JMP_SLOT=21@\/@RELATIVE=22@
--   classes and their static-link refusals);
-- * @gVsx7@: Slice 7 differential VSX checks (permute selection, FMA
--   accumulation, ordered compare with a @NaN@ lane, word splat through
--   16-byte memory traffic, oracle register pins, decode round trip,
--   callee-save preservation);
-- * @gDyn7@: Slice 7 shared-object checks (ET_DYN round trip with exact
--   symbols, @st_other@ bytes, relocations, @.got@ bytes and @.plt@
--   shape; @RELATIVE@ rebasing and @JMP_SLOT@ binding through
--   'loadProcDyn'; static, PLT-bound, GOT-indirect and external calls;
--   static and PLT tail calls; TOC-pair versus relaxed-PCREL agreement
--   on a dynamic slot);
-- * @gNeg7@: Slice 7 negative fail-closed checks: invalid VSX registers
--   and permute masks at encode time, record and reserved fields at
--   decode time, unaligned VSX addresses at run time, misaligned load
--   bases and unresolvable dynamic symbols at load time, unaligned or
--   overlapping @.got@ slots, duplicate dynamic exports and missing
--   @.plt@ stubs at emit time, and corrupt shared objects at verify
--   time;
-- * @gRegression7@: Slice 7 regression pins (permute kernel bytes and
--   execution, PLT tail-call execution, Dyn7 image head and layout).
-- * @gEncode8@: Slice 8 byte-exact encoder goldens (quadword
--   load-reserve\/store-conditional with the even-pair contract,
--   @ISYNC@, @PNOP@, population-count, count-trailing-zeros and
--   bit-permute, plus the decode round trip);
-- * @gAtomic8@: Slice 8 differential quadword CAS checks (success and
--   mismatch paths with memory pins, even-pair register pins, the
--   @lwsync@ release framing);
-- * @gBitcount8@: Slice 8 differential bit-count\/permute checks
--   (@popcntd@\/@cnttzd@\/@cnttzw@\/@bpermd@ against hardcoded
--   expectations, plus direct @bpermdRef@ contract pins);
-- * @gJmm8@: Slice 8 Java-memory-model message-passing litmus through
--   the oracle (release writer, acquire reader, both outcomes, stack
--   preservation and barrier presence);
-- * @gDyn8@: Slice 8 cross-DSO link checks (the provider\/consumer
--   @ET_DYN@ pair, TOC save\/restore around the cross-DSO @bl sym\@plt@
--   with its @nop@ slot, @RELATIVE@ rebasing and @JMP_SLOT@ binding
--   across objects, exact symbols\/@st_other@\/relocations\/@.got@
--   bytes and @.plt@ shapes);
-- * @gNeg8@: Slice 8 negative fail-closed checks: odd quadword register
--   pairs at encode and decode time, missing @Rc=1@ on @stqcx.@,
--   reserved @SYNC L@ bits and nonzero @ISYNC@\/single-source @RB@
--   fields at decode time, unaligned 16-byte effective addresses at run
--   time, non-@nop@ instructions after cross-DSO @bl@ calls, unbound
--   cross-DSO imports, and corrupt Dyn8 images at verify time;
-- * @gRegression8@: Slice 8 regression pins (quadword CAS and bit-mix
--   kernel bytes and execution, cross-DSO call execution, Dyn8A\/Dyn8B
--   image heads and layout).
-- * @gEncode9@: Slice 9 byte-exact encoder goldens (@plwa@\/GOT-slot
--   prefixed templates, @R_PPC64_GOT_PCREL34=133@, @xxperm@, @stdu@,
--   the variadic save-area shape, plus the decode round trip);
-- * @gGot9@: Slice 9 differential large-model checks (@plwa@
--   sign extension, GOT-slot load\/store with direct-load agreement,
--   thread-pointer plus GOT composition);
-- * @gVsxPerm9@: Slice 9 differential permute checks (@xxperm@
--   identity\/splat\/reverse, top-of-@DQ@ traffic, unaligned refusal);
-- * @gVariadic9@: Slice 9 differential variadic save-area checks
--   (@stdu@ backchain, @%r1@ update, eight register save pins);
-- * @gDyn9@: Slice 9 cross-DSO link checks (the provider\/middle\/
--   consumer @ET_DYN@ triple, GOT-indirect call across two edges,
--   exact symbols\/@st_other@\/relocations\/@.got@ bytes and @.plt@
--   shapes);
-- * @gNeg9@: Slice 9 negative fail-closed checks: 64-byte prefix
--   crossing, single-word @GOT_PCREL34@, @R@-bit and nonzero-@RA@
--   violations, truncated prefixes, out-of-range 34-bit offsets, bad
--   @xxperm@\/@stdu@ forms, unaligned VSX traffic, unbound triple-edge
--   imports, and corrupt Dyn9 images;
-- * @gRegression9@: Slice 9 regression pins (@plwa@ bytes and
--   execution, variadic save, two-edge call execution, Dyn9A\/B\/C
--   image heads and layout).
-- * @gEncode10@: Slice 10 byte-exact encoder checks (sibcall range
--   boundaries with @R_PPC64_REL24@ agreement, TOC-domain consistency
--   over @.localentry 0@\/@8@, frame tear-down, probe steps and
--   sequence shapes, the GHC STG pinned multi-register mapping);
-- * @gSibcall10@: Slice 10 differential sibcall checks (15,000-step
--   self-sibcall countdown and 10,000-edge mutual-sibcall ping-pong:
--   exact results, restored @%r1@, one-frame low-water marks,
--   @%r2@ preservation and pinned @Hp@\/@Sp@\/@BaseReg@ agreement);
-- * @gProbe10@: Slice 10 differential stack checks (three-page probe
--   execution with @%r1@ unchanged, limit-check @1@ above and @0@ on
--   overflow);
-- * @gNeg10@: Slice 10 negative fail-closed checks: cross-TOC sibcall
--   without a stub, non-empty frame at a @B@ tail exit, clobbered
--   pinned @Sp@, out-of-range 26-bit displacements (with @REL24@
--   agreement), misaligned targets, bad probe steps, empty\/unaligned
--   probe frames and illegal @.localentry@ values;
-- * @gRegression10@: Slice 10 regression pins (sibcall kernel bytes
--   and execution, span proofs and step counts, probe bytes, STG
--   mapping).
-- * @gEncode11@: Slice 11 byte-exact encoder goldens (GD\/IE GOT
--   templates through @%r2@, @R_PPC64_TLSGD@ call, @R_PPC64_REL24@
--   versus @R_PPC64_REL24_NOTOC@ numbers, the @.localentry 0..6@
--   @st_other@ table, the caller-side @%r2@ save shape, GD\/IE pair
--   shapes and resolver\/align bounds);
-- * @gLink11@: Slice 11 differential link checks (General-Dynamic
--   @__tls_get_addr@ execution, Initial-Exec GOT-pair execution,
--   multi-object PLT call with @%r2@ save\/restore, @%r12@ stub
--   invariant, IFUNC slot binding and resolver execution, TLS
--   executable image execution);
-- * @gDyn11@: Slice 11 object checks (nine-section IFUNC @ET_DYN@
--   round trip with exact symbols, @st_other@ bytes, @.rela.dyn@ and
--   @.rela.plt@ entries, zero IFUNC file slots and @.plt@ shapes, plus
--   the @ET_EXEC@ @PT_TLS@ round trip);
-- * @gNeg11@: Slice 11 negative fail-closed checks: missing @%r2@
--   save\/@PNOP@\/restore, reserved @st_other@ values, TLS negative
--   align and overflow, TLSGD on a branch-conditional template,
--   resolvers outside @.text@, @IRELATIVE@ in a static section, empty
--   @.rela.plt@ tables, wrong @.rela.plt@ classes and overlapping
--   @PT_TLS@ ranges;
-- * @gRegression11@: Slice 11 regression pins (GD kernel bytes and
--   execution, PLT call execution, IFUNC and @ET_EXEC@ image heads,
--   TLS executable execution).
-- * @gEncode12@: Slice 12 byte-exact encoder goldens (prefixed
--   quadword\/word templates, BF16 XOs, even-pair refusal, 64-byte
--   containment predicate, parity decode, @bf16@ bit helpers);
-- * @gSim12@: Slice 12 differential checks (quadword\/word traffic and
--   their agreement, GER2 accumulation, SPN conversion including
--   @NaN@, word-suffix fetch refusal);
-- * @gEhFrame12@: Slice 12 split-CIE checks (CIE personalities, FDE
--   back pointers, restore\/value-expression programs, directives,
--   structural acceptance);
-- * @gFull12@: Slice 12 Full12 object round trip (two functions across
--   both CIEs, exact symbols and relocations, split-CIE coverage),
--   header pins, determinism and emission refusals;
-- * @gNeg12@: Slice 12 negative fail-closed checks: odd register
--   pairs, 64-byte crossings at link\/parity\/fetch time, bad suffix,
--   missing @R@ bit, nonzero @RA@, corrupt CIE\/FDE records and corrupt
--   Full12 objects;
-- * @gRegression12@: Slice 12 regression pins (quadword kernel bytes
--   and execution, GER2 and conversion execution, split-CIE head and
--   Full12 image head).
module Main (main) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.), xor, complement)
import Data.Either (isRight)
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word16, Word32, Word64)
import qualified Data.ByteString as B
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Ppc64BinaryEncode
import Ppc64Elf64Writer
import Ppc64SimOracle

-- | One named check.
type Check = (String, Bool)

-- | Code base and stack/data addresses for the differential runs.
codeBase, stackPtr, dataAddr :: Word64
codeBase = 0x10000
stackPtr = 0x8000
dataAddr = 0x9000

-- | Assemble @is@ at 'codeBase' and run @label@ with @regs@.
runEntry :: [PpcInstr] -> String -> [(Int, Word64)] -> Either String Cpu
runEntry is label regs = do
  prog <- loadProc codeBase is
  entry <- maybe (Left "ppc64-check: no entry") Right (entryAddr prog label)
  runProc prog entry regs stackPtr 2000000

-- | Run @label@ and return @%r3@.
runR3 :: [PpcInstr] -> String -> [(Int, Word64)] -> Either String Word64
runR3 is label regs = fmap (`readReg` 3) (runEntry is label regs)

-- | Assemble @is@ at 'codeBase' and run @label@ with general and
-- floating-point register files.
runEntryF :: [PpcInstr] -> String -> [(Int, Word64)] -> [(Int, Word64)]
  -> Either String Cpu
runEntryF is label regs fregs = do
  prog <- loadProc codeBase is
  entry <- maybe (Left "ppc64-check: no entry") Right (entryAddr prog label)
  runProcF prog entry regs fregs stackPtr 2000000

-- | Run @label@ and return @%r3@ with a float register file.
runR3F :: [PpcInstr] -> String -> [(Int, Word64)] -> [(Int, Word64)]
  -> Either String Word64
runR3F is label regs fregs = fmap (`readReg` 3) (runEntryF is label regs fregs)

-- | Run @label@ and return the raw double bits in @%f1@.
runF1 :: [PpcInstr] -> String -> [(Int, Word64)] -> [(Int, Word64)]
  -> Either String Word64
runF1 is label regs fregs = fmap (`readFReg` 1) (runEntryF is label regs fregs)

-- | Double\/bits coercions for the expected-value side.
d2w :: Double -> Word64
d2w = castDoubleToWord64

w2d :: Word64 -> Double
w2d = castWord64ToDouble

-- | Raw code bytes of an assembled image, in address order.
progBytes :: Prog -> [Word8]
progBytes prog =
  [b | (_, b) <- Map.toAscList (progCode prog)]

-- ---------------------------------------------------------------------------
-- Haskell reference models (the differential side of each kernel check).
-- ---------------------------------------------------------------------------

hsFib :: Word64 -> Word64
hsFib 0 = 0
hsFib 1 = 1
hsFib n = hsFib (n - 1) + hsFib (n - 2)

hsFact :: Word64 -> Word64
hsFact n = product [1 .. n]

hsSum :: Word64 -> Word64
hsSum n = n * (n + 1) `div` 2

hsArith :: Word64 -> Word64 -> Word64 -> Word64 -> Word64
hsArith a b c d = (a + b) * (c - d)

hsBitops :: Word64 -> Word64 -> Word64 -> Word64
hsBitops a b c = (a .&. b) .|. (a `xorW` c)
  where
    xorW :: Word64 -> Word64 -> Word64
    xorW x y = (x .&. complementW y) .|. (complementW x .&. y)
    complementW :: Word64 -> Word64
    complementW z = maxBound - z

-- ---------------------------------------------------------------------------
-- Canonical kernels (Slice 1 instruction sequences, ELFv2 conventions:
-- args in %r3.., result in %r3, %r1 is SP, %r2 TOC untouched, frames of
-- 32 bytes, LR saved at 16(%r1)).
-- ---------------------------------------------------------------------------

-- | @fib(n)@: recursive, @%r3@ in\/out.
fibKernel :: [PpcInstr]
fibKernel =
  [ PLabel "fib"
  , PLI r5 1
  , PCMPD 0 r3 r5
  , PBC 12 2 "fib_base"
  , PBC 12 0 "fib_base"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PSTD r3 24 r1
  , PADDI r3 r3 (-1)
  , PBL "fib"
  , PSTD r3 8 r1
  , PLD r3 24 r1
  , PADDI r3 r3 (-2)
  , PBL "fib"
  , PLD r4 8 r1
  , PADD r3 r3 r4
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  , PLabel "fib_base"
  , PBLR
  ]

-- | @gcd(a,b)@: subtractive Euclid, @%r3\/%r4@ in, @%r3@ out.
gcdKernel :: [PpcInstr]
gcdKernel =
  [ PLabel "gcd"
  , PLI r5 0
  , PCMPD 0 r4 r5
  , PBC 12 2 "gcd_done"
  , PLabel "gcd_loop"
  , PCMPD 0 r3 r4
  , PBC 12 2 "gcd_done"
  , PBC 12 0 "gcd_alt"
  , PSUBF r3 r4 r3
  , PB "gcd_loop"
  , PLabel "gcd_alt"
  , PSUBF r4 r3 r4
  , PB "gcd_loop"
  , PLabel "gcd_done"
  , PBLR
  ]

-- | @fact(n)@: iterative, @%r3@ in\/out.
factKernel :: [PpcInstr]
factKernel =
  [ PLabel "fact"
  , PLI r5 1
  , PLI r6 0
  , PLabel "fact_loop"
  , PCMPD 0 r3 r6
  , PBC 12 2 "fact_done"
  , PMULLD r5 r5 r3
  , PADDI r3 r3 (-1)
  , PB "fact_loop"
  , PLabel "fact_done"
  , POR r3 r5 r5
  , PBLR
  ]

-- | @sum(n)@: @1+..+n@ loop, @%r3@ in\/out.
sumKernel :: [PpcInstr]
sumKernel =
  [ PLabel "sum"
  , PLI r4 0
  , PLI r5 0
  , PLabel "sum_loop"
  , PCMPD 0 r3 r5
  , PBC 12 2 "sum_done"
  , PADD r4 r4 r3
  , PADDI r3 r3 (-1)
  , PB "sum_loop"
  , PLabel "sum_done"
  , POR r3 r4 r4
  , PBLR
  ]

-- | Nested ELFv2 call: @main@ frames around a @BL@ to leaf @add2@.
mainKernel, add2Kernel :: [PpcInstr]
mainKernel =
  [ PLabel "main"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PLI r3 40
  , PLI r4 2
  , PBL "add2"
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

add2Kernel =
  [ PLabel "add2"
  , PADD r3 r3 r4
  , PBLR
  ]

-- | @arith(a,b,c,d) = (a+b)*(c-d)@, @%r3..%r6@ in, @%r3@ out.
arithKernel :: [PpcInstr]
arithKernel =
  [ PLabel "arith"
  , PADD r7 r3 r4
  , PSUBF r8 r6 r5
  , PMULLD r3 r7 r8
  , PBLR
  ]

-- | @bitops(a,b,c) = (a&b)|(a^c)@, @%r3..%r5@ in, @%r3@ out.
bitopsKernel :: [PpcInstr]
bitopsKernel =
  [ PLabel "bitops"
  , PAND r6 r3 r4
  , PXOR r7 r3 r5
  , POR r3 r6 r7
  , PBLR
  ]

-- | Shift kernels: operate @%r3@ by the amount in @%r4@.
shlKernel, shrKernel, sarKernel :: [PpcInstr]
shlKernel = [PLabel "shl", PSLD r3 r3 r4, PBLR]

shrKernel = [PLabel "shr", PSRD r3 r3 r4, PBLR]

sarKernel = [PLabel "sar", PSRAD r3 r3 r4, PBLR]

-- | @divk(num,den) = num\/den@ (truncated), @%r4\/%r5@ in, @%r3@ out.
divKernel :: [PpcInstr]
divKernel =
  [ PLabel "divk"
  , PDIVD r3 r4 r5
  , PBLR
  ]

-- | @LD@\/@STD@ round trip through @dataAddr@: store, reload, re-store
-- at @+8@, reload into @%r3@.
memKernel :: [PpcInstr]
memKernel =
  [PLabel "mem"] ++ matConst r5 dataAddr ++
  [ PSTD r3 0 r5
  , PLD r4 0 r5
  , PSTD r4 8 r5
  , PLD r3 8 r5
  , PBLR
  ]

-- ---------------------------------------------------------------------------
-- Slice 2 kernels: IEEE-754 doubles, tail calls, multi-argument spills.
-- ---------------------------------------------------------------------------

-- | @fpadd@: @%f1 <- %f1+%f2@.
fpAddKernel :: [PpcInstr]
fpAddKernel = [PLabel "fpadd", PFADD f1 f1 f2, PBLR]

-- | @fpsub@: @%f1 <- %f1-%f2@.
fpSubKernel :: [PpcInstr]
fpSubKernel = [PLabel "fpsub", PFSUB f1 f1 f2, PBLR]

-- | @fparith(a,b,c,d) = (a+b)*(c-d)@ over @%f1@..@%f4@, result in @%f1@.
fpArithKernel :: [PpcInstr]
fpArithKernel =
  [ PLabel "fparith"
  , PFADD f5 f1 f2
  , PFSUB f6 f3 f4
  , PFMUL f1 f5 f6
  , PBLR
  ]

-- | @fpdiv@: @%f1 <- %f1\/%f2@.
fpDivKernel :: [PpcInstr]
fpDivKernel = [PLabel "fpdiv", PFDIV f1 f1 f2, PBLR]

-- | @fpmemd(x) = 2*x@ through @dataAddr@: @STFD@, @LFD@ into @%f2@,
-- then @FADD@. Exercises double memory traffic end to end.
fpMemDoubleKernel :: [PpcInstr]
fpMemDoubleKernel =
  [PLabel "fpmemd"] ++ matConst r5 dataAddr ++
  [ PSTFD f1 0 r5
  , PLFD f2 0 r5
  , PFADD f1 f1 f2
  , PBLR
  ]

-- | @fpcmp@: @FCMPU@ on @%f1@\/@%f2@ selecting @1\/0\/-1@ into @%r3@
-- (greater\/equal\/less-or-unordered).
fpCmpKernel :: [PpcInstr]
fpCmpKernel =
  [ PLabel "fpcmp"
  , PFCMPU 0 f1 f2
  , PLI r3 1
  , PBC 12 1 "fcmp_done"
  , PLI r3 0
  , PBC 12 2 "fcmp_done"
  , PLI r3 (-1)
  , PLabel "fcmp_done"
  , PBLR
  ]

-- | @fpcvt(n)@: @int64@ in @%r3@ round-trips through @FCFID@\/@FCTIDZ@
-- (spilling through a framed 8-byte slot at @8(%r1)@).
fpCvtKernel :: [PpcInstr]
fpCvtKernel =
  [ PLabel "fpcvt"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PSTD r3 8 r1
  , PLFD f1 8 r1
  , PFCFID f2 f1
  , PFCTIDZ f3 f2
  , PSTFD f3 8 r1
  , PLD r3 8 r1
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Single @FCTIDZ %f1,%f1@ for domain probing (@NaN@\/@Inf@\/range).
fctidzKernel :: [PpcInstr]
fctidzKernel = [PLabel "fctidz", PFCTIDZ f1 f1, PBLR]

-- | Single @FCFID %f1,%f1@ for conversion probing.
fcfidKernel :: [PpcInstr]
fcfidKernel = [PLabel "fcfid", PFCFID f1 f1, PBLR]

-- | Tail-call pair: @tailEntry@ tears its 32-byte frame down and falls
-- into a link-less @B@ to @tailTarget@, keeping the caller's @LR@.
tailCallerKernel, tailTargetKernel :: [PpcInstr]
tailCallerKernel =
  [ PLabel "tailEntry"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PLI r3 40
  , PLI r4 2
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PB "tailTarget"
  ]

tailTargetKernel =
  [ PLabel "tailTarget"
  , PADD r3 r3 r4
  , PBLR
  ]

-- | Ten doubleword arguments: @%r3@..@%r10@ plus two words the caller
-- spills at @32(%r1)@\/@40(%r1)@ above its 32-byte save area. The leaf
-- callee shares the caller's @%r1@ and sums all ten into @%r3@.
manyCallerKernel, manyKernel :: [PpcInstr]
manyCallerKernel =
  [ PLabel "manyCaller"
  , PMFLR r0
  , PADDI r1 r1 (-64)
  , PSTD r0 16 r1
  , PLI r3 1
  , PLI r4 2
  , PLI r5 3
  , PLI r6 4
  , PLI r7 5
  , PLI r8 6
  , PLI r9 7
  , PLI r10 8
  , PLI r11 9
  , PSTD r11 32 r1
  , PLI r11 10
  , PSTD r11 40 r1
  , PBL "many"
  , PLD r0 16 r1
  , PADDI r1 r1 64
  , PMTLR r0
  , PBLR
  ]

manyKernel =
  [ PLabel "many"
  , PADD r3 r3 r4
  , PADD r3 r3 r5
  , PADD r3 r3 r6
  , PADD r3 r3 r7
  , PADD r3 r3 r8
  , PADD r3 r3 r9
  , PADD r3 r3 r10
  , PLD r11 32 r1
  , PADD r3 r3 r11
  , PLD r11 40 r1
  , PADD r3 r3 r11
  , PBLR
  ]

-- | Materialise one double (given as raw bits) into @fr@ via the
-- 56-byte scratch slot of a 64-byte caller frame.
putDouble :: FReg -> Word64 -> [PpcInstr]
putDouble fr bits = matConst r11 bits ++ [PSTD r11 56 r1, PLFD fr 56 r1]

-- | Six double arguments (@0.5, 1, 1.5, 2, 2.5@ in @%f1@..@%f5@ plus
-- @3.0@ spilled at @32(%r1)@); the leaf sums them into @%f1@ (@10.5@).
fpManyCallerKernel, fpManyKernel :: [PpcInstr]
fpManyCallerKernel =
  [ PLabel "fpManyCaller"
  , PMFLR r0
  , PADDI r1 r1 (-64)
  , PSTD r0 16 r1
  ] ++ putDouble f1 0x3FE0000000000000
    ++ putDouble f2 0x3FF0000000000000
    ++ putDouble f3 0x3FF8000000000000
    ++ putDouble f4 0x4000000000000000
    ++ putDouble f5 0x4004000000000000
    ++ matConst r11 0x4008000000000000
    ++ [ PSTD r11 32 r1
       , PBL "fpMany"
       , PLD r0 16 r1
       , PADDI r1 r1 64
       , PMTLR r0
       , PBLR
       ]

fpManyKernel =
  [ PLabel "fpMany"
  , PLFD f6 32 r1
  , PFADD f1 f1 f2
  , PFADD f1 f1 f3
  , PFADD f1 f1 f4
  , PFADD f1 f1 f5
  , PFADD f1 f1 f6
  , PBLR
  ]

-- ---------------------------------------------------------------------------
-- Slice 3 kernels: TOC slot reads and external PLT calls.
-- ---------------------------------------------------------------------------

-- | TOC base, slot address and datum address for the Slice 3 link runs.
-- The slot (@slotAddr@) holds @datumAddr@; the datum holds @42@. The
-- delta @slotAddr - tocBase = 0x100@ keeps @HA = 0@ and @LO = 0x100@.
tocBase, slotAddr, datumAddr :: Word64
tocBase = 0x20000
slotAddr = 0x20100
datumAddr = 0x30000

-- | Second code base for the separately assembled PLT helper object.
baseH, baseM :: Word64
baseH = 0x30000
baseM = 0x10000

-- | @tget@: read the TOC slot through @%r2@
-- (See Note [PowerPC64 TOC access sequence]) and load the datum into @%r3@.
tocKernel :: [PpcInstr]
tocKernel =
  [PLabel "tget"] ++ tocPair r5 "mydata" ++
  [ PLD r3 0 r5
  , PBLR
  ]

-- | Framed caller of the external @helper@
-- (a PLT call; See Note [PowerPC64 PLT calls are REL24 to UNDEF]).
extCallerKernel :: [PpcInstr]
extCallerKernel =
  [ PLabel "caller"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PLI r3 40
  , PLI r4 2
  , PBL "helper"
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Separately assembled PLT target: @%r3 <- %r3+%r4@.
helperKernel :: [PpcInstr]
helperKernel =
  [ PLabel "helper"
  , PADD r3 r3 r4
  , PBLR
  ]

-- | Run @tget@ with @%r2 = tocBase@ and a preloaded TOC data image.
runTocCpu :: Either String Cpu
runTocCpu = do
  prog <- loadProcFull codeBase tocBase [("mydata", slotAddr)] tocKernel
  entry <- maybe (Left "ppc64-check: no tget entry") Right
    (entryAddr prog "tget")
  runProcFMem prog entry [(2, tocBase)] []
    [(slotAddr, datumAddr), (datumAddr, 42)] stackPtr 2000000

-- | Link @extCallerKernel@ against a separately assembled @helper@
-- object and run the cross-object PLT call.
runExtCpu :: Either String Cpu
runExtCpu = do
  progH <- loadProc baseH helperKernel
  addrH <- maybe (Left "ppc64-check: no helper entry") Right
    (entryAddr progH "helper")
  progM <- loadProcFull baseM tocBase [("helper", addrH)] extCallerKernel
  entry <- maybe (Left "ppc64-check: no caller entry") Right
    (entryAddr progM "caller")
  let merged = Prog (Map.union (progCode progM) (progCode progH))
        (Map.union (progSyms progM) (progSyms progH))
  runProc merged entry [(3, 40), (4, 2)] stackPtr 2000000

-- ---------------------------------------------------------------------------
-- Slice 4 kernels: atomics, barriers, prefixed PC-relative loads, VSX
-- scalar conversions, count-register branches, PIC GOT calls.
-- ---------------------------------------------------------------------------

-- | Word compare-and-swap: @%r3@ = cell address, @%r4@ = expected,
-- @%r5@ = new value; returns @1@ on success, @0@ on mismatch. The retry
-- polls @CR0 EQ@ set by @PSTWCX@
-- (See Note [PowerPC64 atomic LL/SC and barriers]).
casKernel :: [PpcInstr]
casKernel =
  [ PLabel "cas"
  , PLWARX r6 r0 r3
  , PCMPD 0 r6 r4
  , PBC 4 2 "cas_fail"
  , PSTWCX r5 r0 r3
  , PBC 4 2 "cas"
  , PLI r3 1
  , PBLR
  , PLabel "cas_fail"
  , PLI r3 0
  , PBLR
  ]

-- | Doubleword compare-and-swap over @PLDARX@\/@PSTDCX@ (same @%r3@\/
-- @%r4@\/%r5@ contract, 64-bit values).
dcasKernel :: [PpcInstr]
dcasKernel =
  [ PLabel "dcas"
  , PLDARX r6 r0 r3
  , PCMPD 0 r6 r4
  , PBC 4 2 "dcas_fail"
  , PSTDCX r5 r0 r3
  , PBC 4 2 "dcas"
  , PLI r3 1
  , PBLR
  , PLabel "dcas_fail"
  , PLI r3 0
  , PBLR
  ]

-- | Reservation-loss probe: @PLWARX@, then an ordinary @PSTD@ to the
-- same cell (which clears the reservation), then @PSTWCX@ must fail and
-- the kernel returns @0@. @%r7@ carries the clobber value.
clobKernel :: [PpcInstr]
clobKernel =
  [ PLabel "clob"
  , PLWARX r6 r0 r3
  , PSTD r7 0 r3
  , PSTWCX r5 r0 r3
  , PBC 12 2 "clob_won"
  , PLI r3 0
  , PBLR
  , PLabel "clob_won"
  , PLI r3 1
  , PBLR
  ]

-- | Width-mismatch probe: @PLWARX@ (4-byte reservation) followed by
-- @PSTDCX@ (8-byte conditional) to the same address must fail.
mixKernel :: [PpcInstr]
mixKernel =
  [ PLabel "mixw"
  , PLWARX r6 r0 r3
  , PCMPD 0 r6 r4
  , PBC 4 2 "mixw_fail"
  , PSTDCX r5 r0 r3
  , PBC 12 2 "mixw_won"
  , PLI r3 0
  , PBLR
  , PLabel "mixw_fail"
  , PLI r3 0
  , PBLR
  , PLabel "mixw_won"
  , PLI r3 1
  , PBLR
  ]

-- | Barrier pass-through: both syncs execute as ordering no-ops and the
-- kernel returns @7@.
syncKernel :: [PpcInstr]
syncKernel =
  [ PLabel "syncp"
  , PLWSYNC
  , PHWSYNC
  , PLI r3 7
  , PBLR
  ]

-- | Conversion leaf: @%r3@ enters carrying raw double bits, rides
-- through @PMTVSRD@, @PFRSP@, @PFCTIWZ@ and @PMFVSRD@ back into @%r3@
-- (See Note [PowerPC64 VSX scalar conversions]).
convKernel :: [PpcInstr]
convKernel =
  [ PLabel "conv"
  , PLWSYNC
  , PHWSYNC
  , PMTVSRD f1 r3
  , PFRSP f2 f1
  , PFCTIWZ f3 f2
  , PMFVSRD r3 f3
  , PBLR
  ]

-- | Single @PFRSP %f1,%f1@ probe for rounding checks.
frspKernel :: [PpcInstr]
frspKernel = [PLabel "frsp", PFRSP f1 f1, PBLR]

-- | Single @PFCTIWZ %f1,%f1@ probe for truncation and domain checks.
fctiwzKernel :: [PpcInstr]
fctiwzKernel = [PLabel "fctiwz", PFCTIWZ f1 f1, PBLR]

-- | VSX scalar round trip: @%r3@ bits through @%f2@ and back.
vsxKernel :: [PpcInstr]
vsxKernel = [PLabel "vsx", PMTVSRD f2 r3, PMFVSRD r3 f2, PBLR]

-- | PIC GOT-indirect callee: @%r3 <- %r3+%r4@.
gotTargetKernel :: [PpcInstr]
gotTargetKernel =
  [ PLabel "gotTgt"
  , PADD r3 r3 r4
  , PBLR
  ]

-- | Framed PIC GOT caller: PC-relative prefixed load of the GOT slot
-- through @%r12@, @PMTCTR@, @PBCTRL@
-- (See Note [PowerPC64 PIC GOT calls are PCREL34 plus BCTRL]).
gotCallerKernel :: [PpcInstr]
gotCallerKernel =
  [ PLabel "gotCall"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PPLD_PC r12 "gotSlot4"
  , PMTCTR r12
  , PBCTRL
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Framed caller of the Slice 4 external @helper4@ (a PLT call, kept
-- as @R_PPC64_REL24@ against @UNDEF FUNC@ like Slice 3).
extCaller4Kernel :: [PpcInstr]
extCaller4Kernel =
  [ PLabel "extcall"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PLI r3 40
  , PLI r4 2
  , PBL "helper4"
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Slice 4 link addresses: atomic cells plus the GOT slot holding the
-- callee address.
casCell, dcasCell, gotSlot4Addr :: Word64
casCell = 0xA000
dcasCell = 0xA008
gotSlot4Addr = 0x20200

-- | Run @casKernel@ (@%r3@ = cell, @%r4@ = expected, @%r5@ = new,
-- @cell@ preloaded with @old@).
runCasCpu :: Word64 -> Word64 -> Word64 -> Word64 -> Either String Cpu
runCasCpu cell old expected new = do
  prog <- loadProc codeBase casKernel
  entry <- maybe (Left "ppc64-check: no cas entry") Right
    (entryAddr prog "cas")
  runProcFMem prog entry [(3, cell), (4, expected), (5, new)] []
    [(cell, old)] stackPtr 2000000

-- | Run @dcasKernel@ (same contract, 64-bit values).
runDcasCpu :: Word64 -> Word64 -> Word64 -> Word64 -> Either String Cpu
runDcasCpu cell old expected new = do
  prog <- loadProc codeBase dcasKernel
  entry <- maybe (Left "ppc64-check: no dcas entry") Right
    (entryAddr prog "dcas")
  runProcFMem prog entry [(3, cell), (4, expected), (5, new)] []
    [(cell, old)] stackPtr 2000000

-- | Run @clobKernel@: @%r3@ is the cell (preloaded with @old@) and
-- @%r7@ is the clobber value stored by @PSTD@.
runClobCpu :: Word64 -> Word64 -> Word64 -> Either String Cpu
runClobCpu cell old clob = do
  prog <- loadProc codeBase clobKernel
  entry <- maybe (Left "ppc64-check: no clob entry") Right
    (entryAddr prog "clob")
  runProcFMem prog entry [(3, cell), (4, old), (5, 99), (7, clob)] []
    [(cell, old)] stackPtr 2000000

-- | Run @mixKernel@: @%r3@ is the cell (preloaded with @old@);
-- width-mismatched @PSTDCX@ after @PLWARX@ must fail.
runMixCpu :: Word64 -> Word64 -> Word64 -> Either String Cpu
runMixCpu cell old expected = do
  prog <- loadProc codeBase mixKernel
  entry <- maybe (Left "ppc64-check: no mixw entry") Right
    (entryAddr prog "mixw")
  runProcFMem prog entry [(3, cell), (4, expected), (5, 99)] []
    [(cell, old)] stackPtr 2000000

-- | Link @gotCallerKernel@ against a separately assembled @gotTgt@
-- object through the @gotSlot4@ GOT slot and run the PIC indirect call.
runGotCpu :: Either String Cpu
runGotCpu = do
  progT <- loadProc baseH gotTargetKernel
  addrT <- maybe (Left "ppc64-check: no gotTgt entry") Right
    (entryAddr progT "gotTgt")
  progC <- loadProcFull baseM tocBase [("gotSlot4", gotSlot4Addr)] gotCallerKernel
  entry <- maybe (Left "ppc64-check: no gotCall entry") Right
    (entryAddr progC "gotCall")
  let merged = Prog (Map.union (progCode progC) (progCode progT))
        (Map.union (progSyms progC) (progSyms progT))
  runProcFMem merged entry [(3, 40), (4, 2)] []
    [(gotSlot4Addr, addrT)] stackPtr 2000000

-- ---------------------------------------------------------------------------
-- Slice 5 kernels: dual-entry LE TLS getter and single-entry IE getter.
-- ---------------------------------------------------------------------------

-- | Thread-pointer base and TLS link addresses for the Slice 5 link
-- runs. The LE variable sits @0x100@ past @%r13@ (@HA = 0@,
-- @LO = 0x100@). The IE sequence reads its GOT slot at @0x40200@
-- (DS-aligned, @HA = 0@), which holds the TP offset @0x108@ of the IE
-- variable at @0x40108@; the kernel adds @%r13@ to reach it.
tpBase, tlsVarAddr, tlsIeAddr, tlsIeSlotAddr :: Word64
tpBase = 0x40000
tlsVarAddr = 0x40100
tlsIeAddr = 0x40108
tlsIeSlotAddr = 0x40200

-- | Dual-entry LE getter: the global entry establishes @%r2@ from @%r12@
-- (two instructions, skipped by local callers per @.localentry 8@) and
-- the local entry @tlsGet_local@ frames up, saves @LR@\/@%r31@, reads
-- the LE variable through @%r13@ and returns @datum + %r4@.
tlsGetKernel :: [PpcInstr]
tlsGetKernel =
  [ PLabel "tlsGet"
  , PADDIS r2 r12 0
  , PADDI r2 r2 0
  , PLabel "tlsGet_local"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PSTD r31 24 r1
  ] ++ tprelPair r5 "tlsvar" ++
  [ PLD r3 0 r5
  , PADD r3 r3 r4
  , PLD r31 24 r1
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Single-entry IE getter: frames up, saves @LR@\/@%r31@, loads the
-- TP offset from the GOT slot via @%r13@, adds the thread pointer to
-- reach the IE variable and returns @datum + %r4@ (@.localentry 0@:
-- no TOC setup).
tlsIeKernel :: [PpcInstr]
tlsIeKernel =
  [ PLabel "tlsIe"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PSTD r31 24 r1
  , PLD_GOTTPREL r5 "tlsievar"
  , PADD r5 r5 r13
  , PLD r3 0 r5
  , PADD r3 r3 r4
  , PLD r31 24 r1
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Framed caller of the Slice 5 external @helper5@ (a PLT call, kept
-- as @R_PPC64_REL24@ against @UNDEF FUNC@ like Slice 3).
extCaller5Kernel :: [PpcInstr]
extCaller5Kernel =
  [ PLabel "tlsExt"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PLI r3 40
  , PLI r4 2
  , PBL "helper5"
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Run @tlsGetKernel@ from @entry@ with the thread pointer in @%r13@
-- and the TLS data image preloaded (@tlsvar@ holds 42, the IE slot
-- holds the TP offset of @tlsievar@, which holds 7). @regs@ presets
-- general registers (@%r4@ is the addend).
runTlsCpu :: String -> [(Int, Word64)] -> Either String Cpu
runTlsCpu entry regs = do
  prog <- loadProcFullTP codeBase tocBase tpBase
    [("tlsvar", tlsVarAddr), ("tlsievar", tlsIeSlotAddr)] tlsGetKernel
  e <- maybe (Left "ppc64-check: no tls entry") Right (entryAddr prog entry)
  runProcFMem prog e ([(13, tpBase)] ++ regs) [] tlsImage5 stackPtr 2000000

-- | Run @tlsIeKernel@ with the thread pointer in @%r13@; @regs@
-- presets general registers (@%r4@ is the addend).
runTlsIeCpu :: [(Int, Word64)] -> Either String Cpu
runTlsIeCpu regs = do
  prog <- loadProcFullTP codeBase tocBase tpBase
    [("tlsvar", tlsVarAddr), ("tlsievar", tlsIeSlotAddr)] tlsIeKernel
  e <- maybe (Left "ppc64-check: no tlsIe entry") Right
    (entryAddr prog "tlsIe")
  runProcFMem prog e ([(13, tpBase)] ++ regs) [] tlsImage5 stackPtr 2000000

-- | Slice 5 TLS data image: the LE datum, the IE GOT slot holding the
-- TP offset, and the IE datum.
tlsImage5 :: [(Word64, Word64)]
tlsImage5 =
  [(tlsVarAddr, 42), (tlsIeSlotAddr, tlsIeAddr - tpBase), (tlsIeAddr, 7)]

-- | Global-entry LE run (@%r12@ carries the TOC base; @%r2@ starts
-- clear so the two-instruction setup is load-bearing).
runTlsGlobal5 :: Either String Cpu
runTlsGlobal5 = runTlsCpu "tlsGet" [(12, tocBase), (4, 5), (31, tlsSentinel5)]

-- | Local-entry LE run (@%r2@ preset; must agree with the global run).
runTlsLocal5 :: Either String Cpu
runTlsLocal5 =
  runTlsCpu "tlsGet_local" [(2, tocBase), (4, 5), (31, tlsSentinel5)]

-- | IE run through the GOT-slot load.
runTlsIe5 :: Either String Cpu
runTlsIe5 = runTlsIeCpu [(4, 5), (31, tlsSentinel5)]

-- | Sentinel @%r31@ value: the kernels must preserve it.
tlsSentinel5 :: Word64
tlsSentinel5 = 0xDEADBEEFCAFE1234

-- ---------------------------------------------------------------------------
-- Encoder goldens.
-- ---------------------------------------------------------------------------

-- | Encode a label-free instruction to raw bytes.
encB :: PpcInstr -> Maybe [Word8]
encB i = case encodeInstr i of
  Just (Just (PWord bs)) -> Just bs
  _ -> Nothing

-- | Encode a relocation-carrying instruction to its kind, symbol and
-- 32-bit template word (explicit cases: no silent catch-all).
encR :: PpcInstr -> Maybe (PRelocKind, String, Word32)
encR i = case encodeInstr i of
  Just (Just (PReloc kind sym tmpl)) -> Just (kind, sym, tmpl)
  Just (Just (PRelocPref _ _ _ _)) -> Nothing
  Just (Just (PWord _)) -> Nothing
  Just Nothing -> Nothing
  Nothing -> Nothing

-- | Encode a prefixed PC-relative instruction to its kind, symbol and
-- prefix\/suffix template words (explicit cases: no silent catch-all).
encRP :: PpcInstr -> Maybe (PRelocKind, String, Word32, Word32)
encRP i = case encodeInstr i of
  Just (Just (PRelocPref kind sym pref suff)) -> Just (kind, sym, pref, suff)
  Just (Just (PReloc _ _ _)) -> Nothing
  Just (Just (PWord _)) -> Nothing
  Just Nothing -> Nothing
  Nothing -> Nothing

gEncode :: [Check]
gEncode =
  [ ("add", encB (PADD r3 r3 r4) == Just [0x14, 0x22, 0x63, 0x7C])
  , ("subf", encB (PSUBF r3 r4 r5) == Just [0x50, 0x28, 0x64, 0x7C])
  , ("mulld", encB (PMULLD r3 r4 r5) == Just [0xD2, 0x29, 0x64, 0x7C])
  , ("divd", encB (PDIVD r3 r4 r5) == Just [0xD2, 0x2B, 0x64, 0x7C])
  , ("and", encB (PAND r3 r4 r5) == Just [0x38, 0x28, 0x64, 0x7C])
  , ("or", encB (POR r3 r4 r5) == Just [0x78, 0x2B, 0x64, 0x7C])
  , ("xor", encB (PXOR r3 r4 r5) == Just [0x78, 0x2A, 0x64, 0x7C])
  , ("sld", encB (PSLD r3 r4 r5) == Just [0x36, 0x28, 0x64, 0x7C])
  , ("srd", encB (PSRD r3 r4 r5) == Just [0x36, 0x2C, 0x64, 0x7C])
  , ("srad", encB (PSRAD r3 r4 r5) == Just [0x34, 0x2E, 0x64, 0x7C])
  , ("addi", encB (PADDI r3 r3 1) == Just [0x01, 0x00, 0x63, 0x38])
  , ("li-neg", encB (PLI r3 (-1)) == Just [0xFF, 0xFF, 0x60, 0x38])
  , ("lis", encB (PADDIS r3 r0 0x1234) == Just [0x34, 0x12, 0x60, 0x3C])
  , ("ori", encB (PORI r3 r3 0x5678) == Just [0x78, 0x56, 0x63, 0x60])
  , ("oris", encB (PORIS r3 r3 0x8765) == Just [0x65, 0x87, 0x63, 0x64])
  , ("ld", encB (PLD r3 16 r1) == Just [0x10, 0x00, 0x61, 0xE8])
  , ("std", encB (PSTD r3 16 r1) == Just [0x10, 0x00, 0x61, 0xF8])
  , ("cmpd", encB (PCMPD 0 r3 r4) == Just [0x00, 0x20, 0x23, 0x7C])
  , ("mflr", encB (PMFLR r0) == Just [0xA6, 0x02, 0x08, 0x7C])
  , ("mtlr", encB (PMTLR r0) == Just [0xA6, 0x03, 0x08, 0x7C])
  , ("blr", encB PBLR == Just [0x20, 0x00, 0x80, 0x4E])
  , ("lfd", encB (PLFD f1 16 r1) == Just [0x10, 0x00, 0x21, 0xC8])
  , ("stfd", encB (PSTFD f2 8 r1) == Just [0x08, 0x00, 0x41, 0xD8])
  , ("fadd", encB (PFADD f1 f2 f3) == Just [0x2A, 0x18, 0x22, 0xFC])
  , ("fsub", encB (PFSUB f1 f2 f3) == Just [0x28, 0x18, 0x22, 0xFC])
  , ("fmul", encB (PFMUL f1 f2 f3) == Just [0x32, 0x18, 0x22, 0xFC])
  , ("fdiv", encB (PFDIV f1 f2 f3) == Just [0x24, 0x18, 0x22, 0xFC])
  , ("fcmpu", encB (PFCMPU 0 f1 f2) == Just [0x00, 0x10, 0x01, 0xFC])
  , ("fcfid", encB (PFCFID f1 f2) == Just [0x9C, 0x16, 0x20, 0xFC])
  , ("fctidz", encB (PFCTIDZ f1 f2) == Just [0x5E, 0x16, 0x20, 0xFC])
  , ("len-x", instrLen (PADD r1 r2 r3) == 4)
  , ("len-f", instrLen (PFADD f1 f2 f3) == 4)
  , ("len-df", instrLen (PLFD f1 8 r2) == 4)
  , ("len-d", instrLen (PADDI r1 r2 3) == 4)
  , ("len-ds", instrLen (PLD r1 8 r2) == 4)
  , ("len-b", instrLen (PB "x") == 4)
  , ("len-xl", instrLen PBLR == 4)
  , ("len-meta", instrLen (PLabel "x") == 0)
  , ("em-ppc64", emPPC64 == 21)
  , ("elfdata-lsb", elfDataLSB == 1)
  , ("elfclass-64", elfClass64 == 2)
  , ("eflags-abi", eFlagsPPC64ABI == 2)
  , ("reloc-rel24", relocNumber RK_REL24 == 10)
  , ("reloc-toc16-ha", relocNumber RK_TOC16_HA == 50)
  , ("reloc-toc16-lo-ds", relocNumber RK_TOC16_LO_DS == 52)
  , ("b-fwd", fmap progBytes (loadProc codeBase [PB "t", PLabel "t"])
      == Right [0x04, 0x00, 0x00, 0x48])
  , ("bl-fwd", fmap progBytes (loadProc codeBase [PBL "t", PLabel "t"])
      == Right [0x05, 0x00, 0x00, 0x48])
  , ("bc-fwd", fmap progBytes (loadProc codeBase [PBC 12 2 "t", PLabel "t"])
      == Right [0x04, 0x00, 0x82, 0x41])
  , ("bc-back", fmap progBytes (loadProc codeBase
      [PLabel "t", PLI r3 1, PBC 12 2 "t"])
      == Right [0x01, 0x00, 0x60, 0x38, 0xFC, 0xFF, 0x82, 0x41])
  ]

-- ---------------------------------------------------------------------------
-- Positive materialisation battery.
-- ---------------------------------------------------------------------------

matBattery :: [Word64]
matBattery =
  [ 0, 1, 42
  , 0x7FFF, 0x8000, 0xFFFF
  , 0x7FFFFFFF, 0x80000000, 0xFFFFFFFF
  , 0x100000000, 0x1234567887654321, 0xFFFFFFFFFFFFFFFF
  , 0x8000000000000000
  ]

matLane :: Word64 -> [PpcInstr]
matLane w = [PLabel "m"] ++ matConst r3 w ++ [PBLR]

gMatConst :: [Check]
gMatConst =
  -- Shift-and-ORI budget: at most nine instructions per constant.
  [ ("mat-budget-" ++ show w, length (matConst r3 w) <= 9
      && not (null (matConst r3 w)))
  | w <- matBattery
  ]
  ++ [ ("mat-li", matConst r3 42 == [PLI r3 42])
     , ("mat-li-neg", matConst r3 0xFFFFFFFFFFFFFFFF == [PLI r3 (-1)])
     , ("mat-low", matConst r3 0x8000 == [PLI r3 0, PORI r3 r3 0x8000])
     , ("mat-low32", matConst r3 0x12345678
         == [PLI r3 0, PORIS r3 r3 0x1234, PORI r3 r3 0x5678])
     , ("mat-full32", matConst r3 0x100000000
         == [PLI r0 16, PLI r3 0, PORI r3 r3 1, PSLD r3 r3 r0, PSLD r3 r3 r0])
     ]
  ++ [ ("mat-exec-" ++ show w, runR3 (matLane w) "m" [] == Right w)
     | w <- matBattery
     ]

-- ---------------------------------------------------------------------------
-- Negative (refusal) tests: every malformed input fails closed.
-- ---------------------------------------------------------------------------

-- | 'True' iff the result is a 'Left' whose message contains @frag@.
failsWith :: Either String a -> String -> Bool
failsWith (Left msg) frag = frag `isInfixOf` msg
failsWith (Right _) _ = False

-- | 'True' for the exact infix (local, total).
isInfixOf :: String -> String -> Bool
isInfixOf needle haystack = any (prefix needle) (tails haystack)
  where
    prefix [] _ = True
    prefix _ [] = False
    prefix (x : xs) (y : ys) = x == y && prefix xs ys
    tails [] = [[]]
    tails s@(_ : rest) = s : tails rest

gNeg :: [Check]
gNeg =
  [ ("neg-mkreg-32", mkReg 32 == Nothing)
  , ("neg-mkreg-neg", mkReg (-1) == Nothing)
  , ("neg-mkreg-ok", mkReg 0 == Just (Reg 0) && mkReg 31 == Just (Reg 31))
  , ("neg-reg-add", encodeInstr (PADD (Reg 32) r1 r2) == Nothing)
  , ("neg-reg-ld", encodeInstr (PLD r1 0 (Reg 99)) == Nothing)
  , ("neg-reg-cmpd", encodeInstr (PCMPD 0 (Reg 33) r1) == Nothing)
  , ("neg-reg-mflr", encodeInstr (PMFLR (Reg (-1))) == Nothing)
  , ("neg-bf-cmpd", encodeInstr (PCMPD 8 r1 r2) == Nothing)
  , ("neg-bo-bc", encodeInstr (PBC 32 0 "x") == Nothing)
  , ("neg-bi-bc", encodeInstr (PBC 0 32 "x") == Nothing)
  , ("neg-addi-hi", encodeInstr (PADDI r1 r2 32768) == Nothing)
  , ("neg-addi-lo", encodeInstr (PADDI r1 r2 (-32769)) == Nothing)
  , ("neg-ori-hi", encodeInstr (PORI r1 r2 65536) == Nothing)
  , ("neg-ori-neg", encodeInstr (PORI r1 r2 (-1)) == Nothing)
  , ("neg-ds-misaligned", encodeInstr (PLD r1 2 r2) == Nothing)
  , ("neg-ds-misaligned2", encodeInstr (PSTD r1 6 r2) == Nothing)
  , ("neg-ds-hi", encodeInstr (PLD r1 32768 r2) == Nothing)
  , ("neg-ds-lo", encodeInstr (PLD r1 (-32772) r2) == Nothing)
  , ("neg-mkfreg-32", mkFReg 32 == Nothing)
  , ("neg-mkfreg-neg", mkFReg (-1) == Nothing)
  , ("neg-mkfreg-ok", mkFReg 0 == Just (FReg 0) && mkFReg 31 == Just (FReg 31))
  , ("neg-reg-lfd", encodeInstr (PLFD (FReg 32) 0 r1) == Nothing)
  , ("neg-reg-stfd", encodeInstr (PSTFD f1 0 (Reg 99)) == Nothing)
  , ("neg-reg-fadd", encodeInstr (PFADD f1 f2 (FReg 40)) == Nothing)
  , ("neg-reg-fcvt", encodeInstr (PFCFID (FReg (-1)) f2) == Nothing)
  , ("neg-bf-fcmpu", encodeInstr (PFCMPU 8 f1 f2) == Nothing)
  , ("neg-bf-fcmpu-neg", encodeInstr (PFCMPU (-1) f1 f2) == Nothing)
  , ("neg-lfd-hi", encodeInstr (PLFD f1 32768 r1) == Nothing)
  , ("neg-lfd-lo", encodeInstr (PLFD f1 (-32769) r1) == Nothing)
  , ("neg-stfd-hi", encodeInstr (PSTFD f1 32768 r1) == Nothing)
  , ("neg-fp-unknown-xo",
      decodeAt (Map.fromList (xoBytes 0xFC0007CE)) codeBase
        `failsWith` "unknown FP XO")
  , ("neg-fp-rc",
      decodeAt (Map.fromList (xoBytes 0xFC22182B)) codeBase
        `failsWith` "Rc=1")
  , ("neg-fcmpu-reserved",
      decodeAt (Map.fromList (xoBytes 0xFC211000)) codeBase
        `failsWith` "reserved")
  , ("neg-fcfid-fra",
      decodeAt (Map.fromList (xoBytes 0xFC23169C)) codeBase
        `failsWith` "nonzero FRA")
  , ("neg-fctidz-fra",
      decodeAt (Map.fromList (xoBytes 0xFC23165E)) codeBase
        `failsWith` "nonzero FRA")
  , ("neg-fctidz-nan",
      runF1 fctidzKernel "fctidz" [] [(1, 0x7FF8000000000000)]
        `failsWith` "NaN or infinity")
  , ("neg-fctidz-inf",
      runF1 fctidzKernel "fctidz" [] [(1, 0x7FF0000000000000)]
        `failsWith` "NaN or infinity")
  , ("neg-fctidz-range",
      runF1 fctidzKernel "fctidz" [] [(1, d2w 1.0e300)]
        `failsWith` "out of int64 range")
  , ("neg-unresolved",
      loadProc codeBase [PBL "nope"] `failsWith` "unresolved")
  , ("neg-odd-base",
      loadProc (codeBase + 1) [PBLR] `failsWith` "misaligned")
  , ("neg-rel24-misaligned",
      resolveReloc RK_REL24 0 0x10000 0x10002 `failsWith` "word-aligned")
  , ("neg-rel24-range",
      resolveReloc RK_REL24 0x48000000 0 0x4000000 `failsWith` "out of range")
  , ("neg-bc-range",
      resolveReloc RK_REL24 0x41820000 0 0x10000 `failsWith` "out of range")
  , ("neg-rel24-nonzero-tmpl",
      resolveReloc RK_REL24 0x48000004 0 4 `failsWith` "placeholder")
  , ("neg-rel24-not-branch",
      resolveReloc RK_REL24 0x7C632214 0 4 `failsWith` "not a branch")
  , ("neg-ha-range",
      resolveReloc RK_TOC16_HA 0 0 0x80000000 `failsWith` "out of range")
  , ("neg-lo-ds-misaligned",
      resolveReloc RK_TOC16_LO_DS 0 0 0x1002 `failsWith` "multiple of 4")
  , ("neg-unknown-opcode",
      decodeAt (Map.fromList
        [(codeBase + fromIntegral k, 0x00) | k <- [0 .. 3 :: Int]])
        codeBase `failsWith` "unknown opcode")
  , ("neg-unknown-xo",
      decodeAt (Map.fromList (xoBytes 0x7C0000FE)) codeBase `failsWith` "unknown X-form")
  , ("neg-truncated-fetch",
      decodeAt (Map.fromList [(codeBase, 0x38), (codeBase + 1, 0x60)])
        codeBase `failsWith` "fetch outside")
  , ("neg-cmpw",
      runCmpw `failsWith` "CMPW")
  , ("neg-unsupported-bo",
      runR3 [PLabel "b0", PBC 0 0 "b0"] "b0" [] `failsWith` "unsupported BC BO")
  , ("neg-fuel",
      runR3 [PLabel "spin", PB "spin"] "spin" [] `failsWith` "fuel exhausted")
  , ("neg-div-zero",
      runR3 divKernel "divk" [(4, 100), (5, 0)] `failsWith` "division by zero")
  , ("neg-elf-empty", (emitPpc64Obj [] [] [] :: Either String B.ByteString)
      `failsWith` "no functions")
  , ("neg-elf-dup", (emitPpc64Obj [("f", [PBLR]), ("f", [PBLR])] [] []
      :: Either String B.ByteString) `failsWith` "duplicate")
  , ("neg-elf-undef", (emitPpc64Obj [("f", [PBL "nope"])] [] []
      :: Either String B.ByteString) `failsWith` "undefined symbol")
  , ("neg-elf-rela-oob", (emitPpc64Obj [("f", [PBLR])] [] [(100, RK_REL24, "f", 0)]
      :: Either String B.ByteString) `failsWith` "out of bounds")
  , ("neg-elf-rela-misaligned", (emitPpc64Obj [("f", [PBLR])] [] [(2, RK_REL24, "f", 0)]
      :: Either String B.ByteString) `failsWith` "out of bounds")
  ]
  where
    -- | Little-endian bytes of a hand-crafted word at 'codeBase'.
    xoBytes :: Word32 -> [(Word64, Word8)]
    xoBytes w =
      [ (codeBase + fromIntegral k,
         fromIntegral ((w `shiftR` (8 * k)) .&. 0xFF))
      | k <- [0 .. 3 :: Int] ]
    -- | A hand-crafted @CMPW@ word (@L=0@): the decoder fails closed.
    runCmpw :: Either String Cpu
    runCmpw =
      let prog = Prog (Map.fromList (xoBytes 0x7C031800)) Map.empty
      in runProc prog codeBase [] stackPtr 100

-- ---------------------------------------------------------------------------
-- Differential kernel checks (simulator vs Haskell model, pinned values).
-- ---------------------------------------------------------------------------

gKernels :: [Check]
gKernels =
  [ ("fib-10", runR3 fibKernel "fib" [(3, 10)] == Right 55)
  , ("fib-10-model", hsFib 10 == 55)
  , ("fib-20", runR3 fibKernel "fib" [(3, 20)] == Right 6765)
  , ("fib-20-model", hsFib 20 == 6765)
  , ("gcd-48-18", runR3 gcdKernel "gcd" [(3, 48), (4, 18)] == Right 6)
  , ("gcd-48-18-model", (gcd 48 18 :: Word64) == 6)
  , ("gcd-1071-462", runR3 gcdKernel "gcd" [(3, 1071), (4, 462)] == Right 21)
  , ("gcd-1071-462-model", (gcd 1071 462 :: Word64) == 21)
  , ("gcd-zero", runR3 gcdKernel "gcd" [(3, 42), (4, 0)] == Right 42)
  , ("fact-10", runR3 factKernel "fact" [(3, 10)] == Right 3628800)
  , ("fact-10-model", hsFact 10 == 3628800)
  , ("fact-0", runR3 factKernel "fact" [(3, 0)] == Right 1)
  , ("fact-0-model", hsFact 0 == 1)
  , ("sum-100", runR3 sumKernel "sum" [(3, 100)] == Right 5050)
  , ("sum-100-model", hsSum 100 == 5050)
  , ("sum-1000", runR3 sumKernel "sum" [(3, 1000)] == Right (hsSum 1000))
  , ("call-add", runR3 (mainKernel ++ add2Kernel) "main" [] == Right 42)
  , ("call-sp-restored", callSp == Right stackPtr)
  , ("arith-1", runR3 arithKernel "arith" [(3, 10), (4, 20), (5, 100), (6, 30)]
      == Right (hsArith 10 20 100 30))
  , ("arith-neg", runR3 arithKernel "arith"
      [(3, 0xFFFFFFFFFFFFFF9C), (4, 200), (5, 50), (6, 0xFFFFFFFFFFFFFFFF)]
      == Right (hsArith 0xFFFFFFFFFFFFFF9C 200 50 0xFFFFFFFFFFFFFFFF))
  , ("bitops-1", runR3 bitopsKernel "bitops" [(3, 0xF0F0), (4, 0xFF00), (5, 0x0FFF)]
      == Right (hsBitops 0xF0F0 0xFF00 0x0FFF))
  , ("shl-1", runR3 shlKernel "shl" [(3, 1), (4, 16)] == Right (1 `shiftL` 16))
  , ("shr-1", runR3 shrKernel "shr" [(3, 0x12345678), (4, 4)]
      == Right (0x12345678 `shiftR` 4))
  , ("sar-neg", runR3 sarKernel "sar" [(3, 0xFFFFFFFFFFFFFFF8), (4, 2)]
      == Right 0xFFFFFFFFFFFFFFFE)
  , ("sar-neg-model", fromIntegral
      (shiftR (fromIntegral (0xFFFFFFFFFFFFFFF8 :: Word64) :: Int64) 2)
      == (0xFFFFFFFFFFFFFFFE :: Word64))
  , ("sar-63", runR3 sarKernel "sar" [(3, 0xFFFFFFFFFFFFFFFF), (4, 63)]
      == Right 0xFFFFFFFFFFFFFFFF)
  , ("sar-64-sat", runR3 sarKernel "sar" [(3, 0xFFFFFFFFFFFFFFFF), (4, 64)]
      == Right 0xFFFFFFFFFFFFFFFF)
  , ("sar-64-sat-pos", runR3 sarKernel "sar" [(3, 0x7FFFFFFFFFFFFFFF), (4, 64)]
      == Right 0)
  , ("div-100-7", runR3 divKernel "divk" [(4, 100), (5, 7)] == Right 14)
  , ("div-neg", runR3 divKernel "divk"
      [(4, 0xFFFFFFFFFFFFFF9C), (5, 7)]
      == Right (fromIntegral (quot (-100 :: Int64) 7)))
  , ("div-wrap", runR3 divKernel "divk"
      [(4, 0x8000000000000000), (5, 0xFFFFFFFFFFFFFFFF)]
      == Right 0x8000000000000000)
  , ("mem-roundtrip", runR3 memKernel "mem" [(3, 0xDEADBEEFCAFE1234)]
      == Right 0xDEADBEEFCAFE1234)
  , ("toc-ha", resolveReloc RK_TOC16_HA 0x3CA20000 0x10000 0x12345678
      == Right [0x33, 0x12, 0xA2, 0x3C])
  , ("toc-ha-carry", resolveReloc RK_TOC16_HA 0x3CA20000 0 0x1234FFFF
      == Right [0x35, 0x12, 0xA2, 0x3C])
  , ("toc-lo-ds", resolveReloc RK_TOC16_LO_DS 0xE8AC0000 0 0x5678
      == Right [0x78, 0x56, 0xAC, 0xE8])
  ]
  where
    callSp :: Either String Word64
    callSp = do
      cpu <- runEntry (mainKernel ++ add2Kernel) "main" []
      Right (readReg cpu 1)

-- ---------------------------------------------------------------------------
-- Differential IEEE-754 kernel checks (simulator vs Haskell 'Double').
-- ---------------------------------------------------------------------------

gFp :: [Check]
gFp =
  [ ("fp-add", runF1 fpAddKernel "fpadd" [] [(1, d2w 1.5), (2, d2w 2.25)]
      == Right (d2w 3.75))
  , ("fp-add-model", (1.5 + 2.25 :: Double) == 3.75)
  , ("fp-sub", runF1 fpSubKernel "fpsub" [] [(1, d2w 5.5), (2, d2w 2.25)]
      == Right (d2w 3.25))
  , ("fp-sub-model", (5.5 - 2.25 :: Double) == 3.25)
  , ("fp-arith", runF1 fpArithKernel "fparith" []
      [(1, d2w 1.5), (2, d2w 2.5), (3, d2w 10.0), (4, d2w 4.0)]
      == Right (d2w 24.0))
  , ("fp-arith-model", ((1.5 + 2.5) * (10.0 - 4.0) :: Double) == 24.0)
  , ("fp-div", runF1 fpDivKernel "fpdiv" [] [(1, d2w 1.0), (2, d2w 4.0)]
      == Right (d2w 0.25))
  , ("fp-div-model", (1.0 / 4.0 :: Double) == 0.25)
  , ("fp-div-zero", runF1 fpDivKernel "fpdiv" [] [(1, d2w 1.0), (2, d2w 0.0)]
      == Right 0x7FF0000000000000)
  , ("fp-div-zero-model", isInfinite (1.0 / 0.0 :: Double))
  , ("fp-div-nan", isNaNResult)
  , ("fp-mem-double", runF1 fpMemDoubleKernel "fpmemd" [] [(1, d2w 3.25)]
      == Right (d2w 6.5))
  , ("fp-cmp-gt", runR3F fpCmpKernel "fpcmp" [] [(1, d2w 2.0), (2, d2w 1.0)]
      == Right 1)
  , ("fp-cmp-eq", runR3F fpCmpKernel "fpcmp" [] [(1, d2w 1.5), (2, d2w 1.5)]
      == Right 0)
  , ("fp-cmp-lt", runR3F fpCmpKernel "fpcmp" [] [(1, d2w 1.0), (2, d2w 2.0)]
      == Right 0xFFFFFFFFFFFFFFFF)
  , ("fp-cmp-un", runR3F fpCmpKernel "fpcmp"
      [] [(1, 0x7FF8000000000000), (2, d2w 1.0)]
      == Right 0xFFFFFFFFFFFFFFFF)
  , ("fp-cvt-42", runR3 fpCvtKernel "fpcvt" [(3, 42)] == Right 42)
  , ("fp-cvt-neg", runR3 fpCvtKernel "fpcvt" [(3, 0xFFFFFFFFFFFFFF9C)]
      == Right 0xFFFFFFFFFFFFFF9C)
  , ("fp-cvt-zero", runR3 fpCvtKernel "fpcvt" [(3, 0)] == Right 0)
  , ("fp-cvt-2e60", runR3 fpCvtKernel "fpcvt" [(3, 0x1000000000000000)]
      == Right 0x1000000000000000)
  , ("fp-fcfid-42", runF1 fcfidKernel "fcfid" [] [(1, 42)]
      == Right (d2w 42.0))
  , ("fp-fcfid-neg", runF1 fcfidKernel "fcfid" []
      [(1, 0xFFFFFFFFFFFFFF9C)] == Right (d2w (-100.0)))
  , ("fp-fctidz-whole", runF1 fctidzKernel "fctidz" [] [(1, d2w 3.75)]
      == Right 3)
  , ("fp-fctidz-neg", runF1 fctidzKernel "fctidz" [] [(1, d2w (-3.75))]
      == Right 0xFFFFFFFFFFFFFFFD)
  ]
  where
    -- | 'NaN /= NaN', so compare the oracle result through 'isNaN'
    -- instead of '(==)'.
    isNaNResult :: Bool
    isNaNResult = case runF1 fpDivKernel "fpdiv" [] [(1, d2w 0.0), (2, d2w 0.0)] of
      Right w -> isNaN (w2d w)
      Left _ -> False

-- ---------------------------------------------------------------------------
-- ELFv2 multi-argument and tail-call checks.
-- ---------------------------------------------------------------------------

gAbi :: [Check]
gAbi =
  [ ("tail-call", runR3 (tailCallerKernel ++ tailTargetKernel) "tailEntry" []
      == Right 42)
  , ("tail-sp", tailSp == Right stackPtr)
  , ("many-10", runR3 (manyCallerKernel ++ manyKernel) "manyCaller" []
      == Right 55)
  , ("many-10-model", sum [1 .. 10 :: Word64] == 55)
  , ("many-sp", manySp == Right stackPtr)
  , ("fpmany", runF1 (fpManyCallerKernel ++ fpManyKernel) "fpManyCaller" [] []
      == Right (d2w 10.5))
  , ("fpmany-model", (0.5 + 1.0 + 1.5 + 2.0 + 2.5 + 3.0 :: Double) == 10.5)
  , ("fpmany-sp", fpManySp == Right stackPtr)
  ]
  where
    tailSp :: Either String Word64
    tailSp = do
      cpu <- runEntry (tailCallerKernel ++ tailTargetKernel) "tailEntry" []
      Right (readReg cpu 1)
    manySp :: Either String Word64
    manySp = do
      cpu <- runEntry (manyCallerKernel ++ manyKernel) "manyCaller" []
      Right (readReg cpu 1)
    fpManySp :: Either String Word64
    fpManySp = do
      cpu <- runEntryF (fpManyCallerKernel ++ fpManyKernel) "fpManyCaller" [] []
      Right (readReg cpu 1)

-- ---------------------------------------------------------------------------
-- ELF writer/verifier checks.
-- ---------------------------------------------------------------------------

-- | Little-endian 64-bit load from a strict 'B.ByteString'
-- (strict total recursion; INV-QUAL-004: explicit @go@ replaces
-- the old 'Data.List.foldl'').
getU64LE :: B.ByteString -> Int -> Word64
getU64LE bs off = go 0 (0 :: Int)
  where
    go acc k
      | k > 7 = acc
      | otherwise =
          let acc' = acc .|. (fromIntegral (B.index bs (off + k)) `shiftL` (8 * k))
          in acc' `seq` go acc' (k + 1)

-- | Little-endian 16-bit load from a strict 'B.ByteString'.
getU16LE :: B.ByteString -> Int -> Word16
getU16LE bs off =
  fromIntegral (B.index bs off)
    .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)

-- | File offset of section @i@ (parsed from @e_shoff@ + @Elf64_Shdr@).
shSecOff :: B.ByteString -> Int -> Int
shSecOff bs i = fromIntegral (getU64LE bs (shoff + i * 64 + 24))
  where
    shoff = fromIntegral (getU64LE bs 40) :: Int

-- | Size of section @i@.
shSecSize :: B.ByteString -> Int -> Int
shSecSize bs i = fromIntegral (getU64LE bs (shoff + i * 64 + 32))
  where
    shoff = fromIntegral (getU64LE bs 40) :: Int

-- | File offset of the @sh_link@ field of section @i@.
shdrLinkOff :: B.ByteString -> Int -> Int
shdrLinkOff bs i = fromIntegral (getU64LE bs 40) + i * 64 + 40

-- | File offset of the @sh_type@ field of section @i@.
shdrTypeOff :: B.ByteString -> Int -> Int
shdrTypeOff bs i = fromIntegral (getU64LE bs 40) + i * 64 + 4

-- | Replace @B.length new@ bytes at @off@.
patchBytes :: B.ByteString -> Int -> B.ByteString -> B.ByteString
patchBytes bs off new =
  B.concat [B.take off bs, new, B.drop (off + B.length new) bs]

-- | Replace one byte at @off@.
patchByte :: B.ByteString -> Int -> Word8 -> B.ByteString
patchByte bs off v = patchBytes bs off (B.singleton v)

-- | The two-function call object under test.
callObj :: Either String B.ByteString
callObj = emitPpc64Obj [("main", mainKernel), ("add2", add2Kernel)] [] []

-- | The synthetic @TOC16@ probe object.
tocObj :: Either String B.ByteString
tocObj = emitPpc64Obj [("t", [PLI r3 1, PBLR])] [("mydata", 0x12345678)]
  [(0, RK_TOC16_HA, "mydata", 0), (4, RK_TOC16_LO_DS, "mydata", 0)]

-- | The single-function floating-point object under test.
fpObj :: Either String B.ByteString
fpObj = emitPpc64Obj [("fpadd", fpAddKernel)] [] []

gElf :: [Check]
gElf =
  [ ("elf-roundtrip", fmap poText (verifyPpc64Obj objBytes) == Right mainPlusAdd2)
  , ("elf-syms", fmap poSyms (verifyPpc64Obj objBytes)
      == Right [("main", 0), ("add2", 40)])
  , ("elf-relas", fmap poRelas (verifyPpc64Obj objBytes)
      == Right [PpcRela 20 RK_REL24 "add2" 0])
  , ("elf-emit-twice", emitAgain == callObj)
  , ("elf-magic", B.unpack (B.take 4 objBytes) == [0x7F, 0x45, 0x4C, 0x46])
  , ("elf-class-data", B.index objBytes 4 == 2 && B.index objBytes 5 == 1)
  , ("elf-type", getU16LE objBytes 16 == 1)
  , ("elf-machine", getU16LE objBytes 18 == 21)
  , ("elf-flags", [B.index objBytes 48, B.index objBytes 49
      , B.index objBytes 50, B.index objBytes 51] == [2, 0, 0, 0])
  , ("elf-text-size", shSecSize objBytes 1 == 48)
  , ("elf-toc-relas", fmap poRelas (verifyPpc64Obj tocBytes)
      == Right [ PpcRela 0 RK_TOC16_HA "mydata" 0
               , PpcRela 4 RK_TOC16_LO_DS "mydata" 0 ])
  , ("elf-toc-syms", fmap poSyms (verifyPpc64Obj tocBytes)
      == Right [("t", 0), ("mydata", 0x12345678)])
  , ("elf-fp-roundtrip", fmap poText (verifyPpc64Obj fpObjBytes)
      == Right (concatMap instrBytes fpAddKernel))
  , ("elf-fp-syms", fmap poSyms (verifyPpc64Obj fpObjBytes)
      == Right [("fpadd", 0)])
  , ("elf-fp-relas", fmap poRelas (verifyPpc64Obj fpObjBytes) == Right [])
  , ("elf-neg-truncated",
      verifyPpc64Obj (B.take 60 objBytes) `failsWith` "too short")
  , ("elf-neg-magic",
      verifyPpc64Obj (patchByte objBytes 0 0) `failsWith` "magic")
  , ("elf-neg-class",
      verifyPpc64Obj (patchByte objBytes 4 1) `failsWith` "ELFCLASS64")
  , ("elf-neg-data",
      verifyPpc64Obj (patchByte objBytes 5 2) `failsWith` "little-endian")
  , ("elf-neg-machine",
      verifyPpc64Obj (patchByte objBytes 18 22) `failsWith` "EM_PPC64")
  , ("elf-neg-type",
      verifyPpc64Obj (patchByte objBytes 16 2) `failsWith` "ET_REL")
  , ("elf-neg-flags",
      verifyPpc64Obj (patchByte objBytes 48 0) `failsWith` "e_flags")
  , ("elf-neg-shnum",
      verifyPpc64Obj (patchByte objBytes 60 5) `failsWith` "shnum")
  , ("elf-neg-rela-oob",
      verifyPpc64Obj (patchBytes objBytes (shSecOff objBytes 2)
        (B.pack [0x00, 0x00, 0x00, 0x10, 0x00, 0x00, 0x00, 0x00]))
        `failsWith` "out of .text")
  , ("elf-neg-rela-type",
      verifyPpc64Obj (patchByte objBytes (shSecOff objBytes 2 + 8) 99)
        `failsWith` "unknown rela type")
  , ("elf-neg-rela-sym",
      verifyPpc64Obj (patchByte objBytes (shSecOff objBytes 2 + 15) 0xFF)
        `failsWith` "out of range")
  , ("elf-neg-sym-bounds",
      verifyPpc64Obj (patchBytes objBytes (shSecOff objBytes 3 + 2 * 24 + 8)
        (B.pack [0xFF, 0xFF, 0, 0, 0, 0, 0, 0]))
        `failsWith` "outside .text")
  ]
  where
    objBytes :: B.ByteString
    objBytes = case callObj of
      Right bs -> bs
      Left _ -> B.empty
    tocBytes :: B.ByteString
    tocBytes = case tocObj of
      Right bs -> bs
      Left _ -> B.empty
    fpObjBytes :: B.ByteString
    fpObjBytes = case fpObj of
      Right bs -> bs
      Left _ -> B.empty
    -- | The emitter is a pure function: a second evaluation agrees.
    emitAgain :: Either String B.ByteString
    emitAgain =
      emitPpc64Obj [("main", mainKernel), ("add2", add2Kernel)] [] []
    -- | Expected @.text@: per-instruction bytes ('gEncode' pins each
    -- encoding; this checks order and concatenation) with the @BL@
    -- template word standing in for the cross-function relocation.
    mainPlusAdd2 :: [Word8]
    mainPlusAdd2 = concatMap instrBytes mainKernel ++ concatMap instrBytes add2Kernel
    instrBytes :: PpcInstr -> [Word8]
    instrBytes (PBL _) = [0x01, 0x00, 0x00, 0x48]
    instrBytes i = case encB i of
      Just bs -> bs
      Nothing -> []

-- ---------------------------------------------------------------------------
-- Slice 3: real TOC/PLT relocation emission and behavioral simulation.
-- ---------------------------------------------------------------------------

-- | Positive Slice 3 relocation checks: real @TOC16@ template goldens
-- (See Note [PowerPC64 TOC access sequence]), the @tocPair@ shape, TOC
-- slot end-to-end execution against a preloaded data image, and an
-- external PLT call linked across two separately assembled objects
-- (See Note [PowerPC64 PLT calls are REL24 to UNDEF]).
gReloc3 :: [Check]
gReloc3 =
  [ ("toc-addis-tmpl", encR (PADDIS_TOC r3 "d")
      == Just (RK_TOC16_HA, "d", 0x3C620000))
  , ("toc-ld-tmpl", encR (PLD_TOC r4 "d")
      == Just (RK_TOC16_LO_DS, "d", 0xE8820000))
  , ("toc-pair-shape", tocPair r5 "s"
      == [PADDIS_TOC r5 "s", PLD_TOC r5 "s"])
  , ("toc-pair-len", all instrIsFour (tocPair r5 "s"))
  , ("toc-neg-addis-reg", encodeInstr (PADDIS_TOC (Reg 32) "s") == Nothing)
  , ("toc-neg-ld-reg", encodeInstr (PLD_TOC (Reg 99) "s") == Nothing)
  , ("plt-is-rel24", encR (PBL "helper")
      == Just (RK_REL24, "helper", 0x48000001))
  , ("toc-exec", fmap (`readReg` 3) runTocCpu == Right 42)
  , ("toc-r2-preserved", fmap (`readReg` 2) runTocCpu == Right tocBase)
  , ("toc-slot-value", fmap (`readReg` 5) runTocCpu == Right datumAddr)
  , ("plt-exec", fmap (`readReg` 3) runExtCpu == Right 42)
  , ("plt-sp-restored", fmap (`readReg` 1) runExtCpu == Right stackPtr)
  ]
  where
    instrIsFour :: PpcInstr -> Bool
    instrIsFour i = instrLen i == 4

-- ---------------------------------------------------------------------------
-- Slice 3: DWARF @.eh_frame@ and CFI unwind directives.
-- ---------------------------------------------------------------------------

-- | Positive and negative Slice 3 unwind checks over 'ehFrameFor',
-- 'cfiDirectives' and 'verifyEhFrame'
-- (See Note [PowerPC64 eh_frame layout]). Negative probes are corrupt,
-- truncated, misaligned or out-of-range unwind records that must fail
-- closed; the misaligned-FDE probe carries matching extents so only the
-- alignment gate can refuse it.
gEhFrame :: [Check]
gEhFrame =
  [ ("eh-single-bytes", ehFrameFor [("f", 0, 8)] == singleEh)
  , ("eh-single-len", length (ehFrameFor [("f", 0, 8)]) == 40)
  , ("eh-second-fde-ptr",
      take 8 (drop 40 (ehFrameFor [("a", 0, 8), ("b", 8, 12)]))
        == [0x14, 0x00, 0x00, 0x00, 0x2C, 0x00, 0x00, 0x00])
  , ("eh-two-len", length (ehFrameFor [("a", 0, 8), ("b", 8, 12)]) == 64)
  , ("cfi-single", cfiDirectives [("f", 32)]
      == [ ".cfi_startproc  # f"
         , ".cfi_def_cfa 1, 32"
         , ".cfi_offset 65, 16"
         , ".cfi_endproc"
         ])
  , ("cfi-two", length (cfiDirectives [("a", 32), ("b", 64)]) == 8)
  , ("eh-verify-ok", verifyEhFrame (B.pack singleEh) 8 [("f", 0, 8)]
      == Right ())
  , ("eh-neg-truncated-cie",
      verifyEhFrame (B.pack (take 10 singleEh)) 8 [("f", 0, 8)]
        `failsWith` "truncated CIE")
  , ("eh-neg-cie-len",
      verifyEhFrame (B.pack (0x0D : drop 1 singleEh)) 8 [("f", 0, 8)]
        `failsWith` "bad CIE length")
  , ("eh-neg-cie-id",
      verifyEhFrame (B.pack (take 4 singleEh ++ [1] ++ drop 5 singleEh))
        8 [("f", 0, 8)] `failsWith` "bad CIE id")
  , ("eh-neg-cie-version",
      verifyEhFrame (B.pack (take 8 singleEh ++ [2] ++ drop 9 singleEh))
        8 [("f", 0, 8)] `failsWith` "bad CIE version")
  , ("eh-neg-truncated-fde",
      verifyEhFrame (B.pack (take 20 singleEh)) 8 [("f", 0, 8)]
        `failsWith` "truncated FDE")
  , ("eh-neg-fde-len",
      verifyEhFrame (B.pack (take 16 singleEh ++ [0x15] ++ drop 17 singleEh))
        8 [("f", 0, 8)] `failsWith` "bad FDE length")
  , ("eh-neg-cie-pointer",
      verifyEhFrame (B.pack (take 20 singleEh ++ [0] ++ drop 21 singleEh))
        8 [("f", 0, 8)] `failsWith` "bad FDE CIE pointer")
  , ("eh-neg-coverage",
      verifyEhFrame
        (B.pack (take 32 singleEh ++ [4] ++ drop 33 singleEh))
        8 [("f", 0, 8)] `failsWith` "does not cover")
  , ("eh-neg-misaligned",
      verifyEhFrame (B.pack (ehFrameFor [("f", 0, 6)])) 8 [("f", 0, 6)]
        `failsWith` "misaligned FDE")
  , ("eh-neg-trailing",
      verifyEhFrame (B.pack (singleEh ++ [0])) 8 [("f", 0, 8)]
        `failsWith` "trailing bytes")
  ]
  where
    singleEh :: [Word8]
    singleEh =
      [0x0C, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
      , 0x01, 0x00, 0x04, 0x78, 0x41, 0x00, 0x00, 0x00
      , 0x14, 0x00, 0x00, 0x00, 0x14, 0x00, 0x00, 0x00
      , 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
      , 0x08, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]

-- ---------------------------------------------------------------------------
-- Slice 3: Full seven-section ELF objects with PLT externals.
-- ---------------------------------------------------------------------------

-- | The two-function Full object under test: a TOC reader plus a framed
-- caller of the @UNDEF@ PLT external @helper@.
fullObj :: Either String B.ByteString
fullObj = emitPpc64ObjFull [("tget", tocKernel), ("caller", extCallerKernel)]
  [("mydata", slotAddr)] ["helper"]

-- | Slice 3 Full object checks: function, absolute TOC slot and @UNDEF@
-- PLT external symbols, exact @TOC16@\/@REL24@ relocations, @.eh_frame@
-- coverage, header pins, byte determinism and emission refusals
-- (See Note [PowerPC64 Full objects carry eh_frame]).
gElfFull :: [Check]
gElfFull =
  [ ("full-syms", fmap pfoSyms (verifyPpc64ObjFull fullBytes)
      == Right [("tget", 0), ("caller", 16)
               , ("mydata", slotAddr), ("helper", 0)])
  , ("full-relas", fmap pfoRelas (verifyPpc64ObjFull fullBytes)
      == Right [ PpcRela 0 RK_TOC16_HA "mydata" 0
               , PpcRela 4 RK_TOC16_LO_DS "mydata" 0
               , PpcRela 36 RK_REL24 "helper" 0 ])
  , ("full-eh-len", fmap (length . pfoEh) (verifyPpc64ObjFull fullBytes)
      == Right 64)
  , ("full-eh-cover", fmap pfoEh (verifyPpc64ObjFull fullBytes)
      == Right (ehFrameFor [("tget", 0, 16), ("caller", 16, 40)]))
  , ("full-text-len", fmap (length . pfoText) (verifyPpc64ObjFull fullBytes)
      == Right 56)
  , ("full-text-head", take 8 (drop 64 (B.unpack fullBytes))
      == [0x00, 0x00, 0xA2, 0x3C, 0x00, 0x00, 0xA2, 0xE8])
  , ("full-magic", B.unpack (B.take 4 fullBytes) == [0x7F, 0x45, 0x4C, 0x46])
  , ("full-class-data", B.index fullBytes 4 == 2 && B.index fullBytes 5 == 1)
  , ("full-type", getU16LE fullBytes 16 == 1)
  , ("full-machine", getU16LE fullBytes 18 == 21)
  , ("full-flags", B.index fullBytes 48 == 2)
  , ("full-shnum", B.index fullBytes 60 == 7)
  , ("full-shstrndx", B.index fullBytes 62 == 6)
  , ("full-eh-size", shSecSize fullBytes 3 == 64)
  , ("full-emit-twice", emitAgainFull == fullObj)
  , ("full-neg-empty", (emitPpc64ObjFull [] [] []
      :: Either String B.ByteString) `failsWith` "no functions")
  , ("full-neg-dup-ext", (emitPpc64ObjFull [("tget", tocKernel)]
      [("mydata", slotAddr)] ["helper", "helper"]
      :: Either String B.ByteString) `failsWith` "duplicate external")
  , ("full-neg-ext-func", (emitPpc64ObjFull [("tget", tocKernel)]
      [("mydata", slotAddr)] ["tget"]
      :: Either String B.ByteString) `failsWith` "collides with function")
  , ("full-neg-ext-abs", (emitPpc64ObjFull [("tget", tocKernel)]
      [("mydata", slotAddr)] ["mydata"]
      :: Either String B.ByteString) `failsWith` "collides with absolute")
  , ("full-neg-undef", (emitPpc64ObjFull [("c", [PBL "ghost", PBLR])] [] []
      :: Either String B.ByteString) `failsWith` "undefined symbol")
  , ("full-neg-toc-label",
      (emitPpc64ObjFull [("t", [PLabel "t", PBLR] ++ tocPair r5 "t")] [] []
        :: Either String B.ByteString)
        `failsWith` "TOC symbol must be absolute")
  , ("full-neg-fde-outside",
      verifyPpc64ObjFull (patchBytes fullBytes (shSecOff fullBytes 3 + 32)
        (B.pack [0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0x7F]))
        `failsWith` "outside .text")
  , ("full-neg-rela-type",
      verifyPpc64ObjFull (patchByte fullBytes (shSecOff fullBytes 2 + 8) 99)
        `failsWith` "unknown rela type")
  , ("full-neg-rela-link",
      verifyPpc64ObjFull (patchByte fullBytes (shdrLinkOff fullBytes 2) 3)
        `failsWith` "linkage")
  , ("full-neg-sym-link",
      verifyPpc64ObjFull (patchByte fullBytes (shdrLinkOff fullBytes 4) 4)
        `failsWith` "linkage")
  , ("full-neg-rela-oob",
      verifyPpc64ObjFull (patchBytes fullBytes (shSecOff fullBytes 2)
        (B.pack [0x00, 0x00, 0x00, 0x10, 0x00, 0x00, 0x00, 0x00]))
        `failsWith` "out of .text")
  ]
  where
    fullBytes :: B.ByteString
    fullBytes = either (const B.empty) id fullObj
    -- | The emitter is a pure function: a second evaluation agrees.
    emitAgainFull :: Either String B.ByteString
    emitAgainFull = emitPpc64ObjFull
      [("tget", tocKernel), ("caller", extCallerKernel)]
      [("mydata", slotAddr)] ["helper"]

-- ---------------------------------------------------------------------------
-- Slice 3 negative (fail-closed) checks.
-- ---------------------------------------------------------------------------

-- | Slice 3 refusal tests: an out-of-range branch offset and an unaligned
-- relocation target refused at link time, unknown register classes
-- refused at encode time, and corrupt Full objects refused by the
-- structural verifier. Every probe names its expected refusal.
gNeg3 :: [Check]
gNeg3 =
  [ ("neg3-branch-range",
      loadProcFull codeBase tocBase [("far", codeBase + 0x2000000)]
        [PLabel "m", PBL "far", PBLR] `failsWith` "out of range")
  , ("neg3-unaligned-target",
      loadProcFull codeBase tocBase [("odd", codeBase + 2)]
        [PLabel "m", PBL "odd", PBLR] `failsWith` "word-aligned")
  , ("neg3-toc-reg-ha",
      encodeInstr (PADDIS_TOC (Reg 32) "s") == Nothing)
  , ("neg3-toc-reg-lo",
      encodeInstr (PLD_TOC (Reg 99) "s") == Nothing)
  , ("neg3-misaligned-base",
      loadProcFull (codeBase + 1) tocBase [("mydata", slotAddr)] tocKernel
        `failsWith` "misaligned")
  , ("neg3-toc-undef",
      loadProcFull codeBase tocBase [] tocKernel `failsWith` "unresolved")
  , ("neg3-plt-undef",
      loadProcFull codeBase tocBase [] [PLabel "m", PBL "nope", PBLR]
        `failsWith` "unresolved")
  , ("neg3-full-truncated",
      verifyPpc64ObjFull (B.take 60 fullNegBytes) `failsWith` "too short")
  , ("neg3-full-magic",
      verifyPpc64ObjFull (patchByte fullNegBytes 0 0) `failsWith` "magic")
  , ("neg3-full-shnum",
      verifyPpc64ObjFull (patchByte fullNegBytes 60 6) `failsWith` "shnum")
  , ("neg3-full-machine",
      verifyPpc64ObjFull (patchByte fullNegBytes 18 22) `failsWith` "EM_PPC64")
  ]
  where
    fullNegBytes :: B.ByteString
    fullNegBytes = either (const B.empty) id fullObj

-- ---------------------------------------------------------------------------
-- Regression pins: whole-artifact bytes that must never silently change.
-- ---------------------------------------------------------------------------

gRegression :: [Check]
gRegression =
  [ ("regression-fib-len", fibLen == 84)
  , ("regression-fib-head",
      take 4 fibBytes == [0x01, 0x00, 0xA0, 0x38])
  , ("regression-fib-tail",
      drop (fibLen - 4) fibBytes == [0x20, 0x00, 0x80, 0x4E])
  , ("regression-fib10", runR3 fibKernel "fib" [(3, 10)] == Right 55)
  , ("regression-sum1000", runR3 sumKernel "sum" [(3, 1000)] == Right 500500)
  , ("regression-gcd-pin", (gcd 1071 462 :: Word64) == 21)
  , ("regression-fact-pin", runR3 factKernel "fact" [(3, 10)] == Right 3628800)
  , ("regression-call-pin", runR3 (mainKernel ++ add2Kernel) "main" [] == Right 42)
  , ("regression-fpadd-bytes", fmap progBytes (loadProc codeBase fpAddKernel)
      == Right [0x2A, 0x10, 0x21, 0xFC, 0x20, 0x00, 0x80, 0x4E])
  , ("regression-fpadd-pin", runF1 fpAddKernel "fpadd"
      [] [(1, d2w 1.5), (2, d2w 2.25)] == Right (d2w 3.75))
  , ("regression-tail-pin", runR3 (tailCallerKernel ++ tailTargetKernel)
      "tailEntry" [] == Right 42)
  , ("regression-many-pin", runR3 (manyCallerKernel ++ manyKernel)
      "manyCaller" [] == Right 55)
  , ("regression-fpmany-pin", runF1 (fpManyCallerKernel ++ fpManyKernel)
      "fpManyCaller" [] [] == Right (d2w 10.5))
  , ("regression-elf-head",
      B.unpack (B.take 24 objHeadBytes)
        == [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0]
          ++ replicate 8 0
          ++ [1, 0, 21, 0, 1, 0, 0, 0])
  ]
  where
    fibBytes :: [Word8]
    fibBytes = case loadProc codeBase fibKernel of
      Right prog -> progBytes prog
      Left _ -> []
    fibLen :: Int
    fibLen = length fibBytes
    objHeadBytes :: B.ByteString
    objHeadBytes = case callObj of
      Right bs -> bs
      Left _ -> B.empty

-- ---------------------------------------------------------------------------
-- Runner.
-- ---------------------------------------------------------------------------

-- | Slice 3 regression pins: TOC bytes and execution, PLT execution,
-- @.eh_frame@ head and Full image head. These bytes must never change
-- without a deliberate golden update.
gRegression3 :: [Check]
gRegression3 =
  [ ("regression3-toc-head", take 8 tocProgBytes
      == [0x00, 0x00, 0xA2, 0x3C, 0x00, 0x01, 0xA2, 0xE8])
  , ("regression3-toc-exec", fmap (`readReg` 3) runTocCpu == Right 42)
  , ("regression3-plt-exec", fmap (`readReg` 3) runExtCpu == Right 42)
  , ("regression3-plt-sp", fmap (`readReg` 1) runExtCpu == Right stackPtr)
  , ("regression3-eh-head", take 16 (ehFrameFor [("tget", 0, 16)])
      == [0x0C, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
         , 0x01, 0x00, 0x04, 0x78, 0x41, 0x00, 0x00, 0x00])
  , ("regression3-full-head", B.unpack (B.take 24 fullRegBytes)
      == [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0]
        ++ replicate 8 0
        ++ [1, 0, 21, 0, 1, 0, 0, 0])
  , ("regression3-full-text-len", length tocFullText == 56)
  ]
  where
    tocProgBytes :: [Word8]
    tocProgBytes = either (const []) progBytes
      (loadProcFull codeBase tocBase [("mydata", slotAddr)] tocKernel)
    fullRegBytes :: B.ByteString
    fullRegBytes = either (const B.empty) id fullObj
    tocFullText :: [Word8]
    tocFullText =
      either (const []) pfoText (verifyPpc64ObjFull fullRegBytes)

-- ---------------------------------------------------------------------------
-- Slice 4: POWER10 prefixed, barriers, atomics, VSX conversions, PIC GOT.
-- ---------------------------------------------------------------------------

-- | Slice 4 byte-exact encoder goldens: every new word below follows
-- the Power ISA 3.0 field layout; @LWSYNC@\/@HWSYNC@ and @BCTR@ anchor
-- against fixed famous encodings, and the 34-bit PC-relative split is
-- pinned in both directions.
gEncode4 :: [Check]
gEncode4 =
  [ ("s4-lwsync", encB PLWSYNC == Just [0xAC, 0x04, 0x20, 0x7C])
  , ("s4-hwsync", encB PHWSYNC == Just [0xAC, 0x04, 0x00, 0x7C])
  , ("s4-lwarx", encB (PLWARX r3 r4 r5) == Just [0x28, 0x28, 0x64, 0x7C])
  , ("s4-ldarx", encB (PLDARX r3 r4 r5) == Just [0xA8, 0x28, 0x64, 0x7C])
  , ("s4-stwcx", encB (PSTWCX r6 r4 r5) == Just [0x2D, 0x29, 0xC4, 0x7C])
  , ("s4-stdcx", encB (PSTDCX r6 r4 r5) == Just [0xAD, 0x29, 0xC4, 0x7C])
  , ("s4-frsp", encB (PFRSP f1 f2) == Just [0x18, 0x10, 0x20, 0xFC])
  , ("s4-fctiwz", encB (PFCTIWZ f1 f2) == Just [0x1E, 0x10, 0x20, 0xFC])
  , ("s4-mfvrsrd", encB (PMFVSRD r3 f2) == Just [0x66, 0x11, 0x60, 0x7C])
  , ("s4-mtvrsrd", encB (PMTVSRD f1 r4) == Just [0x64, 0x01, 0x24, 0x7C])
  , ("s4-mtctr", encB (PMTCTR r3) == Just [0xA6, 0x4B, 0x60, 0x7C])
  , ("s4-bctr", encB PBCTR == Just [0x20, 0x04, 0x80, 0x4E])
  , ("s4-bctrl", encB PBCTRL == Just [0x21, 0x04, 0x80, 0x4E])
  , ("s4-ppld-tmpl", encRP (PPLD_PC r5 "g")
      == Just (RK_PCREL34, "g", 0x06000000, 0xE8A00000))
  , ("s4-ppstd-tmpl", encRP (PPSTD_PC r5 "g")
      == Just (RK_PCREL34, "g", 0x06000000, 0xF8A00000))
  , ("s4-reloc-pcrel34", relocNumber RK_PCREL34 == 132)
  , ("s4-len-prefixed", instrLen (PPLD_PC r3 "g") == 8
      && instrLen (PPSTD_PC r3 "g") == 8)
  , ("s4-len-s4", all (== 4)
      [ instrLen PLWSYNC, instrLen PHWSYNC
      , instrLen (PLWARX r1 r2 r3), instrLen (PSTWCX r1 r2 r3)
      , instrLen (PFRSP f1 f2), instrLen (PMTVSRD f1 r2)
      , instrLen (PMTCTR r3), instrLen PBCTRL ])
  , ("s4-pcrel34-fwd", resolvePrefReloc 0x06000000 0xE8A00000 0x10000 0x10200
      == Right [0x00, 0x00, 0x00, 0x06, 0x00, 0x02, 0xA0, 0xE8])
  , ("s4-pcrel34-back", resolvePrefReloc 0x06000000 0xE8A00000 0x10200 0x10000
      == Right [0xFF, 0xFF, 0x0F, 0x06, 0x00, 0xFE, 0xA0, 0xE8])
  ]

-- | Slice 4 differential atomic checks (simulator vs expected values
-- with memory pins).
gAtomic4 :: [Check]
gAtomic4 =
  [ ("s4-cas-ok", fmap (`readReg` 3)
      (runCasCpu casCell 10 10 20) == Right 1)
  , ("s4-cas-mem", fmap (`readMem64` casCell)
      (runCasCpu casCell 10 10 20) == Right 20)
  , ("s4-cas-fail", fmap (`readReg` 3)
      (runCasCpu casCell 10 11 20) == Right 0)
  , ("s4-cas-mem-pinned", fmap (`readMem64` casCell)
      (runCasCpu casCell 10 11 20) == Right 10)
  , ("s4-dcas-ok", fmap (`readReg` 3)
      (runDcasCpu dcasCell 0x1234567887654321 0x1234567887654321 0x0FEDCBA987654321)
      == Right 1)
  , ("s4-dcas-mem", fmap (`readMem64` dcasCell)
      (runDcasCpu dcasCell 0x1234567887654321 0x1234567887654321 0x0FEDCBA987654321)
      == Right 0x0FEDCBA987654321)
  , ("s4-dcas-fail", fmap (`readReg` 3)
      (runDcasCpu dcasCell 7 8 9) == Right 0)
  , ("s4-clob-loses", fmap (`readReg` 3)
      (runClobCpu casCell 10 77) == Right 0)
  , ("s4-clob-mem", fmap (`readMem64` casCell)
      (runClobCpu casCell 10 77) == Right 77)
  , ("s4-mixw-fails", fmap (`readReg` 3)
      (runMixCpu casCell 10 10) == Right 0)
  , ("s4-mixw-mem-pinned", fmap (`readMem64` casCell)
      (runMixCpu casCell 10 10) == Right 10)
  , ("s4-sync-exec", runR3 syncKernel "syncp" [] == Right 7)
  ]

-- | Slice 4 PIC GOT-indirect call execution plus the prefixed decode
-- round trip (linked bytes decode back to the same displacement the
-- linker patched).
gPic4 :: [Check]
gPic4 =
  [ ("s4-gotcall-exec", fmap (`readReg` 3) runGotCpu == Right 42)
  , ("s4-gotcall-sp", fmap (`readReg` 1) runGotCpu == Right stackPtr)
  , ("s4-gotcall-ctr", fmap cpuCtr runGotCpu == Right baseH)
  , ("s4-pcrel34-decode", decodePrefAt == Right (MPldPc 12 0x101F4))
  ]
  where
    -- | Link the GOT caller and decode the prefixed load back: the
    -- site is @baseM + 12@ and the slot is @gotSlot4Addr@.
    decodePrefAt :: Either String MicroOp
    decodePrefAt = do
      prog <- loadProcFull baseM tocBase [("gotSlot4", gotSlot4Addr)] gotCallerKernel
      decodeAt (progCode prog) (baseM + 12)

-- | Slice 4 differential conversion checks (simulator vs host
-- IEEE-754 model, the same modeling discipline as Slice 2).
gConv4 :: [Check]
gConv4 =
  [ ("s4-conv-42", runR3 convKernel "conv" [(3, d2w 42.0)] == Right 42)
  , ("s4-conv-frac", runR3 convKernel "conv" [(3, d2w 3.75)] == Right 3)
  , ("s4-conv-neg", runR3 convKernel "conv" [(3, d2w (-100.0))]
      == Right 0xFFFFFF9C)
  , ("s4-frsp-pi", runF1 frspKernel "frsp" [] [(1, d2w piD)]
      == Right 0x400921FB60000000)
  -- ^ @0x400921FB60000000@ is the independently computed (Python
  -- @struct@: single-round @pi@, widen back to double) bit pattern, not
  -- a host-nested conversion: GHC fuses a nested
  -- @float2Double (double2Float x)@ into @x@ at @-O1@, so the
  -- expectation must be a literal.
  , ("s4-fctiwz-whole", runF1 fctiwzKernel "fctiwz" [] [(1, d2w 3.75)]
      == Right 3)
  , ("s4-fctiwz-neg", runF1 fctiwzKernel "fctiwz" [] [(1, d2w (-3.75))]
      == Right 0xFFFFFFFD)
  -- ^ Zero-extended 32-bit result, per the Slice 4 work-order contract.
  , ("s4-vsx-roundtrip",
      runR3 vsxKernel "vsx" [(3, 0xDEADBEEFCAFE1234)]
        == Right 0xDEADBEEFCAFE1234)
  ]
  where
    piD :: Double
    piD = 3.141592653589793

-- | Slice 4 refusal tests: every malformed Slice 4 input fails closed.
-- Hand-crafted words go through 'decodeAt' at 'codeBase' exactly like
-- machine-fetched bytes.
gNeg4 :: [Check]
gNeg4 =
  [ ("s4-neg-lwarx-reg", encodeInstr (PLWARX (Reg 32) r1 r2) == Nothing)
  , ("s4-neg-stwcx-reg", encodeInstr (PSTWCX r1 r2 (Reg 99)) == Nothing)
  , ("s4-neg-ldarx-reg", encodeInstr (PLDARX (Reg (-1)) r1 r2) == Nothing)
  , ("s4-neg-ppld-reg", encodeInstr (PPLD_PC (Reg 40) "g") == Nothing)
  , ("s4-neg-ppstd-reg", encodeInstr (PPSTD_PC (Reg 40) "g") == Nothing)
  , ("s4-neg-frsp-reg", encodeInstr (PFRSP (FReg 32) f1) == Nothing)
  , ("s4-neg-fctiwz-reg", encodeInstr (PFCTIWZ f1 (FReg (-2))) == Nothing)
  , ("s4-neg-mfvrsrd-reg", encodeInstr (PMFVSRD (Reg 33) f1) == Nothing)
  , ("s4-neg-mtvrsrd-reg", encodeInstr (PMTVSRD f1 (Reg 33)) == Nothing)
  , ("s4-neg-mtctr-reg", encodeInstr (PMTCTR (Reg 32)) == Nothing)
  , ("s4-neg-pcrel34-misaligned",
      resolvePrefReloc 0x06000000 0xE8A00000 0x10000 0x10002
        `failsWith` "word-aligned")
  , ("s4-neg-pcrel34-range",
      resolvePrefReloc 0x06000000 0xE8A00000 0 0x800000000
        `failsWith` "out of range")
  , ("s4-neg-pcrel34-via-reloc",
      resolveReloc RK_PCREL34 0 0 4 `failsWith` "prefixed template pair")
  , ("s4-neg-pcrel34-bad-prefix",
      resolvePrefReloc 0x04000000 0xE8A00000 0x10000 0x10200
        `failsWith` "R bit")
  , ("s4-neg-pcrel34-overlap-pref",
      resolvePrefReloc 0x06000001 0xE8A00000 0x10000 0x10200
        `failsWith` "placeholder")
  , ("s4-neg-pcrel34-bad-suffix",
      resolvePrefReloc 0x06000000 0x7C000000 0x10000 0x10200
        `failsWith` "not LD/STD")
  , ("s4-neg-pcrel34-suffix-xo",
      resolvePrefReloc 0x06000000 0xE8A00001 0x10000 0x10200
        `failsWith` "nonzero XO")
  , ("s4-neg-pcrel34-far-link",
      loadProcFull codeBase tocBase [("far", codeBase + 0x800000000)]
        [PLabel "m", PPLD_PC r3 "far", PBLR] `failsWith` "out of range")
  , ("s4-neg-pcrel34-odd-link",
      loadProcFull codeBase tocBase [("odd", codeBase + 0x201)]
        [PLabel "m", PPLD_PC r3 "odd", PBLR] `failsWith` "word-aligned")
  , ("s4-neg-lwarx-rc",
      decodeAt (Map.fromList (xoBytes 0x7C642829)) codeBase
        `failsWith` "record")
  , ("s4-neg-stwcx-norc",
      decodeAt (Map.fromList (xoBytes 0x7CC4292C)) codeBase
        `failsWith` "without Rc")
  , ("s4-neg-sync-l2",
      decodeAt (Map.fromList (xoBytes 0x7C4004AC)) codeBase
        `failsWith` "reserved L")
  , ("s4-neg-sync-rc",
      decodeAt (Map.fromList (xoBytes 0x7C2004AD)) codeBase
        `failsWith` "record")
  , ("s4-neg-mfvrsrd-ra",
      decodeAt (Map.fromList (xoBytes 0x7C611166)) codeBase
        `failsWith` "nonzero RA")
  , ("s4-neg-mtvrsrd-rb",
      decodeAt (Map.fromList (xoBytes 0x7C240964)) codeBase
        `failsWith` "nonzero RB")
  , ("s4-neg-frsp-fra",
      decodeAt (Map.fromList (xoBytes 0xFC211018)) codeBase
        `failsWith` "nonzero FRA")
  , ("s4-neg-fctiwz-fra",
      decodeAt (Map.fromList (xoBytes 0xFC21101E)) codeBase
        `failsWith` "nonzero FRA")
  , ("s4-neg-pref-no-r",
      decodeAt (Map.fromList (prefBytes 0x04000000 0xE8000000)) codeBase
        `failsWith` "R bit")
  , ("s4-neg-pref-reserved",
      decodeAt (Map.fromList (prefBytes 0x06100000 0xE8000000)) codeBase
        `failsWith` "reserved bits")
  , ("s4-neg-pref-bad-suffix",
      decodeAt (Map.fromList (prefBytes 0x06000000 0x00000000)) codeBase
        `failsWith` "not LD/STD")
  , ("s4-neg-pref-truncated",
      decodeAt (Map.fromList (take 4 (prefBytes 0x06000000 0xE8000000))) codeBase
        `failsWith` "fetch outside")
  , ("s4-neg-bctr-bo",
      decodeAt (Map.fromList (xoBytes 0x4C000420)) codeBase
        `failsWith` "want BLR/BCTR")
  , ("s4-neg-cas-unaligned",
      runCasCpu (casCell + 1) 10 10 20 `failsWith` "unaligned")
  , ("s4-neg-stcx-unaligned",
      runMixCpu (casCell + 1) 10 10 `failsWith` "unaligned")
  , ("s4-neg-fctiwz-nan",
      runF1 fctiwzKernel "fctiwz" [] [(1, 0x7FF8000000000000)]
        `failsWith` "NaN or infinity")
  , ("s4-neg-fctiwz-inf",
      runF1 fctiwzKernel "fctiwz" [] [(1, 0x7FF0000000000000)]
        `failsWith` "NaN or infinity")
  , ("s4-neg-fctiwz-range",
      runF1 fctiwzKernel "fctiwz" [] [(1, d2w 1.0e300)]
        `failsWith` "out of int32 range")
  , ("s4-neg-elf4-truncated",
      verifyPpc64ObjFull (B.take 60 fullNeg4Bytes) `failsWith` "too short")
  , ("s4-neg-elf4-magic",
      verifyPpc64ObjFull (patchByte fullNeg4Bytes 0 0) `failsWith` "magic")
  , ("s4-neg-elf4-shnum",
      verifyPpc64ObjFull (patchByte fullNeg4Bytes 60 6) `failsWith` "shnum")
  , ("s4-neg-elf4-rela-type",
      verifyPpc64ObjFull (patchByte fullNeg4Bytes (shSecOff fullNeg4Bytes 2 + 8) 99)
        `failsWith` "unknown rela type")
  , ("s4-neg-elf4-fde-outside",
      verifyPpc64ObjFull (patchBytes fullNeg4Bytes (shSecOff fullNeg4Bytes 3 + 32)
        (B.pack [0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0x7F]))
        `failsWith` "outside .text")
  ]
  where
    -- | Little-endian bytes of a hand-crafted word at 'codeBase'.
    xoBytes :: Word32 -> [(Word64, Word8)]
    xoBytes w =
      [ (codeBase + fromIntegral k,
         fromIntegral ((w `shiftR` (8 * k)) .&. 0xFF))
      | k <- [0 .. 3 :: Int] ]
    -- | Little-endian bytes of a hand-crafted prefix\/suffix pair at
    -- 'codeBase'.
    prefBytes :: Word32 -> Word32 -> [(Word64, Word8)]
    prefBytes pref suff =
      [ (codeBase + fromIntegral k,
         fromIntegral (((if k < 4 then pref else suff) `shiftR` (8 * (k `mod` 4))) .&. 0xFF))
      | k <- [0 .. 7 :: Int] ]
    fullNeg4Bytes :: B.ByteString
    fullNeg4Bytes = either (const B.empty) id fullObj4

-- ---------------------------------------------------------------------------
-- Slice 4: Full seven-section ELF objects with PCREL34 GOT calls.
-- ---------------------------------------------------------------------------

-- | The Slice 4 Full object under test: an atomic CAS loop, a framed
-- PIC GOT caller, a conversion leaf and a framed caller of the @UNDEF@
-- PLT external @helper4@, with the @gotSlot4@ absolute slot.
fullObj4 :: Either String B.ByteString
fullObj4 = emitPpc64ObjFull
  [("cas", casKernel), ("gotcall", gotCallerKernel)
  , ("conv", convKernel), ("extcall", extCaller4Kernel)]
  [("gotSlot4", gotSlot4Addr)] ["helper4"]

-- | Slice 4 Full object checks: functions with exact extents, the
-- absolute GOT slot and @UNDEF@ PLT external, exact @PCREL34@\/@REL24@
-- relocations, @.eh_frame@ coverage, header pins, byte determinism and
-- emission refusals
-- (See Note [PowerPC64 PIC GOT calls are PCREL34 plus BCTRL]).
gElfFull4 :: [Check]
gElfFull4 =
  [ ("s4-full-syms", fmap pfoSyms (verifyPpc64ObjFull fullBytes4)
      == Right [("cas", 0), ("gotcall", 36), ("conv", 80), ("extcall", 108)
               , ("gotSlot4", gotSlot4Addr), ("helper4", 0)])
  , ("s4-full-relas", fmap pfoRelas (verifyPpc64ObjFull fullBytes4)
      == Right [ PpcRela 48 RK_PCREL34 "gotSlot4" 0
               , PpcRela 128 RK_REL24 "helper4" 0 ])
  , ("s4-full-eh-len", fmap (length . pfoEh) (verifyPpc64ObjFull fullBytes4)
      == Right 112)
  , ("s4-full-eh-cover", fmap pfoEh (verifyPpc64ObjFull fullBytes4)
      == Right (ehFrameFor [("cas", 0, 36), ("gotcall", 36, 44)
                           , ("conv", 80, 28), ("extcall", 108, 40)]))
  , ("s4-full-text-len", fmap (length . pfoText) (verifyPpc64ObjFull fullBytes4)
      == Right 148)
  , ("s4-full-text-head", take 4 (drop 64 (B.unpack fullBytes4))
      == [0x28, 0x18, 0xC0, 0x7C])
  , ("s4-full-magic", B.unpack (B.take 4 fullBytes4) == [0x7F, 0x45, 0x4C, 0x46])
  , ("s4-full-class-data", B.index fullBytes4 4 == 2 && B.index fullBytes4 5 == 1)
  , ("s4-full-type", getU16LE fullBytes4 16 == 1)
  , ("s4-full-machine", getU16LE fullBytes4 18 == 21)
  , ("s4-full-flags", B.index fullBytes4 48 == 2)
  , ("s4-full-shnum", B.index fullBytes4 60 == 7)
  , ("s4-full-shstrndx", B.index fullBytes4 62 == 6)
  , ("s4-full-eh-size", shSecSize fullBytes4 3 == 112)
  , ("s4-full-emit-twice", emitAgainFull4 == fullObj4)
  , ("s4-full-neg-empty", (emitPpc64ObjFull [] [] []
      :: Either String B.ByteString) `failsWith` "no functions")
  , ("s4-full-neg-dup-ext", (emitPpc64ObjFull [("cas", casKernel)]
      [("gotSlot4", gotSlot4Addr)] ["helper4", "helper4"]
      :: Either String B.ByteString) `failsWith` "duplicate external")
  , ("s4-full-neg-ext-func", (emitPpc64ObjFull [("cas", casKernel)]
      [("gotSlot4", gotSlot4Addr)] ["cas"]
      :: Either String B.ByteString) `failsWith` "collides with function")
  , ("s4-full-neg-ext-abs", (emitPpc64ObjFull [("cas", casKernel)]
      [("gotSlot4", gotSlot4Addr)] ["gotSlot4"]
      :: Either String B.ByteString) `failsWith` "collides with absolute")
  , ("s4-full-neg-undef", (emitPpc64ObjFull
      [("c", [PBL "ghost", PBLR])] [] []
      :: Either String B.ByteString) `failsWith` "undefined symbol")
  , ("s4-full-neg-undef-pref", (emitPpc64ObjFull
      [("c", [PPLD_PC r3 "ghost", PBLR])] [] []
      :: Either String B.ByteString) `failsWith` "undefined symbol")
  , ("s4-full-neg-fde-outside",
      verifyPpc64ObjFull (patchBytes fullBytes4 (shSecOff fullBytes4 3 + 32)
        (B.pack [0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0x7F]))
        `failsWith` "outside .text")
  , ("s4-full-neg-rela-type",
      verifyPpc64ObjFull (patchByte fullBytes4 (shSecOff fullBytes4 2 + 8) 99)
        `failsWith` "unknown rela type")
  , ("s4-full-neg-rela-link",
      verifyPpc64ObjFull (patchByte fullBytes4 (shdrLinkOff fullBytes4 2) 3)
        `failsWith` "linkage")
  , ("s4-full-neg-sym-link",
      verifyPpc64ObjFull (patchByte fullBytes4 (shdrLinkOff fullBytes4 4) 4)
        `failsWith` "linkage")
  , ("s4-full-neg-rela-oob",
      verifyPpc64ObjFull (patchBytes fullBytes4 (shSecOff fullBytes4 2)
        (B.pack [0x00, 0x00, 0x00, 0x10, 0x00, 0x00, 0x00, 0x00]))
        `failsWith` "out of .text")
  ]
  where
    fullBytes4 :: B.ByteString
    fullBytes4 = either (const B.empty) id fullObj4
    -- | The emitter is a pure function: a second evaluation agrees.
    emitAgainFull4 :: Either String B.ByteString
    emitAgainFull4 = emitPpc64ObjFull
      [("cas", casKernel), ("gotcall", gotCallerKernel)
      , ("conv", convKernel), ("extcall", extCaller4Kernel)]
      [("gotSlot4", gotSlot4Addr)] ["helper4"]

-- ---------------------------------------------------------------------------
-- Slice 4 regression pins.
-- ---------------------------------------------------------------------------

-- | Slice 4 regression pins: CAS bytes and execution, GOT-call
-- execution, conversion execution, @.eh_frame@ head and Full image
-- head. These bytes must never change without a deliberate golden
-- update.
gRegression4 :: [Check]
gRegression4 =
  [ ("regression4-cas-head", take 8 casProgBytes
      == [0x28, 0x18, 0xC0, 0x7C, 0x00, 0x20, 0x26, 0x7C])
  , ("regression4-cas-len", length casProgBytes == 36)
  , ("regression4-cas-exec", fmap (`readReg` 3)
      (runCasCpu casCell 10 10 20) == Right 1)
  , ("regression4-dcas-exec", fmap (`readReg` 3)
      (runDcasCpu dcasCell 7 7 8) == Right 1)
  , ("regression4-gotcall-exec", fmap (`readReg` 3) runGotCpu == Right 42)
  , ("regression4-gotcall-sp", fmap (`readReg` 1) runGotCpu == Right stackPtr)
  , ("regression4-conv-exec", runR3 convKernel "conv" [(3, d2w 42.0)]
      == Right 42)
  , ("regression4-eh-head", take 16 (ehFrameFor [("cas", 0, 36)])
      == [0x0C, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
         , 0x01, 0x00, 0x04, 0x78, 0x41, 0x00, 0x00, 0x00])
  , ("regression4-full-head", B.unpack (B.take 24 fullReg4Bytes)
      == [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0]
        ++ replicate 8 0
        ++ [1, 0, 21, 0, 1, 0, 0, 0])
  , ("regression4-full-text-len", length full4Text == 148)
  ]
  where
    casProgBytes :: [Word8]
    casProgBytes = either (const []) progBytes (loadProc codeBase casKernel)
    fullReg4Bytes :: B.ByteString
    fullReg4Bytes = either (const B.empty) id fullObj4
    full4Text :: [Word8]
    full4Text =
      either (const []) pfoText (verifyPpc64ObjFull fullReg4Bytes)

-- ---------------------------------------------------------------------------
-- Slice 5 checks: TLS templates, dual-entry execution, CFI unwind data,
-- Full5 objects.
-- ---------------------------------------------------------------------------

-- | Slice 5 function extents (@.text@ offsets and sizes) and frame
-- sizes shared by the emitter, the CFI checks and the Full5 object.
exts5 :: [(String, Int, Int)]
exts5 = [("tlsGet", 0, 60), ("tlsIe", 60, 52), ("tlsExt", 112, 40)]

-- | Slice 5 frame sizes: every kernel uses a 32-byte frame.
frames5 :: [(String, Int)]
frames5 = [("tlsGet", 32), ("tlsIe", 32), ("tlsExt", 32)]

-- | Slice 5 byte-exact encoder goldens (TLS templates through @%r13@,
-- relocation numbers, the @.localentry@ codec and TPREL math both
-- directions).
gEncode5 :: [Check]
gEncode5 =
  [ ("s5-addis-tprel-tmpl", encR (PADDIS_TPREL r5 "g")
      == Just (RK_TPREL16_HA, "g", 0x3CAD0000))
  , ("s5-addi-tprel-tmpl", encR (PADDI_TPREL r5 "g")
      == Just (RK_TPREL16_LO, "g", 0x38A50000))
  , ("s5-ld-gottprel-tmpl", encR (PLD_GOTTPREL r5 "g")
      == Just (RK_GOT_TPREL16_DS, "g", 0xE8AD0000))
  , ("s5-reloc-tprel16-ha", relocNumber RK_TPREL16_HA == 72)
  , ("s5-reloc-tprel16-lo", relocNumber RK_TPREL16_LO == 70)
  , ("s5-reloc-got-tprel16-ds", relocNumber RK_GOT_TPREL16_DS == 87)
  , ("s5-len-tls", all (== 4) (map instrLen
      [PADDIS_TPREL r1 "g", PADDI_TPREL r1 "g", PLD_GOTTPREL r1 "g"]))
  , ("s5-tprel-pair", tprelPair r5 "g"
      == [PADDIS_TPREL r5 "g", PADDI_TPREL r5 "g"])
  , ("s5-localentry-0", localEntryStOther 0 == Just 0x00)
  , ("s5-localentry-8", localEntryStOther 8 == Just 0x60)
  , ("s5-localentry-bad", localEntryStOther 4 == Nothing
      && localEntryStOther 16 == Nothing)
  , ("s5-stother-decode", stOtherLocalEntry 0x00 == Just 0
      && stOtherLocalEntry 0x60 == Just 8
      && stOtherLocalEntry 0x40 == Just 4)
  , ("s5-stother-low-bits", stOtherLocalEntry 0x61 == Just 8)
  , ("s5-stother-reserved", stOtherLocalEntry 0x20 == Nothing
      && stOtherLocalEntry 0xE0 == Nothing)
  , ("s5-tprel-ha-fwd", resolveReloc RK_TPREL16_HA 0x3CAD0000
      tpBase (tpBase + 0x100) == Right [0x00, 0x00, 0xAD, 0x3C])
  , ("s5-tprel-lo-fwd", resolveReloc RK_TPREL16_LO 0x38A50000
      tpBase (tpBase + 0x100) == Right [0x00, 0x01, 0xA5, 0x38])
  , ("s5-tprel-ha-back", resolveReloc RK_TPREL16_HA 0x3CAD0000
      tpBase (tpBase - 0x100) == Right [0x00, 0x00, 0xAD, 0x3C])
  , ("s5-tprel-lo-back", resolveReloc RK_TPREL16_LO 0x38A50000
      tpBase (tpBase - 0x100) == Right [0x00, 0xFF, 0xA5, 0x38])
  , ("s5-gottprel-ds", resolveReloc RK_GOT_TPREL16_DS 0xE8AD0000
      tpBase (tpBase + 0x108) == Right [0x08, 0x01, 0xAD, 0xE8])
  ]

-- | Slice 5 differential TLS checks: the LE pair and the IE GOT-slot
-- load execute against the thread pointer, the global and local
-- entries agree, and @%r1@\/@%r13@\/@%r31@ survive the framed calls.
gTls5 :: [Check]
gTls5 =
  [ ("s5-tls-le-exec", fmap (`readReg` 3) runTlsGlobal5 == Right 47)
  , ("s5-tls-le-sp", fmap (`readReg` 1) runTlsGlobal5 == Right stackPtr)
  , ("s5-tls-le-r2", fmap (`readReg` 2) runTlsGlobal5 == Right tocBase)
  , ("s5-tls-le-r13", fmap (`readReg` 13) runTlsGlobal5 == Right tpBase)
  , ("s5-tls-le-r31", fmap (`readReg` 31) runTlsGlobal5
      == Right tlsSentinel5)
  , ("s5-tls-local-exec", fmap (`readReg` 3) runTlsLocal5 == Right 47)
  , ("s5-tls-local-sp", fmap (`readReg` 1) runTlsLocal5 == Right stackPtr)
  , ("s5-tls-localentry-off",
      lookup "tlsGet_local" (collectLabels tlsGetKernel) == Just 8)
  , ("s5-tls-ie-exec", fmap (`readReg` 3) runTlsIe5 == Right 12)
  , ("s5-tls-ie-r13", fmap (`readReg` 13) runTlsIe5 == Right tpBase)
  ]

-- | Slice 5 @.eh_frame@\/CFI checks: CIE\/FDE byte pins with the
-- @DW_CFA_def_cfa_offset@\/@DW_CFA_offset@ program, directive pins and
-- structural acceptance.
gEhFrame5 :: [Check]
gEhFrame5 =
  [ ("s5-eh5-cie", take 16 eh5Bytes
      == [0x0C, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
         , 0x01, 0x00, 0x04, 0x78, 0x41, 0x00, 0x00, 0x00])
  , ("s5-eh5-fde1", take 32 (drop 16 eh5Bytes)
      == [0x1C, 0x00, 0x00, 0x00, 0x14, 0x00, 0x00, 0x00]
        ++ [0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]
        ++ [0x3C, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]
        ++ [0x0E, 0x20, 0x9F, 0x01, 0x05, 0x41, 0x02, 0x00])
  , ("s5-eh5-len", length eh5Bytes == 112)
  , ("s5-eh5-accepts", verifyEhFrame5 (B.pack eh5Bytes) 152 exts5 frames5
      == Right ())
  , ("s5-cfi-directives", cfiDirectives5 [("tlsGet", 32)]
      == [ ".cfi_startproc  # tlsGet"
         , ".cfi_def_cfa 1, 32"
         , ".cfi_offset 31, 24"
         , ".cfi_offset 65, 16"
         , ".cfi_endproc"
         ])
  ]
  where
    eh5Bytes :: [Word8]
    eh5Bytes = either (const []) id (ehFrameFor5 exts5 frames5)

-- | The Slice 5 Full5 object under test: a dual-entry LE getter (local
-- entry 8), a single-entry IE getter and a framed caller of the
-- @UNDEF@ PLT external @helper5@, with the two absolute TLS symbols.
fullObj5 :: Either String B.ByteString
fullObj5 = emitPpc64ObjFull5
  [("tlsGet", tlsGetKernel), ("tlsIe", tlsIeKernel)
  , ("tlsExt", extCaller5Kernel)]
  [("tlsvar", tlsVarAddr), ("tlsievar", tlsIeSlotAddr)] ["helper5"]
  [("tlsGet", 8), ("tlsIe", 0), ("tlsExt", 0)]

-- | Slice 5 Full5 object checks: functions with exact extents and
-- @st_other@ bytes, absolute TLS symbols and @UNDEF@ PLT external,
-- exact TLS\/@REL24@ relocations, CFI-carrying @.eh_frame@ coverage,
-- header pins, byte determinism and emission refusals.
gElfFull5 :: [Check]
gElfFull5 =
  [ ("s5-full-syms", fmap (pfoSyms . fst)
      (verifyPpc64ObjFull5 fullBytes5 frames5)
      == Right [("tlsGet", 0), ("tlsIe", 60), ("tlsExt", 112)
               , ("tlsvar", tlsVarAddr), ("tlsievar", tlsIeSlotAddr)
               , ("helper5", 0)])
  , ("s5-full-others", fmap snd (verifyPpc64ObjFull5 fullBytes5 frames5)
      == Right [("tlsGet", 0x60), ("tlsIe", 0x00), ("tlsExt", 0x00)
               , ("tlsvar", 0x00), ("tlsievar", 0x00), ("helper5", 0x00)])
  , ("s5-full-relas", fmap (pfoRelas . fst)
      (verifyPpc64ObjFull5 fullBytes5 frames5)
      == Right [ PpcRela 24 RK_TPREL16_HA "tlsvar" 0
               , PpcRela 28 RK_TPREL16_LO "tlsvar" 0
               , PpcRela 76 RK_GOT_TPREL16_DS "tlsievar" 0
               , PpcRela 132 RK_REL24 "helper5" 0 ])
  , ("s5-full-eh-len", fmap (length . pfoEh . fst)
      (verifyPpc64ObjFull5 fullBytes5 frames5) == Right 112)
  , ("s5-full-eh-cover", fmap (pfoEh . fst)
      (verifyPpc64ObjFull5 fullBytes5 frames5)
      == ehFrameFor5 exts5 frames5)
  , ("s5-full-text-len", fmap (length . pfoText . fst)
      (verifyPpc64ObjFull5 fullBytes5 frames5) == Right 152)
  , ("s5-full-text-head", take 4 (drop 64 (B.unpack fullBytes5))
      == [0x00, 0x00, 0x4C, 0x3C])
  , ("s5-full-magic", B.unpack (B.take 4 fullBytes5)
      == [0x7F, 0x45, 0x4C, 0x46])
  , ("s5-full-class-data", B.index fullBytes5 4 == 2
      && B.index fullBytes5 5 == 1)
  , ("s5-full-type", getU16LE fullBytes5 16 == 1)
  , ("s5-full-machine", getU16LE fullBytes5 18 == 21)
  , ("s5-full-flags", B.index fullBytes5 48 == 2)
  , ("s5-full-shnum", B.index fullBytes5 60 == 7)
  , ("s5-full-shstrndx", B.index fullBytes5 62 == 6)
  , ("s5-full-eh-size", shSecSize fullBytes5 3 == 112)
  , ("s5-full-emit-twice", emitAgainFull5 == fullObj5)
  , ("s5-full-neg-empty", (emitPpc64ObjFull5 [] [] [] []
      :: Either String B.ByteString) `failsWith` "no functions")
  , ("s5-full-neg-dup-ext", (emitPpc64ObjFull5 [("tlsGet", tlsGetKernel)]
      [("tlsvar", tlsVarAddr), ("tlsievar", tlsIeSlotAddr)]
      ["helper5", "helper5"]
      [("tlsGet", 8)] :: Either String B.ByteString)
      `failsWith` "duplicate external")
  , ("s5-full-neg-ext-func", (emitPpc64ObjFull5 [("tlsGet", tlsGetKernel)]
      [("tlsvar", tlsVarAddr), ("tlsievar", tlsIeSlotAddr)] ["tlsGet"]
      [("tlsGet", 8)] :: Either String B.ByteString)
      `failsWith` "collides with function")
  , ("s5-full-neg-ext-abs", (emitPpc64ObjFull5 [("tlsGet", tlsGetKernel)]
      [("tlsvar", tlsVarAddr), ("tlsievar", tlsIeSlotAddr)] ["tlsvar"]
      [("tlsGet", 8)] :: Either String B.ByteString)
      `failsWith` "collides with absolute")
  , ("s5-full-neg-undef", (emitPpc64ObjFull5
      [("c", [PBL "ghost", PBLR])] [] [] [("c", 0)]
      :: Either String B.ByteString) `failsWith` "undefined symbol")
  , ("s5-full-neg-tls-label", (emitPpc64ObjFull5
      [("c", [PLabel "c", PLabel "x"] ++ tprelPair r3 "x" ++ [PBLR])]
      [] [] [("c", 0)] :: Either String B.ByteString)
      `failsWith` "TLS symbol must be absolute")
  , ("s5-full-neg-tls-undef", (emitPpc64ObjFull5
      [("c", tprelPair r3 "ghost" ++ [PBLR])] [] [] [("c", 0)]
      :: Either String B.ByteString) `failsWith` "undefined symbol")
  , ("s5-full-neg-le-missing", (emitPpc64ObjFull5
      [("c", [PBLR])] [] [] [] :: Either String B.ByteString)
      `failsWith` "localentry entries must cover")
  , ("s5-full-neg-le-bad", (emitPpc64ObjFull5
      [("c", [PBLR])] [] [] [("c", 4)] :: Either String B.ByteString)
      `failsWith` "bad localentry")
  , ("s5-full-neg-le-unknown", (emitPpc64ObjFull5
      [("c", [PBLR])] [] [] [("c", 0), ("zz", 0)]
      :: Either String B.ByteString) `failsWith` "unknown function")
  , ("s5-full-neg-fde-outside",
      verifyPpc64ObjFull5 (patchBytes fullBytes5 (shSecOff fullBytes5 3 + 32)
        (B.pack [0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0x7F])) frames5
        `failsWith` "outside .text")
  , ("s5-full-neg-rela-type",
      verifyPpc64ObjFull5
        (patchByte fullBytes5 (shSecOff fullBytes5 2 + 8) 99) frames5
        `failsWith` "unknown rela type")
  , ("s5-full-neg-rela-link",
      verifyPpc64ObjFull5
        (patchByte fullBytes5 (shdrLinkOff fullBytes5 2) 3) frames5
        `failsWith` "linkage")
  , ("s5-full-neg-sym-link",
      verifyPpc64ObjFull5
        (patchByte fullBytes5 (shdrLinkOff fullBytes5 4) 4) frames5
        `failsWith` "linkage")
  , ("s5-full-neg-rela-oob",
      verifyPpc64ObjFull5 (patchBytes fullBytes5 (shSecOff fullBytes5 2)
        (B.pack [0x00, 0x00, 0x00, 0x10, 0x00, 0x00, 0x00, 0x00])) frames5
        `failsWith` "out of .text")
  ]
  where
    fullBytes5 :: B.ByteString
    fullBytes5 = either (const B.empty) id fullObj5
    -- | The emitter is a pure function: a second evaluation agrees.
    emitAgainFull5 :: Either String B.ByteString
    emitAgainFull5 = emitPpc64ObjFull5
      [("tlsGet", tlsGetKernel), ("tlsIe", tlsIeKernel)
      , ("tlsExt", extCaller5Kernel)]
      [("tlsvar", tlsVarAddr), ("tlsievar", tlsIeSlotAddr)] ["helper5"]
      [("tlsGet", 8), ("tlsIe", 0), ("tlsExt", 0)]

-- | Slice 5 refusal tests: every malformed Slice 5 input fails closed.
gNeg5 :: [Check]
gNeg5 =
  [ ("s5-neg-addis-tprel-reg",
      encodeInstr (PADDIS_TPREL (Reg 32) "g") == Nothing)
  , ("s5-neg-addi-tprel-reg",
      encodeInstr (PADDI_TPREL (Reg 40) "g") == Nothing)
  , ("s5-neg-gottprel-reg",
      encodeInstr (PLD_GOTTPREL (Reg (-1)) "g") == Nothing)
  , ("s5-neg-tprel-ha-range",
      resolveReloc RK_TPREL16_HA 0 0 0x80000000 `failsWith` "out of range")
  , ("s5-neg-gottprel-misaligned",
      resolveReloc RK_GOT_TPREL16_DS 0 tpBase (tpBase + 0x102)
        `failsWith` "multiple of 4")
  , ("s5-neg-tprel-needs-tp",
      loadProc codeBase tlsGetKernel `failsWith` "thread pointer")
  , ("s5-neg-tprel-needs-tp-full",
      loadProcFull codeBase tocBase
        [("tlsvar", tlsVarAddr), ("tlsievar", tlsIeAddr)] tlsGetKernel
        `failsWith` "thread pointer")
  , ("s5-neg-tls-unresolved",
      loadProcFullTP codeBase tocBase tpBase [] tlsGetKernel
        `failsWith` "unresolved symbol")
  , ("s5-neg-tls-far-link",
      loadProcFullTP codeBase tocBase tpBase [("far", tpBase + 0x80000000)]
        [PLabel "m", PADDIS_TPREL r3 "far", PBLR] `failsWith` "out of range")
  , ("s5-neg-tls-odd-link",
      loadProcFullTP codeBase tocBase tpBase [("odd", tpBase + 0x102)]
        [PLabel "m", PLD_GOTTPREL r3 "odd", PBLR]
        `failsWith` "multiple of 4")
  , ("s5-neg-localentry-bad",
      localEntryStOther 4 == Nothing && localEntryStOther 16 == Nothing)
  , ("s5-neg-stother-reserved",
      stOtherLocalEntry 0x20 == Nothing
        && stOtherLocalEntry 0xE0 == Nothing)
  , ("s5-neg-elf5-truncated",
      verifyPpc64ObjFull5 (B.take 60 fullNeg5Bytes) frames5
        `failsWith` "too short")
  , ("s5-neg-elf5-magic",
      verifyPpc64ObjFull5 (patchByte fullNeg5Bytes 0 0) frames5
        `failsWith` "magic")
  , ("s5-neg-elf5-shnum",
      verifyPpc64ObjFull5 (patchByte fullNeg5Bytes 60 6) frames5
        `failsWith` "shnum")
  , ("s5-neg-elf5-rela-type",
      verifyPpc64ObjFull5
        (patchByte fullNeg5Bytes (shSecOff fullNeg5Bytes 2 + 8) 99) frames5
        `failsWith` "unknown rela type")
  , ("s5-neg-elf5-stother",
      verifyPpc64ObjFull5
        (patchByte fullNeg5Bytes (shSecOff fullNeg5Bytes 4 + 3 * 24 + 5) 0x20)
        frames5 `failsWith` "reserved local-entry")
  , ("s5-neg-elf5-cfi-cfa",
      verifyPpc64ObjFull5
        (patchByte fullNeg5Bytes (shSecOff fullNeg5Bytes 3 + 40 + 1) 0x10)
        frames5 `failsWith` "CFA offset does not match")
  , ("s5-neg-eh5-cfa",
      verifyEhFrame5 (B.pack (patchCfi
        [0x0E, 0x10, 0x9F, 0x01, 0x05, 0x41, 0x02, 0x00])) 152 exts5 frames5
        `failsWith` "CFA offset does not match")
  , ("s5-neg-eh5-reg",
      verifyEhFrame5 (B.pack (patchCfi
        [0x0E, 0x20, 0x9E, 0x01, 0x05, 0x41, 0x02, 0x00])) 152 exts5 frames5
        `failsWith` "unexpected CFI register")
  , ("s5-neg-eh5-range",
      verifyEhFrame5 (B.pack (patchCfi
        [0x0E, 0x20, 0x9F, 0x09, 0x05, 0x41, 0x02, 0x00])) 152 exts5 frames5
        `failsWith` "outside frame")
  , ("s5-neg-eh5-opcode",
      verifyEhFrame5 (B.pack (patchCfi
        [0x0E, 0x20, 0x9F, 0x01, 0x05, 0x41, 0x02, 0x06])) 152 exts5 frames5
        `failsWith` "unsupported CFI opcode")
  , ("s5-neg-eh5-dup",
      verifyEhFrame5 dupEh 148 [("f", 0, 60)] [("f", 32)]
        `failsWith` "duplicate CFI register")
  , ("s5-neg-eh5-trunc-uleb",
      getULEB [0x80] `failsWith` "truncated ULEB")
  , ("s5-neg-eh5-uleb-overflow",
      getULEB (replicate 11 0x80) `failsWith` "overflow")
  , ("s5-neg-uleb-roundtrip", uleb128 0x2001 == [0x81, 0x40])
  ]
  where
    fullNeg5Bytes :: B.ByteString
    fullNeg5Bytes = either (const B.empty) id fullObj5
    -- | The pristine Slice 5 @.eh_frame@ with FDE 1's CFI program
    -- replaced: bytes @40..47@ hold the 8-byte program.
    goodEh5 :: [Word8]
    goodEh5 = either (const []) id (ehFrameFor5 exts5 frames5)
    patchCfi :: [Word8] -> [Word8]
    patchCfi cfi = take 40 goodEh5 ++ cfi ++ drop 48 goodEh5
    -- | Hand-built 48-byte image (CIE plus one FDE) whose CFI program
    -- saves @%r31@ twice.
    dupEh :: B.ByteString
    dupEh = B.pack
      ([0x0C, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
       , 0x01, 0x00, 0x04, 0x78, 0x41, 0x00, 0x00, 0x00]
        ++ [0x1C, 0x00, 0x00, 0x00, 0x14, 0x00, 0x00, 0x00]
        ++ [0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]
        ++ [0x3C, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]
        ++ [0x0E, 0x20, 0x9F, 0x01, 0x9F, 0x01, 0x00, 0x00])

-- ---------------------------------------------------------------------------
-- Slice 5 regression pins.
-- ---------------------------------------------------------------------------

-- | Slice 5 regression pins: dual-entry LE bytes and execution,
-- global\/local agreement, IE execution, TLS templates in the Full5
-- image, @.eh_frame@ head and Full5 image head. These bytes must never
-- change without a deliberate golden update.
gRegression5 :: [Check]
gRegression5 =
  [ ("regression5-tls-head", take 8 tlsProgBytes
      == [0x00, 0x00, 0x4C, 0x3C, 0x00, 0x00, 0x42, 0x38])
  , ("regression5-tls-len", length tlsProgBytes == 60)
  , ("regression5-tls-exec", fmap (`readReg` 3) runTlsGlobal5 == Right 47)
  , ("regression5-tls-local-agrees",
      fmap (`readReg` 3) runTlsLocal5
        == fmap (`readReg` 3) runTlsGlobal5)
  , ("regression5-tls-ie-exec", fmap (`readReg` 3) runTlsIe5 == Right 12)
  , ("regression5-tls-text-tmpl", take 8 (drop 24 full5Text)
      == [0x00, 0x00, 0xAD, 0x3C, 0x00, 0x00, 0xA5, 0x38])
  , ("regression5-tls-ie-text-tmpl", take 4 (drop 76 full5Text)
      == [0x00, 0x00, 0xAD, 0xE8])
  , ("regression5-eh-head", take 16 full5Eh
      == [0x0C, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
         , 0x01, 0x00, 0x04, 0x78, 0x41, 0x00, 0x00, 0x00])
  , ("regression5-full-head", B.unpack (B.take 24 fullReg5Bytes)
      == [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0]
        ++ replicate 8 0
        ++ [1, 0, 21, 0, 1, 0, 0, 0])
  , ("regression5-full-text-len", length full5Text == 152)
  , ("regression5-full-eh-len", length full5Eh == 112)
  ]
  where
    tlsProgBytes :: [Word8]
    tlsProgBytes = either (const []) progBytes
      (loadProcFullTP codeBase tocBase tpBase
        [("tlsvar", tlsVarAddr), ("tlsievar", tlsIeAddr)] tlsGetKernel)
    fullReg5Bytes :: B.ByteString
    fullReg5Bytes = either (const B.empty) id fullObj5
    full5Text :: [Word8]
    full5Text =
      either (const []) (pfoText . fst) (verifyPpc64ObjFull5 fullReg5Bytes frames5)
    full5Eh :: [Word8]
    full5Eh =
      either (const []) (pfoEh . fst) (verifyPpc64ObjFull5 fullReg5Bytes frames5)

-- ---------------------------------------------------------------------------
-- Slice 6 kernels: VSX quadword arithmetic, TOC-slot load, PLT caller,
-- and the multi-object link fixtures.
-- ---------------------------------------------------------------------------

-- | 16-byte vector data addresses for the Slice 6 VSX runs.
vecA, vecB, vecOut :: Word64
vecA = 0xA000
vecB = 0xA020
vecOut = 0xA040

-- | Sentinel @%r31@ value: the VSX kernel must preserve it.
vsxSentinel6 :: Word64
vsxSentinel6 = 0xDEADBEEFCAFE1235

-- | Framed VSX quadword kernel: loads two 16-byte vectors (@%r4@,
-- @%r5@), computes lane-wise add\/mul\/xor and stores the three
-- result quadwords at @%r6@, @%r6+16@, @%r6+32@
-- (See Note [PowerPC64 VSX quadword SIMD]).
vsxArithKernel :: [PpcInstr]
vsxArithKernel =
  [ PLabel "vsxArith"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PSTD r31 24 r1
  , PLXV (VReg 10) 0 r4
  , PLXV (VReg 11) 0 r5
  , PXVADDDP (VReg 12) (VReg 10) (VReg 11)
  , PXVMULDP (VReg 13) (VReg 10) (VReg 11)
  , PXXLXOR (VReg 14) (VReg 10) (VReg 11)
  , PSTXV (VReg 12) 0 r6
  , PSTXV (VReg 13) 16 r6
  , PSTXV (VReg 14) 32 r6
  , PLD r31 24 r1
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Slice 6 VSX data image: @vecA = (1.5, 2.5)@, @vecB = (3.0, 4.0)@.
vsxImage6 :: [(Word64, Word64)]
vsxImage6 =
  [(vecA, d2w 1.5), (vecA + 8, d2w 2.5)
  , (vecB, d2w 3.0), (vecB + 8, d2w 4.0)]

-- | Run @vsxArithKernel@ with the vector addresses in @%r4@..@%r6@
-- and @regs@ presets (@%r31@ preservation included).
runVsx6 :: [(Int, Word64)] -> Either String Cpu
runVsx6 regs = do
  prog <- loadProc codeBase vsxArithKernel
  e <- maybe (Left "ppc64-check: no vsx entry") Right
    (entryAddr prog "vsxArith")
  runProcFMem prog e ([(4, vecA), (5, vecB), (6, vecOut)
                      , (31, vsxSentinel6)] ++ regs)
    [] vsxImage6 stackPtr 2000000

-- | Dual-entry TOC-slot load through @%r2@ with a @.localentry 8@
-- prologue, returning the datum plus @%r4@.
vsxSlotKernel :: [PpcInstr]
vsxSlotKernel =
  [ PLabel "vsxSlot"
  , PADDIS r2 r12 0
  , PADDI r2 r2 0
  , PLabel "vsxSlot_local"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PSTD r31 24 r1
  ] ++ tocPair r5 "vecslot" ++
  [ PLD r3 0 r5
  , PADD r3 r3 r4
  , PLD r31 24 r1
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Framed caller of the Slice 6 external @helper6@ (a PLT call, kept
-- as @R_PPC64_REL24@ against @UNDEF FUNC@).
vsxExtKernel :: [PpcInstr]
vsxExtKernel =
  [ PLabel "vsxExt"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PLI r3 40
  , PLI r4 2
  , PBL "helper6"
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Absolute address of the Slice 6 TOC slot symbol.
vecSlotAddr :: Word64
vecSlotAddr = 0x40300

-- | The cross-module shared callee: @%r3 <- 77@.
modSharedKernel :: [PpcInstr]
modSharedKernel = [PLabel "sharedFn", PLI r3 77, PBLR]

-- | Framed caller in a separate object: calls @sharedFn@ across the
-- multi-object link.
modCallerKernel :: [PpcInstr]
modCallerKernel =
  [ PLabel "modCall"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PBL "sharedFn"
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Cross-module tail call in a third object: tears its frame down,
-- then jumps to @sharedFn@ without linking.
modTailKernel :: [PpcInstr]
modTailKernel =
  [ PLabel "tailC"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PB "sharedFn"
  ]

-- | The three Slice 6 link objects under one symbol table.
modObjs6 :: [(String, [PpcInstr])]
modObjs6 =
  [("modA", modCallerKernel), ("modB", modSharedKernel)
  , ("modC", modTailKernel)]

-- | Run @label@ of the linked multi-object image.
runMulti6 :: String -> [(Int, Word64)] -> Either String Cpu
runMulti6 label regs = do
  prog <- loadProcMulti codeBase modObjs6 []
  e <- maybe (Left "ppc64-check: no multi entry") Right
    (entryAddr prog label)
  runProc prog e regs stackPtr 2000000

-- | TOC-pair access to an absolute slot, for the relaxation-agreement
-- check.
tocProbeKernel :: [PpcInstr]
tocProbeKernel =
  [PLabel "t6", PADDIS_TOC r5 "slot6", PLD_TOC r5 "slot6"
  , PLD r3 0 r5, PBLR]

-- | Relaxed PC-relative access to the same absolute slot.
pcrelProbeKernel :: [PpcInstr]
pcrelProbeKernel =
  [PLabel "p6", PPLD_PC r5 "slot6", PLD r3 0 r5, PBLR]

-- | Absolute slot and datum for the Slice 6 relaxation check: the
-- slot sits @0x100@ past the TOC base (@HA = 0@, like the Slice 3
-- kernels), so the pair and the relaxed load read the same address.
slot6Addr, datum6Addr :: Word64
slot6Addr = 0x20100
datum6Addr = 0x20200

-- | Run the TOC-pair probe against its slot image.
runTocProbe6 :: Either String Cpu
runTocProbe6 = do
  prog <- loadProcFullTP codeBase tocBase tpBase [("slot6", slot6Addr)]
    tocProbeKernel
  e <- maybe (Left "ppc64-check: no toc probe") Right
    (entryAddr prog "t6")
  runProcFMem prog e [(2, tocBase), (13, tpBase)] []
    [(slot6Addr, datum6Addr), (datum6Addr, 42)] stackPtr 2000000

-- | Run the relaxed PC-relative probe against the same slot image.
runPcrelProbe6 :: Either String Cpu
runPcrelProbe6 = do
  prog <- loadProcFull codeBase tocBase [("slot6", slot6Addr)]
    pcrelProbeKernel
  e <- maybe (Left "ppc64-check: no pcrel probe") Right
    (entryAddr prog "p6")
  runProcFMem prog e [] []
    [(slot6Addr, datum6Addr), (datum6Addr, 42)] stackPtr 2000000

-- ---------------------------------------------------------------------------
-- Slice 6 encoder goldens.
-- ---------------------------------------------------------------------------

-- | Slice 6 byte-exact encoder goldens (hand-derived from the field
-- layout in Note [PowerPC64 VSX quadword SIMD]).
gEncode6 :: [Check]
gEncode6 =
  [ ("s6-lxv", encB (PLXV (VReg 10) 0 r4)
      == Just [0x00, 0x00, 0x44, 0xF5])
  , ("s6-stxv", encB (PSTXV (VReg 11) 16 r5)
      == Just [0x12, 0x00, 0x65, 0xF5])
  , ("s6-xvadddp", encB (PXVADDDP (VReg 12) (VReg 10) (VReg 11))
      == Just [0x84, 0x58, 0x8A, 0xF1])
  , ("s6-xvmuldp", encB (PXVMULDP (VReg 13) (VReg 10) (VReg 11))
      == Just [0xC4, 0x58, 0xAA, 0xF1])
  , ("s6-xxlxor", encB (PXXLXOR (VReg 33) (VReg 34) (VReg 35))
      == Just [0x86, 0x1F, 0x22, 0xF0])
  , ("s6-lxv-hi", encB (PLXV (VReg 33) 0 r4)
      == Just [0x08, 0x00, 0x24, 0xF4])
  , ("s6-stxv-neg-dq", encB (PSTXV (VReg 1) (-16) r5)
      == Just [0xF2, 0xFF, 0x25, 0xF4])
  , ("s6-len-vq", instrLen (PLXV (VReg 0) 0 r1) == 4)
  , ("s6-len-va", instrLen (PXXLXOR (VReg 0) (VReg 1) (VReg 2)) == 4)
  , ("s6-mkvreg",
      mkVReg 0 == Just (VReg 0) && mkVReg 63 == Just (VReg 63))
  , ("s6-mkvreg-bad", mkVReg 64 == Nothing && mkVReg (-1) == Nothing)
  , ("s6-relax-near", canRelaxTocToPcrel 0x10000 0x10200)
  , ("s6-relax-far", not (canRelaxTocToPcrel 0 0x800000000))
  , ("s6-relax-misaligned", not (canRelaxTocToPcrel 0x10000 0x10002))
  , ("s6-localentry-ok",
      checkLocalEntry6 0 == Right 0x00
        && checkLocalEntry6 8 == Right 0x60)
  ]

-- ---------------------------------------------------------------------------
-- Slice 6 differential VSX checks.
-- ---------------------------------------------------------------------------

-- | Slice 6 differential VSX quadword checks: @(1.5, 2.5) +\/\* (3.0,
-- 4.0)@ lane-wise plus the 128-bit xor, through 16-byte memory
-- traffic (See Note [PowerPC64 VSX quadword SIMD]).
gVsx6 :: [Check]
gVsx6 =
  [ ("s6-vsx-add-lo", fmap (`readMem64` vecOut) runVsx0 == Right (d2w 4.5))
  , ("s6-vsx-add-hi", fmap (`readMem64` (vecOut + 8)) runVsx0
      == Right (d2w 6.5))
  , ("s6-vsx-mul-lo", fmap (`readMem64` (vecOut + 16)) runVsx0
      == Right (d2w 4.5))
  , ("s6-vsx-mul-hi", fmap (`readMem64` (vecOut + 24)) runVsx0
      == Right (d2w 10.0))
  , ("s6-vsx-xor-lo", fmap (`readMem64` (vecOut + 32)) runVsx0
      == Right (d2w 1.5 `xor` d2w 3.0))
  , ("s6-vsx-xor-hi", fmap (`readMem64` (vecOut + 40)) runVsx0
      == Right (d2w 2.5 `xor` d2w 4.0))
  , ("s6-vsx-reg", fmap (`readVReg` 12) runVsx0
      == Right (d2w 4.5, d2w 6.5))
  , ("s6-vsx-decode-lxv",
      decodeAt (Map.fromList (w6 0xF5440000)) codeBase
        == Right (MLxv 10 4 0))
  , ("s6-vsx-decode-stxv",
      decodeAt (Map.fromList (w6 0xF5650012)) codeBase
        == Right (MStxv 11 5 16))
  , ("s6-vsx-decode-va",
      decodeAt (Map.fromList (w6 0xF18A5884)) codeBase
        == Right (MXvadddp 12 10 11))
  , ("s6-vsx-r31-kept", fmap (`readReg` 31) runVsx0
      == Right vsxSentinel6)
  ]
  where
    runVsx0 :: Either String Cpu
    runVsx0 = runVsx6 []
    -- | Little-endian bytes of a hand-crafted word at 'codeBase'.
    w6 :: Word32 -> [(Word64, Word8)]
    w6 w =
      [ (codeBase + fromIntegral k,
         fromIntegral ((w `shiftR` (8 * k)) .&. 0xFF))
      | k <- [0 .. 3 :: Int] ]

-- ---------------------------------------------------------------------------
-- Slice 6 multi-object link checks.
-- ---------------------------------------------------------------------------

-- | Slice 6 multi-object ELF64 link checks: cross-module calls and
-- tail calls through 'loadProcMulti', TOC-pair versus relaxed-PCREL
-- agreement, and the Full6 object round trip
-- (See Note [PowerPC64 TOC-to-PCREL relaxation]).
gLink6 :: [Check]
gLink6 =
  [ ("s6-link-call", fmap (`readReg` 3) (runMulti6 "modCall" [])
      == Right 77)
  , ("s6-link-call-sp", fmap (`readReg` 1) (runMulti6 "modCall" [])
      == Right stackPtr)
  , ("s6-link-tail", fmap (`readReg` 3) (runMulti6 "tailC" [])
      == Right 77)
  , ("s6-link-tail-sp", fmap (`readReg` 1) (runMulti6 "tailC" [])
      == Right stackPtr)
  , ("s6-link-entries",
      fmap (entryAddr `flip` "modCall") (loadProcMulti codeBase modObjs6 [])
        /= Right Nothing
        && fmap (entryAddr `flip` "tailC")
          (loadProcMulti codeBase modObjs6 []) /= Right Nothing)
  , ("s6-relax-agrees",
      fmap (`readReg` 3) runTocProbe6
        == fmap (`readReg` 3) runPcrelProbe6
        && fmap (`readReg` 3) runPcrelProbe6 == Right 42)
  , ("s6-full6-syms", fmap (pfoSyms . fst)
      (verifyPpc64ObjFull5 full6Bytes frames6)
      == Right [("vsxArith", 0), ("vsxSlot", 68), ("vsxExt", 128)
               , ("vecslot", vecSlotAddr), ("helper6", 0)])
  , ("s6-full6-others", fmap snd
      (verifyPpc64ObjFull5 full6Bytes frames6)
      == Right [("vsxArith", 0x00), ("vsxSlot", 0x60), ("vsxExt", 0x00)
               , ("vecslot", 0x00), ("helper6", 0x00)])
  , ("s6-full6-relas", fmap (pfoRelas . fst)
      (verifyPpc64ObjFull5 full6Bytes frames6)
      == Right [ PpcRela 92 RK_TOC16_HA "vecslot" 0
               , PpcRela 96 RK_TOC16_LO_DS "vecslot" 0
               , PpcRela 148 RK_REL24 "helper6" 0 ])
  , ("s6-full6-eh-len", fmap (length . pfoEh . fst)
      (verifyPpc64ObjFull5 full6Bytes frames6) == Right 112)
  , ("s6-full6-eh-cover", fmap (pfoEh . fst)
      (verifyPpc64ObjFull5 full6Bytes frames6)
      == ehFrameFor5 exts6 frames6)
  , ("s6-full6-text-len", fmap (length . pfoText . fst)
      (verifyPpc64ObjFull5 full6Bytes frames6) == Right 168)
  , ("s6-full6-emit-twice", emitAgainFull6 == fullObj6)
  ]
  where
    full6Bytes :: B.ByteString
    full6Bytes = either (const B.empty) id fullObj6
    -- | The emitter is a pure function: a second evaluation agrees.
    emitAgainFull6 :: Either String B.ByteString
    emitAgainFull6 = emitPpc64ObjFull5
      [("vsxArith", vsxArithKernel), ("vsxSlot", vsxSlotKernel)
      , ("vsxExt", vsxExtKernel)]
      [("vecslot", vecSlotAddr)] ["helper6"]
      [("vsxArith", 0), ("vsxSlot", 8), ("vsxExt", 0)]

-- | Slice 6 Full6 function extents, for the @.eh_frame@ coverage and
-- the triad oracle.
exts6 :: [(String, Int, Int)]
exts6 = [("vsxArith", 0, 68), ("vsxSlot", 68, 60), ("vsxExt", 128, 40)]

-- | Slice 6 Full6 per-function frame sizes (all kernels frame 32 bytes).
frames6 :: [(String, Int)]
frames6 = [("vsxArith", 32), ("vsxSlot", 32), ("vsxExt", 32)]

-- | The Slice 6 Full6 object: VSX plus TOC-slot plus PLT functions
-- with exact extents and @st_other@ bytes.
fullObj6 :: Either String B.ByteString
fullObj6 = emitPpc64ObjFull5
  [("vsxArith", vsxArithKernel), ("vsxSlot", vsxSlotKernel)
  , ("vsxExt", vsxExtKernel)]
  [("vecslot", vecSlotAddr)] ["helper6"]
  [("vsxArith", 0), ("vsxSlot", 8), ("vsxExt", 0)]

-- ---------------------------------------------------------------------------
-- Slice 6 refusal tests.
-- ---------------------------------------------------------------------------

-- | Slice 6 refusal tests: every malformed Slice 6 input fails closed.
gNeg6 :: [Check]
gNeg6 =
  [ ("s6-neg-lxv-vreg", encodeInstr (PLXV (VReg 64) 0 r4) == Nothing)
  , ("s6-neg-stxv-vreg", encodeInstr (PSTXV (VReg (-1)) 0 r4) == Nothing)
  , ("s6-neg-va-vreg",
      encodeInstr (PXVADDDP (VReg 0) (VReg 99) (VReg 1)) == Nothing)
  , ("s6-neg-xor-vreg",
      encodeInstr (PXXLXOR (VReg 64) (VReg 0) (VReg 0)) == Nothing)
  , ("s6-neg-lxv-gpr",
      encodeInstr (PLXV (VReg 0) 0 (Reg 32)) == Nothing)
  , ("s6-neg-lxv-dq-unaligned",
      encodeInstr (PLXV (VReg 0) 8 r4) == Nothing)
  , ("s6-neg-stxv-dq-unaligned",
      encodeInstr (PSTXV (VReg 1) 4 r5) == Nothing)
  , ("s6-neg-lxv-dq-range",
      encodeInstr (PLXV (VReg 0) 32768 r4) == Nothing)
  , ("s6-neg-va-rc",
      decodeAt (Map.fromList (w6 0xF1A05885)) codeBase
        `failsWith` "record")
  , ("s6-neg-va-xo",
      decodeAt (Map.fromList (w6 0xF1A05800)) codeBase
        `failsWith` "unknown VSX")
  , ("s6-neg-lxv-reserved",
      decodeAt (Map.fromList (w6 0xF5440004)) codeBase
        `failsWith` "reserved bits")
  , ("s6-neg-lxv-unaligned-run", runVsxOdd6 `failsWith` "unaligned VSX")
  , ("s6-neg-localentry-4",
      checkLocalEntry6 4 `failsWith` "illegal .localentry")
  , ("s6-neg-localentry-16",
      checkLocalEntry6 16 `failsWith` "illegal .localentry")
  , ("s6-neg-relas-misaligned",
      verifyPpc64Relas 168 [(1, RK_REL24, "f", 0)]
        `failsWith` "misaligned")
  , ("s6-neg-relas-oob",
      verifyPpc64Relas 168 [(168, RK_REL24, "f", 0)]
        `failsWith` "out of .text")
  , ("s6-neg-relas-empty",
      verifyPpc64Relas 168 [(0, RK_REL24, "", 0)] `failsWith` "empty symbol")
  , ("s6-neg-relas-pcrel-width",
      verifyPpc64Relas 168 [(164, RK_PCREL34, "f", 0)]
        `failsWith` "out of .text")
  , ("s6-neg-multi-dup",
      loadProcMulti codeBase
        [("a", [PLabel "x", PBLR]), ("b", [PLabel "x", PBLR])] []
        `failsWith` "duplicate symbol")
  , ("s6-neg-multi-unresolved",
      loadProcMulti codeBase [("a", [PBL "ghost", PBLR])] []
        `failsWith` "unresolved symbol")
  , ("s6-neg-multi-toc",
      loadProcMulti codeBase [("a", tocPair r3 "g" ++ [PBLR])] []
        `failsWith` "base register")
  , ("s6-neg-multi-empty",
      loadProcMulti codeBase [] [] `failsWith` "no objects")
  , ("s6-neg-full6-rela-type",
      verifyPpc64ObjFull5
        (patchByte fullNeg6Bytes (shSecOff fullNeg6Bytes 2 + 8) 99) frames6
        `failsWith` "unknown rela type")
  , ("s6-neg-full6-stother",
      verifyPpc64ObjFull5
        (patchByte fullNeg6Bytes (shSecOff fullNeg6Bytes 4 + 3 * 24 + 5) 0x20)
        frames6 `failsWith` "reserved local-entry")
  , ("s6-neg-full6-rela-oob",
      verifyPpc64ObjFull5 (patchBytes fullNeg6Bytes (shSecOff fullNeg6Bytes 2)
        (B.pack [0x00, 0x00, 0x00, 0x10, 0x00, 0x00, 0x00, 0x00])) frames6
        `failsWith` "out of .text")
  ]
  where
    fullNeg6Bytes :: B.ByteString
    fullNeg6Bytes = either (const B.empty) id fullObj6
    -- | Little-endian bytes of a hand-crafted word at 'codeBase'.
    w6 :: Word32 -> [(Word64, Word8)]
    w6 w =
      [ (codeBase + fromIntegral k,
         fromIntegral ((w `shiftR` (8 * k)) .&. 0xFF))
      | k <- [0 .. 3 :: Int] ]
    -- | The VSX kernel with a misaligned quadword base fails at run
    -- time.
    runVsxOdd6 :: Either String Cpu
    runVsxOdd6 = runVsx6 [(4, vecA + 8)]

-- ---------------------------------------------------------------------------
-- Slice 6 regression pins.
-- ---------------------------------------------------------------------------

-- | Slice 6 regression pins: VSX kernel bytes and execution,
-- multi-object tail-call execution and Full6 image pins. These bytes
-- must never change without a deliberate golden update.
gRegression6 :: [Check]
gRegression6 =
  [ ("regression6-vsx-head", take 8 vsxProgBytes6
      == [0xA6, 0x02, 0x08, 0x7C, 0xE0, 0xFF, 0x21, 0x38])
  , ("regression6-vsx-len", length vsxProgBytes6 == 68)
  , ("regression6-lxv-bytes", take 4 (drop 16 vsxProgBytes6)
      == [0x00, 0x00, 0x44, 0xF5])
  , ("regression6-xor-bytes", take 4 (drop 32 vsxProgBytes6)
      == [0x84, 0x59, 0xCA, 0xF1])
  , ("regression6-vsx-exec", fmap (`readMem64` vecOut) runVsxReg6
      == Right (d2w 4.5))
  , ("regression6-multi-exec", fmap (`readReg` 3) (runMulti6 "tailC" [])
      == Right 77)
  , ("regression6-multi-sp", fmap (`readReg` 1) (runMulti6 "tailC" [])
      == Right stackPtr)
  , ("regression6-full-head", B.unpack (B.take 24 fullReg6Bytes)
      == [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0]
        ++ replicate 8 0
        ++ [1, 0, 21, 0, 1, 0, 0, 0])
  , ("regression6-full-text-len", length full6Text == 168)
  , ("regression6-full-eh-len", length full6Eh == 112)
  ]
  where
    vsxProgBytes6 :: [Word8]
    vsxProgBytes6 = either (const []) progBytes
      (loadProc codeBase vsxArithKernel)
    runVsxReg6 :: Either String Cpu
    runVsxReg6 = runVsx6 []
    fullReg6Bytes :: B.ByteString
    fullReg6Bytes = either (const B.empty) id fullObj6
    full6Text :: [Word8]
    full6Text =
      either (const []) (pfoText . fst) (verifyPpc64ObjFull5 fullReg6Bytes frames6)
    full6Eh :: [Word8]
    full6Eh =
      either (const []) (pfoEh . fst) (verifyPpc64ObjFull5 fullReg6Bytes frames6)

-- ---------------------------------------------------------------------------
-- Slice 7 kernels: VSX permute/FMA/compare/splat, dynamic PLT callers.
-- ---------------------------------------------------------------------------

-- | 16-byte vector data addresses for the Slice 7 VSX runs.
vecC, vecD, vecOut7 :: Word64
vecC = 0xB000
vecD = 0xB020
vecOut7 = 0xB040

-- | Sentinel @%r31@ value: the Slice 7 kernels must preserve it.
vsxSentinel7 :: Word64
vsxSentinel7 = 0xDEADBEEFCAFE1236

-- | Word source for the Slice 7 splat: only the low word survives.
splatSrc7 :: Word64
splatSrc7 = 0xDEADBEEF

-- | Slice 7 VSX data image: @vecC = (1.5, 5.0)@, @vecD = (3.0, 4.0)@.
vecImage7 :: [(Word64, Word64)]
vecImage7 =
  [(vecC, d2w 1.5), (vecC + 8, d2w 5.0)
  , (vecD, d2w 3.0), (vecD + 8, d2w 4.0)]

-- | Framed VSX permute\/FMA\/compare kernel: loads two 16-byte vectors
-- (@%r4@, @%r5@), permutes lanes with @DM=2@, seeds a lane-wise sum,
-- accumulates a fused multiply-add over it, compares ordered
-- greater-or-equal, splats @%r7@[32:63] and stores the four result
-- quadwords at @%r6@, @%r6+16@, @%r6+32@, @%r6+48@
-- (See Note [PowerPC64 VSX permute/compare/FMA] in Ppc64BinaryEncode).
dynArithKernel :: [PpcInstr]
dynArithKernel =
  [ PLabel "dynArith"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PSTD r31 24 r1
  , PLXV (VReg 10) 0 r4
  , PLXV (VReg 11) 0 r5
  , PXXPERMDI (VReg 12) (VReg 10) (VReg 11) 2
  , PXVADDDP (VReg 13) (VReg 10) (VReg 11)
  , PXVMADDADP (VReg 13) (VReg 10) (VReg 11)
  , PXVCMPGEDP (VReg 14) (VReg 10) (VReg 11)
  , PMTVSRWS (VReg 15) r7
  , PSTXV (VReg 12) 0 r6
  , PSTXV (VReg 13) 16 r6
  , PSTXV (VReg 14) 32 r6
  , PSTXV (VReg 15) 48 r6
  , PLD r31 24 r1
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Run @dynArithKernel@ with the vector addresses in @%r4@..@%r6@, the
-- splat source in @%r7@ and @regs@ presets (@%r31@ preservation
-- included).
runDynArith7 :: [(Int, Word64)] -> Either String Cpu
runDynArith7 regs = do
  prog <- loadProc codeBase dynArithKernel
  e <- maybe (Left "ppc64-check: no dyn entry") Right
    (entryAddr prog "dynArith")
  runProcFMem prog e ([(4, vecC), (5, vecD), (6, vecOut7)
                      , (7, splatSrc7), (31, vsxSentinel7)] ++ regs)
    [] vecImage7 stackPtr 2000000

-- | Frameless ordered-compare leaf over caller-supplied vectors, for the
-- @NaN@ lane check.
cmpNaNKernel :: [PpcInstr]
cmpNaNKernel =
  [ PLabel "cmpNaN"
  , PLXV (VReg 10) 0 r4
  , PLXV (VReg 11) 0 r5
  , PXVCMPGEDP (VReg 12) (VReg 10) (VReg 11)
  , PSTXV (VReg 12) 0 r6
  , PBLR
  ]

-- | Run the @NaN@-lane compare: @vecC = (NaN, 1.0)@ against
-- @vecD = (2.0, 0.5)@: the @NaN@ lane compares false, the ordered lane
-- compares true.
runCmpNaN7 :: Either String Cpu
runCmpNaN7 = do
  prog <- loadProc codeBase cmpNaNKernel
  e <- maybe (Left "ppc64-check: no nan entry") Right
    (entryAddr prog "cmpNaN")
  runProcFMem prog e [(4, vecC), (5, vecD), (6, vecOut7)] []
    [(vecC, 0x7FF8000000000000), (vecC + 8, d2w 1.0)
    , (vecD, d2w 2.0), (vecD + 8, d2w 0.5)] stackPtr 2000000

-- | The cross-module shared callee: @%r3 <- 77@.
dynSharedKernel :: [PpcInstr]
dynSharedKernel = [PLabel "dynShared", PLI r3 77, PBLR]

-- | Framed caller of @dynShared@ through a static intra-object branch.
dynCallKernel :: [PpcInstr]
dynCallKernel =
  [ PLabel "dynCall"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PBL "dynShared"
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Framed caller of @dynShared@ through its @.plt@ stub (the
-- @JMP_SLOT@ path).
dynCallPKernel :: [PpcInstr]
dynCallPKernel =
  [ PLabel "dynCallP"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PBL "pltDynShared"
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Framed caller of the external @helper7@ through its @.plt@ stub.
dynExtKernel :: [PpcInstr]
dynExtKernel =
  [ PLabel "dynExt"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PBL "pltHelper"
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Framed GOT-indirect caller of the external @helper7@: a PC-relative
-- GOT-slot load plus a count-register call
-- (See Note [PowerPC64 PIC GOT calls are PCREL34 plus BCTRL] in
-- Ppc64BinaryEncode).
dynGotKernel :: [PpcInstr]
dynGotKernel =
  [ PLabel "dynGot"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PPLD_PC r12 "pltHelper"
  , PMTCTR r12
  , PBCTRL
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Cross-module tail call to @dynShared@: tears the frame down, then
-- jumps without linking.
dynTailKernel :: [PpcInstr]
dynTailKernel =
  [ PLabel "dynTail"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PB "dynShared"
  ]

-- | Cross-module tail call to the external @helper7@ through its @.plt@
-- stub: the stub ends in @BCTR@, so the caller's return address in @LR@
-- survives the torn-down frame.
dynTailExtKernel :: [PpcInstr]
dynTailExtKernel =
  [ PLabel "dynTailExt"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PB "pltHelper"
  ]

-- | The Slice 7 shared-object functions in emission order.
dynFuncs7 :: [(String, [PpcInstr])]
dynFuncs7 =
  [("dynArith", dynArithKernel), ("dynShared", dynSharedKernel)
  ,("dynCall", dynCallKernel), ("dynCallP", dynCallPKernel)
  ,("dynExt", dynExtKernel), ("dynTail", dynTailKernel)
  ,("dynTailExt", dynTailExtKernel), ("dynGot", dynGotKernel)]

-- | Slice 7 function extents, derived from the assembler (single source
-- of truth for the @GotRelative@ slots and the triad oracle).
dynExts7 :: [(String, Int, Int)]
dynExts7 = case assembleText dynFuncs7 of
  Right (_, exts, _) -> exts
  Left _ -> []

-- | @.text@ offset of a Slice 7 function (@-1@ when absent, which the
-- emitter rejects as a non-function slot target).
dynOff7 :: String -> Int
dynOff7 n = case lookup n [(m, o) | (m, o, _) <- dynExts7] of
  Just o -> o
  Nothing -> -1

-- | Slice 7 @.got@ slots: one rebased link-base-0 @dynShared@ address
-- plus one @JMP_SLOT@ per PLT-bound symbol.
gotSpecs7 :: [(String, Int, GotKind)]
gotSpecs7 =
  [ ("relShared", 0, GotRelative (dynOff7 "dynShared"))
  , ("pltDynShared", 8, GotJump "dynShared")
  , ("pltHelper", 16, GotJump "helper7")
  ]

-- | Slice 7 @.plt@ stubs, in stub order; the stub label doubles as the
-- @.got@ slot name.
pltSyms7 :: [String]
pltSyms7 = ["pltDynShared", "pltHelper"]

-- | Slice 7 exports: every defined function exactly once; @dynShared@
-- carries the dual-entry @.localentry 8@ prologue skip.
exports7 :: [(String, Int)]
exports7 =
  [("dynArith", 0), ("dynShared", 8), ("dynCall", 0), ("dynCallP", 0)
  ,("dynExt", 0), ("dynTail", 0), ("dynTailExt", 0), ("dynGot", 0)]

-- | Slice 7 imports.
imports7 :: [String]
imports7 = ["helper7"]

-- | The Slice 7 shared object.
fullObj7 :: Either String B.ByteString
fullObj7 = emitPpc64DynObj dynFuncs7 gotSpecs7 pltSyms7 exports7 imports7

-- | The verified Slice 7 layout for the dynamic loader.
dynLayout7 :: Either String DynLayout
dynLayout7 = do
  bs <- fullObj7
  (obj, _) <- verifyPpc64DynObj bs
  Right (DynLayout (pdoText obj) (pdoFuncs obj)
    (fromIntegral (pdoGotLink obj)) (pdoGot obj)
    (fromIntegral (pdoPltLink obj)) (pdoPlt obj) (pdoRelas obj))

-- | Load addresses: the shared object slides by @dynBase7@, the
-- external helper lives at @helperBase7@, and the relaxation probes use
-- a second slide that keeps the TOC pair in range.
dynBase7, helperBase7, probeBase7 :: Word64
dynBase7 = 0x30000
helperBase7 = 0x40000
probeBase7 = 0x20200

-- | The external helper: @%r3 <- 99@.
helperKernel7 :: [PpcInstr]
helperKernel7 = [PLabel "helper7", PLI r3 99, PBLR]

-- | Load the shared object at @base@ with @externs@.
loadDyn7 :: Word64 -> [(String, Word64)] -> Either String Prog
loadDyn7 base externs = do
  lay <- dynLayout7
  loadProcDyn base lay externs

-- | Post-relocation @.got@ words of a loaded shared object as a
-- 'runProcFMem' data image. The loader lays @.got@ into the code map
-- and applies the dynamic relocations there, but data loads (the
-- @.plt@ PC-relative slot loads, GOT-indirect calls) execute against
-- the memory image, so the runners seed it explicitly -- exactly as
-- the Slice 6 probes seed their slot images (see 'runTocProbe6').
gotImage7 :: Prog -> Word64 -> Int -> [(Word64, Word64)]
gotImage7 prog gotBase n =
  [(gotBase + fromIntegral (8 * i)
   , gotWord (gotBase + fromIntegral (8 * i)))
  | i <- [0 .. n - 1]]
  where
    -- Strict total recursion; INV-QUAL-004: explicit @go@ replaces
    -- the old 'Data.List.foldl''.
    gotWord a = go 0 (0 :: Int)
      where
        go acc k
          | k > 7 = acc
          | otherwise =
              let acc' = acc .|.
                    (fromIntegral (Map.findWithDefault 0 (a + fromIntegral k)
                      (progCode prog)) `shiftL` (8 * k))
              in acc' `seq` go acc' (k + 1)

-- | Load the shared object at @base@ with @externs@, together with its
-- post-relocation @.got@ data image for 'runProcFMem'.
loadDyn7Mem :: Word64 -> [(String, Word64)]
  -> Either String (Prog, [(Word64, Word64)])
loadDyn7Mem base externs = do
  lay <- dynLayout7
  prog <- loadProcDyn base lay externs
  let gotBase = base + dynGotAddr lay
      n = length (dynGotBytes lay) `div` 8
  Right (prog, gotImage7 prog gotBase n)

-- | Run @label@ of the loaded shared object with @regs@; the external
-- helper is linked at @helperBase7@.
runDyn7 :: String -> [(Int, Word64)] -> Either String Cpu
runDyn7 label regs = do
  helper <- loadProc helperBase7 helperKernel7
  (dyn, gotMem) <- loadDyn7Mem dynBase7 [("helper7", helperBase7)]
  let merged = Prog (Map.union (progCode dyn) (progCode helper))
        (progSyms dyn)
  e <- maybe (Left "ppc64-check: no dyn entry") Right
    (entryAddr merged label)
  runProcFMem merged e regs [] gotMem stackPtr 2000000

-- | TOC-pair access to a dynamic @.got@ slot, for the relaxation
-- agreement check.
tocProbeKernel7 :: [PpcInstr]
tocProbeKernel7 =
  [PLabel "t7", PADDIS_TOC r5 "gslot", PLD_TOC r5 "gslot"
  , POR r3 r5 r5, PBLR]

-- | Relaxed PC-relative access to the same dynamic @.got@ slot.
pcrelProbeKernel7 :: [PpcInstr]
pcrelProbeKernel7 = [PLabel "p7", PPLD_PC r3 "gslot", PBLR]

-- | Run a probe kernel against the loaded shared object: the probe code
-- assembles at @codeBase@ while the @gslot@ extra points at the
-- @pltHelper@ slot of the @probeBase7@ slide.
runProbe7 :: [PpcInstr] -> String -> Either String Cpu
runProbe7 kernel label = do
  lay <- dynLayout7
  helper <- loadProc helperBase7 helperKernel7
  dyn <- loadProcDyn probeBase7 lay [("helper7", helperBase7)]
  probe <- loadProcFull codeBase tocBase
    [("gslot", probeBase7 + dynGotAddr lay + 16)] kernel
  let merged = Prog
        (Map.unions [progCode dyn, progCode probe, progCode helper])
        (progSyms probe)
      gotBase = probeBase7 + dynGotAddr lay
      gotMem = gotImage7 dyn gotBase (length (dynGotBytes lay) `div` 8)
  e <- maybe (Left "ppc64-check: no probe entry") Right
    (entryAddr merged label)
  runProcFMem merged e [(2, tocBase)] [] gotMem stackPtr 2000000

-- ---------------------------------------------------------------------------
-- Slice 7 encoder goldens.
-- ---------------------------------------------------------------------------

-- | Slice 7 byte-exact encoder goldens (hand-derived from the field
-- layout in Note [PowerPC64 VSX permute/compare/FMA] in
-- Ppc64BinaryEncode).
gEncode7 :: [Check]
gEncode7 =
  [ ("s7-permdi", encB (PXXPERMDI (VReg 10) (VReg 11) (VReg 12) 2)
      == Just [0x14, 0x60, 0x4B, 0xF1])
  , ("s7-permdi-hi", encB (PXXPERMDI (VReg 33) (VReg 34) (VReg 35) 2)
      == Just [0x15, 0x1E, 0x22, 0xF0])
  , ("s7-madd", encB (PXVMADDADP (VReg 12) (VReg 10) (VReg 11))
      == Just [0x9C, 0x58, 0x8A, 0xF1])
  , ("s7-cmpge", encB (PXVCMPGEDP (VReg 14) (VReg 10) (VReg 11))
      == Just [0x38, 0x59, 0xCA, 0xF1])
  , ("s7-mtvsrws", encB (PMTVSRWS (VReg 14) r5)
      == Just [0x64, 0x11, 0xC5, 0x7D])
  , ("s7-len-permdi",
      instrLen (PXXPERMDI (VReg 0) (VReg 1) (VReg 2) 0) == 4)
  , ("s7-len-splat", instrLen (PMTVSRWS (VReg 0) r1) == 4)
  , ("s7-rel-dyn",
      resolveDynReloc RK_RELATIVE 0x30000 80 == Right 0x30050)
  , ("s7-jmp-dyn",
      resolveDynReloc RK_JMP_SLOT 0x30000 0x40000 == Right 0x40000)
  , ("s7-jmp-static", resolveReloc RK_JMP_SLOT 0 0 0
      `failsWith` "dynamic loader")
  , ("s7-rel-static", resolveReloc RK_RELATIVE 0 0 0
      `failsWith` "dynamic loader")
  , ("s7-dyn-static", resolveDynReloc RK_REL24 0 0
      `failsWith` "not a dynamic relocation")
  ]

-- ---------------------------------------------------------------------------
-- Slice 7 differential VSX checks.
-- ---------------------------------------------------------------------------

-- | Slice 7 differential VSX checks: @(1.5, 5.0)@ permuted with @DM=2@
-- against @(3.0, 4.0)@, the fused multiply-add over the lane-wise sum,
-- the ordered compare, and the word splat, all through 16-byte memory
-- traffic (See Note [PowerPC64 VSX permute/compare/FMA] in
-- Ppc64BinaryEncode).
gVsx7 :: [Check]
gVsx7 =
  [ ("s7-perm-lo", fmap (`readMem64` vecOut7) runArith7
      == Right (d2w 1.5))
  , ("s7-perm-hi", fmap (`readMem64` (vecOut7 + 8)) runArith7
      == Right (d2w 4.0))
  , ("s7-madd-lo", fmap (`readMem64` (vecOut7 + 16)) runArith7
      == Right (d2w 9.0))
  , ("s7-madd-hi", fmap (`readMem64` (vecOut7 + 24)) runArith7
      == Right (d2w 29.0))
  , ("s7-cmpge-lo", fmap (`readMem64` (vecOut7 + 32)) runArith7
      == Right 0)
  , ("s7-cmpge-hi", fmap (`readMem64` (vecOut7 + 40)) runArith7
      == Right 0xFFFFFFFFFFFFFFFF)
  , ("s7-splat-lo", fmap (`readMem64` (vecOut7 + 48)) runArith7
      == Right 0xDEADBEEFDEADBEEF)
  , ("s7-splat-hi", fmap (`readMem64` (vecOut7 + 56)) runArith7
      == Right 0xDEADBEEFDEADBEEF)
  , ("s7-perm-reg", fmap (`readVReg` 12) runArith7
      == Right (d2w 1.5, d2w 4.0))
  , ("s7-madd-reg", fmap (`readVReg` 13) runArith7
      == Right (d2w 9.0, d2w 29.0))
  , ("s7-decode-permdi",
      decodeAt (Map.fromList (w7 0xF0221E15)) codeBase
        == Right (MXxpermdi 33 34 35 2))
  , ("s7-decode-madd",
      decodeAt (Map.fromList (w7 0xF18A589C)) codeBase
        == Right (MXvmaddadp 12 10 11))
  , ("s7-decode-cmpge",
      decodeAt (Map.fromList (w7 0xF1CA5938)) codeBase
        == Right (MXvcmpgedp 14 10 11))
  , ("s7-decode-splat",
      decodeAt (Map.fromList (w7 0x7DC51164)) codeBase
        == Right (MMtvsrws 14 5))
  , ("s7-nan-lo", fmap (`readMem64` vecOut7) runCmpNaN7 == Right 0)
  , ("s7-nan-hi", fmap (`readMem64` (vecOut7 + 8)) runCmpNaN7
      == Right 0xFFFFFFFFFFFFFFFF)
  , ("s7-r31-kept", fmap (`readReg` 31) runArith7
      == Right vsxSentinel7)
  ]
  where
    runArith7 :: Either String Cpu
    runArith7 = runDynArith7 []
    -- | Little-endian bytes of a hand-crafted word at 'codeBase'.
    w7 :: Word32 -> [(Word64, Word8)]
    w7 w =
      [ (codeBase + fromIntegral k,
         fromIntegral ((w `shiftR` (8 * k)) .&. 0xFF))
      | k <- [0 .. 3 :: Int] ]

-- ---------------------------------------------------------------------------
-- Slice 7 shared-object link checks.
-- ---------------------------------------------------------------------------

-- | Slice 7 shared-object checks: the Dyn7 round trip with exact
-- symbols, @st_other@ bytes, relocations and @.got@ bytes; @RELATIVE@
-- rebasing and @JMP_SLOT@ binding through 'loadProcDyn'; static,
-- PLT-bound, GOT-indirect and external calls; static and PLT tail
-- calls; and TOC-pair versus relaxed-PCREL agreement on the
-- @pltHelper@ slot
-- (See Note [PowerPC64 dynamic shared objects] in Ppc64Elf64Writer).
gDyn7 :: [Check]
gDyn7 =
  [ ("s7-link-call", fmap (`readReg` 3) (runDyn7 "dynCall" [])
      == Right 77)
  , ("s7-link-call-sp", fmap (`readReg` 1) (runDyn7 "dynCall" [])
      == Right stackPtr)
  , ("s7-link-plt", fmap (`readReg` 3) (runDyn7 "dynCallP" [])
      == Right 77)
  , ("s7-link-plt-agrees", fmap (`readReg` 3) (runDyn7 "dynCallP" [])
      == fmap (`readReg` 3) (runDyn7 "dynCall" []))
  , ("s7-link-ext", fmap (`readReg` 3) (runDyn7 "dynExt" [])
      == Right 99)
  , ("s7-link-ext-sp", fmap (`readReg` 1) (runDyn7 "dynExt" [])
      == Right stackPtr)
  , ("s7-link-got", fmap (`readReg` 3) (runDyn7 "dynGot" [])
      == Right 99)
  , ("s7-link-tail", fmap (`readReg` 3) (runDyn7 "dynTail" [])
      == Right 77)
  , ("s7-link-tail-sp", fmap (`readReg` 1) (runDyn7 "dynTail" [])
      == Right stackPtr)
  , ("s7-link-tailext", fmap (`readReg` 3) (runDyn7 "dynTailExt" [])
      == Right 99)
  , ("s7-link-tailext-sp", fmap (`readReg` 1) (runDyn7 "dynTailExt" [])
      == Right stackPtr)
  , ("s7-relax-agrees",
      fmap (`readReg` 3) (runProbe7 tocProbeKernel7 "t7")
        == fmap (`readReg` 3) (runProbe7 pcrelProbeKernel7 "p7")
        && fmap (`readReg` 3) (runProbe7 pcrelProbeKernel7 "p7")
          == Right helperBase7)
  , ("s7-dyn-syms", fmap (pdoSyms . fst)
      (verifyPpc64DynObj full7Bytes)
      == Right [(n, fromIntegral o) | (n, o, _) <- dynExts7])
  , ("s7-dyn-imports", fmap (pdoImports . fst)
      (verifyPpc64DynObj full7Bytes) == Right ["helper7"])
  , ("s7-dyn-others", fmap snd
      (verifyPpc64DynObj full7Bytes)
      == Right [(n, if n == "dynShared" then 0x60 else 0x00)
               | (n, _, _) <- dynExts7])
  , ("s7-dyn-relas", fmap (pdoRelas . fst)
      (verifyPpc64DynObj full7Bytes)
      == Right [ DynRela 0 RK_RELATIVE ""
                   (fromIntegral (dynOff7 "dynShared"))
               , DynRela 8 RK_JMP_SLOT "dynShared" 0
               , DynRela 16 RK_JMP_SLOT "helper7" 0 ])
  , ("s7-dyn-got", fmap (pdoGot . fst)
      (verifyPpc64DynObj full7Bytes)
      == Right (le64list (dynOff7 "dynShared") ++ replicate 16 0))
  , ("s7-dyn-plt-len", fmap (length . pdoPlt . fst)
      (verifyPpc64DynObj full7Bytes) == Right 32)
  , ("s7-dyn-text-len", fmap (length . pdoText . fst)
      (verifyPpc64DynObj full7Bytes) == Right 284)
  , ("s7-dyn-emit-twice", emitAgainFull7 == fullObj7)
  ]
  where
    full7Bytes :: B.ByteString
    full7Bytes = either (const B.empty) id fullObj7
    -- | The emitter is a pure function: a second evaluation agrees.
    emitAgainFull7 :: Either String B.ByteString
    emitAgainFull7 =
      emitPpc64DynObj dynFuncs7 gotSpecs7 pltSyms7 exports7 imports7
    -- | Little-endian bytes of a link-base-0 @.got@ value.
    le64list :: Int -> [Word8]
    le64list v = [fromIntegral ((v `shiftR` (8 * k)) .&. 0xFF)
                 | k <- [0 :: Int .. 7]]

-- ---------------------------------------------------------------------------
-- Slice 7 refusal tests.
-- ---------------------------------------------------------------------------

-- | Slice 7 refusal tests: every malformed Slice 7 input fails closed.
gNeg7 :: [Check]
gNeg7 =
  [ ("s7-neg-permdi-vreg",
      encodeInstr (PXXPERMDI (VReg 64) (VReg 0) (VReg 0) 0) == Nothing)
  , ("s7-neg-permdi-dm4",
      encodeInstr (PXXPERMDI (VReg 0) (VReg 1) (VReg 2) 4) == Nothing)
  , ("s7-neg-permdi-dmneg",
      encodeInstr (PXXPERMDI (VReg 0) (VReg 1) (VReg 2) (-1)) == Nothing)
  , ("s7-neg-madd-vreg",
      encodeInstr (PXVMADDADP (VReg 0) (VReg 99) (VReg 1)) == Nothing)
  , ("s7-neg-cmpge-vreg",
      encodeInstr (PXVCMPGEDP (VReg 64) (VReg 0) (VReg 0)) == Nothing)
  , ("s7-neg-splat-vreg",
      encodeInstr (PMTVSRWS (VReg 64) r1) == Nothing)
  , ("s7-neg-splat-gpr",
      encodeInstr (PMTVSRWS (VReg 0) (Reg 32)) == Nothing)
  , ("s7-neg-va-rc",
      decodeAt (Map.fromList (w7 0xF18A589D)) codeBase
        `failsWith` "record")
  , ("s7-neg-va-xo",
      decodeAt (Map.fromList (w7 0xF18A58A0)) codeBase
        `failsWith` "unknown VSX")
  , ("s7-neg-splat-rb1",
      decodeAt (Map.fromList (w7 (splatRb 1))) codeBase
        `failsWith` "nonzero RB")
  , ("s7-neg-splat-rb3",
      decodeAt (Map.fromList (w7 (splatRb 3))) codeBase
        `failsWith` "nonzero RB")
  , ("s7-neg-perm-unaligned",
      runDynArith7 [(4, vecC + 8)] `failsWith` "unaligned VSX")
  , ("s7-neg-dyn-base",
      loadDyn7 (dynBase7 + 1) [] `failsWith` "misaligned")
  , ("s7-neg-dyn-unresolved",
      loadDyn7 dynBase7 [] `failsWith` "unresolved dynamic symbol")
  , ("s7-neg-dyn-dup",
      loadDyn7 dynBase7 [("dynShared", 0)]
        `failsWith` "duplicate dynamic symbol")
  , ("s7-neg-dyn-relsym",
      loadDyn7With (\lay -> lay { dynRelas = [DynRela 0 RK_RELATIVE "x" 0] })
        `failsWith` "nonzero symbol")
  , ("s7-neg-dyn-static",
      loadDyn7With
        (\lay -> lay { dynRelas = [DynRela 0 RK_REL24 "dynShared" 0] })
        `failsWith` "static REL24")
  , ("s7-neg-emit-unaligned",
      emitPpc64DynObj dynFuncs7 [("s", 4, GotJump "helper7")] ["s"]
        exports7 imports7 `failsWith` "unaligned .got")
  , ("s7-neg-emit-overlap",
      emitPpc64DynObj dynFuncs7
        [("a", 0, GotJump "helper7"), ("b", 0, GotJump "helper7")]
        ["a", "b"] exports7 imports7 `failsWith` "overlapping")
  , ("s7-neg-emit-dup-export",
      emitPpc64DynObj dynFuncs7 gotSpecs7 pltSyms7
        (("dynCall", 0) : exports7) imports7
        `failsWith` "duplicate dynamic export")
  , ("s7-neg-emit-cover",
      emitPpc64DynObj dynFuncs7 gotSpecs7 pltSyms7
        (drop 1 exports7) imports7
        `failsWith` "must cover every function exactly once")
  , ("s7-neg-emit-plt-rel",
      emitPpc64DynObj dynFuncs7 gotSpecs7 ["relShared"]
        exports7 imports7 `failsWith` "needs a JMP_SLOT")
  , ("s7-neg-emit-undef",
      emitPpc64DynObj [("only", [PLabel "only", PBL "ghost", PBLR])]
        [("s", 0, GotJump "helper7")] ["s"] [("only", 0)] ["helper7"]
        `failsWith` "undefined symbol")
  , ("s7-neg-emit-jump-unknown",
      emitPpc64DynObj dynFuncs7 [("s", 0, GotJump "ghost")] ["s"]
        exports7 imports7 `failsWith` "unknown dynamic symbol")
  , ("s7-neg-emit-toc",
      emitPpc64DynObj tocOnly7
        [("s", 0, GotRelative 0), ("j", 8, GotJump "t")] ["j"]
        [("t", 0)] [] `failsWith` "no slot in a shared object")
  , ("s7-neg-full7-etype",
      verifyPpc64DynObj (patchByte fullNeg7Bytes 16 1)
        `failsWith` "not ET_DYN")
  , ("s7-neg-full7-shnum",
      verifyPpc64DynObj (patchByte fullNeg7Bytes 60 7)
        `failsWith` "shnum")
  , ("s7-neg-full7-rela-type",
      verifyPpc64DynObj
        (patchByte fullNeg7Bytes (shSecOff fullNeg7Bytes 4 + 8) 99)
        `failsWith` "unknown dynamic rela type")
  -- @SHT_REL@ (9) section type on an addend-carrying @.rela.dyn@ is
  -- malformed ELF: third-party readers size entries as 16-byte @Rel@
  -- records and refuse the 24-byte @Rela@ blobs.
  , ("s7-neg-full7-rela-shtype",
      verifyPpc64DynObj
        (patchByte fullNeg7Bytes (shdrTypeOff fullNeg7Bytes 4) 9)
        `failsWith` "bad section types")
  , ("s7-neg-full7-got-unaligned",
      verifyPpc64DynObj
        (patchBytes fullNeg7Bytes (shSecOff fullNeg7Bytes 4)
          (B.pack [0x04, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]))
        `failsWith` "dynamic slot unaligned")
  , ("s7-neg-full7-rela-trunc",
      verifyPpc64DynObj (patchByte fullNeg7Bytes (shoff7 + 4 * 64 + 32) 0x47)
        `failsWith` "bad .rela.dyn size")
  , ("s7-neg-full7-stother",
      verifyPpc64DynObj
        (patchByte fullNeg7Bytes (shSecOff fullNeg7Bytes 5 + 2 * 24 + 5) 0x20)
        `failsWith` "reserved local-entry")
  , ("s7-neg-full7-rel-sym",
      verifyPpc64DynObj
        (patchByte fullNeg7Bytes (shSecOff fullNeg7Bytes 4 + 8 + 4) 1)
        `failsWith` "RELATIVE rela with nonzero symbol")
  , ("s7-neg-full7-dup-slot",
      verifyPpc64DynObj
        (patchBytes fullNeg7Bytes (shSecOff fullNeg7Bytes 4 + 24)
          (B.pack [0x20, 0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]))
        `failsWith` "duplicate dynamic slot")
  , ("s7-neg-full7-dup-sym",
      verifyPpc64DynObj
        (patchBytes fullNeg7Bytes (shSecOff fullNeg7Bytes 5 + 2 * 24)
          (B.pack [0x01, 0x00, 0x00, 0x00]))
        `failsWith` "duplicate dynamic symbol")
  , ("s7-neg-relas-jmp",
      verifyPpc64Relas 284 [(0, RK_JMP_SLOT, "f", 0)]
        `failsWith` "dynamic relocation in static section")
  , ("s7-neg-relas-rel",
      verifyPpc64Relas 284 [(0, RK_RELATIVE, "f", 0)]
        `failsWith` "dynamic relocation in static section")
  , ("s7-neg-dynrel-toc",
      resolveDynReloc RK_TOC16_HA 0 0
        `failsWith` "not a dynamic relocation")
  ]
  where
    fullNeg7Bytes :: B.ByteString
    fullNeg7Bytes = either (const B.empty) id fullObj7
    -- | File offset of the ELF header table (@e_shoff@).
    shoff7 :: Int
    shoff7 = fromIntegral (getU64LE fullNeg7Bytes 40) :: Int
    -- | Little-endian bytes of a hand-crafted word at 'codeBase'.
    w7 :: Word32 -> [(Word64, Word8)]
    w7 w =
      [ (codeBase + fromIntegral k,
         fromIntegral ((w `shiftR` (8 * k)) .&. 0xFF))
      | k <- [0 .. 3 :: Int] ]
    -- | A Slice 7 splat word with the @RB@ selector replaced.
    splatRb :: Word32 -> Word32
    splatRb rb =
      (0x7DC51164 .&. complement (31 `shiftL` 11)) .|. (rb `shiftL` 11)
    -- | A single TOC-pair function for the shared-object refusal check.
    tocOnly7 :: [(String, [PpcInstr])]
    tocOnly7 = [("t", tocPair r3 "abs" ++ [PBLR])]
    -- | Load the shared object with a modified layout.
    loadDyn7With :: (DynLayout -> DynLayout) -> Either String Prog
    loadDyn7With f = do
      lay <- dynLayout7
      loadProcDyn dynBase7 (f lay) [("helper7", helperBase7)]

-- ---------------------------------------------------------------------------
-- Slice 7 regression pins.
-- ---------------------------------------------------------------------------

-- | Slice 7 regression pins: permute kernel bytes and execution,
-- PLT tail-call execution and Dyn7 image pins. These bytes must never
-- change without a deliberate golden update.
gRegression7 :: [Check]
gRegression7 =
  [ ("regression7-arith-head", take 8 arithProgBytes
      == [0xA6, 0x02, 0x08, 0x7C, 0xE0, 0xFF, 0x21, 0x38])
  , ("regression7-arith-len", length arithProgBytes == 80)
  , ("regression7-permdi-bytes", take 4 (drop 24 arithProgBytes)
      == [0x14, 0x58, 0x8A, 0xF1])
  , ("regression7-splat-bytes", take 4 (drop 40 arithProgBytes)
      == [0x64, 0x11, 0xE7, 0x7D])
  , ("regression7-arith-exec", fmap (`readMem64` vecOut7) runArithReg7
      == Right (d2w 1.5))
  , ("regression7-tailext-exec", fmap (`readReg` 3) (runDyn7 "dynTailExt" [])
      == Right 99)
  , ("regression7-tailext-sp", fmap (`readReg` 1) (runDyn7 "dynTailExt" [])
      == Right stackPtr)
  , ("regression7-full-head", B.unpack (B.take 24 fullReg7Bytes)
      == [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0]
        ++ replicate 8 0
        ++ [3, 0, 21, 0, 1, 0, 0, 0])
  , ("regression7-full-text-len", length full7Text == 284)
  , ("regression7-full-got", full7Got
      == le64list7 (dynOff7 "dynShared") ++ replicate 16 0)
  , ("regression7-full-plt-len", length full7Plt == 32)
  ]
  where
    arithProgBytes :: [Word8]
    arithProgBytes = either (const []) progBytes
      (loadProc codeBase dynArithKernel)
    runArithReg7 :: Either String Cpu
    runArithReg7 = runDynArith7 []
    fullReg7Bytes :: B.ByteString
    fullReg7Bytes = either (const B.empty) id fullObj7
    full7Text :: [Word8]
    full7Text =
      either (const []) (pdoText . fst) (verifyPpc64DynObj fullReg7Bytes)
    full7Got :: [Word8]
    full7Got =
      either (const []) (pdoGot . fst) (verifyPpc64DynObj fullReg7Bytes)
    full7Plt :: [Word8]
    full7Plt =
      either (const []) (pdoPlt . fst) (verifyPpc64DynObj fullReg7Bytes)
    le64list7 :: Int -> [Word8]
    le64list7 v = [fromIntegral ((v `shiftR` (8 * k)) .&. 0xFF)
                  | k <- [0 :: Int .. 7]]

-- ---------------------------------------------------------------------------
-- Slice 8 kernels: quadword CAS, bit-count/permute, MP litmus, DSO pair.
-- ---------------------------------------------------------------------------

-- | 16-byte quadword CAS address and message-passing litmus addresses.
qcasAddr, mpData, mpFlag :: Word64
qcasAddr = 0xC100
mpData = 0xC200
mpFlag = 0xC208

-- | 128-bit compare-and-swap leaf: @%r3@ is the 16-byte-aligned address,
-- @%r4:%r5@ the expected (lo, hi) pair, @%r6:%r7@ the new (lo, hi)
-- pair; returns 1 on success and 0 on a mismatch. The store side is
-- release-framed with @lwsync@
-- (See Note [PowerPC64 quadword atomics and barriers] in
-- Ppc64BinaryEncode).
qcasKernel :: [PpcInstr]
qcasKernel =
  [ PLabel "qcas"
  , PLQARX r8 r3 r0
  , PCMPD 0 r8 r4
  , PBC 12 2 "qeq_lo"
  , PLI r3 0
  , PBLR
  , PLabel "qeq_lo"
  , PCMPD 0 r9 r5
  , PBC 12 2 "qeq_hi"
  , PLI r3 0
  , PBLR
  , PLabel "qeq_hi"
  , PLWSYNC
  , PSTQCX r6 r3 r0
  , PBC 12 2 "qok"
  , PLI r3 0
  , PBLR
  , PLabel "qok"
  , PLI r3 1
  , PBLR
  ]

-- | Run @qcasKernel@ at @addr@ with expected\/new pairs and a preset
-- memory image.
runQcas8 :: Word64 -> (Word64, Word64) -> (Word64, Word64)
  -> (Word64, Word64) -> Either String Cpu
runQcas8 addr (expLo, expHi) (newLo, newHi) (curLo, curHi) = do
  prog <- loadProc codeBase qcasKernel
  e <- maybe (Left "ppc64-check: no qcas entry") Right
    (entryAddr prog "qcas")
  runProcFMem prog e
    [(3, addr), (4, expLo), (5, expHi), (6, newLo), (7, newHi)]
    [] [(addr, curLo), (addr + 8, curHi)] stackPtr 2000000

-- | Bit-count\/permute leaf: @%r4@ is the input, @%r8@ the permute
-- selector; results land in @%r3@ (@popcntd@), @%r5@ (@cnttzd@),
-- @%r6@ (@cnttzw@) and @%r7@ (@bpermd@).
bitmixKernel :: [PpcInstr]
bitmixKernel =
  [ PLabel "bitmix"
  , PPOPCNTD r3 r4
  , PCNTTZD r5 r4
  , PCNTTZW r6 r4
  , PBPERMD r7 r4 r8
  , PBLR
  ]

-- | Run @bitmixKernel@ with the input and selector.
runBitmix8 :: Word64 -> Word64 -> Either String Cpu
runBitmix8 x sel = do
  prog <- loadProc codeBase bitmixKernel
  e <- maybe (Left "ppc64-check: no bitmix entry") Right
    (entryAddr prog "bitmix")
  runProcFMem prog e [(4, x), (8, sel)] [] [] stackPtr 2000000

-- | Message-passing release writer: store @data@, @lwsync@, store @flag@
-- (See Note [PowerPC64 JMM release-acquire mapping] in Ppc64SimOracle).
mpWriterKernel :: [PpcInstr]
mpWriterKernel =
  [ PLabel "mpw"
  , PLI r3 1
  , PSTD r3 0 r4
  , PLWSYNC
  , PSTD r3 0 r5
  , PBLR
  ]

-- | Message-passing acquire reader: load @flag@ and, when it is set,
-- cross an @isync@ acquire barrier before loading @data@.
mpReaderKernel :: [PpcInstr]
mpReaderKernel =
  [ PLabel "mpr"
  , PLD r3 0 r5
  , PLI r6 0
  , PCMPD 0 r3 r6
  , PBC 12 1 "mpr_acq"
  , PLI r3 0
  , PBLR
  , PLabel "mpr_acq"
  , PISYNC
  , PLD r3 0 r4
  , PBLR
  ]

-- | Run the release writer against a zeroed litmus image.
runMpWriter8 :: Either String Cpu
runMpWriter8 = do
  prog <- loadProc codeBase mpWriterKernel
  e <- maybe (Left "ppc64-check: no mpw entry") Right
    (entryAddr prog "mpw")
  runProcFMem prog e [(4, mpData), (5, mpFlag)] []
    [(mpData, 0), (mpFlag, 0)] stackPtr 2000000

-- | Run the acquire reader against @mem@.
runMpReader8 :: [(Word64, Word64)] -> Either String Cpu
runMpReader8 mem = do
  prog <- loadProc codeBase mpReaderKernel
  e <- maybe (Left "ppc64-check: no mpr entry") Right
    (entryAddr prog "mpr")
  runProcFMem prog e [(4, mpData), (5, mpFlag)] [] mem stackPtr 2000000

-- | The provider DSO's local service: @%r3 <- 42@.
svcAKernel :: [PpcInstr]
svcAKernel = [PLabel "svcA", PLI r3 42, PBLR]

-- | Framed intra-DSO caller of @svcA@ through its @.plt@ stub.
callSvcPKernel :: [PpcInstr]
callSvcPKernel =
  [ PLabel "callSvcP"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PBL "pltSvcA"
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Framed cross-DSO caller of @svcA@: saves the TOC @%r2@, calls
-- through the @.plt@ stub with the @nop@ restore slot the linker
-- rewrites on a local bind, then restores @%r2@
-- (See Note [PowerPC64 quadword atomics and barriers] in
-- Ppc64BinaryEncode).
useSvcKernel :: [PpcInstr]
useSvcKernel =
  [ PLabel "useSvc"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PSTD r2 24 r1
  , PBL "pltSvcA"
  , PNOP
  , PLD r2 24 r1
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | The Slice 8 provider shared-object functions in emission order.
dynFuncs8A :: [(String, [PpcInstr])]
dynFuncs8A =
  [("qcas", qcasKernel), ("bitmix", bitmixKernel)
  ,("svcA", svcAKernel), ("callSvcP", callSvcPKernel)]

-- | Slice 8 provider function extents, derived from the assembler
-- (single source of truth for the @GotRelative@ slots).
dynExts8A :: [(String, Int, Int)]
dynExts8A = case assembleText dynFuncs8A of
  Right (_, exts, _) -> exts
  Left _ -> []

-- | @.text@ offset of a Slice 8 provider function (@-1@ when absent).
dynOff8A :: String -> Int
dynOff8A n = case lookup n [(m, o) | (m, o, _) <- dynExts8A] of
  Just o -> o
  Nothing -> -1

-- | Slice 8 provider @.got@ slots: one rebased link-base-0 @svcA@
-- address plus one @JMP_SLOT@ for the intra-DSO PLT call.
gotSpecs8A :: [(String, Int, GotKind)]
gotSpecs8A =
  [ ("relSvc", 0, GotRelative (dynOff8A "svcA"))
  , ("pltSvcA", 8, GotJump "svcA")
  ]

-- | Slice 8 provider @.plt@ stubs.
pltSyms8A :: [String]
pltSyms8A = ["pltSvcA"]

-- | Slice 8 provider exports: @svcA@ carries the dual-entry
-- @.localentry 8@ prologue skip.
exports8A :: [(String, Int)]
exports8A = [("qcas", 0), ("bitmix", 0), ("svcA", 8), ("callSvcP", 0)]

-- | Slice 8 provider imports: none (the provider is self-contained).
imports8A :: [String]
imports8A = []

-- | The Slice 8 provider shared object.
fullObj8A :: Either String B.ByteString
fullObj8A = emitPpc64DynObj dynFuncs8A gotSpecs8A pltSyms8A exports8A imports8A

-- | The verified Slice 8 provider layout for the dynamic loader.
dynLayout8A :: Either String DynLayout
dynLayout8A = do
  bs <- fullObj8A
  (obj, _) <- verifyPpc64DynObj bs
  Right (DynLayout (pdoText obj) (pdoFuncs obj)
    (fromIntegral (pdoGotLink obj)) (pdoGot obj)
    (fromIntegral (pdoPltLink obj)) (pdoPlt obj) (pdoRelas obj))

-- | The Slice 8 consumer shared-object functions in emission order.
dynFuncs8B :: [(String, [PpcInstr])]
dynFuncs8B = [("useSvc", useSvcKernel)]

-- | Slice 8 consumer @.got@ slots: one @JMP_SLOT@ for the cross-DSO
-- @svcA@ call.
gotSpecs8B :: [(String, Int, GotKind)]
gotSpecs8B = [("pltSvcA", 0, GotJump "svcA")]

-- | Slice 8 consumer @.plt@ stubs.
pltSyms8B :: [String]
pltSyms8B = ["pltSvcA"]

-- | Slice 8 consumer exports and imports.
exports8B :: [(String, Int)]
exports8B = [("useSvc", 0)]

-- | Slice 8 consumer imports.
imports8B :: [String]
imports8B = ["svcA"]

-- | The Slice 8 consumer shared object.
fullObj8B :: Either String B.ByteString
fullObj8B = emitPpc64DynObj dynFuncs8B gotSpecs8B pltSyms8B exports8B imports8B

-- | The verified Slice 8 consumer layout for the dynamic loader.
dynLayout8B :: Either String DynLayout
dynLayout8B = do
  bs <- fullObj8B
  (obj, _) <- verifyPpc64DynObj bs
  Right (DynLayout (pdoText obj) (pdoFuncs obj)
    (fromIntegral (pdoGotLink obj)) (pdoGot obj)
    (fromIntegral (pdoPltLink obj)) (pdoPlt obj) (pdoRelas obj))

-- | Load addresses: the provider and consumer DSOs slide apart so their
-- @.text@\/@.got@\/@.plt@ ranges never overlap.
dynBase8A, dynBase8B :: Word64
dynBase8A = 0x30000
dynBase8B = 0x50000

-- | Sentinel TOC value: the cross-DSO caller must preserve @%r2@.
tocSentinel8 :: Word64
tocSentinel8 = 0x12345678ABCDEF00

-- | Run @label@ of the provider DSO loaded at @dynBase8A@.
runSvcA8 :: String -> [(Int, Word64)] -> Either String Cpu
runSvcA8 label regs = do
  lay <- dynLayout8A
  prog <- loadProcDyn dynBase8A lay []
  let gotBase = dynBase8A + dynGotAddr lay
      gotMem = gotImage7 prog gotBase (length (dynGotBytes lay) `div` 8)
  e <- maybe (Left "ppc64-check: no svcA entry") Right
    (entryAddr prog label)
  runProcFMem prog e regs [] gotMem stackPtr 2000000

-- | Run the consumer's cross-DSO @useSvc@ with the provider bound at
-- @dynBase8A@, seeding both post-relocation @.got@ images.
runUseSvc8 :: [(Int, Word64)] -> Either String Cpu
runUseSvc8 regs = do
  layA <- dynLayout8A
  layB <- dynLayout8B
  prog <- loadProcDyn2 dynBase8A layA dynBase8B layB ["svcA"]
  e <- maybe (Left "ppc64-check: no useSvc entry") Right
    (entryAddr prog "useSvc")
  let gotA = dynBase8A + dynGotAddr layA
      gotB = dynBase8B + dynGotAddr layB
      gotMem = gotImage7 prog gotA (length (dynGotBytes layA) `div` 8)
        ++ gotImage7 prog gotB (length (dynGotBytes layB) `div` 8)
  runProcFMem prog e regs [] gotMem stackPtr 2000000

-- ---------------------------------------------------------------------------
-- Slice 9 kernels: large-model GOT pairs, xxperm, variadic save area.
-- ---------------------------------------------------------------------------

-- | Slice 9 scratch addresses (disjoint from the Slice 8 litmus cells).
slot9, cell9, data9, tlsSlot9, tlsData9, tpBase9, buf9 :: Word64
slot9 = 0xC300
cell9 = 0xC310
data9 = 0xC320
tlsSlot9 = 0xC400
tlsData9 = 0xC410
tpBase9 = 0xB000
buf9 = 0xD000

-- | Word-algebraic large-model load leaf: @%r3 <- sext32(*cell)@.
plwaKernel9 :: [PpcInstr]
plwaKernel9 = [PLabel "plwa9", PPLWA_PC r3 "cell", PBLR]

-- | Run @plwaKernel9@ with @cell9@ holding @w@ (only the low 32 bits
-- are loaded).
runPlwa9 :: Word64 -> Either String Cpu
runPlwa9 w = do
  prog <- loadProcFull codeBase 0 [("cell", cell9)] plwaKernel9
  e <- maybe (Left "ppc64-check: no plwa9 entry") Right
    (entryAddr prog "plwa9")
  runProcFMem prog e [] [] [(cell9, w)] stackPtr 2000000

-- | GOT-slot doubleword load leaf: @%r4 <- *slot@, @%r3 <- *%r4@.
gotLdKernel9 :: [PpcInstr]
gotLdKernel9 =
  [ PLabel "gotld9"
  , PPLD_GOTPC r4 "slot"
  , PLD r3 0 r4
  , PBLR
  ]

-- | Run @gotLdKernel9@: the slot holds @data9@, which holds @val@.
runGotLd9 :: Word64 -> Either String Cpu
runGotLd9 val = do
  prog <- loadProcFull codeBase 0 [("slot", slot9)] gotLdKernel9
  e <- maybe (Left "ppc64-check: no gotld9 entry") Right
    (entryAddr prog "gotld9")
  runProcFMem prog e [] [] [(slot9, data9), (data9, val)] stackPtr 2000000

-- | Direct PC-relative load of the same datum, for the GOT agreement
-- check.
gotDirectKernel9 :: [PpcInstr]
gotDirectKernel9 = [PLabel "gotd9", PPLD_PC r3 "cell", PBLR]

-- | Run the direct load of @data9@ holding @val@.
runGotDirect9 :: Word64 -> Either String Cpu
runGotDirect9 val = do
  prog <- loadProcFull codeBase 0 [("cell", data9)] gotDirectKernel9
  e <- maybe (Left "ppc64-check: no gotd9 entry") Right
    (entryAddr prog "gotd9")
  runProcFMem prog e [] [] [(data9, val)] stackPtr 2000000

-- | GOT-slot doubleword store leaf: @*slot <- %r3@.
gotStKernel9 :: [PpcInstr]
gotStKernel9 = [PLabel "gotst9", PPSTD_GOTPC r3 "slot", PBLR]

-- | Run @gotStKernel9@ storing @val@ through the slot.
runGotSt9 :: Word64 -> Either String Cpu
runGotSt9 val = do
  prog <- loadProcFull codeBase 0 [("slot", slot9)] gotStKernel9
  e <- maybe (Left "ppc64-check: no gotst9 entry") Right
    (entryAddr prog "gotst9")
  runProcFMem prog e [(3, val)] [] [(slot9, 0)] stackPtr 2000000

-- | Thread-pointer plus GOT composition: @%r3 <- (tp+0x100) + *slot@.
tlsGotKernel9 :: [PpcInstr]
tlsGotKernel9 =
  [PLabel "tlsgot9"] ++ tprelPair r3 "tlsvar" ++
  [ PPLD_GOTPC r4 "slot"
  , PLD r5 0 r4
  , PADD r3 r3 r5
  , PBLR
  ]

-- | Run @tlsGotKernel9@ with @%r13@ preset to @tpBase9@.
runTlsGot9 :: Either String Cpu
runTlsGot9 = do
  prog <- loadProcFullTP codeBase 0 tpBase9
    [("tlsvar", tpBase9 + 0x100), ("slot", tlsSlot9)] tlsGotKernel9
  e <- maybe (Left "ppc64-check: no tlsgot9 entry") Right
    (entryAddr prog "tlsgot9")
  runProcFMem prog e [(13, tpBase9)] []
    [(tlsSlot9, tlsData9), (tlsData9, 7)] stackPtr 2000000

-- | VSX byte-permute leaf: permute the quadword at @%r5@ with the
-- selector at @%r5+16@, spilling the result at @%r5+32@.
permKernel9 :: [PpcInstr]
permKernel9 =
  [ PLabel "perm9"
  , PLXV (VReg 11) 0 r5
  , PLXV (VReg 12) 16 r5
  , PXXPERM (VReg 10) (VReg 11) (VReg 12)
  , PSTXV (VReg 10) 32 r5
  , PBLR
  ]

-- | Run @permKernel9@ over the source\/selector image at @buf9@.
runPerm9 :: (Word64, Word64) -> (Word64, Word64) -> Either String Cpu
runPerm9 (slo, shi) (clo, chi) = do
  prog <- loadProc codeBase permKernel9
  e <- maybe (Left "ppc64-check: no perm9 entry") Right
    (entryAddr prog "perm9")
  runProcFMem prog e [(5, buf9)] []
    [(buf9, slo), (buf9 + 8, shi), (buf9 + 16, clo), (buf9 + 24, chi)]
    stackPtr 2000000

-- | 16-byte traffic at the top of the @DQ@ range: @DQ=32752@ is the
-- largest 16-aligned offset.
lxvMaxKernel9 :: [PpcInstr]
lxvMaxKernel9 =
  [ PLabel "lxvmax9"
  , PLXV (VReg 0) 32752 r5
  , PSTXV (VReg 0) 0 r6
  , PBLR
  ]

-- | Run @lxvMaxKernel9@: @%r5@ is @0x9000@ so the effective address is
-- the aligned @0x10FF0@, spilling to @0xA000@.
runLxvMax9 :: (Word64, Word64) -> Either String Cpu
runLxvMax9 (lo, hi) = do
  prog <- loadProc codeBase lxvMaxKernel9
  e <- maybe (Left "ppc64-check: no lxvmax9 entry") Right
    (entryAddr prog "lxvmax9")
  runProcFMem prog e [(5, 0x9000), (6, 0xA000)] []
    [(0x10FF0, lo), (0x10FF8, hi)] stackPtr 2000000

-- | Variadic save-area leaf: @stdu@ plus the eight register saves.
variadicKernel9 :: [PpcInstr]
variadicKernel9 = [PLabel "var9"] ++ variadicSaveArea 96 ++ [PBLR]

-- | Run @variadicKernel9@ with @%r3@..@%r10@ preset to @vals@.
runVariadic9 :: [Word64] -> Either String Cpu
runVariadic9 vals = do
  prog <- loadProc codeBase variadicKernel9
  e <- maybe (Left "ppc64-check: no var9 entry") Right
    (entryAddr prog "var9")
  runProcFMem prog e (zip [3 .. 10] vals) [] [] stackPtr 2000000

-- | The Slice 9 provider leaf and framed intra-DSO caller.
svcKernel9 :: [PpcInstr]
svcKernel9 = [PLabel "svc9", PLI r3 42, PBLR]

callSvc9PKernel :: [PpcInstr]
callSvc9PKernel =
  [ PLabel "callSvc9P"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PBL "stubSvc"
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | The middle forwarder: a framed caller of the provider through its
-- own @.plt@ stub.
fwdKernel9 :: [PpcInstr]
fwdKernel9 =
  [ PLabel "fwd9"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PBL "stubFwd"
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | The consumer: a GOT-indirect cross-DSO call (@PPLD_GOTPC@ into
-- @%r12@, @MTCTR@, @BCTRL@) with TOC save\/restore around it.
useSvcKernel9 :: [PpcInstr]
useSvcKernel9 =
  [ PLabel "useSvc9"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PSTD r2 24 r1
  , PPLD_GOTPC r12 "gotSvc"
  , PMTCTR r12
  , PBCTRL
  , PLD r2 24 r1
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | The Slice 9 provider shared-object functions in emission order.
dynFuncs9A :: [(String, [PpcInstr])]
dynFuncs9A = [("svc9", svcKernel9), ("callSvc9P", callSvc9PKernel)]

-- | Slice 9 provider function extents, derived from the assembler
-- (single source of truth for the @GotRelative@ slots).
dynExts9A :: [(String, Int, Int)]
dynExts9A = case assembleText dynFuncs9A of
  Right (_, exts, _) -> exts
  Left _ -> []

-- | @.text@ offset of a Slice 9 provider function (@-1@ when absent).
dynOff9A :: String -> Int
dynOff9A n = case lookup n [(m, o) | (m, o, _) <- dynExts9A] of
  Just o -> o
  Nothing -> -1

-- | Slice 9 provider @.got@ slots: one rebased link-base-0 @svc9@
-- address plus one @JMP_SLOT@ for the intra-DSO PLT call.
gotSpecs9A :: [(String, Int, GotKind)]
gotSpecs9A =
  [ ("relSvc", 0, GotRelative (dynOff9A "svc9"))
  , ("stubSvc", 8, GotJump "svc9")
  ]

-- | Slice 9 provider @.plt@ stubs.
pltSyms9A :: [String]
pltSyms9A = ["stubSvc"]

-- | Slice 9 provider exports: @svc9@ carries the dual-entry
-- @.localentry 8@ prologue skip.
exports9A :: [(String, Int)]
exports9A = [("svc9", 8), ("callSvc9P", 0)]

-- | Slice 9 provider imports: none (the provider is self-contained).
imports9A :: [String]
imports9A = []

-- | The Slice 9 provider shared object.
fullObj9A :: Either String B.ByteString
fullObj9A = emitPpc64DynObj dynFuncs9A gotSpecs9A pltSyms9A exports9A imports9A

-- | The verified Slice 9 provider layout for the dynamic loader.
dynLayout9A :: Either String DynLayout
dynLayout9A = do
  bs <- fullObj9A
  (obj, _) <- verifyPpc64DynObj bs
  Right (DynLayout (pdoText obj) (pdoFuncs obj)
    (fromIntegral (pdoGotLink obj)) (pdoGot obj)
    (fromIntegral (pdoPltLink obj)) (pdoPlt obj) (pdoRelas obj))

-- | The Slice 9 middle shared-object functions in emission order.
dynFuncs9B :: [(String, [PpcInstr])]
dynFuncs9B = [("fwd9", fwdKernel9)]

-- | Slice 9 middle @.got@ slots: one @JMP_SLOT@ for the provider call.
gotSpecs9B :: [(String, Int, GotKind)]
gotSpecs9B = [("stubFwd", 0, GotJump "svc9")]

-- | Slice 9 middle @.plt@ stubs.
pltSyms9B :: [String]
pltSyms9B = ["stubFwd"]

-- | Slice 9 middle exports and imports.
exports9B :: [(String, Int)]
exports9B = [("fwd9", 0)]

imports9B :: [String]
imports9B = ["svc9"]

-- | The Slice 9 middle shared object.
fullObj9B :: Either String B.ByteString
fullObj9B = emitPpc64DynObj dynFuncs9B gotSpecs9B pltSyms9B exports9B imports9B

-- | The verified Slice 9 middle layout for the dynamic loader.
dynLayout9B :: Either String DynLayout
dynLayout9B = do
  bs <- fullObj9B
  (obj, _) <- verifyPpc64DynObj bs
  Right (DynLayout (pdoText obj) (pdoFuncs obj)
    (fromIntegral (pdoGotLink obj)) (pdoGot obj)
    (fromIntegral (pdoPltLink obj)) (pdoPlt obj) (pdoRelas obj))

-- | The Slice 9 consumer shared-object functions in emission order.
dynFuncs9C :: [(String, [PpcInstr])]
dynFuncs9C = [("useSvc9", useSvcKernel9)]

-- | Slice 9 consumer @.got@ slots: one @JMP_SLOT@ for the middle call.
gotSpecs9C :: [(String, Int, GotKind)]
gotSpecs9C = [("gotSvc", 0, GotJump "fwd9")]

-- | Slice 9 consumer @.plt@ stubs.
pltSyms9C :: [String]
pltSyms9C = ["gotSvc"]

-- | Slice 9 consumer exports and imports.
exports9C :: [(String, Int)]
exports9C = [("useSvc9", 0)]

imports9C :: [String]
imports9C = ["fwd9"]

-- | The Slice 9 consumer shared object.
fullObj9C :: Either String B.ByteString
fullObj9C = emitPpc64DynObj dynFuncs9C gotSpecs9C pltSyms9C exports9C imports9C

-- | The verified Slice 9 consumer layout for the dynamic loader.
dynLayout9C :: Either String DynLayout
dynLayout9C = do
  bs <- fullObj9C
  (obj, _) <- verifyPpc64DynObj bs
  Right (DynLayout (pdoText obj) (pdoFuncs obj)
    (fromIntegral (pdoGotLink obj)) (pdoGot obj)
    (fromIntegral (pdoPltLink obj)) (pdoPlt obj) (pdoRelas obj))

-- | Load addresses: the three DSOs slide apart so their
-- @.text@\/@.got@\/@.plt@ ranges never overlap.
dynBase9A, dynBase9B, dynBase9C :: Word64
dynBase9A = 0x30000
dynBase9B = 0x50000
dynBase9C = 0x70000

-- | Sentinel TOC value: the cross-DSO caller must preserve @%r2@.
tocSentinel9 :: Word64
tocSentinel9 = 0x9ABCDEF012345678

-- | Run @label@ of the provider DSO loaded at @dynBase9A@.
runSvc9 :: String -> [(Int, Word64)] -> Either String Cpu
runSvc9 label regs = do
  lay <- dynLayout9A
  prog <- loadProcDyn dynBase9A lay []
  let gotBase = dynBase9A + dynGotAddr lay
      gotMem = gotImage7 prog gotBase (length (dynGotBytes lay) `div` 8)
  e <- maybe (Left "ppc64-check: no svc9 entry") Right
    (entryAddr prog label)
  runProcFMem prog e regs [] gotMem stackPtr 2000000

-- | Run the middle forwarder with the provider bound at @dynBase9A@.
runFwd9 :: [(Int, Word64)] -> Either String Cpu
runFwd9 regs = do
  layA <- dynLayout9A
  layB <- dynLayout9B
  prog <- loadProcDyn2 dynBase9A layA dynBase9B layB ["svc9"]
  e <- maybe (Left "ppc64-check: no fwd9 entry") Right
    (entryAddr prog "fwd9")
  let gotA = dynBase9A + dynGotAddr layA
      gotB = dynBase9B + dynGotAddr layB
      gotMem = gotImage7 prog gotA (length (dynGotBytes layA) `div` 8)
        ++ gotImage7 prog gotB (length (dynGotBytes layB) `div` 8)
  runProcFMem prog e regs [] gotMem stackPtr 2000000

-- | Run the consumer's GOT-indirect @useSvc9@ across both cross-DSO
-- edges with the provider and middle bound, seeding all three
-- post-relocation @.got@ images.
runUseSvc9 :: [(Int, Word64)] -> Either String Cpu
runUseSvc9 regs = do
  layA <- dynLayout9A
  layB <- dynLayout9B
  layC <- dynLayout9C
  prog <- loadProcDyn3 dynBase9A layA dynBase9B layB dynBase9C layC
    ["svc9"] ["fwd9"]
  e <- maybe (Left "ppc64-check: no useSvc9 entry") Right
    (entryAddr prog "useSvc9")
  let gotA = dynBase9A + dynGotAddr layA
      gotB = dynBase9B + dynGotAddr layB
      gotC = dynBase9C + dynGotAddr layC
      gotMem = gotImage7 prog gotA (length (dynGotBytes layA) `div` 8)
        ++ gotImage7 prog gotB (length (dynGotBytes layB) `div` 8)
        ++ gotImage7 prog gotC (length (dynGotBytes layC) `div` 8)
  runProcFMem prog e regs [] gotMem stackPtr 2000000

-- ---------------------------------------------------------------------------
-- Slice 8 encoder goldens.
-- ---------------------------------------------------------------------------

-- | Slice 8 byte-exact encoder goldens (hand-derived from the field
-- layout in Notes [PowerPC64 quadword atomics and barriers] and
-- [PowerPC64 bit-count and permute] in Ppc64BinaryEncode).
gEncode8 :: [Check]
gEncode8 =
  [ ("s8-lqarx", encB (PLQARX r4 r3 r2)
      == Just [0x28, 0x12, 0x83, 0x7C])
  , ("s8-stqcx", encB (PSTQCX r6 r3 r2)
      == Just [0x6D, 0x11, 0xC3, 0x7C])
  , ("s8-isync", encB PISYNC == Just [0x2C, 0x01, 0x00, 0x4C])
  , ("s8-nop", encB PNOP == Just [0x00, 0x00, 0x00, 0x60])
  , ("s8-popcntd", encB (PPOPCNTD r3 r4)
      == Just [0xF4, 0x03, 0x64, 0x7C])
  , ("s8-cnttzd", encB (PCNTTZD r3 r4)
      == Just [0x74, 0x04, 0x64, 0x7C])
  , ("s8-cnttzw", encB (PCNTTZW r3 r4)
      == Just [0x34, 0x04, 0x64, 0x7C])
  , ("s8-bpermd", encB (PBPERMD r3 r4 r5)
      == Just [0xF8, 0x29, 0x64, 0x7C])
  , ("s8-len-lqarx", instrLen (PLQARX r4 r3 r2) == 4)
  , ("s8-len-stqcx", instrLen (PSTQCX r6 r3 r2) == 4)
  , ("s8-len-isync", instrLen PISYNC == 4)
  , ("s8-len-nop", instrLen PNOP == 4)
  , ("s8-decode-lqarx",
      decodeAt (Map.fromList (w8 0x7C831228)) codeBase
        == Right (MLqarx 4 3 2))
  , ("s8-decode-stqcx",
      decodeAt (Map.fromList (w8 0x7CC3116D)) codeBase
        == Right (MStqcx 6 3 2))
  , ("s8-decode-isync",
      decodeAt (Map.fromList (w8 0x4C00012C)) codeBase
        == Right MIsync)
  , ("s8-decode-nop",
      decodeAt (Map.fromList (w8 0x60000000)) codeBase
        == Right (MOri 0 0 0))
  , ("s8-decode-popcntd",
      decodeAt (Map.fromList (w8 0x7C6403F4)) codeBase
        == Right (MPopcntd 3 4))
  , ("s8-decode-cnttzd",
      decodeAt (Map.fromList (w8 0x7C640474)) codeBase
        == Right (MCnttzd 3 4))
  , ("s8-decode-cnttzw",
      decodeAt (Map.fromList (w8 0x7C640434)) codeBase
        == Right (MCnttzw 3 4))
  , ("s8-decode-bpermd",
      decodeAt (Map.fromList (w8 0x7C6429F8)) codeBase
        == Right (MBpermd 3 4 5))
  ]
  where
    -- | Little-endian bytes of a hand-crafted word at 'codeBase'.
    w8 :: Word32 -> [(Word64, Word8)]
    w8 w =
      [ (codeBase + fromIntegral k,
         fromIntegral ((w `shiftR` (8 * k)) .&. 0xFF))
      | k <- [0 .. 3 :: Int] ]

-- ---------------------------------------------------------------------------
-- Slice 8 differential quadword CAS checks.
-- ---------------------------------------------------------------------------

-- | Slice 8 differential quadword CAS checks: the success path stores
-- the new pair and reports 1, the low- and high-mismatch paths report
-- 0 without touching memory, the even pair loads visibly, and the
-- store side carries its @lwsync@ release framing.
gAtomic8 :: [Check]
gAtomic8 =
  [ ("s8-qcas-success", fmap (`readReg` 3) runOk8 == Right 1)
  , ("s8-qcas-success-lo", fmap (`readMem64` qcasAddr) runOk8
      == Right 9)
  , ("s8-qcas-success-hi", fmap (`readMem64` (qcasAddr + 8)) runOk8
      == Right 10)
  , ("s8-qcas-pair-lo", fmap (`readReg` 8) runOk8 == Right 1)
  , ("s8-qcas-pair-hi", fmap (`readReg` 9) runOk8 == Right 2)
  , ("s8-qcas-mismatch-lo", fmap (`readReg` 3)
      (runQcas8 qcasAddr (0, 2) (9, 10) (1, 2)) == Right 0)
  , ("s8-qcas-mismatch-lo-mem", fmap (`readMem64` qcasAddr)
      (runQcas8 qcasAddr (0, 2) (9, 10) (1, 2)) == Right 1)
  , ("s8-qcas-mismatch-hi", fmap (`readReg` 3)
      (runQcas8 qcasAddr (1, 0) (9, 10) (1, 2)) == Right 0)
  , ("s8-qcas-mismatch-hi-mem", fmap (`readMem64` (qcasAddr + 8))
      (runQcas8 qcasAddr (1, 0) (9, 10) (1, 2)) == Right 2)
  , ("s8-qcas-release-sync", (PLWSYNC `elem` qcasKernel))
  ]
  where
    runOk8 :: Either String Cpu
    runOk8 = runQcas8 qcasAddr (1, 2) (9, 10) (1, 2)

-- ---------------------------------------------------------------------------
-- Slice 8 differential bit-count/permute checks.
-- ---------------------------------------------------------------------------

-- | Slice 8 differential bit-count checks: @0x8000000000000100@ has two
-- set bits and eight trailing zeros (eight in the low word too), and
-- selecting bit 8 into every output bit yields all ones; zero yields
-- the @64@\/@32@ counts and a zero permute.
gBitcount8 :: [Check]
gBitcount8 =
  [ ("s8-pop-two", fmap (`readReg` 3) runMix8 == Right 2)
  , ("s8-ctzd-eight", fmap (`readReg` 5) runMix8 == Right 8)
  , ("s8-ctzw-eight", fmap (`readReg` 6) runMix8 == Right 8)
  , ("s8-bperm-ones", fmap (`readReg` 7) runMix8
      == Right 0xFFFFFFFFFFFFFFFF)
  , ("s8-pop-zero", fmap (`readReg` 3) runZero8 == Right 0)
  , ("s8-ctzd-zero", fmap (`readReg` 5) runZero8 == Right 64)
  , ("s8-ctzw-zero", fmap (`readReg` 6) runZero8 == Right 32)
  , ("s8-bperm-zero", fmap (`readReg` 7) runZero8 == Right 0)
  , ("s8-bperm-ref-ones",
      bpermdRef 0x8000000000000100 0x0808080808080808
        == 0xFFFFFFFFFFFFFFFF)
  , ("s8-bperm-ref-oob",
      bpermdRef 0xFFFFFFFFFFFFFFFF 0xFFFFFFFFFFFFFFFF == 0)
  ]
  where
    runMix8 :: Either String Cpu
    runMix8 = runBitmix8 0x8000000000000100 0x0808080808080808
    runZero8 :: Either String Cpu
    runZero8 = runBitmix8 0 0x0808080808080808

-- ---------------------------------------------------------------------------
-- Slice 8 JMM message-passing litmus checks.
-- ---------------------------------------------------------------------------

-- | Slice 8 JMM litmus checks: the release writer publishes @data@ and
-- @flag@, the acquire reader observes @data@ exactly when it observes
-- @flag@, both leaves preserve the stack, and both barriers are
-- present in the kernels
-- (See Note [PowerPC64 JMM release-acquire mapping] in Ppc64SimOracle).
gJmm8 :: [Check]
gJmm8 =
  [ ("s8-mp-writer-data", fmap (`readMem64` mpData) runMpWriter8
      == Right 1)
  , ("s8-mp-writer-flag", fmap (`readMem64` mpFlag) runMpWriter8
      == Right 1)
  , ("s8-mp-reader-sees", fmap (`readReg` 3) runReaderAfter8
      == Right 1)
  , ("s8-mp-reader-misses", fmap (`readReg` 3)
      (runMpReader8 [(mpData, 0), (mpFlag, 0)]) == Right 0)
  , ("s8-mp-writer-sp", fmap (`readReg` 1) runMpWriter8
      == Right stackPtr)
  , ("s8-mp-reader-sp", fmap (`readReg` 1)
      (runMpReader8 [(mpData, 0), (mpFlag, 0)]) == Right stackPtr)
  , ("s8-mp-release-present", (PLWSYNC `elem` mpWriterKernel))
  , ("s8-mp-acquire-present", (PISYNC `elem` mpReaderKernel))
  ]
  where
    -- | The acquire reader over the release writer's published image.
    runReaderAfter8 :: Either String Cpu
    runReaderAfter8 = do
      w <- runMpWriter8
      runMpReader8 [(mpData, readMem64 w mpData)
                   , (mpFlag, readMem64 w mpFlag)]

-- ---------------------------------------------------------------------------
-- Slice 8 cross-DSO link checks.
-- ---------------------------------------------------------------------------

-- | Slice 8 cross-DSO checks: the consumer's TOC-saving caller reaches
-- the provider's service through the cross-DSO @.plt@ stub (@%r3@,
-- @%r2@ and @%r1@ pins), agrees with the intra-DSO PLT call, carries
-- the @nop@ restore slot, and the provider image round-trips with
-- exact symbols, @st_other@ bytes, relocations, @.got@ bytes and
-- @.plt@ shape
-- (See Note [PowerPC64 dynamic shared objects] in Ppc64Elf64Writer).
gDyn8 :: [Check]
gDyn8 =
  [ ("s8-link-usesvc", fmap (`readReg` 3) (runUseSvc8 [(2, tocSentinel8)])
      == Right 42)
  , ("s8-link-toc-kept", fmap (`readReg` 2) (runUseSvc8 [(2, tocSentinel8)])
      == Right tocSentinel8)
  , ("s8-link-sp", fmap (`readReg` 1) (runUseSvc8 [(2, tocSentinel8)])
      == Right stackPtr)
  , ("s8-link-callsvcp", fmap (`readReg` 3) (runSvcA8 "callSvcP" [])
      == Right 42)
  , ("s8-link-agrees", fmap (`readReg` 3) (runUseSvc8 [(2, tocSentinel8)])
      == fmap (`readReg` 3) (runSvcA8 "callSvcP" []))
  , ("s8-link-qcas-plt", fmap (`readReg` 3)
      (runSvcA8 "qcas" [(3, qcasAddr), (4, 5), (5, 6), (6, 7), (7, 8)])
      == Right 0)
  , ("s8-nopslot-ok", checkPltNopSlots useSvcKernel == Right ())
  , ("s8-dyn-syms", fmap (pdoSyms . fst)
      (verifyPpc64DynObj full8ABytes)
      == Right [(n, fromIntegral o) | (n, o, _) <- dynExts8A])
  , ("s8-dyn-others", fmap snd
      (verifyPpc64DynObj full8ABytes)
      == Right [(n, if n == "svcA" then 0x60 else 0x00)
               | (n, _, _) <- dynExts8A])
  , ("s8-dyn-relas", fmap (pdoRelas . fst)
      (verifyPpc64DynObj full8ABytes)
      == Right [ DynRela 0 RK_RELATIVE ""
                   (fromIntegral (dynOff8A "svcA"))
               , DynRela 8 RK_JMP_SLOT "svcA" 0 ])
  , ("s8-dyn-got", fmap (pdoGot . fst)
      (verifyPpc64DynObj full8ABytes)
      == Right (le64list8 (dynOff8A "svcA") ++ replicate 8 0))
  , ("s8-dyn-plt-len", fmap (length . pdoPlt . fst)
      (verifyPpc64DynObj full8ABytes) == Right 16)
  , ("s8-dyn-text-len", fmap (length . pdoText . fst)
      (verifyPpc64DynObj full8ABytes) == Right 124)
  , ("s8-dynb-syms", fmap (pdoSyms . fst)
      (verifyPpc64DynObj full8BBytes)
      == Right [(n, fromIntegral o)
               | (n, o, _) <- dynExts8B])
  , ("s8-dynb-imports", fmap (pdoImports . fst)
      (verifyPpc64DynObj full8BBytes) == Right ["svcA"])
  , ("s8-dynb-relas", fmap (pdoRelas . fst)
      (verifyPpc64DynObj full8BBytes)
      == Right [DynRela 0 RK_JMP_SLOT "svcA" 0])
  , ("s8-dynb-text-len", fmap (length . pdoText . fst)
      (verifyPpc64DynObj full8BBytes) == Right 44)
  , ("s8-dyn-emit-twice", emitAgain8A == fullObj8A)
  , ("s8-dynb-emit-twice", emitAgain8B == fullObj8B)
  ]
  where
    full8ABytes :: B.ByteString
    full8ABytes = either (const B.empty) id fullObj8A
    full8BBytes :: B.ByteString
    full8BBytes = either (const B.empty) id fullObj8B
    -- | The emitter is a pure function: a second evaluation agrees.
    emitAgain8A :: Either String B.ByteString
    emitAgain8A =
      emitPpc64DynObj dynFuncs8A gotSpecs8A pltSyms8A exports8A imports8A
    emitAgain8B :: Either String B.ByteString
    emitAgain8B =
      emitPpc64DynObj dynFuncs8B gotSpecs8B pltSyms8B exports8B imports8B
    -- | Little-endian bytes of a link-base-0 @.got@ value.
    le64list8 :: Int -> [Word8]
    le64list8 v = [fromIntegral ((v `shiftR` (8 * k)) .&. 0xFF)
                 | k <- [0 :: Int .. 7]]
    -- | Slice 8 consumer function extents, derived from the assembler.
    dynExts8B :: [(String, Int, Int)]
    dynExts8B = case assembleText dynFuncs8B of
      Right (_, exts, _) -> exts
      Left _ -> []

-- ---------------------------------------------------------------------------
-- Slice 8 refusal tests.
-- ---------------------------------------------------------------------------

-- | Slice 8 refusal tests: every malformed Slice 8 input fails closed.
gNeg8 :: [Check]
gNeg8 =
  [ ("s8-neg-lqarx-odd",
      encodeInstr (PLQARX r3 r1 r2) == Nothing)
  , ("s8-neg-stqcx-odd",
      encodeInstr (PSTQCX r5 r1 r2) == Nothing)
  , ("s8-neg-popcntd-reg",
      encodeInstr (PPOPCNTD (Reg 32) r1) == Nothing)
  , ("s8-neg-bpermd-reg",
      encodeInstr (PBPERMD (Reg 0) (Reg 32) r1) == Nothing)
  , ("s8-neg-lqarx-decode-odd",
      decodeAt (Map.fromList (w8 (rtField 0x7C831228 3))) codeBase
        `failsWith` "odd RTp")
  , ("s8-neg-stqcx-decode-odd",
      decodeAt (Map.fromList (w8 (rtField 0x7CC3116D 7))) codeBase
        `failsWith` "odd RSp")
  , ("s8-neg-stqcx-no-rc",
      decodeAt (Map.fromList (w8 0x7CC3116C)) codeBase
        `failsWith` "store-conditional without Rc=1")
  , ("s8-neg-lqarx-rc",
      decodeAt (Map.fromList (w8 0x7C831229)) codeBase
        `failsWith` "record")
  , ("s8-neg-sync-l2",
      decodeAt (Map.fromList (w8 0x7C4004AC)) codeBase
        `failsWith` "reserved L")
  , ("s8-neg-isync-bo",
      decodeAt (Map.fromList (w8 0x4C20012C)) codeBase
        `failsWith` "nonzero BO/BI/LK")
  , ("s8-neg-popcntd-rb",
      decodeAt (Map.fromList (w8 0x7C640BF4)) codeBase
        `failsWith` "nonzero RB")
  , ("s8-neg-bpermd-rc",
      decodeAt (Map.fromList (w8 0x7C6429F9)) codeBase
        `failsWith` "record")
  , ("s8-neg-qcas-unaligned",
      runQcas8 (qcasAddr + 8) (1, 2) (9, 10) (1, 2)
        `failsWith` "unaligned quadword-reserve")
  , ("s8-neg-nopslot",
      checkPltNopSlots [PLabel "x", PBL "pltGhost", PLI r3 0, PBLR]
        `failsWith` "non-nop")
  , ("s8-neg-toc16-range",
      resolveReloc RK_TOC16_HA tocTmpl 0 0x80000000
        `failsWith` "TOC16 offset out of range")
  , ("s8-neg-plt-range",
      resolveReloc RK_REL24 0x48000000 0 0x4000000
        `failsWith` "out of range")
  , ("s8-neg-xdso-unbound",
      loadDyn28 [] `failsWith` "unresolved dynamic symbol")
  , ("s8-neg-xdso-ghost",
      loadDyn28 ["ghost"] `failsWith` "cross-DSO unresolved import")
  , ("s8-neg-full8a-magic",
      verifyPpc64DynObj (patchByte fullNeg8ABytes 0 0)
        `failsWith` "magic")
  , ("s8-neg-full8a-shnum",
      verifyPpc64DynObj (patchByte fullNeg8ABytes 60 7)
        `failsWith` "shnum")
  ]
  where
    fullNeg8ABytes :: B.ByteString
    fullNeg8ABytes = either (const B.empty) id fullObj8A
    -- | Little-endian bytes of a hand-crafted word at 'codeBase'.
    w8 :: Word32 -> [(Word64, Word8)]
    w8 w =
      [ (codeBase + fromIntegral k,
         fromIntegral ((w `shiftR` (8 * k)) .&. 0xFF))
      | k <- [0 .. 3 :: Int] ]
    -- | A Slice 8 word with the @RT@ field replaced.
    rtField :: Word32 -> Word32 -> Word32
    rtField w rt =
      (w .&. complement (31 `shiftL` 21)) .|. (rt `shiftL` 21)
    -- | The @PADDIS_TOC@ template word for the TOC-range probe.
    tocTmpl :: Word32
    tocTmpl = case encR (PADDIS_TOC r3 "s") of
      Just (_, _, t) -> t
      Nothing -> 0
    -- | Load the provider\/consumer pair with the given bindings.
    loadDyn28 :: [String] -> Either String Prog
    loadDyn28 binds = do
      layA <- dynLayout8A
      layB <- dynLayout8B
      loadProcDyn2 dynBase8A layA dynBase8B layB binds

-- ---------------------------------------------------------------------------
-- Slice 8 regression pins.
-- ---------------------------------------------------------------------------

-- | Slice 8 regression pins: quadword CAS and bit-mix kernel bytes and
-- execution, cross-DSO call execution and Dyn8A\/Dyn8B image pins.
-- These bytes must never change without a deliberate golden update.
gRegression8 :: [Check]
gRegression8 =
  [ ("regression8-qcas-head", take 8 qcasProgBytes
      == [0x28, 0x02, 0x03, 0x7D, 0x00, 0x20, 0x28, 0x7C])
  , ("regression8-qcas-len", length qcasProgBytes == 64)
  , ("regression8-bitmix-head", take 4 bitmixProgBytes
      == [0xF4, 0x03, 0x64, 0x7C])
  , ("regression8-qcas-exec", fmap (`readReg` 3)
      (runQcas8 qcasAddr (1, 2) (9, 10) (1, 2)) == Right 1)
  , ("regression8-bitmix-exec", fmap (`readReg` 3)
      (runBitmix8 0x8000000000000100 0x0808080808080808) == Right 2)
  , ("regression8-usesvc-exec", fmap (`readReg` 3)
      (runUseSvc8 [(2, tocSentinel8)]) == Right 42)
  , ("regression8-usesvc-toc", fmap (`readReg` 2)
      (runUseSvc8 [(2, tocSentinel8)]) == Right tocSentinel8)
  , ("regression8-full-head", B.unpack (B.take 24 fullReg8ABytes)
      == [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0]
        ++ replicate 8 0
        ++ [3, 0, 21, 0, 1, 0, 0, 0])
  , ("regression8-full-text-len", length full8AText == 124)
  , ("regression8-full-got", full8AGot
      == le64listR8 (dynOff8A "svcA") ++ replicate 8 0)
  , ("regression8-full-plt-len", length full8APlt == 16)
  , ("regression8-fullb-text-len", length full8BText == 44)
  ]
  where
    qcasProgBytes :: [Word8]
    qcasProgBytes = either (const []) progBytes
      (loadProc codeBase qcasKernel)
    bitmixProgBytes :: [Word8]
    bitmixProgBytes = either (const []) progBytes
      (loadProc codeBase bitmixKernel)
    fullReg8ABytes :: B.ByteString
    fullReg8ABytes = either (const B.empty) id fullObj8A
    fullReg8BBytes :: B.ByteString
    fullReg8BBytes = either (const B.empty) id fullObj8B
    full8AText :: [Word8]
    full8AText =
      either (const []) (pdoText . fst) (verifyPpc64DynObj fullReg8ABytes)
    full8AGot :: [Word8]
    full8AGot =
      either (const []) (pdoGot . fst) (verifyPpc64DynObj fullReg8ABytes)
    full8APlt :: [Word8]
    full8APlt =
      either (const []) (pdoPlt . fst) (verifyPpc64DynObj fullReg8ABytes)
    full8BText :: [Word8]
    full8BText =
      either (const []) (pdoText . fst) (verifyPpc64DynObj fullReg8BBytes)
    le64listR8 :: Int -> [Word8]
    le64listR8 v = [fromIntegral ((v `shiftR` (8 * k)) .&. 0xFF)
                  | k <- [0 :: Int .. 7]]

-- ---------------------------------------------------------------------------
-- Slice 9 encoder goldens.
-- ---------------------------------------------------------------------------

-- | Slice 9 byte-exact encoder goldens (hand-derived from the field
-- layout in Notes [PowerPC64 GOT PCREL34 large model],
-- [PowerPC64 VSX byte permute] and [PowerPC64 ELFv2 variadic save area]
-- in Ppc64BinaryEncode).
gEncode9 :: [Check]
gEncode9 =
  [ ("s9-plwa-tmpl", encRP (PPLWA_PC r3 "g")
      == Just (RK_PCREL34, "g", 0x06000000, 0x80600000))
  , ("s9-gotld-tmpl", encRP (PPLD_GOTPC r4 "g")
      == Just (RK_GOT_PCREL34, "g", 0x06000000, 0xE8800000))
  , ("s9-gotst-tmpl", encRP (PPSTD_GOTPC r5 "g")
      == Just (RK_GOT_PCREL34, "g", 0x06000000, 0xF8A00000))
  , ("s9-got-reloc", relocNumber RK_GOT_PCREL34 == 133
      && relocNumber RK_PCREL34 == 132)
  , ("s9-xxperm", encB (PXXPERM (VReg 10) (VReg 11) (VReg 12))
      == Just [0x90, 0x61, 0x4B, 0xF1])
  , ("s9-xxperm-hi", encB (PXXPERM (VReg 33) (VReg 34) (VReg 35))
      == Just [0x92, 0x1F, 0x22, 0xF0])
  , ("s9-stdu", encB (PSTDU r3 (-16) r1)
      == Just [0xF1, 0xFF, 0x61, 0xF8])
  , ("s9-len-prefixed", instrLen (PPLWA_PC r3 "g") == 8
      && instrLen (PPLD_GOTPC r3 "g") == 8
      && instrLen (PPSTD_GOTPC r3 "g") == 8)
  , ("s9-len-s9", all (== 4)
      [ instrLen (PXXPERM (VReg 0) (VReg 1) (VReg 2))
      , instrLen (PSTDU r3 (-16) r1) ])
  , ("s9-var-len", length (variadicSaveArea 96) == 9)
  , ("s9-var-shape", case variadicSaveArea 96 of
      (PSTDU r d b : PSTD r3' o _ : _) ->
        r == r1 && d == -96 && b == r1 && r3' == r3 && o == 8
      _ -> False)
  , ("s9-var-bad-frame", variadicSaveArea 64 == []
      && variadicSaveArea 0 == [] && variadicSaveArea 100 == [])
  , ("s9-decode-plwa",
      decodeAt (Map.fromList (pw8 0x06000000 0x80600100)) codeBase
        == Right (MPldWaPc 3 0x100))
  , ("s9-decode-gotld",
      decodeAt (Map.fromList (pw8 0x06000000 0xE8800100)) codeBase
        == Right (MPldPc 4 0x100))
  , ("s9-decode-gotst",
      decodeAt (Map.fromList (pw8 0x06000000 0xF8A00100)) codeBase
        == Right (MPstPc 5 0x100))
  , ("s9-decode-xxperm",
      decodeAt (Map.fromList (w8 0xF14B6190)) codeBase
        == Right (MXxperm 10 11 12))
  , ("s9-decode-stdu",
      decodeAt (Map.fromList (w8 0xF861FFF1)) codeBase
        == Right (MStdu 3 1 (-16)))
  ]
  where
    -- | Little-endian bytes of a hand-crafted word at 'codeBase'.
    w8 :: Word32 -> [(Word64, Word8)]
    w8 w =
      [ (codeBase + fromIntegral k,
         fromIntegral ((w `shiftR` (8 * k)) .&. 0xFF))
      | k <- [0 .. 3 :: Int] ]
    -- | Little-endian bytes of a hand-crafted prefixed pair.
    pw8 :: Word32 -> Word32 -> [(Word64, Word8)]
    pw8 pref suff =
      w8 pref ++
      [ (codeBase + 4 + fromIntegral k,
         fromIntegral ((suff `shiftR` (8 * k)) .&. 0xFF))
      | k <- [0 .. 3 :: Int] ]

-- ---------------------------------------------------------------------------
-- Slice 9 differential large-model GOT checks.
-- ---------------------------------------------------------------------------

-- | Slice 9 differential GOT checks: @plwa@ sign extension both ways,
-- the GOT-slot load and its agreement with the direct PC-relative
-- load, the GOT-slot store memory pin, and the thread-pointer plus GOT
-- composition.
gGot9 :: [Check]
gGot9 =
  [ ("s9-plwa-neg", fmap (`readReg` 3) (runPlwa9 0x00000000FFFFFFFF)
      == Right 0xFFFFFFFFFFFFFFFF)
  , ("s9-plwa-pos", fmap (`readReg` 3) (runPlwa9 0x000000007FFFFFFF)
      == Right 0x000000007FFFFFFF)
  , ("s9-gotld", fmap (`readReg` 3) (runGotLd9 gotVal9)
      == Right gotVal9)
  , ("s9-gotld-agrees", fmap (`readReg` 3) (runGotLd9 gotVal9)
      == fmap (`readReg` 3) (runGotDirect9 gotVal9))
  , ("s9-gotst", fmap (`readMem64` slot9) (runGotSt9 gotVal9)
      == Right gotVal9)
  , ("s9-tlsgot", fmap (`readReg` 3) runTlsGot9
      == Right (tpBase9 + 0x100 + 7))
  ]
  where
    gotVal9 :: Word64
    gotVal9 = 0x1122334455667788

-- ---------------------------------------------------------------------------
-- Slice 9 differential VSX permute checks.
-- ---------------------------------------------------------------------------

-- | Slice 9 differential permute checks: the identity selector copies,
-- the zero selector splats the low byte, the reverse selector mirrors,
-- and 16-byte traffic works at the top of the @DQ@ range.
gVsxPerm9 :: [Check]
gVsxPerm9 =
  [ ("s9-perm-ident", fmap (permAt9 buf9) (runPerm9 src9 ident9)
      == Right src9)
  , ("s9-perm-splat", fmap (permAt9 buf9) (runPerm9 src9 (0, 0))
      == Right (0x0101010101010101, 0x0101010101010101))
  , ("s9-perm-reverse", fmap (permAt9 buf9) (runPerm9 src9 rev9)
      == Right (0x090A0B0C0D0E0F10, 0x0102030405060708))
  , ("s9-lxvmax", fmap (\cpu -> readMem128 cpu 0xA000) (runLxvMax9 src9)
      == Right src9)
  , ("s9-lxv-unaligned",
      (do prog <- loadProc codeBase [PLabel "u9", PLXV (VReg 0) 0 r5, PBLR]
          e <- maybe (Left "ppc64-check: no u9 entry") Right
            (entryAddr prog "u9")
          runProcFMem prog e [(5, 0x9001)] [] [] stackPtr 2000000)
        `failsWith` "unaligned VSX")
  ]
  where
    src9 :: (Word64, Word64)
    src9 = (0x0807060504030201, 0x100F0E0D0C0B0A09)
    ident9 :: (Word64, Word64)
    ident9 = (0x0706050403020100, 0x0F0E0D0C0B0A0908)
    rev9 :: (Word64, Word64)
    rev9 = (0x08090A0B0C0D0E0F, 0x0001020304050607)
    permAt9 :: Word64 -> Cpu -> (Word64, Word64)
    permAt9 a cpu = readMem128 cpu (a + 32)

-- ---------------------------------------------------------------------------
-- Slice 9 differential variadic save-area checks.
-- ---------------------------------------------------------------------------

-- | Slice 9 variadic save-area checks: the @stdu@ updates @%r1@, the
-- backchain word holds the old stack pointer, and @%r3@..@%r10@ land
-- at the ABI save offsets above it.
gVariadic9 :: [Check]
gVariadic9 =
  [ ("s9-var-sp", fmap (`readReg` 1) runVar9 == Right (stackPtr - 96))
  , ("s9-var-backchain", fmap (`readMem64` (stackPtr - 96)) runVar9
      == Right stackPtr)
  , ("s9-var-r3", fmap (`readMem64` (stackPtr - 88)) runVar9 == Right 0x31)
  , ("s9-var-r4", fmap (`readMem64` (stackPtr - 80)) runVar9 == Right 0x32)
  , ("s9-var-r5", fmap (`readMem64` (stackPtr - 72)) runVar9 == Right 0x33)
  , ("s9-var-r6", fmap (`readMem64` (stackPtr - 64)) runVar9 == Right 0x34)
  , ("s9-var-r7", fmap (`readMem64` (stackPtr - 56)) runVar9 == Right 0x35)
  , ("s9-var-r8", fmap (`readMem64` (stackPtr - 48)) runVar9 == Right 0x36)
  , ("s9-var-r9", fmap (`readMem64` (stackPtr - 40)) runVar9 == Right 0x37)
  , ("s9-var-r10", fmap (`readMem64` (stackPtr - 32)) runVar9 == Right 0x38)
  ]
  where
    runVar9 :: Either String Cpu
    runVar9 = runVariadic9 [0x31 .. 0x38]

-- ---------------------------------------------------------------------------
-- Slice 9 cross-DSO link checks.
-- ---------------------------------------------------------------------------

-- | Slice 9 cross-DSO checks: the consumer's GOT-indirect call reaches
-- the provider's service across two DSO edges (@%r3@, @%r2@ and @%r1@
-- pins), agrees with the middle forwarder and the intra-DSO call, and
-- all three images round-trip with exact symbols, @st_other@ bytes,
-- relocations, @.got@ bytes and @.plt@ shapes
-- (See Note [PowerPC64 dynamic shared objects] in Ppc64Elf64Writer).
gDyn9 :: [Check]
gDyn9 =
  [ ("s9-link-usesvc", fmap (`readReg` 3) (runUseSvc9 [(2, tocSentinel9)])
      == Right 42)
  , ("s9-link-toc-kept", fmap (`readReg` 2) (runUseSvc9 [(2, tocSentinel9)])
      == Right tocSentinel9)
  , ("s9-link-sp", fmap (`readReg` 1) (runUseSvc9 [(2, tocSentinel9)])
      == Right stackPtr)
  , ("s9-link-fwd", fmap (`readReg` 3) (runFwd9 [(2, tocSentinel9)])
      == Right 42)
  , ("s9-link-agrees", fmap (`readReg` 3) (runUseSvc9 [(2, tocSentinel9)])
      == fmap (`readReg` 3) (runFwd9 [(2, tocSentinel9)]))
  , ("s9-link-callsvc", fmap (`readReg` 3) (runSvc9 "callSvc9P" [])
      == Right 42)
  , ("s9-dyn-syms", fmap (pdoSyms . fst)
      (verifyPpc64DynObj full9ABytes)
      == Right [(n, fromIntegral o) | (n, o, _) <- dynExts9A])
  , ("s9-dyn-others", fmap snd
      (verifyPpc64DynObj full9ABytes)
      == Right [(n, if n == "svc9" then 0x60 else 0x00)
               | (n, _, _) <- dynExts9A])
  , ("s9-dyn-relas", fmap (pdoRelas . fst)
      (verifyPpc64DynObj full9ABytes)
      == Right [ DynRela 0 RK_RELATIVE ""
                   (fromIntegral (dynOff9A "svc9"))
               , DynRela 8 RK_JMP_SLOT "svc9" 0 ])
  , ("s9-dyn-got", fmap (pdoGot . fst)
      (verifyPpc64DynObj full9ABytes)
      == Right (replicate 16 0))
  , ("s9-dyn-plt-len", fmap (length . pdoPlt . fst)
      (verifyPpc64DynObj full9ABytes) == Right 16)
  , ("s9-dyn-text-len", fmap (length . pdoText . fst)
      (verifyPpc64DynObj full9ABytes) == Right 40)
  , ("s9-dynb-syms", fmap (pdoSyms . fst)
      (verifyPpc64DynObj full9BBytes)
      == Right [("fwd9", 0)])
  , ("s9-dynb-imports", fmap (pdoImports . fst)
      (verifyPpc64DynObj full9BBytes) == Right ["svc9"])
  , ("s9-dynb-relas", fmap (pdoRelas . fst)
      (verifyPpc64DynObj full9BBytes)
      == Right [DynRela 0 RK_JMP_SLOT "svc9" 0])
  , ("s9-dynb-text-len", fmap (length . pdoText . fst)
      (verifyPpc64DynObj full9BBytes) == Right 32)
  , ("s9-dync-syms", fmap (pdoSyms . fst)
      (verifyPpc64DynObj full9CBytes)
      == Right [("useSvc9", 0)])
  , ("s9-dync-imports", fmap (pdoImports . fst)
      (verifyPpc64DynObj full9CBytes) == Right ["fwd9"])
  , ("s9-dync-relas", fmap (pdoRelas . fst)
      (verifyPpc64DynObj full9CBytes)
      == Right [DynRela 0 RK_JMP_SLOT "fwd9" 0])
  , ("s9-dync-text-len", fmap (length . pdoText . fst)
      (verifyPpc64DynObj full9CBytes) == Right 52)
  , ("s9-dyn-emit-twice", emitAgain9A == fullObj9A)
  , ("s9-dynb-emit-twice", emitAgain9B == fullObj9B)
  , ("s9-dync-emit-twice", emitAgain9C == fullObj9C)
  ]
  where
    full9ABytes :: B.ByteString
    full9ABytes = either (const B.empty) id fullObj9A
    full9BBytes :: B.ByteString
    full9BBytes = either (const B.empty) id fullObj9B
    full9CBytes :: B.ByteString
    full9CBytes = either (const B.empty) id fullObj9C
    -- | The emitter is a pure function: a second evaluation agrees.
    emitAgain9A :: Either String B.ByteString
    emitAgain9A =
      emitPpc64DynObj dynFuncs9A gotSpecs9A pltSyms9A exports9A imports9A
    emitAgain9B :: Either String B.ByteString
    emitAgain9B =
      emitPpc64DynObj dynFuncs9B gotSpecs9B pltSyms9B exports9B imports9B
    emitAgain9C :: Either String B.ByteString
    emitAgain9C =
      emitPpc64DynObj dynFuncs9C gotSpecs9C pltSyms9C exports9C imports9C

-- ---------------------------------------------------------------------------
-- Slice 9 refusal tests.
-- ---------------------------------------------------------------------------

-- | Slice 9 refusal tests: every malformed Slice 9 input fails closed.
-- The 64-byte containment contract is covered twice: a @plwa@ pair at
-- @60 mod 64@ fails at decode time, and a GOT pair at @60 mod 64@
-- fails at link time.
gNeg9 :: [Check]
gNeg9 =
  [ ("s9-neg-64b-cross",
      decodeAt (Map.fromList
        [(codeBase + 60 + fromIntegral k, b)
        | (k, b) <- zip [0 .. 7 :: Int]
            [0x00, 0x00, 0x00, 0x06, 0x00, 0x00, 0x60, 0x80]])
        (codeBase + 60) `failsWith` "crosses 64B")
  , ("s9-neg-got-64b-cross",
      loadProcFull codeBase 0 [("slot", slot9)]
        ([PLabel "m9"] ++ replicate 15 (PLI r0 0)
          ++ [PPLD_GOTPC r3 "slot", PBLR])
        `failsWith` "crosses 64B")
  , ("s9-neg-got-single",
      resolveReloc RK_GOT_PCREL34 0 0 4
        `failsWith` "prefixed template pair")
  , ("s9-neg-r-bit",
      resolvePrefReloc 0x04000000 0xE8800000 0x10000 0x10200
        `failsWith` "R bit")
  , ("s9-neg-ra",
      resolvePrefReloc 0x06000000 0xE8810000 0x10000 0x10200
        `failsWith` "nonzero RA")
  , ("s9-neg-truncated",
      decodeAt (Map.fromList (take 4 (pw9 0x06000000 0xE8800000))) codeBase
        `failsWith` "truncated prefixed")
  , ("s9-neg-range",
      resolvePrefReloc 0x06000000 0xE8800000 0 0x800000000
        `failsWith` "out of range")
  , ("s9-neg-xxperm-reg",
      encodeInstr (PXXPERM (VReg 64) (VReg 1) (VReg 2)) == Nothing)
  , ("s9-neg-stdu-ra0",
      encodeInstr (PSTDU r3 (-16) r0) == Nothing)
  , ("s9-neg-stdu-misaligned",
      encodeInstr (PSTDU r3 2 r1) == Nothing)
  , ("s9-neg-stdu-xo",
      decodeAt (Map.fromList (w9 0xF861FFF2)) codeBase
        `failsWith` "unknown XO")
  , ("s9-neg-stdu-decode-ra0",
      decodeAt (Map.fromList (w9 0xF860FFF1)) codeBase
        `failsWith` "RA=0")
  , ("s9-neg-lxv-unaligned",
      (do prog <- loadProc codeBase [PLabel "u9", PLXV (VReg 0) 0 r5, PBLR]
          e <- maybe (Left "ppc64-check: no u9 entry") Right
            (entryAddr prog "u9")
          runProcFMem prog e [(5, 0x9001)] [] [] stackPtr 2000000)
        `failsWith` "unaligned VSX")
  , ("s9-neg-xdso3-unbound",
      loadDyn39 ["svc9"] ["ghost"] `failsWith` "unresolved import")
  , ("s9-neg-full9a-magic",
      verifyPpc64DynObj (patchByte fullNeg9ABytes 0 0)
        `failsWith` "magic")
  , ("s9-neg-full9a-shnum",
      verifyPpc64DynObj (patchByte fullNeg9ABytes 60 7)
        `failsWith` "shnum")
  ]
  where
    fullNeg9ABytes :: B.ByteString
    fullNeg9ABytes = either (const B.empty) id fullObj9A
    -- | Little-endian bytes of a hand-crafted word at 'codeBase'.
    w9 :: Word32 -> [(Word64, Word8)]
    w9 w =
      [ (codeBase + fromIntegral k,
         fromIntegral ((w `shiftR` (8 * k)) .&. 0xFF))
      | k <- [0 .. 3 :: Int] ]
    -- | Little-endian bytes of a hand-crafted prefixed pair.
    pw9 :: Word32 -> Word32 -> [(Word64, Word8)]
    pw9 pref suff =
      w9 pref ++
      [ (codeBase + 4 + fromIntegral k,
         fromIntegral ((suff `shiftR` (8 * k)) .&. 0xFF))
      | k <- [0 .. 3 :: Int] ]
    -- | Load the provider\/middle\/consumer triple with the given bindings.
    loadDyn39 :: [String] -> [String] -> Either String Prog
    loadDyn39 bindsB bindsC = do
      layA <- dynLayout9A
      layB <- dynLayout9B
      layC <- dynLayout9C
      loadProcDyn3 dynBase9A layA dynBase9B layB dynBase9C layC
        bindsB bindsC

-- ---------------------------------------------------------------------------
-- Slice 9 regression pins.
-- ---------------------------------------------------------------------------

-- | Slice 9 regression pins: large-model kernel bytes and execution,
-- the variadic save, the two-edge cross-DSO call and Dyn9A\/B\/C image
-- pins. These bytes must never change without a deliberate golden update.
gRegression9 :: [Check]
gRegression9 =
  [ ("regression9-plwa-head", take 8 plwaProgBytes
      == [0xFF, 0xFF, 0x0F, 0x06, 0x10, 0xC3, 0x60, 0x80])
  , ("regression9-plwa-exec", fmap (`readReg` 3)
      (runPlwa9 0x00000000FFFFFFFF) == Right 0xFFFFFFFFFFFFFFFF)
  , ("regression9-var-exec", fmap (`readReg` 1)
      (runVariadic9 [1 .. 8]) == Right (stackPtr - 96))
  , ("regression9-usesvc-exec", fmap (`readReg` 3)
      (runUseSvc9 [(2, tocSentinel9)]) == Right 42)
  , ("regression9-usesvc-toc", fmap (`readReg` 2)
      (runUseSvc9 [(2, tocSentinel9)]) == Right tocSentinel9)
  , ("regression9-perm-exec", fmap (\cpu -> readMem128 cpu (buf9 + 32))
      (runPerm9 (0x0807060504030201, 0x100F0E0D0C0B0A09)
        (0x0706050403020100, 0x0F0E0D0C0B0A0908))
      == Right (0x0807060504030201, 0x100F0E0D0C0B0A09))
  , ("regression9-full-head", B.unpack (B.take 24 fullReg9ABytes)
      == [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0]
        ++ replicate 8 0
        ++ [3, 0, 21, 0, 1, 0, 0, 0])
  , ("regression9-full-text-len", length full9AText == 40)
  , ("regression9-full-got", full9AGot == replicate 16 0)
  , ("regression9-fullb-text-len", length full9BText == 32)
  , ("regression9-fullc-text-len", length full9CText == 52)
  ]
  where
    plwaProgBytes :: [Word8]
    plwaProgBytes = either (const []) progBytes
      (loadProcFull codeBase 0 [("cell", cell9)] plwaKernel9)
    fullReg9ABytes :: B.ByteString
    fullReg9ABytes = either (const B.empty) id fullObj9A
    fullReg9BBytes :: B.ByteString
    fullReg9BBytes = either (const B.empty) id fullObj9B
    fullReg9CBytes :: B.ByteString
    fullReg9CBytes = either (const B.empty) id fullObj9C
    full9AText :: [Word8]
    full9AText =
      either (const []) (pdoText . fst) (verifyPpc64DynObj fullReg9ABytes)
    full9AGot :: [Word8]
    full9AGot =
      either (const []) (pdoGot . fst) (verifyPpc64DynObj fullReg9ABytes)
    full9BText :: [Word8]
    full9BText =
      either (const []) (pdoText . fst) (verifyPpc64DynObj fullReg9BBytes)
    full9CText :: [Word8]
    full9CText =
      either (const []) (pdoText . fst) (verifyPpc64DynObj fullReg9CBytes)

-- ---------------------------------------------------------------------------
-- Slice 10 kernels: ELFv2 tail-call sibcalls, stack probes, STG pins.
-- ---------------------------------------------------------------------------

-- | Slice 10 self-sibcall iteration count: 15,000 countdown steps,
-- strictly above the 10,000-iteration work-order floor while fitting
-- the signed @PLI@ immediate.
stgIters10 :: Int
stgIters10 = 15000

-- | Slice 10 mutual-sibcall iteration count: the even\/odd ping-pong
-- pair decrements once per edge, 10,000 edges total.
ppIters10 :: Int
ppIters10 = 10000

-- | Slice 10 pinned STG register presets: @Hp@, @Sp@ and @BaseReg@
-- values every sibcall edge must preserve.
hpVal10, spVal10, baseVal10 :: Word64
hpVal10 = 0x1111111111111111
spVal10 = 0x2222222222222222
baseVal10 = 0x3333333333333333

-- | STG entry: a 32-byte ELFv2 frame around a @BL@ to the tail loop,
-- presetting the counter, the zero comparator, the decrement unit and
-- the TOC base. The pinned @Hp@\/@Sp@\/@BaseReg@ values ride the
-- caller register file untouched.
stgMainKernel10 :: [PpcInstr]
stgMainKernel10 =
  [ PLabel "stgMain10"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PSTD r2 24 r1
  , PLI r3 stgIters10
  , PLI r4 0
  , PLI r11 1
  , PBL "stgLoop10"
  , PLD r2 24 r1
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | STG tail loop: a 32-byte ELFv2 frame per iteration, an @R1 == 0@
-- exit test, a decrement, a full frame tear-down and a link-less @B@
-- self-sibcall that keeps the caller's @LR@. The stack height stays at
-- one transient frame no matter how many iterations run
-- (See Note [PowerPC64 ELFv2 tail-call sibcalls] in
-- Ppc64BinaryEncode).
stgLoopKernel10 :: [PpcInstr]
stgLoopKernel10 =
  [ PLabel "stgLoop10"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PCMPD 0 r3 r4
  , PBC 12 2 "stgDone10"
  , PSUBF r3 r11 r3
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PB "stgLoop10"
  , PLabel "stgDone10"
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Run the STG self-sibcall loop with span tracking: returns the final
-- CPU, the @%r1@ low-water mark and the executed step count.
runStgLoop10 :: Either String (Cpu, Word64, Int)
runStgLoop10 = do
  prog <- loadProc codeBase (stgMainKernel10 ++ stgLoopKernel10)
  e <- maybe (Left "ppc64-check: no stgMain10 entry") Right
    (entryAddr prog "stgMain10")
  runProcFMemSpan prog e
    [(2, tocBase), (29, hpVal10), (30, spVal10), (31, baseVal10)]
    [] [] stackPtr 2000000

-- | Ping-pong entry: like 'stgMainKernel10' with the mutual-sibcall
-- count and a @BL@ to the even edge.
ppMainKernel10 :: [PpcInstr]
ppMainKernel10 =
  [ PLabel "ppMain10"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PSTD r2 24 r1
  , PLI r3 ppIters10
  , PLI r4 0
  , PLI r11 1
  , PBL "ppEven10"
  , PLD r2 24 r1
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Ping-pong sibcall pair: each edge frames, tests @R1 == 0@,
-- decrements, tears down and sibcalls the other edge with @B@. Both
-- taken exit tests leave the edge frame live, so the shared
-- @ppDone10@ exit tears it down exactly like @stgDone10@ before
-- returning directly to the entry's caller through the preserved
-- @LR@. A frameless shared exit would leak one frame here and only
-- recover by accident through slot aliasing.
ppEvenKernel10, ppOddKernel10, ppDoneKernel10 :: [PpcInstr]
ppEvenKernel10 =
  [ PLabel "ppEven10"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PCMPD 0 r3 r4
  , PBC 12 2 "ppDone10"
  , PSUBF r3 r11 r3
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PB "ppOdd10"
  ]
ppOddKernel10 =
  [ PLabel "ppOdd10"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PCMPD 0 r3 r4
  , PBC 12 2 "ppDone10"
  , PSUBF r3 r11 r3
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PB "ppEven10"
  ]
ppDoneKernel10 =
  [ PLabel "ppDone10"
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Run the mutual-sibcall ping-pong with span tracking.
runPp10 :: Either String (Cpu, Word64, Int)
runPp10 = do
  prog <- loadProc codeBase
    (ppMainKernel10 ++ ppEvenKernel10 ++ ppOddKernel10 ++ ppDoneKernel10)
  e <- maybe (Left "ppc64-check: no ppMain10 entry") Right
    (entryAddr prog "ppMain10")
  runProcFMemSpan prog e
    [(2, tocBase), (29, hpVal10), (30, spVal10), (31, baseVal10)]
    [] [] stackPtr 2000000

-- | The pinned STG callee-save contract: @%r29@\/@%r30@\/@%r31@ still
-- hold the @Hp@\/@Sp@\/@BaseReg@ presets. A sibcall edge that clobbers
-- @BaseReg@ or @Sp@ fails closed here.
checkStgPinned10 :: Cpu -> Either String ()
checkStgPinned10 cpu =
  if readReg cpu 29 == hpVal10
    && readReg cpu 30 == spVal10
    && readReg cpu 31 == baseVal10
    then Right ()
    else Left
      "ppc64: pinned STG register clobbered across sibcall (Hp/Sp/BaseReg)"

-- | Sibcall edge that clobbers the pinned @Sp@ (@%r30@) before the @B@:
-- the 'checkStgPinned10' refusal target.
clobberKernel10, clobberTgtKernel10 :: [PpcInstr]
clobberKernel10 =
  [ PLabel "clob10"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PLI r30 0
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PB "clobTgt10"
  ]
clobberTgtKernel10 = [PLabel "clobTgt10", PBLR]

-- | Run the clobbering edge with the pinned presets in place.
runClobber10 :: Either String Cpu
runClobber10 = do
  prog <- loadProc codeBase (clobberKernel10 ++ clobberTgtKernel10)
  e <- maybe (Left "ppc64-check: no clob10 entry") Right
    (entryAddr prog "clob10")
  runProc prog e
    [(2, tocBase), (29, hpVal10), (30, spVal10), (31, baseVal10)]
    stackPtr 2000000

-- | Slice 10 unrolled probe touches for a three-page frame: one @LD@
-- per 4096-byte page. The 'length' pin below guards the total
-- left-biased fallback: a contract break here is a loud empty kernel,
-- never a silent pass.
probeTouches10 :: [PpcInstr]
probeTouches10 = case stackProbeSeq r1 12288 4096 of
  Right is -> is
  Left _ -> []

-- | Slice 10 probe leaf: the touches plus a frameless return.
probeKernel10 :: [PpcInstr]
probeKernel10 = [PLabel "probe10"] ++ probeTouches10 ++ [PBLR]

-- | Run the probe leaf: every page touch must execute cleanly with
-- @%r1@ unchanged.
runProbe10 :: Either String Cpu
runProbe10 = do
  prog <- loadProc codeBase probeKernel10
  e <- maybe (Left "ppc64-check: no probe10 entry") Right
    (entryAddr prog "probe10")
  runProc prog e [(2, tocBase)] stackPtr 2000000

-- | Slice 10 stack-limit check: an ordinary signed @CMPD@ of @%r1@
-- against the limit in @%r4@ with a @BC@ to the overflow path; @%r3@
-- reports @1@ when the stack is above the limit and @0@ on overflow.
limitKernel10 :: [PpcInstr]
limitKernel10 =
  [ PLabel "lim10"
  , PCMPD 0 r1 r4
  , PBC 12 0 "limFail10"
  , PLI r3 1
  , PBLR
  , PLabel "limFail10"
  , PLI r3 0
  , PBLR
  ]

-- | Run the limit check with @%r4@ preset to @limit@.
runLimit10 :: Word64 -> Either String Cpu
runLimit10 limit = do
  prog <- loadProc codeBase limitKernel10
  e <- maybe (Left "ppc64-check: no lim10 entry") Right
    (entryAddr prog "lim10")
  runProc prog e [(4, limit)] stackPtr 2000000

-- ---------------------------------------------------------------------------
-- Slice 10 encoder checks.
-- ---------------------------------------------------------------------------

-- | Slice 10 encoder checks: sibcall range boundaries and
-- @R_PPC64_REL24@ agreement, TOC-domain consistency over the
-- @.localentry 0@\/@8@ bytes, frame tear-down, probe steps and shapes,
-- and the GHC STG pinned multi-register mapping.
gEncode10 :: [Check]
gEncode10 =
  [ ("s10-range-ok", checkSibcallRange 0x10000 0x10004 == Right ())
  , ("s10-range-max-pos",
      checkSibcallRange 0x10000 (0x10000 + 0x1FFFFFC) == Right ())
  , ("s10-range-max-neg",
      checkSibcallRange 0x2000000 0 == Right ())
  , ("s10-range-agrees-ok",
      isRight (resolveReloc RK_REL24 (18 `shiftL` 26) 0x10000
        (0x10000 + 0x1FFFFFC))
        && checkSibcallRange 0x10000 (0x10000 + 0x1FFFFFC) == Right ())
  , ("s10-toc-same88", checkSibcallToc 8 8 True False == Right ())
  , ("s10-toc-same00", checkSibcallToc 0 0 True False == Right ())
  , ("s10-toc-same08", checkSibcallToc 0 8 True False == Right ())
  , ("s10-toc-stub", checkSibcallToc 8 8 False True == Right ())
  , ("s10-toc-stub00", checkSibcallToc 0 0 False True == Right ())
  , ("s10-frame-ok", checkTailFrameEmpty stackPtr stackPtr == Right ())
  , ("s10-step-page", checkStackProbeStep 4096 == Right ())
  , ("s10-step-one", checkStackProbeStep 1 == Right ())
  , ("s10-seq-shape", stackProbeSeq r1 12288 4096
      == Right [PLD r0 0 r1, PLD r0 (-4096) r1, PLD r0 (-8192) r1])
  , ("s10-seq-single", stackProbeSeq r1 4096 4096
      == Right [PLD r0 0 r1])
  , ("s10-page-size", stackProbePage == 4096)
  , ("s10-stg-hp", stgGpr StgHp == Just 29)
  , ("s10-stg-sp", stgGpr StgSp == Just 30)
  , ("s10-stg-base", stgGpr StgBase == Just 31)
  , ("s10-stg-r16", all (\n -> stgGpr (StgR n) == Just (n + 2)) [1 .. 6])
  , ("s10-stg-f14", all (\n -> stgFpr (StgF n) == Just (n + 13)) [1 .. 4])
  , ("s10-stg-class",
      stgRegClass StgHp == Just StgPinned
        && stgRegClass StgSp == Just StgPinned
        && stgRegClass StgBase == Just StgPinned
        && stgRegClass (StgR 1) == Just StgVolatileArg
        && stgRegClass (StgR 6) == Just StgVolatileArg
        && stgRegClass (StgF 1) == Just StgPinned
        && stgRegClass (StgF 4) == Just StgPinned)
  , ("s10-stg-pinned", stgPinnedGprs == [29, 30, 31]
      && stgPinnedFprs == [14, 15, 16, 17])
  , ("s10-stg-unpinned",
      stgGpr (StgR 0) == Nothing
        && stgGpr (StgR 7) == Nothing
        && stgFpr (StgF 0) == Nothing
        && stgFpr (StgF 5) == Nothing
        && stgGpr (StgF 1) == Nothing
        && stgFpr (StgR 1) == Nothing
        && stgFpr StgHp == Nothing
        && stgRegClass (StgR 0) == Nothing
        && stgRegClass (StgR 7) == Nothing
        && stgRegClass (StgF 0) == Nothing
        && stgRegClass (StgF 5) == Nothing)
  ]

-- ---------------------------------------------------------------------------
-- Slice 10 differential sibcall checks.
-- ---------------------------------------------------------------------------

-- | Slice 10 differential sibcall checks: the 15,000-iteration
-- self-sibcall countdown and the 10,000-edge mutual-sibcall ping-pong
-- both return the exact result with @%r1@ restored, a two-frame
-- low-water mark (the entry frame plus one transient edge frame:
-- bounded stack height over the whole run), @%r2@ TOC preservation and
-- the pinned @Hp@\/@Sp@\/@BaseReg@ contract intact.
gSibcall10 :: [Check]
gSibcall10 =
  [ ("s10-loop-result", fmap (\(cpu, _, _) -> readReg cpu 3) runStgLoop10
      == Right 0)
  , ("s10-loop-sp", fmap (\(cpu, _, _) -> readReg cpu 1) runStgLoop10
      == Right stackPtr)
  , ("s10-loop-low", fmap (\(_, lo, _) -> lo) runStgLoop10
      == Right (stackPtr - 64))
  , ("s10-loop-steps", fmap (\(_, _, n) -> n >= 10 * stgIters10) runStgLoop10
      == Right True)
  , ("s10-loop-r2", fmap (\(cpu, _, _) -> readReg cpu 2) runStgLoop10
      == Right tocBase)
  , ("s10-loop-pinned", (runStgLoop10 >>= (\(cpu, _, _) -> checkStgPinned10 cpu))
      == Right ())
  , ("s10-pp-result", fmap (\(cpu, _, _) -> readReg cpu 3) runPp10
      == Right 0)
  , ("s10-pp-sp", fmap (\(cpu, _, _) -> readReg cpu 1) runPp10
      == Right stackPtr)
  , ("s10-pp-low", fmap (\(_, lo, _) -> lo) runPp10
      == Right (stackPtr - 64))
  , ("s10-pp-steps", fmap (\(_, _, n) -> n >= 10 * ppIters10) runPp10
      == Right True)
  , ("s10-pp-r2", fmap (\(cpu, _, _) -> readReg cpu 2) runPp10
      == Right tocBase)
  , ("s10-pp-pinned", (runPp10 >>= (\(cpu, _, _) -> checkStgPinned10 cpu))
      == Right ())
  ]

-- ---------------------------------------------------------------------------
-- Slice 10 differential stack-probe checks.
-- ---------------------------------------------------------------------------

-- | Slice 10 differential probe checks: the three-page touch sequence
-- executes cleanly with @%r1@ unchanged, and the signed limit check
-- reports @1@ above the limit and @0@ on overflow.
gProbe10 :: [Check]
gProbe10 =
  [ ("s10-probe-ok", fmap (`readReg` 1) runProbe10 == Right stackPtr)
  , ("s10-probe-touches", length probeTouches10 == 3)
  , ("s10-limit-ok", fmap (`readReg` 3) (runLimit10 (stackPtr - 0x1000))
      == Right 1)
  , ("s10-limit-fail", fmap (`readReg` 3) (runLimit10 (stackPtr + 0x1000))
      == Right 0)
  ]

-- ---------------------------------------------------------------------------
-- Slice 10 refusal tests.
-- ---------------------------------------------------------------------------

-- | Slice 10 refusal tests: every malformed Slice 10 input fails
-- closed. The five work-order negatives are covered first: a cross-TOC
-- sibcall without a stub, a non-empty frame left at a @B@ tail exit, a
-- clobbered pinned @Sp@, an out-of-range 26-bit displacement, and a
-- probe step above the page size.
gNeg10 :: [Check]
gNeg10 =
  [ ("s10-neg-toc-domain",
      checkSibcallToc 8 8 False False `failsWith` "without stub")
  , ("s10-neg-toc-mixed",
      checkSibcallToc 0 8 False False `failsWith` "without stub")
  , ("s10-neg-frame",
      checkTailFrameEmpty stackPtr (stackPtr - 32)
        `failsWith` "non-empty frame")
  , ("s10-neg-pinned",
      (runClobber10 >>= checkStgPinned10) `failsWith` "clobbered")
  , ("s10-neg-range",
      checkSibcallRange 0x10000 (0x10000 + 0x2000000)
        `failsWith` "out of range")
  , ("s10-neg-range-neg",
      checkSibcallRange 0x2000004 0 `failsWith` "out of range")
  , ("s10-neg-misaligned",
      checkSibcallRange 0x10000 0x10002 `failsWith` "word-aligned")
  , ("s10-neg-probe-step",
      checkStackProbeStep 8192 `failsWith` "page size")
  , ("s10-neg-probe-zero",
      checkStackProbeStep 0 `failsWith` "positive")
  , ("s10-neg-probe-frame0",
      stackProbeSeq r1 0 4096 `failsWith` "empty")
  , ("s10-neg-probe-unaligned",
      stackProbeSeq r1 100 4096 `failsWith` "16-aligned")
  , ("s10-neg-bad-le",
      checkSibcallToc 4 8 True False `failsWith` "localentry")
  , ("s10-neg-rel24-agrees",
      resolveReloc RK_REL24 (18 `shiftL` 26) 0x10000 (0x10000 + 0x2000000)
        `failsWith` "out of range")
  ]

-- ---------------------------------------------------------------------------
-- Slice 10 regression pins.
-- ---------------------------------------------------------------------------

-- | Slice 10 regression pins: sibcall kernel bytes and execution, the
-- span proofs, the probe bytes and the STG mapping. These bytes and
-- counts must never change without a deliberate golden update.
gRegression10 :: [Check]
gRegression10 =
  [ ("regression10-loop-head", take 4 loopProgBytes10
      == [0xA6, 0x02, 0x08, 0x7C])
  , ("regression10-loop-exec", fmap (\(cpu, _, _) -> readReg cpu 3)
      runStgLoop10 == Right 0)
  , ("regression10-loop-span",
      fmap (\(cpu, lo, _) -> (readReg cpu 1, lo)) runStgLoop10
        == Right (stackPtr, stackPtr - 64))
  , ("regression10-loop-steps", fmap (\(_, _, n) -> n) runStgLoop10
      == Right 150022)
  , ("regression10-pp-exec", fmap (\(cpu, _, _) -> readReg cpu 3) runPp10
      == Right 0)
  , ("regression10-pp-span",
      fmap (\(cpu, lo, _) -> (readReg cpu 1, lo)) runPp10
        == Right (stackPtr, stackPtr - 64))
  , ("regression10-pp-steps", fmap (\(_, _, n) -> n) runPp10
      == Right 100022)
  , ("regression10-probe-head", take 4 probeProgBytes10
      == [0x00, 0x00, 0x01, 0xE8])
  , ("regression10-stg", stgGpr StgBase == Just 31
      && stgPinnedGprs == [29, 30, 31])
  ]
  where
    loopProgBytes10 :: [Word8]
    loopProgBytes10 = either (const []) progBytes
      (loadProc codeBase (stgMainKernel10 ++ stgLoopKernel10))
    probeProgBytes10 :: [Word8]
    probeProgBytes10 =
      either (const []) progBytes (loadProc codeBase probeKernel10)

-- ---------------------------------------------------------------------------
-- Slice 11 fixtures: GD/IE TLS kernels, PLT caller, IFUNC DSO pair and
-- the TLS executable image.
-- ---------------------------------------------------------------------------

-- | Slice 11 link addresses. The GD slot holds the TP offset of the GD
-- variable (which holds @11@); the IE pair slot holds the TP offset of
-- the IE variable (which holds @7@). Deltas past @%r2@\/@%r13@ keep
-- @HA = 0@ with 4-aligned low parts.
gdSlotAddr, gdVarAddr, ie2SlotAddr, ie2VarAddr :: Word64
gdSlotAddr = 0x20300
gdVarAddr = 0x40110
ie2SlotAddr = 0x20310
ie2VarAddr = 0x40118

-- | Sentinel @%r2@ value: the PLT caller must preserve it.
tocSentinel11 :: Word64
tocSentinel11 = 0x51CE11AB51CE11AB

-- | Sentinel @%r31@ value: the TLS kernels must preserve it.
tlsSentinel11 :: Word64
tlsSentinel11 = 0x5EED11AB5EED11AB

-- | General-Dynamic getter: frames up, materialises the GOT slot
-- address in @%r3@ through @%r2@, calls the local @__tls_get_addr@
-- stub with @R_PPC64_TLSGD@, loads the datum and returns @datum +
-- %r4@. The stub loads the TP offset from the slot and adds @%r13@
-- (See Note [PowerPC64 ELFv2 TLS General-Dynamic and Initial-Exec] in
-- Ppc64BinaryEncode).
tlsGdKernel :: [PpcInstr]
tlsGdKernel =
  [ PLabel "tlsGd"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PSTD r31 24 r1
  ] ++ gdTlsPair r3 "tlsgdslot" ++
  [ PBL_TLSGD "__tls_get_addr"
  , PLD r3 0 r3
  , PADD r3 r3 r4
  , PLD r31 24 r1
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  , PLabel "__tls_get_addr"
  , PLD r3 0 r3
  , PADD r3 r3 r13
  , PBLR
  ]

-- | Run the General-Dynamic getter with @%r13@ preset and the GD slot
-- image preloaded.
runTlsGd11 :: [(Int, Word64)] -> Either String Cpu
runTlsGd11 regs = do
  prog <- loadProcFullTP codeBase tocBase tpBase
    [("tlsgdslot", gdSlotAddr)] tlsGdKernel
  e <- maybe (Left "ppc64-check: no tlsGd entry") Right
    (entryAddr prog "tlsGd")
  runProcFMem prog e ([(2, tocBase), (13, tpBase)] ++ regs) []
    [(gdSlotAddr, gdVarAddr - tpBase), (gdVarAddr, 11)] stackPtr 2000000

-- | Initial-Exec GOT-pair getter: frames up, loads the TP offset from
-- the GOT slot through @%r2@, adds @%r13@ and returns @datum + %r4@
-- (See Note [PowerPC64 ELFv2 TLS General-Dynamic and Initial-Exec] in
-- Ppc64BinaryEncode).
tlsIe2Kernel :: [PpcInstr]
tlsIe2Kernel =
  [ PLabel "tlsIe2"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PSTD r31 24 r1
  ] ++ ieTlsPair r5 "ie2slot" ++
  [ PADD r5 r5 r13
  , PLD r3 0 r5
  , PADD r3 r3 r4
  , PLD r31 24 r1
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Run the Initial-Exec GOT-pair getter.
runTlsIe211 :: [(Int, Word64)] -> Either String Cpu
runTlsIe211 regs = do
  prog <- loadProcFullTP codeBase tocBase tpBase
    [("ie2slot", ie2SlotAddr)] tlsIe2Kernel
  e <- maybe (Left "ppc64-check: no tlsIe2 entry") Right
    (entryAddr prog "tlsIe2")
  runProcFMem prog e ([(2, tocBase), (13, tpBase)] ++ regs) []
    [(ie2SlotAddr, ie2VarAddr - tpBase), (ie2VarAddr, 7)] stackPtr 2000000

-- | Separately assembled PLT target: clobbers @%r2@ (the caller save
-- must repair it) and returns @%r3 + %r4@.
helper11Kernel :: [PpcInstr]
helper11Kernel =
  [ PLabel "helper11"
  , PLI r2 0
  , PADD r3 r3 r4
  , PBLR
  ]

-- | Framed caller of the external @helper11@ with caller-side @%r2@
-- save and restore
-- (See Note [PowerPC64 ELFv2 dynamic PLT calls and TOC save] in
-- Ppc64BinaryEncode).
pltCaller11Kernel :: [PpcInstr]
pltCaller11Kernel =
  [ PLabel "pltCaller11"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  ] ++ dynPltCall "helper11" ++
  [ PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | Link @pltCaller11Kernel@ against a separately assembled
-- @helper11@ and run the cross-object PLT call.
runPlt11 :: [(Int, Word64)] -> Either String Cpu
runPlt11 regs = do
  progH <- loadProc baseH helper11Kernel
  addrH <- maybe (Left "ppc64-check: no helper11 entry") Right
    (entryAddr progH "helper11")
  progM <- loadProcFull baseM tocBase [("helper11", addrH)] pltCaller11Kernel
  entry <- maybe (Left "ppc64-check: no pltCaller11 entry") Right
    (entryAddr progM "pltCaller11")
  let merged = Prog (Map.union (progCode progM) (progCode progH))
        (Map.union (progSyms progM) (progSyms progH))
  runProc merged entry regs stackPtr 2000000

-- | The Slice 11 provider leaf and framed intra-DSO caller.
svcKernel11 :: [PpcInstr]
svcKernel11 = [PLabel "svc11", PLI r3 42, PBLR]

-- | The Slice 11 IFUNC resolver: returns @7@ when executed through the
-- bound slot.
resolverKernel11 :: [PpcInstr]
resolverKernel11 = [PLabel "resolver11", PLI r3 7, PBLR]

callSvc11Kernel :: [PpcInstr]
callSvc11Kernel =
  [ PLabel "callSvc11P"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PBL "stubSvc11"
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | The Slice 11 provider shared-object functions in emission order.
dynFuncs11A :: [(String, [PpcInstr])]
dynFuncs11A =
  [ ("svc11", svcKernel11)
  , ("resolver11", resolverKernel11)
  , ("callSvc11P", callSvc11Kernel)
  ]

-- | Slice 11 provider function extents, derived from the assembler
-- (single source of truth for the @GotRelative@ slots).
dynExts11A :: [(String, Int, Int)]
dynExts11A = case assembleText dynFuncs11A of
  Right (_, exts, _) -> exts
  Left _ -> []

-- | @.text@ offset of a Slice 11 provider function (@-1@ when absent).
dynOff11A :: String -> Int
dynOff11A n = case lookup n [(m, o) | (m, o, _) <- dynExts11A] of
  Just o -> o
  Nothing -> -1

-- | Slice 11 provider @.got@ slots: one rebased link-base-0 @svc11@
-- address, one @JMP_SLOT@ for the intra-DSO PLT call and one
-- @GotIFunc@ slot bound to @resolver11@.
gotSpecs11A :: [(String, Int, GotKind)]
gotSpecs11A =
  [ ("relSvc11", 0, GotRelative (dynOff11A "svc11"))
  , ("stubSvc11", 8, GotJump "svc11")
  , ("ifuncSvc11", 16, GotIFunc "resolver11")
  ]

-- | Slice 11 provider @.plt@ stubs.
pltSyms11A :: [String]
pltSyms11A = ["stubSvc11", "ifuncSvc11"]

-- | Slice 11 provider exports and imports.
exports11A :: [(String, Int)]
exports11A = [("svc11", 8), ("resolver11", 0), ("callSvc11P", 0)]

imports11A :: [String]
imports11A = []

-- | Slice 11 provider IFUNC table: the @GotIFunc@ slot and its resolver.
ifuncs11A :: [(String, String)]
ifuncs11A = [("ifuncSvc11", "resolver11")]

-- | The Slice 11 provider shared object (nine sections).
fullObj11A :: Either String B.ByteString
fullObj11A = emitPpc64DynObjIFunc dynFuncs11A gotSpecs11A pltSyms11A
  exports11A imports11A ifuncs11A

-- | The verified Slice 11 provider layout for the dynamic loader.
dynLayout11A :: Either String DynLayout
dynLayout11A = do
  bs <- fullObj11A
  (obj, _, _) <- verifyPpc64DynObjIFunc bs
  Right (DynLayout (pdoText obj) (pdoFuncs obj)
    (fromIntegral (pdoGotLink obj)) (pdoGot obj)
    (fromIntegral (pdoPltLink obj)) (pdoPlt obj) (pdoRelas obj))

-- | The parsed @.rela.plt@ entries of the Slice 11 provider image.
dynPltRelas11A :: Either String [DynRela]
dynPltRelas11A = do
  bs <- fullObj11A
  (_, _, relas) <- verifyPpc64DynObjIFunc bs
  Right relas

-- | The Slice 11 consumer: a framed caller of the provider through its
-- own @.plt@ stub with caller-side @%r2@ save and restore.
useSvc11Kernel :: [PpcInstr]
useSvc11Kernel =
  [ PLabel "useSvc11"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  ] ++ dynPltCall "pltUse11" ++
  [ PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

-- | The Slice 11 consumer shared-object functions in emission order.
dynFuncs11B :: [(String, [PpcInstr])]
dynFuncs11B = [("useSvc11", useSvc11Kernel)]

-- | Slice 11 consumer @.got@ slots, @.plt@ stubs, exports and imports.
gotSpecs11B :: [(String, Int, GotKind)]
gotSpecs11B = [("pltUse11", 0, GotJump "svc11")]

pltSyms11B :: [String]
pltSyms11B = ["pltUse11"]

exports11B :: [(String, Int)]
exports11B = [("useSvc11", 0)]

imports11B :: [String]
imports11B = ["svc11"]

-- | The Slice 11 consumer shared object (eight sections, no IFUNC).
fullObj11B :: Either String B.ByteString
fullObj11B = emitPpc64DynObj dynFuncs11B gotSpecs11B pltSyms11B
  exports11B imports11B

-- | The verified Slice 11 consumer layout for the dynamic loader.
dynLayout11B :: Either String DynLayout
dynLayout11B = do
  bs <- fullObj11B
  (obj, _) <- verifyPpc64DynObj bs
  Right (DynLayout (pdoText obj) (pdoFuncs obj)
    (fromIntegral (pdoGotLink obj)) (pdoGot obj)
    (fromIntegral (pdoPltLink obj)) (pdoPlt obj) (pdoRelas obj))

-- | Load addresses: the two DSOs slide apart so their
-- @.text@\/@.got@\/@.plt@ ranges never overlap.
dynBase11A, dynBase11B :: Word64
dynBase11A = 0x30000
dynBase11B = 0x50000

-- | Run the consumer's cross-DSO @useSvc11@ with the provider bound at
-- @dynBase11A@.
runUseSvc11 :: [(Int, Word64)] -> Either String Cpu
runUseSvc11 regs = do
  layA <- dynLayout11A
  layB <- dynLayout11B
  prog <- loadProcDyn2 dynBase11A layA dynBase11B layB ["svc11"]
  e <- maybe (Left "ppc64-check: no useSvc11 entry") Right
    (entryAddr prog "useSvc11")
  let gotA = dynBase11A + dynGotAddr layA
      gotB = dynBase11B + dynGotAddr layB
      gotMem = gotImage7 prog gotA (length (dynGotBytes layA) `div` 8)
        ++ gotImage7 prog gotB (length (dynGotBytes layB) `div` 8)
  runProcFMem prog e regs [] gotMem stackPtr 2000000

-- | Load the provider at @dynBase11A@ and apply its @.rela.plt@
-- IFUNC entries with no extra externals.
runIfunc11 :: Either String Prog
runIfunc11 = do
  lay <- dynLayout11A
  relas <- dynPltRelas11A
  loadProcDynIFunc dynBase11A lay [] relas

-- | Slice 11 TLS executable: a single-entry LE getter over an
-- absolute variable, linked at @execTextVA11@.
execTextVA11, execTlsVA11 :: Word64
execTextVA11 = 0x1000000
execTlsVA11 = 0x2000000

execVarAddr11 :: Word64
execVarAddr11 = 0x40130

execLeKernel11 :: [PpcInstr]
execLeKernel11 =
  [ PLabel "execLE11"
  , PMFLR r0
  , PADDI r1 r1 (-32)
  , PSTD r0 16 r1
  , PSTD r31 24 r1
  ] ++ tprelPair r5 "execvar" ++
  [ PLD r3 0 r5
  , PADD r3 r3 r4
  , PLD r31 24 r1
  , PLD r0 16 r1
  , PADDI r1 r1 32
  , PMTLR r0
  , PBLR
  ]

execFuncs11 :: [(String, [PpcInstr])]
execFuncs11 = [("execLE11", execLeKernel11)]

execAbs11 :: [(String, Word64)]
execAbs11 = [("execvar", execVarAddr11)]

-- | The Slice 11 TLS executable image (16 @.tdata@ bytes).
fullObjExec11 :: Either String B.ByteString
fullObjExec11 = emitPpc64ExecTLS execFuncs11 execAbs11 tocBase tpBase
  execTextVA11 execTlsVA11 16

-- | Run the @ET_EXEC@ image bytes: lay the verified @.text@ at
-- @execTextVA11@ and execute the entry with @%r13@ preset.
runExec11Bytes :: Either String Cpu
runExec11Bytes = do
  img <- fullObjExec11
  obj <- verifyPpc64ExecTLS img
  exts <- case assembleText execFuncs11 of
    Right (_, xs, _) -> Right xs
    Left err -> Left err
  let code = Map.fromList
        (zip [execTextVA11 ..] (pxoText obj))
      syms = Map.fromList
        ([(n, execTextVA11 + fromIntegral o) | (n, o, _) <- exts]
          ++ execAbs11)
  e <- maybe (Left "ppc64-check: no execLE11 entry") Right
    (Map.lookup "execLE11" syms)
  runProcFMem (Prog code syms) e [(13, tpBase), (4, 5), (31, tlsSentinel11)]
    [] [(execVarAddr11, 21)] stackPtr 2000000

-- ---------------------------------------------------------------------------
-- Slice 11 encoder checks.
-- ---------------------------------------------------------------------------

-- | Slice 11 byte-exact encoder checks: the GD\/IE GOT templates
-- through @%r2@, the @R_PPC64_TLSGD@ call, the call-variant numbers,
-- the @.localentry 0..6@ table, the caller-side @%r2@ save shape and
-- the resolver\/align bounds.
gEncode11 :: [Check]
gEncode11 =
  [ ("s11-gd-tmpl-ha", encR (PADDIS_GOT_TLSGD r3 "g")
      == Just (RK_GOT_TLSGD_HA, "g", 0x3C620000))
  , ("s11-gd-tmpl-lo", encR (PADDI_GOT_TLSGD r4 "g")
      == Just (RK_GOT_TLSGD_LO, "g", 0x38840000))
  , ("s11-tlsgd-call", encR (PBL_TLSGD "t")
      == Just (RK_TLSGD, "t", 0x48000001))
  , ("s11-ie-tmpl-ha", encR (PADDIS_GOT_TPREL r5 "g")
      == Just (RK_GOT_TPREL_HA, "g", 0x3CA20000))
  , ("s11-ie-tmpl-lo", encR (PLD_GOT_TPREL r6 "g")
      == Just (RK_GOT_TPREL_LO_DS, "g", 0xE8C60000))
  , ("s11-reloc-numbers",
      relocNumber RK_REL24_NOTOC == 116
        && relocNumber RK_TLSGD == 107
        && relocNumber RK_GOT_TLSGD_HA == 82
        && relocNumber RK_GOT_TLSGD_LO == 80
        && relocNumber RK_GOT_TPREL_HA == 90
        && relocNumber RK_GOT_TPREL_LO_DS == 88
        && relocNumber RK_IRELATIVE == 248)
  , ("s11-variant-0", rel24VariantForLocalEntry 0 == Right RK_REL24_NOTOC)
  , ("s11-variant-8", rel24VariantForLocalEntry 8 == Right RK_REL24)
  , ("s11-variant-bad",
      rel24VariantForLocalEntry 4 `failsWith` "localentry")
  , ("s11-stother-table",
      stOtherLocalEntry 0x00 == Just 0
        && stOtherLocalEntry 0x40 == Just 4
        && stOtherLocalEntry 0x60 == Just 8
        && stOtherLocalEntry 0x80 == Just 16
        && stOtherLocalEntry 0xA0 == Just 32
        && stOtherLocalEntry 0xC0 == Just 64
        && stOtherLocalEntry 0x20 == Nothing
        && stOtherLocalEntry 0xE0 == Nothing)
  , ("s11-tlsgd-bc",
      resolveReloc RK_TLSGD (16 `shiftL` 26) 0x10000 0x10004
        `failsWith` "BL template")
  , ("s11-gd-pair", gdTlsPair r3 "g"
      == [PADDIS_GOT_TLSGD r3 "g", PADDI_GOT_TLSGD r3 "g"])
  , ("s11-ie-pair", ieTlsPair r5 "g"
      == [PADDIS_GOT_TPREL r5 "g", PLD_GOT_TPREL r5 "g"])
  , ("s11-plt-shape", dynPltCall "e"
      == [PSTD r2 24 r1, PBL "e", PNOP, PLD r2 24 r1])
  , ("s11-r2save-ok", checkPltR2Save ["e"] (dynPltCall "e") == Right ())
  , ("s11-r2save-meta",
      checkPltR2Save ["e"]
        ([PLabel "pre", PComment "save r2"] ++ dynPltCall "e"
          ++ [PLabel "post", PBLR])
        == Right ())
  , ("s11-ifunc-ok", checkIfuncResolver 0x10 0x100 == Right ())
  , ("s11-ifunc-empty",
      checkIfuncResolver 0x00 0x00 `failsWith` "empty")
  , ("s11-tlsalign-ok", checkTlsSlotAlign "s" 16 == Right ())
  , ("s11-len-new", all (== 4)
      [ instrLen (PADDIS_GOT_TLSGD r3 "g")
      , instrLen (PADDI_GOT_TLSGD r3 "g")
      , instrLen (PBL_TLSGD "g")
      , instrLen (PADDIS_GOT_TPREL r3 "g")
      , instrLen (PLD_GOT_TPREL r3 "g") ])
  , ("s11-rel24-notoc-math",
      resolveReloc RK_REL24_NOTOC (18 `shiftL` 26) 0x10000 0x10004
        == resolveReloc RK_REL24 (18 `shiftL` 26) 0x10000 0x10004)
  ]

-- ---------------------------------------------------------------------------
-- Slice 11 differential link checks.
-- ---------------------------------------------------------------------------

-- | Slice 11 differential link checks: the General-Dynamic getter, the
-- Initial-Exec GOT-pair getter, the multi-object PLT call with
-- caller-side @%r2@ save\/restore, the @%r12@ stub invariant, the
-- IFUNC slot binding plus resolver execution and the TLS executable
-- image execution.
gLink11 :: [Check]
gLink11 =
  [ ("s11-gd-exec", fmap (`readReg` 3)
      (runTlsGd11 [(4, 5), (31, tlsSentinel11)]) == Right 16)
  , ("s11-gd-sp", fmap (`readReg` 1)
      (runTlsGd11 [(4, 5), (31, tlsSentinel11)]) == Right stackPtr)
  , ("s11-gd-r31", fmap (`readReg` 31)
      (runTlsGd11 [(4, 5), (31, tlsSentinel11)]) == Right tlsSentinel11)
  , ("s11-ie2-exec", fmap (`readReg` 3)
      (runTlsIe211 [(4, 5), (31, tlsSentinel11)]) == Right 12)
  , ("s11-plt-exec", fmap (`readReg` 3)
      (runPlt11 [(2, tocSentinel11), (3, 40), (4, 2)]) == Right 42)
  , ("s11-plt-sp", fmap (`readReg` 1)
      (runPlt11 [(2, tocSentinel11), (3, 40), (4, 2)]) == Right stackPtr)
  , ("s11-plt-r2", fmap (`readReg` 2)
      (runPlt11 [(2, tocSentinel11), (3, 40), (4, 2)])
      == Right tocSentinel11)
  , ("s11-plt-r2save",
      checkPltR2Save ["helper11"] pltCaller11Kernel == Right ())
  , ("s11-plt-nop", checkPltNopSlots useSvc11Kernel == Right ())
  , ("s11-plt-r12", pltStubR11 0 && pltStubR11 1)
  , ("s11-xdso-exec", fmap (`readReg` 3)
      (runUseSvc11 [(2, tocSentinel11)]) == Right 42)
  , ("s11-xdso-r2", fmap (`readReg` 2)
      (runUseSvc11 [(2, tocSentinel11)]) == Right tocSentinel11)
  , ("s11-xdso-sp", fmap (`readReg` 1)
      (runUseSvc11 [(2, tocSentinel11)]) == Right stackPtr)
  , ("s11-ifunc-slot", ifuncSlot11 == Right (dynBase11A + resOff11))
  , ("s11-ifunc-exec", fmap (`readReg` 3) runResolver11 == Right 7)
  , ("s11-exec-run", fmap (`readReg` 3) runExec11Bytes == Right 26)
  , ("s11-exec-sp", fmap (`readReg` 1) runExec11Bytes == Right stackPtr)
  ]
  where
    -- | The @RT@ field of the @i@-th provider @.plt@ stub suffix must
    -- be @%r12@ (the global-entry invariant).
    pltStubR11 :: Int -> Bool
    pltStubR11 i = case fullObj11A of
      Right img -> leWord11 (B.unpack img) (pltOff11 + i * 16 + 4) == 12
      Left _ -> False
      where
        pltOff11 :: Int
        pltOff11 = case fullObj11A of
          Right img -> pltFileOff11 img
          Left _ -> -16
    -- | Little-endian 32-bit word at a byte offset with the @RT@
    -- field extracted.
    leWord11 :: [Word8] -> Int -> Word32
    leWord11 bytes off =
      ((wordAt11 bytes off `shiftR` 21) .&. 31)
    wordAt11 :: [Word8] -> Int -> Word32
    wordAt11 bytes off =
      fromIntegral (byteAt11 bytes off)
        .|. (fromIntegral (byteAt11 bytes (off + 1)) `shiftL` 8)
        .|. (fromIntegral (byteAt11 bytes (off + 2)) `shiftL` 16)
        .|. (fromIntegral (byteAt11 bytes (off + 3)) `shiftL` 24)
    byteAt11 :: [Word8] -> Int -> Word8
    byteAt11 bytes off = case drop off bytes of
      (b : _) -> b
      [] -> 0xFF
    -- | File offset of the provider @.plt@ section: the @sh_offset@
    -- field of the fourth section header.
    pltFileOff11 :: B.ByteString -> Int
    pltFileOff11 img = fromIntegral
      (u64le11 img (fromIntegral (u64le11 img 40) + 3 * 64 + 24))
    -- | Little-endian 64-bit word at a byte offset (strict total
    -- recursion; INV-QUAL-004: explicit @go@ replaces the old
    -- 'Data.List.foldl'').
    u64le11 :: B.ByteString -> Int -> Word64
    u64le11 image off = go 0 (0 :: Int)
      where
        go acc k
          | k > 7 = acc
          | otherwise =
              let acc' = acc
                    .|. (fromIntegral (B.index image (off + k)) `shiftL` (8 * k))
              in acc' `seq` go acc' (k + 1)
    -- | The bound IFUNC slot value: @base + resolver@.
    ifuncSlot11 :: Either String Word64
    ifuncSlot11 = do
      prog <- runIfunc11
      lay <- dynLayout11A
      let slot = dynBase11A + dynGotAddr lay + 16
      Right (gotWord11 prog slot)
    -- | Little-endian 64-bit word from a loaded program image
    -- (strict total recursion; INV-QUAL-004: explicit @go@ replaces
    -- the old 'Data.List.foldl'').
    gotWord11 :: Prog -> Word64 -> Word64
    gotWord11 prog a = go 0 (0 :: Int)
      where
        go acc k
          | k > 7 = acc
          | otherwise =
              let acc' = acc .|.
                    (fromIntegral (Map.findWithDefault 0 (a + fromIntegral k)
                      (progCode prog)) `shiftL` (8 * k))
              in acc' `seq` go acc' (k + 1)
    -- | The link-base-0 resolver offset of the provider IFUNC entry.
    resOff11 :: Word64
    resOff11 = fromIntegral (dynOff11A "resolver11")
    -- | Run the resolver through the loaded image.
    runResolver11 :: Either String Cpu
    runResolver11 = do
      prog <- runIfunc11
      e <- maybe (Left "ppc64-check: no resolver11 entry") Right
        (entryAddr prog "resolver11")
      runProc prog e [] stackPtr 2000000

-- ---------------------------------------------------------------------------
-- Slice 11 object checks.
-- ---------------------------------------------------------------------------

-- | Slice 11 object checks: the nine-section IFUNC @ET_DYN@ round trip
-- with exact symbols, @st_other@ bytes, @.rela.dyn@ and @.rela.plt@
-- entries, zero IFUNC file slots and @.plt@ shapes, plus the @ET_EXEC@
-- @PT_TLS@ round trip
-- (See Note [PowerPC64 IFUNC shared objects] in Ppc64Elf64Writer;
-- See Note [PowerPC64 TLS executable images] in Ppc64Elf64Writer).
gDyn11 :: [Check]
gDyn11 =
  [ ("s11-dyn-syms", fmap (pdoSyms . fst3)
      (verifyPpc64DynObjIFunc full11ABytes)
      == Right [(n, fromIntegral o) | (n, o, _) <- dynExts11A])
  , ("s11-dyn-others", fmap snd3
      (verifyPpc64DynObjIFunc full11ABytes)
      == Right [(n, if n == "svc11" then 0x60 else 0x00)
               | (n, _, _) <- dynExts11A])
  , ("s11-dyn-relas", fmap (pdoRelas . fst3)
      (verifyPpc64DynObjIFunc full11ABytes)
      == Right [ DynRela 0 RK_RELATIVE ""
                   (fromIntegral (dynOff11A "svc11"))
               , DynRela 8 RK_JMP_SLOT "svc11" 0 ])
  , ("s11-dyn-pltrelas", fmap thd3
      (verifyPpc64DynObjIFunc full11ABytes)
      == Right [DynRela 16 RK_IRELATIVE ""
                  (fromIntegral (dynOff11A "resolver11"))])
  , ("s11-dyn-got", fmap (pdoGot . fst3)
      (verifyPpc64DynObjIFunc full11ABytes)
      == Right (replicate 24 0))
  , ("s11-dyn-plt-len", fmap (length . pdoPlt . fst3)
      (verifyPpc64DynObjIFunc full11ABytes) == Right 32)
  , ("s11-dyn-text-len", fmap (length . pdoText . fst3)
      (verifyPpc64DynObjIFunc full11ABytes) == Right (length dynText11A))
  , ("s11-dynb-syms", fmap (pdoSyms . fst)
      (verifyPpc64DynObj full11BBytes)
      == Right [("useSvc11", 0)])
  , ("s11-dynb-imports", fmap (pdoImports . fst)
      (verifyPpc64DynObj full11BBytes) == Right ["svc11"])
  , ("s11-dyn-emit-twice", emitAgain11A == fullObj11A)
  , ("s11-dynb-emit-twice", emitAgain11B == fullObj11B)
  , ("s11-exec-text-len", fmap (length . pxoText)
      (verifyPpc64ExecTLS fullExec11Bytes) == Right (length execText11))
  , ("s11-exec-tls-len", fmap (length . pxoTls)
      (verifyPpc64ExecTLS fullExec11Bytes) == Right 16)
  , ("s11-exec-tls-addr", fmap pxoTlsAddr
      (verifyPpc64ExecTLS fullExec11Bytes) == Right execTlsVA11)
  , ("s11-exec-tls-flags", fmap pxoTlsFlags
      (verifyPpc64ExecTLS fullExec11Bytes) == Right 4)
  , ("s11-exec-emit-twice", emitAgainExec11 == fullObjExec11)
  ]
  where
    fst3 :: (a, b, c) -> a
    fst3 (x, _, _) = x
    snd3 :: (a, b, c) -> b
    snd3 (_, y, _) = y
    thd3 :: (a, b, c) -> c
    thd3 (_, _, z) = z
    full11ABytes :: B.ByteString
    full11ABytes = either (const B.empty) id fullObj11A
    full11BBytes :: B.ByteString
    full11BBytes = either (const B.empty) id fullObj11B
    fullExec11Bytes :: B.ByteString
    fullExec11Bytes = either (const B.empty) id fullObjExec11
    dynText11A :: [Word8]
    dynText11A =
      either (const []) (pdoText . fst3) (verifyPpc64DynObjIFunc full11ABytes)
    execText11 :: [Word8]
    execText11 =
      either (const []) pxoText (verifyPpc64ExecTLS fullExec11Bytes)
    -- | The emitter is a pure function: a second evaluation agrees.
    emitAgain11A :: Either String B.ByteString
    emitAgain11A =
      emitPpc64DynObjIFunc dynFuncs11A gotSpecs11A pltSyms11A
        exports11A imports11A ifuncs11A
    emitAgain11B :: Either String B.ByteString
    emitAgain11B =
      emitPpc64DynObj dynFuncs11B gotSpecs11B pltSyms11B
        exports11B imports11B
    emitAgainExec11 :: Either String B.ByteString
    emitAgainExec11 = emitPpc64ExecTLS execFuncs11 execAbs11 tocBase tpBase
      execTextVA11 execTlsVA11 16

-- ---------------------------------------------------------------------------
-- Slice 11 refusal tests.
-- ---------------------------------------------------------------------------

-- | Slice 11 refusal tests: every malformed Slice 11 input fails
-- closed.
gNeg11 :: [Check]
gNeg11 =
  [ ("s11-neg-r2save",
      checkPltR2Save ["e"] [PLabel "x", PBL "e", PBLR]
        `failsWith` "missing r2 save")
  , ("s11-neg-nop",
      checkPltR2Save ["e"] [PSTD r2 24 r1, PBL "e", PLI r3 0, PBLR]
        `failsWith` "missing r2 save")
  , ("s11-neg-restore-reg",
      checkPltR2Save ["e"] [PSTD r2 24 r1, PBL "e", PNOP, PLD r3 24 r1]
        `failsWith` "missing r2 save")
  , ("s11-neg-stother7",
      stOtherLocalEntry 0xE0 == Nothing)
  , ("s11-neg-stother1",
      stOtherLocalEntry 0x20 == Nothing)
  , ("s11-neg-tls-negalign",
      checkTlsSlotAlign "s" (-8) `failsWith` "negative")
  , ("s11-neg-tls-unaligned",
      checkTlsSlotAlign "s" 4 `failsWith` "unaligned")
  , ("s11-neg-tls-overflow",
      resolveReloc RK_GOT_TPREL_HA 0 tocBase (tocBase + 0x80000000)
        `failsWith` "out of range")
  , ("s11-neg-ie-misaligned",
      resolveReloc RK_GOT_TPREL_LO_DS 0xE8C60000 tocBase (tocBase + 0x102)
        `failsWith` "multiple of 4")
  , ("s11-neg-ifunc-range",
      checkIfuncResolver 0x1000 0x100 `failsWith` "outside .text")
  , ("s11-neg-irelative-static",
      verifyPpc64Relas 64 [(0, RK_IRELATIVE, "f", 0)]
        `failsWith` "dynamic relocation")
  , ("s11-neg-tlsgd-bc",
      resolveReloc RK_TLSGD (16 `shiftL` 26) 0x10000 0x10010
        `failsWith` "BL template")
  , ("s11-neg-ifunc-empty",
      emitPpc64DynObjIFunc dynFuncs11A gotSpecs11A pltSyms11A
        exports11A imports11A []
        `failsWith` ".rela.plt entry")
  , ("s11-neg-ifunc-shinfo",
      verifyPpc64DynObjIFunc (patchByte fullNeg11ABytes shinfoOff11 0)
        `failsWith` "empty .rela.plt")
  , ("s11-neg-ifunc-type",
      verifyPpc64DynObjIFunc (patchByte fullNeg11ABytes relaTypeOff11 21)
        `failsWith` "rela.plt without IRELATIVE")
  -- Same @SHT_REL@-on-@.rela.dyn@ malformation as
  -- @s7-neg-full7-rela-shtype@, on the nine-section IFUNC image.
  , ("s11-neg-ifunc-dyn-shtype",
      verifyPpc64DynObjIFunc (patchByte fullNeg11ABytes (shdrTypeOff fullNeg11ABytes 4) 9)
        `failsWith` "bad section types")
  , ("s11-neg-exec-overlap",
      verifyPpc64ExecTLS (patchByte fullNegExec11Bytes 128 0xB0)
        `failsWith` "overlapping PT_TLS")
  ]
  where
    fullNeg11ABytes :: B.ByteString
    fullNeg11ABytes = either (const B.empty) id fullObj11A
    fullNegExec11Bytes :: B.ByteString
    fullNegExec11Bytes = either (const B.empty) id fullObjExec11
    -- | File offset of the @.rela.plt@ @sh_info@ field (strict total
    -- recursion; INV-QUAL-004: explicit @go@ replaces the old
    -- 'Data.List.foldl'').
    shinfoOff11 :: Int
    shinfoOff11 = fromIntegral (u64 imaging 40) + 5 * 64 + 44
      where
        imaging = fullNeg11ABytes
        u64 :: B.ByteString -> Int -> Word64
        u64 bs off = go 0 (0 :: Int)
          where
            go acc k
              | k > 7 = acc
              | otherwise =
                  let acc' = acc
                        .|. (fromIntegral (B.index bs (off + k)) `shiftL` (8 * k))
                  in acc' `seq` go acc' (k + 1)
    -- | File offset of the @.rela.plt@ entry type field.
    relaTypeOff11 :: Int
    relaTypeOff11 = relaPltFileOff11 + 8
    -- | File offset of the @.rela.plt@ section: the @sh_offset@ field
    -- of the sixth section header.
    relaPltFileOff11 :: Int
    relaPltFileOff11 = fromIntegral
      (u64 imaging (fromIntegral (u64 imaging shoffField) + 5 * 64 + 24))
      where
        imaging = fullNeg11ABytes
        shoffField = 40
        -- Strict total recursion; INV-QUAL-004: explicit @go@ replaces
        -- the old 'Data.List.foldl''.
        u64 :: B.ByteString -> Int -> Word64
        u64 bs off = go 0 (0 :: Int)
          where
            go acc k
              | k > 7 = acc
              | otherwise =
                  let acc' = acc
                        .|. (fromIntegral (B.index bs (off + k)) `shiftL` (8 * k))
                  in acc' `seq` go acc' (k + 1)

-- ---------------------------------------------------------------------------
-- Slice 11 regression pins.
-- ---------------------------------------------------------------------------

-- | Slice 11 regression pins: GD kernel bytes and execution, the PLT
-- call execution, IFUNC and @ET_EXEC@ image heads and the TLS
-- executable execution. These bytes must never change without a
-- deliberate golden update.
gRegression11 :: [Check]
gRegression11 =
  [ ("regression11-gd-head", take 4 gdProgBytes11
      == [0xA6, 0x02, 0x08, 0x7C])
  , ("regression11-gd-exec", fmap (`readReg` 3)
      (runTlsGd11 [(4, 5), (31, tlsSentinel11)]) == Right 16)
  , ("regression11-plt-exec", fmap (`readReg` 3)
      (runPlt11 [(2, tocSentinel11), (3, 40), (4, 2)]) == Right 42)
  , ("regression11-ifunc-head", B.unpack (B.take 24 fullReg11ABytes)
      == [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0]
        ++ replicate 8 0
        ++ [3, 0, 21, 0, 1, 0, 0, 0])
  , ("regression11-exec-head", B.unpack (B.take 24 fullRegExec11Bytes)
      == [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0]
        ++ replicate 8 0
        ++ [2, 0, 21, 0, 1, 0, 0, 0])
  , ("regression11-exec-run", fmap (`readReg` 3)
      runExec11Bytes == Right 26)
  ]
  where
    gdProgBytes11 :: [Word8]
    gdProgBytes11 = either (const []) progBytes
      (loadProcFullTP codeBase tocBase tpBase
        [("tlsgdslot", gdSlotAddr)] tlsGdKernel)
    fullReg11ABytes :: B.ByteString
    fullReg11ABytes = either (const B.empty) id fullObj11A
    fullRegExec11Bytes :: B.ByteString
    fullRegExec11Bytes = either (const B.empty) id fullObjExec11

-- ---------------------------------------------------------------------------
-- Slice 12: prefixed quadword/word pairs, VSX BF16 SIMD, split-CIE objects.
-- ---------------------------------------------------------------------------

-- | Slice 12 scratch addresses: quadword cells, word cell and VSX buffer.
qcell12, qcell12b, wcell12, buf12 :: Word64
qcell12 = 0xC400
qcell12b = 0xC408
wcell12 = 0xC410
buf12 = 0xC420

-- | Slice 12 quadword load through an even pair: @r4 <- qcell@
-- (See Note [PowerPC64 Slice 12 prefixed quadword pairs] in
-- Ppc64BinaryEncode).
quadLoadKernel12 :: [PpcInstr]
quadLoadKernel12 = [PLabel "q12", PPLQ_PC r4 "qcell", PBLR]

-- | Slice 12 quadword store through an even pair: @qcell2 <- r6@.
quadStoreKernel12 :: [PpcInstr]
quadStoreKernel12 = [PLabel "qs12", PPSTQ_PC r6 "qcell2", PBLR]

-- | Slice 12 word load: @r7 <- (word) wcell@, sign-extended through
-- the shared @LWZ@-suffix word traffic (as for @plwa@).
wordKernel12 :: [PpcInstr]
wordKernel12 = [PLabel "w12", PPLWZ_PC r7 "wcell", PBLR]

-- | Run @quadLoadKernel12@ with @qcell12@ holding @val@.
runQuadLoad12 :: Word64 -> Either String Cpu
runQuadLoad12 val = do
  prog <- loadProcFull codeBase 0 [("qcell", qcell12)] quadLoadKernel12
  e <- maybe (Left "ppc64-check: no q12 entry") Right
    (entryAddr prog "q12")
  runProcFMem prog e [] [] [(qcell12, val)] stackPtr 2000000

-- | Run @quadStoreKernel12@ with @%r6 = val@ over a zeroed cell.
runQuadStore12 :: Word64 -> Either String Cpu
runQuadStore12 val = do
  prog <- loadProcFull codeBase 0 [("qcell2", qcell12b)] quadStoreKernel12
  e <- maybe (Left "ppc64-check: no qs12 entry") Right
    (entryAddr prog "qs12")
  runProcFMem prog e [(6, val)] [] [(qcell12b, 0)] stackPtr 2000000

-- | Run @wordKernel12@ with @wcell12@ holding @val@.
runWord12 :: Word64 -> Either String Cpu
runWord12 val = do
  prog <- loadProcFull codeBase 0 [("wcell", wcell12)] wordKernel12
  e <- maybe (Left "ppc64-check: no w12 entry") Right
    (entryAddr prog "w12")
  runProcFMem prog e [] [] [(wcell12, val)] stackPtr 2000000

-- | Slice 12 GER2 kernel: accumulate the low four @bf16@ lanes of
-- @VS10@\/@VS11@ into the four @f32@ lanes of @VS13@
-- (See Note [PowerPC64 Slice 12 VSX BF16 SIMD] in Ppc64BinaryEncode).
ger2Kernel12 :: [PpcInstr]
ger2Kernel12 =
  [ PLabel "ger2"
  , PLXV (VReg 10) 0 r5
  , PLXV (VReg 11) 16 r5
  , PLXV (VReg 13) 32 r5
  , PXVBF16GER2 (VReg 13) (VReg 10) (VReg 11)
  , PSTXV (VReg 13) 48 r5
  , PBLR
  ]

-- | GER2 fixtures: @A = (2, 3, 4, 0.5)@, @B = (0.5, 1.5, 2, 2.5)@,
-- accumulators @(10, 20, 30, 40)@, all exactly representable in
-- @bf16@ and @f32@ so the host-@Float@ oracle agrees bit-exactly.
alo12, blo12, tlo12, thi12 :: Word64
alo12 = 0x3F00408040404000
blo12 = 0x402040003FC03F00
tlo12 = 0x41A0000041200000
thi12 = 0x4220000041F00000

-- | Run @ger2Kernel12@ over the Slice 12 fixtures.
runGer212 :: Either String Cpu
runGer212 = do
  prog <- loadProc codeBase ger2Kernel12
  e <- maybe (Left "ppc64-check: no ger212 entry") Right
    (entryAddr prog "ger2")
  runProcFMem prog e [(5, buf12)] []
    [(buf12, alo12), (buf12 + 8, 0)
    , (buf12 + 16, blo12), (buf12 + 24, 0)
    , (buf12 + 32, tlo12), (buf12 + 40, thi12)] stackPtr 2000000

-- | Slice 12 SPN kernel: convert the two @bf16@ lanes of @VS10@'s low
-- doubleword into @f32@ lanes of @VS11@ (high doubleword zeroed).
cvtKernel12 :: [PpcInstr]
cvtKernel12 =
  [ PLabel "cvt12"
  , PLXV (VReg 10) 0 r5
  , PXVCVBF16SPN (VReg 11) (VReg 10)
  , PSTXV (VReg 11) 16 r5
  , PBLR
  ]

-- | Run @cvtKernel12@ with the low doubleword @alo@ at @buf12@.
runCvt12 :: Word64 -> Either String Cpu
runCvt12 alo = do
  prog <- loadProc codeBase cvtKernel12
  e <- maybe (Left "ppc64-check: no cvt12 entry") Right
    (entryAddr prog "cvt12")
  runProcFMem prog e [(5, buf12)] []
    [(buf12, alo), (buf12 + 8, 0)] stackPtr 2000000

-- | Slice 12 byte-exact encoder goldens: prefixed quadword\/word
-- templates, BF16 XOs, even-pair refusal, the 64-byte containment
-- predicate, parity decode and @bf16@ bit helpers
-- (See Note [PowerPC64 Slice 12 prefixed quadword pairs] and
-- See Note [PowerPC64 Slice 12 VSX BF16 SIMD] in Ppc64BinaryEncode).
gEncode12 :: [Check]
gEncode12 =
  [ ("s12-plq-tmpl", encRP (PPLQ_PC r4 "g")
      == Just (RK_PCREL34, "g", 0x06000000, 0xE8800000))
  , ("s12-pstq-tmpl", encRP (PPSTQ_PC r6 "g")
      == Just (RK_PCREL34, "g", 0x06000000, 0xF8C00000))
  , ("s12-plwz-tmpl", encRP (PPLWZ_PC r3 "g")
      == Just (RK_PCREL34, "g", 0x06000000, 0x80600000))
  , ("s12-ger2", encB (PXVBF16GER2 (VReg 10) (VReg 11) (VReg 12))
      == Just [0xAC, 0x61, 0x4B, 0xF1])
  , ("s12-ger2-hi", encB (PXVBF16GER2 (VReg 33) (VReg 34) (VReg 35))
      == Just [0xAE, 0x1F, 0x22, 0xF0])
  , ("s12-cvt", encB (PXVCVBF16SPN (VReg 10) (VReg 12))
      == Just [0xB4, 0x61, 0x4C, 0xF1])
  , ("s12-len-prefixed", instrLen (PPLQ_PC r3 "g") == 8
      && instrLen (PPSTQ_PC r3 "g") == 8
      && instrLen (PPLWZ_PC r3 "g") == 8)
  , ("s12-odd-refused", encodeInstr (PPLQ_PC r3 "g") == Nothing
      && encodeInstr (PPSTQ_PC r5 "g") == Nothing
      && encodeInstr (PPSTQ_PC r6 "g") /= Nothing)
  , ("s12-decode-plq",
      decodePrefPair 0x06000000 0xE8800100 codeBase == Right (58, 4, 0x40))
  , ("s12-decode-pstq",
      decodePrefPair 0x06000000 0xF8C00100 codeBase == Right (62, 6, 0x40))
  , ("s12-decode-plwz",
      decodePrefPair 0x06000000 0x80600100 codeBase == Right (32, 3, 0x40))
  , ("s12-bf16-helpers", floatToBf16Bits 1.0 == 0x3F80
      && bf16BitsToFloat 0x3F80 == 1.0
      && bf16BitsToFloat 0xC000 == -2.0
      && floatToBf16Bits (0 / 0) == 0x7FC0)
  ]

-- | Slice 12 differential checks: quadword\/word traffic and their
-- doubleword agreement, GER2 accumulation, SPN conversion including
-- @NaN@, and the word-suffix fetch refusal.
gSim12 :: [Check]
gSim12 =
  [ ("s12-quad-load", fmap (`readReg` 4) (runQuadLoad12 quadVal12)
      == Right quadVal12)
  , ("s12-quad-store", fmap (`readMem64` qcell12b) (runQuadStore12 quadVal12)
      == Right quadVal12)
  , ("s12-quad-agrees", fmap (`readReg` 4) (runQuadLoad12 quadVal12)
      == fmap (`readReg` 3) (runWord64Direct12 quadVal12))
  , ("s12-word-sign", fmap (`readReg` 7) (runWord12 0xFFFFFFFFFFFFFFFF)
      == Right 0xFFFFFFFFFFFFFFFF)
  , ("s12-ger2-exec", fmap (`readMem64` (buf12 + 48)) runGer212
      == Right 0x41C4000041300000
      && fmap (`readMem64` (buf12 + 56)) runGer212
        == Right 0x4225000042180000)
  , ("s12-ger2-dec",
      decodeAt (Map.fromList (w12 0xF14B61AC)) codeBase
        == Right (MXvbf16ger2 10 11 12))
  , ("s12-cvt-exec", fmap (`readMem64` (buf12 + 16)) (runCvt12 0xC0003FC0)
      == Right 0xC00000003FC00000
      && fmap (`readMem64` (buf12 + 24)) (runCvt12 0xC0003FC0)
        == Right 0)
  , ("s12-cvt-nan", fmap (`readMem64` (buf12 + 16)) (runCvt12 0x3F807FC0)
      == Right 0x3F8000007FC00000)
  , ("s12-cvt-dec",
      decodeAt (Map.fromList (w12 0xF14C61B4)) codeBase
        == Right (MXvcvbf16spn 10 12))
  , ("s12-plwz-fetch-neg",
      decodeAt (Map.fromList
        [(codeBase + 60 + fromIntegral k, b)
        | (k, b) <- zip [0 .. 7 :: Int]
            [0x00, 0x00, 0x00, 0x06, 0x00, 0x01, 0x60, 0x80]])
        (codeBase + 60) `failsWith` "cannot cross 64B page")
  ]
  where
    -- | Little-endian bytes of a hand-crafted word at 'codeBase'.
    w12 :: Word32 -> [(Word64, Word8)]
    w12 w =
      [ (codeBase + fromIntegral k,
         fromIntegral ((w `shiftR` (8 * k)) .&. 0xFF))
      | k <- [0 .. 3 :: Int] ]
    quadVal12 :: Word64
    quadVal12 = 0x1122334455667788

-- | The doubleword PC-relative load of the same datum, for the
-- quadword agreement check.
quadDirectKernel12 :: [PpcInstr]
quadDirectKernel12 = [PLabel "qd12", PPLD_PC r3 "qcell", PBLR]

-- | Run the direct load of @qcell12@ holding @val@.
runWord64Direct12 :: Word64 -> Either String Cpu
runWord64Direct12 val = do
  prog <- loadProcFull codeBase 0 [("qcell", qcell12)] quadDirectKernel12
  e <- maybe (Left "ppc64-check: no qd12 entry") Right
    (entryAddr prog "qd12")
  runProcFMem prog e [] [] [(qcell12, val)] stackPtr 2000000

-- | Slice 12 split-CIE extents and frame sizes: two functions so both
-- CIE personalities are covered.
exts12 :: [(String, Int, Int)]
exts12 = [("q12a", 0, 64), ("q12b", 64, 48)]

frames12 :: [(String, Int)]
frames12 = [("q12a", 32), ("q12b", 32)]

-- | Slice 12 split-CIE checks: CIE personalities, FDE back pointers,
-- restore\/value-expression programs, directives and structural
-- acceptance (See Note [PowerPC64 Slice 12 split-CIE unwinding] in
-- Ppc64Elf64Writer).
gEhFrame12 :: [Check]
gEhFrame12 =
  [ ("s12-eh12-accepts", verifyEhFrame12 (B.pack eh12Bytes) 112 exts12 frames12
      == Right ())
  , ("s12-eh12-cie", take 16 eh12Bytes
      == [0x0C, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
         , 0x01, 0x00, 0x04, 0x78, 0x41, 0x00, 0x00, 0x00]
      && take 16 (drop 16 eh12Bytes)
        == [0x0C, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
           , 0x01, 0x00, 0x04, 0x78, 0x41, 0x01, 0x00, 0x00])
  , ("s12-eh12-ptrs", take 4 (drop 36 eh12Bytes) == [0x04, 0x00, 0x00, 0x00]
      && take 4 (drop 76 eh12Bytes) == [0x14, 0x00, 0x00, 0x00])
  , ("s12-eh12-program", take 16 (drop 56 eh12Bytes)
      == [0x0E, 0x20, 0xDF, 0x9F, 0x01, 0x05, 0x41, 0x02
         , 0x16, 0x1E, 0x02, 0x23, 0x10, 0x00, 0x00, 0x00])
  , ("s12-eh12-directives", ".cfi_restore 31" `elem` cfiDirectives12 frames12
      && ".cfi_escape 0x16, 0x1e, 0x2, 0x23, 0x10" `elem` cfiDirectives12 frames12
      && "# CIE1 personality (split-CIE)" `elem` cfiDirectives12 frames12)
  ]
  where
    eh12Bytes :: [Word8]
    eh12Bytes = either (const []) id (ehFrameFor12 exts12 frames12)

-- | Slice 12 Full12 kernels: framed 32-byte kernels whose CFI rules
-- match the split-CIE programs (@LR@ at @16(%r1)@, @%r31@ at @24(%r1)@).
q12aKernel, q12bKernel :: [PpcInstr]
q12aKernel =
  [ PLabel "q12a", PMFLR r0, PADDI r1 r1 (-32), PSTD r0 16 r1
  , PSTD r31 24 r1, PPLQ_PC r4 "qcell12", POR r3 r4 r4
  , PLD r31 24 r1, PLD r0 16 r1, PADDI r1 r1 32, PMTLR r0, PBLR
  ]
q12bKernel =
  [ PLabel "q12b", PMFLR r0, PADDI r1 r1 (-32), PSTD r0 16 r1
  , PSTD r31 24 r1, PPLWZ_PC r3 "wcell12"
  , PLD r31 24 r1, PLD r0 16 r1, PADDI r1 r1 32, PMTLR r0, PBLR
  ]

-- | Slice 12 Full12 local entries.
localEntries12 :: [(String, Int)]
localEntries12 = [("q12a", 8), ("q12b", 0)]

-- | The Slice 12 Full12 object under test.
fullObj12 :: Either String B.ByteString
fullObj12 = emitPpc64ObjFull12
  [("q12a", q12aKernel), ("q12b", q12bKernel)]
  [("qcell12", qcell12), ("wcell12", wcell12)] []
  localEntries12

-- | Slice 12 Full12 object checks: functions with exact extents across
-- both CIEs, absolute symbols, exact @PCREL34@ relocations and the
-- split-CIE @.eh_frame@ coverage.
gFull12 :: [Check]
gFull12 =
  [ ("s12-full12-accepts", isRight (verifyPpc64ObjFull12 full12Bytes frames12))
  , ("s12-full12-syms", fmap (pfoSyms . fst)
      (verifyPpc64ObjFull12 full12Bytes frames12)
      == Right [("q12a", 0), ("q12b", 48)
               , ("qcell12", qcell12), ("wcell12", wcell12)])
  , ("s12-full12-relas", fmap (pfoRelas . fst)
      (verifyPpc64ObjFull12 full12Bytes frames12)
      == Right [PpcRela 16 RK_PCREL34 "qcell12" 0
               , PpcRela 64 RK_PCREL34 "wcell12" 0])
  , ("s12-full12-eh", fmap (pfoEh . fst)
      (verifyPpc64ObjFull12 full12Bytes frames12)
      == ehFrameFor12 [("q12a", 0, 48), ("q12b", 48, 44)] frames12)
  , ("s12-full12-emit-twice", emitPpc64ObjFull12
      [("q12a", q12aKernel), ("q12b", q12bKernel)]
      [("qcell12", qcell12), ("wcell12", wcell12)] []
      localEntries12 == fullObj12)
  ]
  where
    full12Bytes :: B.ByteString
    full12Bytes = either (const B.empty) id fullObj12

-- | Slice 12 negative fail-closed checks: odd register pairs, 64-byte
-- crossings at link\/parity\/fetch time, bad suffix, missing @R@ bit,
-- nonzero @RA@, corrupt CIE\/FDE records and corrupt Full12 objects.
gNeg12 :: [Check]
gNeg12 =
  [ ("s12-neg-odd-rt", encodeInstr (PPLQ_PC r3 "g") == Nothing)
  , ("s12-neg-odd-rs", encodeInstr (PPSTQ_PC r5 "g") == Nothing)
  , ("s12-neg-64b-link", checkPref64B (codeBase + 60)
      `failsWith` "cannot cross 64B page")
  , ("s12-neg-64b-parity", decodePrefPair 0x06000000 0xE8800100 (codeBase + 60)
      `failsWith` "cannot cross 64B page")
  , ("s12-neg-64b-fetch",
      decodeAt (Map.fromList
        [(codeBase + 60 + fromIntegral k, b)
        | (k, b) <- zip [0 .. 7 :: Int]
            [0x00, 0x00, 0x00, 0x06, 0x00, 0x01, 0x60, 0x80]])
        (codeBase + 60) `failsWith` "cannot cross 64B page")
  , ("s12-neg-bad-suffix", decodePrefPair 0x06000000 0x88000100 codeBase
      `failsWith` "not LD/STD/LWZ")
  , ("s12-neg-no-r-bit", decodePrefPair 0x04000000 0xE8800100 codeBase
      `failsWith` "R bit")
  , ("s12-neg-nonzero-ra", decodePrefPair 0x06000000 0xE8810100 codeBase
      `failsWith` "nonzero RA")
  , ("s12-neg-eh12-cie1", verifyEhFrame12
      (B.pack (patchAt12 29 0)) 112 exts12 frames12
      `failsWith` "CIE1 personality")
  , ("s12-neg-eh12-ptr", verifyEhFrame12
      (B.pack (patchAt12 76 4)) 112 exts12 frames12
      `failsWith` "CIE pointer")
  , ("s12-neg-eh12-restore", verifyEhFrame12
      (B.pack (patchAt12 58 0x9F)) 112 exts12 frames12
      `failsWith` "restore")
  , ("s12-neg-eh12-valexpr", verifyEhFrame12
      (B.pack (patchAt12 66 3)) 112 exts12 frames12
      `failsWith` "val_expression")
  , ("s12-neg-eh12-len", verifyEhFrame12
      (B.pack (patchAt12 32 35)) 112 exts12 frames12
      `failsWith` "FDE length")
  , ("s12-neg-full12-magic", verifyPpc64ObjFull12
      (patchByte fullNeg12Bytes 0 0) frames12
      `failsWith` "magic")
  , ("s12-neg-full12-short", verifyPpc64ObjFull12
      (B.take 60 fullNeg12Bytes) frames12
      `failsWith` "short")
  ]
  where
    -- | Patch one byte of the pristine Slice 12 @.eh_frame@ at @off@.
    patchAt12 :: Int -> Word8 -> [Word8]
    patchAt12 off v =
      take off eh12Bytes ++ [v] ++ drop (off + 1) eh12Bytes
    eh12Bytes :: [Word8]
    eh12Bytes = either (const []) id (ehFrameFor12 exts12 frames12)
    fullNeg12Bytes :: B.ByteString
    fullNeg12Bytes = either (const B.empty) id fullObj12

-- | Slice 12 regression pins: quadword kernel bytes and execution,
-- GER2 and conversion execution, split-CIE head and Full12 image head.
gRegression12 :: [Check]
gRegression12 =
  [ ("regression12-quad-head", take 8 quadProgBytes
      == [0xFF, 0xFF, 0x0F, 0x06, 0x00, 0xC4, 0x80, 0xE8])
  , ("regression12-quad-exec", fmap (`readReg` 4)
      (runQuadLoad12 0x1122334455667788) == Right 0x1122334455667788)
  , ("regression12-ger2-exec", fmap (`readMem64` (buf12 + 48)) runGer212
      == Right 0x41C4000041300000
      && fmap (`readMem64` (buf12 + 56)) runGer212
        == Right 0x4225000042180000)
  , ("regression12-cvt-exec", fmap (`readMem64` (buf12 + 16))
      (runCvt12 0xC0003FC0) == Right 0xC00000003FC00000)
  , ("regression12-eh-head", take 32 full12Eh
      == [0x0C, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
         , 0x01, 0x00, 0x04, 0x78, 0x41, 0x00, 0x00, 0x00]
        ++ [0x0C, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
           , 0x01, 0x00, 0x04, 0x78, 0x41, 0x01, 0x00, 0x00])
  , ("regression12-full-head", B.unpack (B.take 24 fullReg12Bytes)
      == [0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0]
        ++ replicate 8 0
        ++ [1, 0, 21, 0, 1, 0, 0, 0])
  ]
  where
    quadProgBytes :: [Word8]
    quadProgBytes = either (const []) progBytes
      (loadProcFull codeBase 0 [("qcell", qcell12)] quadLoadKernel12)
    full12Eh :: [Word8]
    full12Eh = either (const []) id
      (ehFrameFor12 [("q12a", 0, 48), ("q12b", 48, 44)] frames12)
    fullReg12Bytes :: B.ByteString
    fullReg12Bytes = either (const B.empty) id fullObj12

allChecks :: [Check]
allChecks = concat
  [ gEncode, gMatConst, gNeg, gKernels, gFp, gAbi, gElf
  , gReloc3, gEhFrame, gElfFull, gNeg3, gRegression, gRegression3
  , gEncode4, gAtomic4, gPic4, gConv4, gNeg4, gElfFull4, gRegression4
  , gEncode5, gTls5, gEhFrame5, gElfFull5, gNeg5, gRegression5
  , gEncode6, gVsx6, gLink6, gNeg6, gRegression6
  , gEncode7, gVsx7, gDyn7, gNeg7, gRegression7
  , gEncode8, gAtomic8, gBitcount8, gJmm8, gDyn8, gNeg8, gRegression8
  , gEncode9, gGot9, gVsxPerm9, gVariadic9, gDyn9, gNeg9, gRegression9
  , gEncode10, gSibcall10, gProbe10, gNeg10, gRegression10
  , gEncode11, gLink11, gDyn11, gNeg11, gRegression11
  , gEncode12, gSim12, gEhFrame12, gFull12, gNeg12, gRegression12 ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--emit-full", path] -> emitFull path
    ["--verify-full", path] -> verifyFull path
    ["--emit-full4", path] -> emitFull4 path
    ["--verify-full4", path] -> verifyFull4 path
    ["--emit-full5", path] -> emitFull5 path
    ["--verify-full5", path] -> verifyFull5 path
    ["--emit-full6", path] -> emitFull6 path
    ["--verify-full6", path] -> verifyFull6 path
    ["--emit-full7", path] -> emitFull7 path
    ["--verify-full7", path] -> verifyFull7 path
    ["--emit-full8", path] -> emitFull8A path
    ["--verify-full8", path] -> verifyFull8A path
    ["--emit-full8b", path] -> emitFull8B path
    ["--verify-full8b", path] -> verifyFull8B path
    ["--emit-full9", path] -> emitFull9A path
    ["--verify-full9", path] -> verifyFull9A path
    ["--emit-full9b", path] -> emitFull9B path
    ["--verify-full9b", path] -> verifyFull9B path
    ["--emit-full9c", path] -> emitFull9C path
    ["--verify-full9c", path] -> verifyFull9C path
    ["--emit-dyn11", path] -> emitDyn11A path
    ["--verify-dyn11", path] -> verifyDyn11A path
    ["--emit-dyn11b", path] -> emitDyn11B path
    ["--verify-dyn11b", path] -> verifyDyn11B path
    ["--emit-exec11", path] -> emitExec11 path
    ["--verify-exec11", path] -> verifyExec11 path
    ["--emit-full12", path] -> emitFull12 path
    ["--verify-full12", path] -> verifyFull12 path
    _knownOrEmpty -> runChecks

-- | Write the Slice 3 Full object to @path@ for external structural
-- verification (See Note [PowerPC64 Full objects carry eh_frame]).
emitFull :: FilePath -> IO ()
emitFull path = case fullObj of
  Right bs -> B.writeFile path bs
  Left err -> do
    hPutStrLn stderr ("ppc64-ncg: emit failed: " ++ err)
    exitFailure

-- | Verify the object at @path@ with 'verifyPpc64ObjFull', reporting the
-- symbol and relocation counts. Fails closed on any malformed input.
verifyFull :: FilePath -> IO ()
verifyFull path = do
  bs <- B.readFile path
  case verifyPpc64ObjFull bs of
    Right obj -> putStrLn ("ppc64-ncg: verified "
      ++ show (length (pfoSyms obj)) ++ " symbols, "
      ++ show (length (pfoRelas obj)) ++ " relocations, "
      ++ show (length (pfoEh obj)) ++ " eh_frame bytes")
    Left err -> do
      hPutStrLn stderr ("ppc64-ncg: verify failed: " ++ err)
      exitFailure

-- | Write the Slice 4 Full object to @path@ for external structural
-- verification (See Note [PowerPC64 PIC GOT calls are PCREL34 plus
-- BCTRL]).
emitFull4 :: FilePath -> IO ()
emitFull4 path = case fullObj4 of
  Right bs -> B.writeFile path bs
  Left err -> do
    hPutStrLn stderr ("ppc64-ncg: emit failed: " ++ err)
    exitFailure

-- | Verify the Slice 4 object at @path@ with 'verifyPpc64ObjFull'.
-- Fails closed on any malformed input.
verifyFull4 :: FilePath -> IO ()
verifyFull4 path = do
  bs <- B.readFile path
  case verifyPpc64ObjFull bs of
    Right obj -> putStrLn ("ppc64-ncg: verified "
      ++ show (length (pfoSyms obj)) ++ " symbols, "
      ++ show (length (pfoRelas obj)) ++ " relocations, "
      ++ show (length (pfoEh obj)) ++ " eh_frame bytes")
    Left err -> do
      hPutStrLn stderr ("ppc64-ncg: verify failed: " ++ err)
      exitFailure

-- | Write the Slice 5 Full5 object at @path@ for external structural
-- verification (See Note [PowerPC64 Full5 objects carry localentry and
-- CFI]).
emitFull5 :: FilePath -> IO ()
emitFull5 path = case fullObj5 of
  Right bs -> B.writeFile path bs
  Left err -> do
    hPutStrLn stderr ("ppc64-ncg: emit failed: " ++ err)
    exitFailure

-- | Verify the Slice 5 object at @path@ with 'verifyPpc64ObjFull5'.
-- The per-function frame sizes are the Slice 5 kernel frames.
-- Fails closed on any malformed input.
verifyFull5 :: FilePath -> IO ()
verifyFull5 path = do
  bs <- B.readFile path
  case verifyPpc64ObjFull5 bs frames5 of
    Right (obj, _) -> putStrLn ("ppc64-ncg: verified "
      ++ show (length (pfoSyms obj)) ++ " symbols, "
      ++ show (length (pfoRelas obj)) ++ " relocations, "
      ++ show (length (pfoEh obj)) ++ " eh_frame bytes")
    Left err -> do
      hPutStrLn stderr ("ppc64-ncg: verify failed: " ++ err)
      exitFailure

-- | Write the Slice 6 Full6 object at @path@ for external structural
-- verification (See Note [PowerPC64 TOC-to-PCREL relaxation]).
emitFull6 :: FilePath -> IO ()
emitFull6 path = case fullObj6 of
  Right bs -> B.writeFile path bs
  Left err -> do
    hPutStrLn stderr ("ppc64-ncg: emit failed: " ++ err)
    exitFailure

-- | Verify the Slice 6 object at @path@ with 'verifyPpc64ObjFull5'.
-- The per-function frame sizes are the Slice 6 kernel frames.
-- Fails closed on any malformed input.
verifyFull6 :: FilePath -> IO ()
verifyFull6 path = do
  bs <- B.readFile path
  case verifyPpc64ObjFull5 bs frames6 of
    Right (obj, _) -> putStrLn ("ppc64-ncg: verified "
      ++ show (length (pfoSyms obj)) ++ " symbols, "
      ++ show (length (pfoRelas obj)) ++ " relocations, "
      ++ show (length (pfoEh obj)) ++ " eh_frame bytes")
    Left err -> do
      hPutStrLn stderr ("ppc64-ncg: verify failed: " ++ err)
      exitFailure

-- | Write the Slice 7 shared object at @path@ for external structural
-- verification (See Note [PowerPC64 dynamic shared objects] in
-- Ppc64Elf64Writer).
emitFull7 :: FilePath -> IO ()
emitFull7 path = case fullObj7 of
  Right bs -> B.writeFile path bs
  Left err -> do
    hPutStrLn stderr ("ppc64-ncg: emit failed: " ++ err)
    exitFailure

-- | Verify the Slice 7 object at @path@ with 'verifyPpc64DynObj'.
-- Fails closed on any malformed input.
verifyFull7 :: FilePath -> IO ()
verifyFull7 path = do
  bs <- B.readFile path
  case verifyPpc64DynObj bs of
    Right (obj, _) -> putStrLn ("ppc64-ncg: verified "
      ++ show (length (pdoSyms obj)) ++ " symbols, "
      ++ show (length (pdoImports obj)) ++ " imports, "
      ++ show (length (pdoRelas obj)) ++ " relocations, "
      ++ show (length (pdoGot obj)) ++ " got bytes, "
      ++ show (length (pdoPlt obj)) ++ " plt bytes")
    Left err -> do
      hPutStrLn stderr ("ppc64-ncg: verify failed: " ++ err)
      exitFailure

-- | Write the Slice 8 provider shared object at @path@ for external
-- structural verification
-- (See Note [PowerPC64 dynamic shared objects] in Ppc64Elf64Writer).
emitFull8A :: FilePath -> IO ()
emitFull8A path = case fullObj8A of
  Right bs -> B.writeFile path bs
  Left err -> do
    hPutStrLn stderr ("ppc64-ncg: emit failed: " ++ err)
    exitFailure

-- | Verify the Slice 8 provider object at @path@ with
-- 'verifyPpc64DynObj'. Fails closed on any malformed input.
verifyFull8A :: FilePath -> IO ()
verifyFull8A path = do
  bs <- B.readFile path
  case verifyPpc64DynObj bs of
    Right (obj, _) -> putStrLn ("ppc64-ncg: verified "
      ++ show (length (pdoSyms obj)) ++ " symbols, "
      ++ show (length (pdoImports obj)) ++ " imports, "
      ++ show (length (pdoRelas obj)) ++ " relocations, "
      ++ show (length (pdoGot obj)) ++ " got bytes, "
      ++ show (length (pdoPlt obj)) ++ " plt bytes")
    Left err -> do
      hPutStrLn stderr ("ppc64-ncg: verify failed: " ++ err)
      exitFailure

-- | Write the Slice 8 consumer shared object at @path@ for external
-- structural verification (the cross-DSO TOC save\/restore caller).
emitFull8B :: FilePath -> IO ()
emitFull8B path = case fullObj8B of
  Right bs -> B.writeFile path bs
  Left err -> do
    hPutStrLn stderr ("ppc64-ncg: emit failed: " ++ err)
    exitFailure

-- | Verify the Slice 8 consumer object at @path@ with
-- 'verifyPpc64DynObj'. Fails closed on any malformed input.
verifyFull8B :: FilePath -> IO ()
verifyFull8B path = do
  bs <- B.readFile path
  case verifyPpc64DynObj bs of
    Right (obj, _) -> putStrLn ("ppc64-ncg: verified "
      ++ show (length (pdoSyms obj)) ++ " symbols, "
      ++ show (length (pdoImports obj)) ++ " imports, "
      ++ show (length (pdoRelas obj)) ++ " relocations, "
      ++ show (length (pdoGot obj)) ++ " got bytes, "
      ++ show (length (pdoPlt obj)) ++ " plt bytes")
    Left err -> do
      hPutStrLn stderr ("ppc64-ncg: verify failed: " ++ err)
      exitFailure

-- | Write the Slice 9 provider shared object at @path@ for external
-- structural verification
-- (See Note [PowerPC64 dynamic shared objects] in Ppc64Elf64Writer).
emitFull9A :: FilePath -> IO ()
emitFull9A path = case fullObj9A of
  Right bs -> B.writeFile path bs
  Left err -> do
    hPutStrLn stderr ("ppc64-ncg: emit failed: " ++ err)
    exitFailure

-- | Verify the Slice 9 provider object at @path@ with
-- 'verifyPpc64DynObj'. Fails closed on any malformed input.
verifyFull9A :: FilePath -> IO ()
verifyFull9A path =
  verifyDyn9 path "provider"

-- | Write the Slice 9 middle shared object at @path@ for external
-- structural verification (the single-edge forwarder).
emitFull9B :: FilePath -> IO ()
emitFull9B path = case fullObj9B of
  Right bs -> B.writeFile path bs
  Left err -> do
    hPutStrLn stderr ("ppc64-ncg: emit failed: " ++ err)
    exitFailure

-- | Verify the Slice 9 middle object at @path@ with
-- 'verifyPpc64DynObj'. Fails closed on any malformed input.
verifyFull9B :: FilePath -> IO ()
verifyFull9B path =
  verifyDyn9 path "middle"

-- | Write the Slice 9 consumer shared object at @path@ for external
-- structural verification (the GOT-indirect two-edge caller).
emitFull9C :: FilePath -> IO ()
emitFull9C path = case fullObj9C of
  Right bs -> B.writeFile path bs
  Left err -> do
    hPutStrLn stderr ("ppc64-ncg: emit failed: " ++ err)
    exitFailure

-- | Verify the Slice 9 consumer object at @path@ with
-- 'verifyPpc64DynObj'. Fails closed on any malformed input.
verifyFull9C :: FilePath -> IO ()
verifyFull9C path =
  verifyDyn9 path "consumer"

-- | Write the Slice 11 IFUNC provider shared object at @path@ for
-- external structural verification
-- (See Note [PowerPC64 IFUNC shared objects] in Ppc64Elf64Writer).
emitDyn11A :: FilePath -> IO ()
emitDyn11A path = case fullObj11A of
  Right bs -> B.writeFile path bs
  Left err -> do
    hPutStrLn stderr ("ppc64-ncg: emit failed: " ++ err)
    exitFailure

-- | Verify the Slice 11 provider object at @path@ with
-- 'verifyPpc64DynObjIFunc', reporting the symbol, relocation,
-- @.rela.plt@, @.got@ and @.plt@ counts. Fails closed on any malformed
-- input.
verifyDyn11A :: FilePath -> IO ()
verifyDyn11A path = do
  bs <- B.readFile path
  case verifyPpc64DynObjIFunc bs of
    Right (obj, others, pltRelas) -> putStrLn ("ppc64-ncg: verified "
      ++ show (length (pdoSyms obj)) ++ " symbols, "
      ++ show (length others) ++ " localentries, "
      ++ show (length (pdoRelas obj)) ++ " relocations, "
      ++ show (length pltRelas) ++ " pltrelas "
      ++ show (map relocNumber (map dynRelaKind pltRelas)) ++ ", "
      ++ show (length (pdoGot obj)) ++ " got bytes, "
      ++ show (length (pdoPlt obj)) ++ " plt bytes")
    Left err -> do
      hPutStrLn stderr ("ppc64-ncg: verify failed: " ++ err)
      exitFailure

-- | Write the Slice 11 consumer shared object at @path@ for external
-- structural verification (the cross-DSO @%r2@ save\/restore caller).
emitDyn11B :: FilePath -> IO ()
emitDyn11B path = case fullObj11B of
  Right bs -> B.writeFile path bs
  Left err -> do
    hPutStrLn stderr ("ppc64-ncg: emit failed: " ++ err)
    exitFailure

-- | Verify the Slice 11 consumer object at @path@ with
-- 'verifyPpc64DynObj'. Fails closed on any malformed input.
verifyDyn11B :: FilePath -> IO ()
verifyDyn11B path = do
  bs <- B.readFile path
  case verifyPpc64DynObj bs of
    Right (obj, _) -> putStrLn ("ppc64-ncg: verified "
      ++ show (length (pdoSyms obj)) ++ " symbols, "
      ++ show (length (pdoImports obj)) ++ " imports, "
      ++ show (length (pdoRelas obj)) ++ " relocations, "
      ++ show (length (pdoGot obj)) ++ " got bytes, "
      ++ show (length (pdoPlt obj)) ++ " plt bytes")
    Left err -> do
      hPutStrLn stderr ("ppc64-ncg: verify failed: " ++ err)
      exitFailure

-- | Write the Slice 11 TLS executable at @path@ for external
-- structural verification
-- (See Note [PowerPC64 TLS executable images] in Ppc64Elf64Writer).
emitExec11 :: FilePath -> IO ()
emitExec11 path = case fullObjExec11 of
  Right bs -> B.writeFile path bs
  Left err -> do
    hPutStrLn stderr ("ppc64-ncg: emit failed: " ++ err)
    exitFailure

-- | Verify the Slice 11 TLS executable at @path@ with
-- 'verifyPpc64ExecTLS', reporting the @.text@\/@.tdata@ sizes and the
-- @PT_TLS@ flags. Fails closed on any malformed input.
verifyExec11 :: FilePath -> IO ()
verifyExec11 path = do
  bs <- B.readFile path
  case verifyPpc64ExecTLS bs of
    Right obj -> putStrLn ("ppc64-ncg: verified "
      ++ show (length (pxoText obj)) ++ " text bytes, "
      ++ show (length (pxoTls obj)) ++ " tls bytes, "
      ++ "tls flags " ++ show (pxoTlsFlags obj))
    Left err -> do
      hPutStrLn stderr ("ppc64-ncg: verify failed: " ++ err)
      exitFailure

-- | Write the Slice 12 Full12 object at @path@ for external structural
-- verification (See Note [PowerPC64 Slice 12 split-CIE unwinding] in
-- Ppc64Elf64Writer).
emitFull12 :: FilePath -> IO ()
emitFull12 path = case fullObj12 of
  Right bs -> B.writeFile path bs
  Left err -> do
    hPutStrLn stderr ("ppc64-ncg: emit failed: " ++ err)
    exitFailure

-- | Verify the Slice 12 object at @path@ with 'verifyPpc64ObjFull12'.
-- The per-function frame sizes are the Slice 12 kernel frames.
-- Fails closed on any malformed input.
verifyFull12 :: FilePath -> IO ()
verifyFull12 path = do
  bs <- B.readFile path
  case verifyPpc64ObjFull12 bs frames12 of
    Right (obj, _) -> putStrLn ("ppc64-ncg: verified "
      ++ show (length (pfoSyms obj)) ++ " symbols, "
      ++ show (length (pfoRelas obj)) ++ " relocations, "
      ++ show (length (pfoEh obj)) ++ " eh_frame bytes")
    Left err -> do
      hPutStrLn stderr ("ppc64-ncg: verify failed: " ++ err)
      exitFailure

-- | Verify the Slice 9 shared object at @path@ (which of the triple is
-- named only for the failure message).
verifyDyn9 :: FilePath -> String -> IO ()
verifyDyn9 path _who = do
  bs <- B.readFile path
  case verifyPpc64DynObj bs of
    Right (obj, _) -> putStrLn ("ppc64-ncg: verified "
      ++ show (length (pdoSyms obj)) ++ " symbols, "
      ++ show (length (pdoImports obj)) ++ " imports, "
      ++ show (length (pdoRelas obj)) ++ " relocations, "
      ++ show (length (pdoGot obj)) ++ " got bytes, "
      ++ show (length (pdoPlt obj)) ++ " plt bytes")
    Left err -> do
      hPutStrLn stderr ("ppc64-ncg: verify failed: " ++ err)
      exitFailure

runChecks :: IO ()
runChecks = do
  results <- mapM runOne allChecks
  let total = length results
      failed = length (filter not results)
  putStrLn ("ppc64-ncg: " ++ show (total - failed) ++ "/" ++ show total ++ " passed")
  if failed /= 0
    then do
      hPutStrLn stderr ("ppc64-ncg: " ++ show failed ++ " FAILURES")
      exitFailure
    else return ()
  where
    runOne :: Check -> IO Bool
    runOne (label, ok) = do
      putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
      return ok
