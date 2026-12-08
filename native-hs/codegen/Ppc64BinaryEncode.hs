-- SPDX-License-Identifier: Apache-2.0
-- | Slices 1--2: PowerPC64 little-endian (@ppc64le@, ELFv2 ABI) NCG binary
-- encoder.
--
-- Covers the literal-pool-free Slice 1 subset: 32x64-bit GPRs (@%r0@..@%r31@),
-- D-form @ADDI@\/@ADDIS@\/@ORI@\/@ORIS@, @LI@\/@LIS@ idioms, X-form arithmetic
-- (@ADD@\/@SUBF@\/@MULLD@\/@DIVD@\/@AND@\/@OR@\/@XOR@), shifts
-- (@SLD@\/@SRD@\/@SRAD@), DS-form @LD@\/@STD@ spills, X-form @CMPD@, B-form
-- @BC@, I-form @B@\/@BL@ (including tail-call @B@ after an ELFv2 frame
-- tear-down), XL-form @BLR@, XFX-form @MFLR@\/@MTLR@, and the
-- @LI@\/@ORI@\/@SLD@ 64-bit materialisation of 'matConst'; plus the Slice 2
-- IEEE-754 double-precision subset over 32x64-bit FPRs (@%f0@..@%f31@):
-- D-form @LFD@\/@STFD@, @PO=63@ arithmetic (@FADD@\/@FSUB@\/@FMUL@\/@FDIV@),
-- @FCMPU@, and conversions (@FCFID@\/@FCTIDZ@). All multi-byte fields are
-- little-endian. Multi-argument ELFv2 calls pass @%r3@..@%r10@ and
-- @%f1@..@%f13@ in registers with further words spilled above the 32-byte
-- ELFv2 parameter\/TOC save area (see Note [PowerPC64 ELFv2 multi-argument
-- spills]); the kernels in 'Ppc64NcgCheck' pin that layout.
--
-- Opcode provenance: Power ISA 3.0, Book I: D-form @ADDI=14@, @ADDIS=15@,
-- @ORI=24@, @ORIS=25@, @BC=16@, @B=18@, @LFD=50@, @STFD=54@; DS-form
-- @LD=58@, @STD=62@; X-form @PO=31@ with @ADD=266@, @SUBF=40@, @MULLD=233@,
-- @DIVD=489@, @AND=28@, @OR=444@, @XOR=316@, @SLD=27@, @SRD=539@,
-- @SRAD=794@, @CMPD@ (@XO=0@, @L=1@), @MFLR@ (@XO=339@, @SPR=256@),
-- @MTLR@ (@XO=467@, @SPR=256@); @PO=63@ with @FADD=21@, @FSUB=20@,
-- @FMUL=25@, @FDIV=18@, @FCMPU@ (@XO=0@), @FCFID=846@, @FCTIDZ=815@,
-- @FRSP=12@, @FCTIWZ=15@; X-form @PO=31@ with @LWARX=20@, @LDARX=84@,
-- @STWCX=150@, @STDCX=214@, @MFVSRD=179@, @MTVSRD=178@, @SYNC=598@,
-- @MTCTR@ (@SPR=9@, @XO=467@); XL-form @PO=19@, @BLR@ (@BO=20@, @XO=16@),
-- @BCTR@\/@BCTRL@ (@BO=20@, @XO=528@); prefixed @PO=1@ with the
-- PC-relative @R@ bit. Corroborated against the fixed
-- encodings @BLR=0x4E800020@, @BCTR=0x4E800420@, @MFLR %r0=0x7C0802A6@,
-- @MTLR %r0=0x7C0803A6@, @ADDI %r3,%r3,1=0x38630001@,
-- @LWSYNC=0x7C2004AC@, @HWSYNC=0x7C0004AC@,
-- @FADD %f0,%f0,%f0=0xFC00002A@,
-- @FSUB %f0,%f0,%f0=0xFC000028@, @FMUL %f0,%f0,%f0=0xFC000032@ and
-- @FDIV %f0,%f0,%f0=0xFC000024@.
-- Relocation numbers follow the ELFv2\/glibc @EM_PPC64@ table from memory:
-- @R_PPC64_REL24=10@ (shared with @R_PPC_REL24@, used for 26-bit branch
-- displacements), @R_PPC64_TOC16_HA=50@, @R_PPC64_TOC16_LO_DS=52@,
-- @R_PPC64_PCREL34=132@ (binutils @include\/elf\/ppc64.h@, corroborated by
-- Apple @objdump@ printing @R_PPC64_PCREL34@).
-- Slice 5 TLS numbers (@R_PPC64_TPREL16_LO=70@, @R_PPC64_TPREL16_HA=72@,
-- @R_PPC64_GOT_TPREL16_DS=87@) come from the same @binutils@ table
-- (corroborated by a source fetch during development).
--
-- Slice 3 adds real TOC access instructions
-- (See Note [PowerPC64 TOC access sequence]) and documents external PLT
-- calls (See Note [PowerPC64 PLT calls are REL24 to UNDEF]).
--
-- Slice 4 adds POWER10 PC-relative prefixed loads\/stores
-- (See Note [PowerPC64 PC-relative prefixed loads and stores]), memory
-- barriers and atomic load-reserve\/store-conditional pairs
-- (See Note [PowerPC64 atomic LL/SC and barriers]), IEEE-754 scalar
-- single-precision conversions plus VSX scalar moves
-- (See Note [PowerPC64 VSX scalar conversions]), and count-register
-- branches for PIC GOT-indirect calls
-- (See Note [PowerPC64 PIC GOT calls are PCREL34 plus BCTRL]).
--
-- Slice 5 adds POWER10 \/ ELFv2 thread-local storage access through the
-- thread pointer @%r13@: a Local-Exec @ADDIS@\/@ADDI@ pair
-- (@R_PPC64_TPREL16_HA@\/@R_PPC64_TPREL16_LO@) and an Initial-Exec
-- GOT-slot @LD@ (@R_PPC64_GOT_TPREL16_DS@)
-- (See Note [PowerPC64 TLS thread-pointer sequences]), plus the ELFv2
-- local-entry @st_other@ codec for GOTless versus TOC-using callees
-- (See Note [PowerPC64 ELFv2 local entry points]).
--
-- Slice 6 adds POWER9\/10 VSX 128-bit quadword SIMD over @VS0@..@VS63@
-- (See Note [PowerPC64 VSX quadword SIMD]): DQ-form @LXV@\/@STXV@
-- quadword loads\/stores, lane-wise double-precision @XVADDDP@\/
-- @XVMULDP@, and @XXLXOR@, plus the ELFv2 TOC-to-PCREL relaxation
-- contract used by the link step
-- (See Note [PowerPC64 TOC-to-PCREL relaxation]).
--
-- Slice 7 adds POWER9\/10 VSX lane permute\/compare, word-and-splat and
-- fused multiply-add over @VS0@..@VS63@
-- (See Note [PowerPC64 VSX permute/compare/FMA]), plus the ELFv2 dynamic
-- relocation kinds (@R_PPC64_JMP_SLOT@, @R_PPC64_RELATIVE@) applied by the
-- shared-object loader
-- (See Note [PowerPC64 dynamic JMP_SLOT/RELATIVE relocations]).
--
-- Slice 8 adds POWER10 ELFv2 128-bit quadword atomics (@PLQARX@,
-- @PSTQCX.@) with an even-register-pair contract and 16-byte effective
-- addresses (See Note [PowerPC64 quadword atomics and barriers]), the
-- remaining barrier forms (@PISYNC@, @PNOP@ alongside the Slice 4
-- @PLWSYNC@\/@PHWSYNC@), and POWER bit-count\/permute instructions
-- (@PPOPCNTD@, @PCNTTZD@, @PCNTTZW@, @PBPERMD@)
-- (See Note [PowerPC64 bit-count and permute]).
--
-- Slice 9 adds the POWER10 ELFv2 large code model and GOT-relative
-- PC-relative pairs (@PPLWA_PC@ word-algebraic loads plus @PPLD_GOTPC@\/
-- @PPSTD_GOTPC@ GOT-slot loads\/stores through @R_PPC64_PCREL34=132@ and
-- @R_PPC64_GOT_PCREL34=133@), the VSX byte permute @PXXPERM@, the
-- with-update store @PSTDU@ behind the ELFv2 variadic parameter save
-- area (See Note [PowerPC64 GOT PCREL34 large model],
-- See Note [PowerPC64 VSX byte permute] and
-- See Note [PowerPC64 ELFv2 variadic save area]). A Slice 9 pair carries a
-- 64-byte containment contract enforced without disturbing established
-- layouts: @RK_GOT_PCREL34@ pairs must not cross a 64-byte boundary at
-- link time, and @plwa@ (@LWZ@-suffix) pairs must not cross one at
-- decode time. Every prefix must carry the PC-relative @R@ bit, and
-- every suffix must be an @LD@, @STD@ or @LWZ@ (@plwa@) template with a
-- zero @RA@ field.
--
-- Slice 10 adds ELFv2 tail-call sibcalls with TOC-domain consistency
-- (See Note [PowerPC64 ELFv2 tail-call sibcalls]), the stack-limit
-- check and guard-page probe loop
-- (See Note [PowerPC64 stack probes and guard pages]), and the GHC STG
-- pinned multi-register convention
-- (See Note [PowerPC64 GHC STG register convention]).
--
-- Slice 11 adds ELFv2 dynamic PLT calls with caller-side @%r2@ save and
-- restore plus the @R_PPC64_REL24@ versus @R_PPC64_REL24_NOTOC@ call
-- variant selected by the callee local entry
-- (See Note [PowerPC64 ELFv2 dynamic PLT calls and TOC save]), the
-- General-Dynamic (@__tls_get_addr@) and Initial-Exec GOT TLS sequences
-- (See Note [PowerPC64 ELFv2 TLS General-Dynamic and Initial-Exec]),
-- and GNU IFUNC resolvers applied through @R_PPC64_IRELATIVE@
-- (See Note [PowerPC64 ELFv2 GNU IFUNC resolvers]).
--
-- Slice 12 adds POWER10 PC-relative prefixed quadword (@PLQ@\/@PSTQ@) and
-- word (@PLWZ@) pairs alongside the Slice 4\/9 doubleword forms
-- (See Note [PowerPC64 Slice 12 prefixed quadword pairs]), POWER10 VSX
-- SIMD @bf16@ outer-product and convert instructions (@XVBF16GER2@,
-- @XVCVBF16SPN@) over @VS0@..@VS63@
-- (See Note [PowerPC64 Slice 12 VSX BF16 SIMD]), and ELFv2 multi-CIE
-- @.eh_frame@ split-personality unwinding with @DW_CFA_restore@ and
-- @DW_CFA_val_expression@ programs
-- (See Note [PowerPC64 Slice 12 split-CIE unwinding]).
--
-- Note [PowerPC64 TOC access sequence]:
-- An ELFv2 TOC slot at @tocBase + off@ is read with an @ADDIS@\/@LD@ pair
-- through the TOC base pointer @%r2@ (which every kernel preserves):
-- @PADDIS_TOC rt sym@ (@ADDIS rt,%r2,0@ template, @RK_TOC16_HA@) followed
-- by @PLD_TOC rt sym@ (@LD rt,0(%r2)@ template, @RK_TOC16_LO_DS@). The
-- 'Ppc64SimOracle.loadProcFull' linker resolves both against the TOC base
-- plus the absolute slot address, exactly as a static linker would.
-- (See Note [PowerPC64 PLT calls are REL24 to UNDEF].)
--
-- Note [PowerPC64 PLT calls are REL24 to UNDEF]:
-- A @PBL@ whose target is listed in the Full emitter's external set (see
-- 'Ppc64Elf64Writer.emitPpc64ObjFull') is kept as an @R_PPC64_REL24@
-- relocation against an @UNDEF FUNC@ symbol: the ELFv2 PLT call
-- convention. Intra-object @PBL@ targets keep resolving statically.
-- (See Note [PowerPC64 TOC access sequence].)
--
-- Note [PowerPC64 PC-relative prefixed loads and stores]:
-- A Slice 4 PC-relative doubleword access is an 8-byte POWER10-style
-- pair: a @PO=1@ prefix word carrying the PC-relative @R@ bit plus the
-- high 20 bits of the word offset, followed by a classic DS-form @LD@
-- (@PO=58@) or @STD@ (@PO=62@) suffix holding the low 14 bits. The link
-- step ('resolvePrefReloc') splits the word-aligned @target - site@
-- delta (@q = d `div` 4@, signed 34 bits) into @hi20 = (q `shiftR` 14)@
-- and @lo14 = q .&. 0x3FFF@ and ORs them into zero placeholders; the
-- oracle decodes the pair back through the same split. Out-of-range or
-- misaligned deltas, a prefix without @PO=1@\/@R@, and a suffix outside
-- @LD@\/@STD@ fail closed. The layout is the Slice 4 work-order
-- contract (POWER10-style @PO=1@ prefix plus @LD@\/@STD@ suffix); byte
-- identity with hardware @pld@ is not claimed.
-- (See Note [PowerPC64 PIC GOT calls are PCREL34 plus BCTRL].)
--
-- Note [PowerPC64 atomic LL/SC and barriers]:
-- @PLWARX@\/@PLDARX@ (@PO=31@, @XO=20@\/@84@, @Rc=0@) load a word or
-- doubleword and take a single-threaded reservation on its address; a
-- misaligned effective address fails closed. @PSTWCX@\/@PSTDCX@
-- (@XO=150@\/@214@) require @Rc=1@ and store only when the reservation
-- still covers the same address and width, reporting success in @CR0@
-- (@EQ=1@) exactly as polled by a @PBC@ retry loop; any other store
-- clears the reservation. @PLWSYNC@ (@SYNC L=1 = 0x7C2004AC@) and
-- @PHWSYNC@ (@SYNC L=0 = 0x7C0004AC@) are ordering barriers that the
-- sequential oracle executes as no-ops; @SYNC L>=2@ fails closed as a
-- reserved form.
-- (See Note [PowerPC64 PC-relative prefixed loads and stores].)
--
-- Note [PowerPC64 VSX scalar conversions]:
-- @PFRSP@ (@PO=63@, @XO=12@) rounds a double to single precision (host
-- @Float@ round trip, bit-for-bit through the oracle), @PFCTIWZ@
-- (@XO=15@) truncates a double to a zero-extended 32-bit int and fails
-- closed on @NaN@, infinities and out-of-@int32@-range doubles, and
-- @PMFVSRD@\/@PMTVSRD@ (@PO=31@, @XO=179@\/@178@) move raw 64-bit scalar
-- patterns between a GPR and a VSX scalar (floating-point) register.
-- The @FRA@ field of the @PO=63@ conversions, the @RA@ field of
-- @PMFVSRD@ and the @RB@ field of @PMTVSRD@ are reserved zero and fail
-- closed when nonzero.
-- (See Note [PowerPC64 atomic LL/SC and barriers].)
--
-- Note [PowerPC64 PIC GOT calls are PCREL34 plus BCTRL]:
-- A position-independent GOT-indirect call loads the callee address
-- from its GOT slot with @PPLD_PC@ (an @R_PPC64_PCREL34@ relocation
-- against the absolute slot symbol, resolved @target - site@ exactly
-- like @REL24@), moves it to the count register with @PMTCTR@ and
-- transfers control with @PBCTRL@, which sets @LR@ to the return
-- address exactly like @PBL@. The caller keeps its ELFv2 frame across
-- the call, so the sequence composes with ordinary framed calls.
-- (See Note [PowerPC64 PC-relative prefixed loads and stores].)
--
-- Note [PowerPC64 TLS thread-pointer sequences]:
-- Slice 5 models the two ELFv2 thread-local access sequences the
-- work order names. Local-Exec is an @ADDIS@\/@ADDI@ pair through the
-- thread pointer @%r13@: @PADDIS_TPREL rt sym@ (@ADDIS rt,%r13,0@
-- template, @RK_TPREL16_HA@) followed by @PPADDI_TPREL rt sym@
-- (@ADDI rt,rt,0@ template, @RK_TPREL16_LO@), exactly the shape GCC
-- emits for @-ftls-model=local-exec@. Initial-Exec is a single GOT-slot
-- @LD@ through the thread pointer: @PLD_GOTTPREL rt sym@
-- (@LD rt,0(%r13)@ template, @RK_GOT_TPREL16_DS@). Relocation numbers
-- follow @binutils\/include\/elf\/ppc64.h@: @R_PPC64_TPREL16_LO=70@,
-- @R_PPC64_TPREL16_HA=72@, @R_PPC64_GOT_TPREL16_DS=87@. The link step
-- ('Ppc64SimOracle.loadProcFullTP') resolves them against the thread
-- pointer value exactly like TOC relocations resolve against @%r2@
-- (See Note [PowerPC64 TOC access sequence]): the @HA@ high-adjusted
-- half, the D-form @LO@ low half, and the DS-form GOT low part all
-- split the signed @target - tp@ delta, failing closed when it leaves
-- the 32-bit TPREL window or breaks DS alignment. A linked
-- Initial-Exec slot holds the TP offset and the kernel adds @%r13@ to
-- reach the variable, exactly like the ABI sequence. Byte identity
-- with hardware TLS descriptors is not claimed; the contract is the
-- triple of relocation numbers, the @%r13@ base register, and the
-- oracle resolution math.
-- (See Note [PowerPC64 ELFv2 local entry points].)
--
-- Note [PowerPC64 ELFv2 local entry points]:
-- An ELFv2 function may have two entries: the global entry (which
-- establishes @%r2@ for TOC-using callees with a two-instruction
-- setup) and the local entry (used by local callers that already hold
-- @%r2@). The offset from global to local entry is encoded in the top
-- three bits of the symbol @st_other@ field (@STO_PPC64_LOCAL_BIT=5@,
-- mask @0xE0@ per the ELFv2 ABI): @Val = st_other >> 5@ selects the
-- offset @((1 << Val) >> 2) << 2@, so @Val 0@ means a single entry
-- (@.localentry 0@, GOTless callees, @st_other 0x00@) and @Val 3@
-- means an 8-byte prologue skip (@.localentry 8@, TOC-using callees,
-- @st_other 0x60@). @Val 1@ and @Val 7@ are reserved and fail closed.
-- 'localEntryStOther' encodes the two work-order entries (@0@ and @8@);
-- 'stOtherLocalEntry' decodes every @Val@, refusing the reserved pair.
-- (See Note [PowerPC64 TLS thread-pointer sequences].)
--
-- Note [PowerPC64 VSX quadword SIMD]:
-- Slice 6 models 128-bit VSX vectors as ordered lane pairs @(lo, hi)@ of
-- raw 64-bit patterns, addressed by 6-bit vector registers @VS0@..@VS63@
-- ('VReg', built by 'mkVReg'; raw 'VReg' values outside @0..63@ fail
-- closed at encode time). @PLXV@\/@PSTXV@ are DQ-form quadword accesses
-- with @PO=61@: the 6-bit @XT@ splits into a low 5-bit field plus a high
-- bit at word bit 3, the signed @DQ@ offset occupies a 12-bit field at
-- bits 4--15 holding @DQ `div` 16@ (so every encoded offset is a multiple
-- of 16 and out-of-range or unaligned offsets fail closed), word bit 1
-- selects store, and bits 0 and 2 are reserved zero. @PXVADDDP@\/
-- @PXVMULDP@\/@PXXLXOR@ use @PO=60@ with a 7-bit @XO@ (@33@\/@49@\/@97@)
-- at bits 2--8, the three 5-bit low register fields in the X-form slots,
-- the three high bits at words bits 1\/9\/10, and @Rc@ at bit 0 (record
-- forms fail closed). The oracle executes lane-wise IEEE-754 arithmetic
-- bit-for-bit through host double round trips and bitwise @XXLXOR@
-- exactly; misaligned effective addresses fail closed at run time.
-- (See Note [PowerPC64 TOC-to-PCREL relaxation].)
--
-- Note [PowerPC64 TOC-to-PCREL relaxation]:
-- An ELFv2 TOC access pair ('tocPair': @ADDIS@\/@LD@ through @%r2@ with
-- @RK_TOC16_HA@\/@RK_TOC16_LO_DS@) relaxes to a single PC-relative
-- doubleword load ('PPLD_PC', @RK_PCREL34@) exactly when the word-aligned
-- @target - site@ delta fits the signed 34-bit PCREL34 window that
-- 'resolvePrefReloc' accepts. 'canRelaxTocToPcrel' is that predicate
-- (site, then target); the oracle pins the semantic agreement by running
-- the pair and the relaxed load against the same absolute slot. A
-- relaxed sequence keeps the @R_PPC64_PCREL34@ relocation class, so
-- Apple @llvm-objdump@ agreement on the class is preserved across the
-- relaxation. Cross-module tail calls need no relaxation of their own:
-- they stay @R_PPC64_REL24@ branches resolved by the multi-object link
-- step ('Ppc64SimOracle.loadProcMulti').
-- (See Note [PowerPC64 VSX quadword SIMD].)
--
-- Note [PowerPC64 VSX permute/compare/FMA]:
-- Slice 7 extends the @PO=60@ VSX arithmetic block
-- (See Note [PowerPC64 VSX quadword SIMD]) with lane permute, ordered
-- double-precision compare and fused multiply-add over the same
-- @(lo, hi)@ lane model, plus an X-form word-and-splat move. @PXXPERMDI@
-- (@XT,XA,XB,DM@) carries the 2-bit doubleword-permute mask @DM@ at word
-- bits 1--2 with the 6-bit @XO@ remainder (@2@) at bits 3--8: @DM@ bit 0
-- selects the low-lane source (@0 = XA@, @1 = XB@) and bit 1 the high-lane
-- source, so @DM=0@ copies @XA@ and @DM=3@ copies @XB@. The @XT@ high bit
-- rides at word bit 0 (there is no record form: a set bit 0 is the high
-- register bit, never @Rc@), the @XA@\/@XB@ high bits stay at bits 9\/10,
-- and every @DM@ in @0..3@ is valid while anything else fails closed at
-- encode time. @PXVMADDADP@ (@XO=39@) is the type-A fused multiply-add
-- @XT <- XA*XB+XT@ lane-wise in double precision; the oracle models it
-- with two host roundings (multiply, then add) and pins that deviation
-- from single-rounding hardware in the differential suite. @PXVCMPGEDP@
-- (@XO=78@) is the ordered greater-or-equal compare: each lane is
-- all-ones when @XA >= XB@ on finite-or-infinite doubles and zero
-- otherwise (@NaN@ lanes compare false). @PMTVSRWS@ (@PO=31@, @XO=178@,
-- @RB=2@) moves the low 32 bits of a GPR into every word element of a
-- @VS0@..@VS63@ register; the @RB=2@ selector shares the @MTVSRD@
-- extended opcode while @RB=0@ stays @MTVSRD@ and every other @RB@ value
-- (including @RB=1@) fails closed, preserving the Slice 4 reserved-field
-- refusal.
-- (See Note [PowerPC64 VSX quadword SIMD].)
--
-- Note [PowerPC64 quadword atomics and barriers]:
-- Slice 8 models the POWER10 ELFv2 128-bit quadword load-reserve and
-- store-conditional pair plus the remaining barrier forms. @PLQARX@
-- (@PO=31@, @XO=276@, @Rc=0@) loads the 16-byte quadword at its indexed
-- effective address into the even register pair @RTp:RTp+1@ and takes a
-- 16-byte reservation; @PSTQCX@ (@PO=31@, @XO=182@, @Rc=1@) stores the
-- even pair @RSp:RSp+1@ only when the reservation still covers the same
-- 16-byte address, reporting success in @CR0@ (@EQ=1@) exactly like the
-- Slice 4 word\/doubleword pair. An odd @RTp@\/@RSp@ fails closed at
-- encode time (the pair would overlap a neighbour), a @PSTQCX@ without
-- @Rc=1@ or a @PLQARX@ with @Rc=1@ fails closed at decode time, and a
-- non-16-aligned effective address fails closed at run time
-- (See Note [PowerPC64 atomic LL/SC and barriers]). @PISYNC@ (@PO=19@,
-- @XO=150@, @BO=0@, @BI=0@, @LK=0@) is the instruction-synchronisation
-- barrier and @PNOP@ (@ORI 0,0,0 = 0x60000000@) the ELFv2 cross-DSO call
-- nop slot: a cross-DSO @PBL sym\@plt@ must be followed by @PNOP@ (the
-- linker rewrites the slot to the @LD %r2@ TOC restore on a local bind),
-- enforced by 'Ppc64SimOracle.checkPltNopSlots'.
-- Corroborated against binutils\/QEMU\/OpenJDK opcode tables (@LQARX@
-- @XO=276@, @STQCX@ @XO=182@) and the fixed @ISYNC=0x4C00012C@ encoding.
-- (See Note [PowerPC64 bit-count and permute].)
--
-- Note [PowerPC64 bit-count and permute]:
-- Slice 8 models the POWER population-count, count-trailing-zeros and
-- bit-permute instructions over GPRs. @PPOPCNTD@ (@PO=31@, @XO=506@)
-- counts the set bits of @RA@ into @RT@; @PCNTTZD@ (@PO=31@, @XO=570@)
-- and @PCNTTZW@ (@PO=31@, @XO=538@) count the trailing zero bits of the
-- doubleword and of the low word respectively (64 and 32 on a zero
-- input); @PBPERMD@ (@PO=31@, @XO=252@) permutes @RA@ by @RB@ into @RT@.
-- All four carry @Rc=0@: record forms fail closed. The single-source
-- forms (@POPCNTD@\/@CNTTZD@\/@CNTTZW@) have no @RB@ operand, so a
-- nonzero @RB@ field fails closed as reserved at decode time.
-- 'bpermdRef' is the executable bit-permute contract: output bit @k@
-- (0 = least significant) takes input bit @n@, where @n@ is the value of
-- byte @(k `div` 8)@ of the selector (0 = least significant byte), and
-- is zero when @n >= 64@. Corroborated against binutils\/QEMU\/LLVM
-- opcode tables (@POPCNTD@ @XO=506@, @CNTTZD@ @XO=570@, @CNTTZW@
-- @XO=538@, @BPERMD@ @XO=252@).
-- (See Note [PowerPC64 quadword atomics and barriers].)
--
-- Note [PowerPC64 GOT PCREL34 large model]:
-- Slice 9 models the POWER10 ELFv2 large-model GOT access. @PPLD_GOTPC@
-- and @PPSTD_GOTPC@ are @PO=1@-prefixed @LD@\/@STD@ pairs carrying an
-- @R_PPC64_GOT_PCREL34=133@ relocation against a @.got@ slot symbol;
-- @PPLWA_PC@ is the word-algebraic large-model load (a prefixed @LWZ@
-- suffix, sign-extended to 64 bits) carrying @R_PPC64_PCREL34=132@. The
-- link step ('resolveGotPrefReloc') splits the word-aligned @target - site@
-- delta exactly like Slice 4; the GOT pair additionally requires the
-- caller to pass the slot through the loaded @.got@ image, so a static
-- link resolves the slot address while the dynamic loader binds the
-- slot value. Relocation numbers follow @binutils\/include\/elf\/ppc64.h@:
-- @R_PPC64_PCREL34=132@, @R_PPC64_GOT_PCREL34=133@. A single-word
-- @RK_GOT_PCREL34@ template is out of contract: the class needs the
-- prefix\/suffix pair and 'resolveReloc' fails closed on it. The GOT
-- class carries a 64-byte containment contract: a pair starting at
-- @site mod 64 == 60@ would fetch across the boundary, so the link step
-- fails closed there; legacy @R_PPC64_PCREL34@ @LD@\/@STD@ pairs keep
-- their established layouts (only the new @plwa@ @LWZ@ suffix is
-- boundary-checked at decode time, where it is distinguishable).
-- (See Note [PowerPC64 PC-relative prefixed loads and stores].)
--
-- Note [PowerPC64 VSX byte permute]:
-- Slice 9 models the POWER10 @PXXPERM@ VSX byte permute over @VS0@..@VS63@
-- (See Note [PowerPC64 VSX quadword SIMD]): @PXXPERM XT,XA,XB@ (@PO=60@,
-- 7-bit @XO=100@ at bits 2--8, @Rc@ at bit 0) treats the @(lo, hi)@ lane
-- pair of @XA@ as sixteen bytes @(b0 .. b15)@ (byte 0 is least
-- significant) and the sixteen bytes of @XB@ as selectors: result byte
-- @i@ is source byte @(sel_i `mod` 16)@, so the identity selector copies
-- @XA@ and a constant selector splats one byte. The oracle executes the
-- permute exactly; misaligned quadword traffic around it still fails
-- closed at run time.
-- (See Note [PowerPC64 VSX permute/compare/FMA].)
--
-- Note [PowerPC64 ELFv2 variadic save area]:
-- Slice 9 models the ELFv2 variadic parameter save area used when a
-- callee spills its register arguments. @PSTDU RS,D(RA)@ (@PO=62@,
-- @DS@-form with @XO=1@) stores @RS@ at @RA+D@ and then updates
-- @RA <- RA+D@; the kernel shape is @stdu %r1,-frame(%r1)@ (backchain
-- at @0(new %r1)@) followed by eight @STD@ saves of @%r3@..@%r10@ at the
-- ABI save offsets above the new backchain ('variadicSaveArea'). The
-- update form with @RA=0@ is out of contract (there is no register to
-- update) and fails closed at encode time; @STD@ (@XO=0@) keeps its
-- non-updating semantics.
-- (See Note [PowerPC64 ELFv2 multi-argument spills].)
--
-- Note [PowerPC64 dynamic JMP_SLOT/RELATIVE relocations]:
-- Slice 7 models the two ELFv2 dynamic relocation classes applied by the
-- shared-object loader
-- (See Note [PowerPC64 dynamic shared objects]): @RK_JMP_SLOT@
-- (@R_PPC64_JMP_SLOT=21@) binds a @.got@ slot to a dynamic symbol address,
-- and @RK_RELATIVE@ (@R_PPC64_RELATIVE=22@) rebases a @.got@ slot holding
-- a link-base-0 address by adding the load base. Both fail closed in
-- 'resolveReloc' (a static link never carries dynamic relocations) and
-- are applied by 'resolveDynReloc' (@RELATIVE@: @base + addend@;
-- @JMP_SLOT@: the resolved symbol address); the static relocation-section
-- validator refuses both.
-- (See Note [PowerPC64 dynamic shared objects].)
--
-- Note [PowerPC64 ELFv2 multi-argument spills]:
-- A Slice 2 call passes the first eight doublewords in @%r3@..@%r10@ and
-- the first thirteen doubles in @%f1@..@%f13@. The caller reserves the
-- 32-byte ELFv2 parameter\/TOC save area (@0..31(%r1)@; LR is saved at
-- @16(%r1)@ by framed kernels) and spills further argument words above it
-- at @32(%r1)@, @40(%r1)@, and so on. A frameless leaf callee shares the
-- caller's @%r1@, so it loads the spilled words from the same offsets.
--
-- Note [PowerPC64 LI/ORI/SLD materialisation]:
-- @ORI@\/@ORIS@ zero-extend their 16-bit operand and touch only the low
-- 32 bits, while @ADDIS@ sign-extends its operand into the top 32 bits, so
-- @LIS@\/@ORI@ pairs cannot build values whose bit 32 is set. 'matConst'
-- therefore builds constants bottom-up with @LI@\/@ORI@ (exact on every
-- 16-bit chunk, including @0x8000@..@0xFFFF@) and positions each chunk with
-- @SLD@ by 16, skipping zero chunks. See Note [PowerPC64 shift-amount
-- scratch] for the @SLD@ amount register.
--
-- Note [PowerPC64 shift-amount scratch]:
-- @SLD@\/@SRD@\/@SRAD@ take their shift amount from a register, so
-- 'matConst' materialises @16@ into a scratch register with @LI@ whenever
-- a shift is needed. The scratch is @%r0@ (the ELFv2 volatile scratch
-- register), or @%r12@ when the destination itself is @%r0@. Kernels must
-- not keep live values in @%r0@\/@%r12@ across 'matConst'.
-- (See Note [PowerPC64 LI/ORI/SLD materialisation].)
module Ppc64BinaryEncode
  ( Reg (..)
  , mkReg
  , r0, r1, r2, r3, r4, r5, r6, r7
  , r8, r9, r10, r11, r12, r13, r14, r15
  , r16, r17, r18, r19, r20, r21, r22, r23
  , r24, r25, r26, r27, r28, r29, r30, r31
  , FReg (..)
  , mkFReg
  , f0, f1, f2, f3, f4, f5, f6, f7
  , f8, f9, f10, f11, f12, f13, f14, f15
  , f16, f17, f18, f19, f20, f21, f22, f23
  , f24, f25, f26, f27, f28, f29, f30, f31
  , VReg (..)
  , mkVReg
  , validVReg
  , regSP
  , regTOC
  , PpcInstr (..)
  , PEnc (..)
  , PRelocKind (..)
  , DynRela (..)
  , encodeInstr
  , encodeProc
  , collectLabels
  , instrLen
  , matConst
  , tocPair
  , tprelPair
  , gdTlsPair
  , ieTlsPair
  , dynPltCall
  , rel24VariantForLocalEntry
  , checkPltR2Save
  , checkIfuncResolver
  , checkTlsSlotAlign
  , variadicSaveArea
  , canRelaxTocToPcrel
  , checkLocalEntry6
  , localEntryStOther
  , stOtherLocalEntry
  , bpermdRef
  , stackProbePage
  , checkSibcallRange
  , checkSibcallToc
  , checkTailFrameEmpty
  , checkStackProbeStep
  , stackProbeSeq
  , StgReg (..)
  , StgClass (..)
  , stgGpr
  , stgFpr
  , stgRegClass
  , stgPinnedGprs
  , stgPinnedFprs
  , emPPC64
  , elfDataLSB
  , elfClass64
  , eFlagsPPC64ABI
  , relocNumber
  , resolveReloc
  , resolvePrefReloc
  , resolveGotPrefReloc
  , resolveDynReloc
  , checkPref64B
  , decodePrefPair
  , bf16BitsToFloat
  , floatToBf16Bits
  ) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Int (Int64)
import qualified Data.Set as Set
import Data.Word (Word8, Word16, Word32, Word64)
import GHC.Float (castFloatToWord32, castWord32ToFloat)

-- | A PowerPC64 general-purpose register @%r0@..@%r31@.
newtype Reg = Reg { regNum :: Int } deriving (Eq, Ord, Show)

-- | Fail-closed register construction: only @0..31@ are valid.
mkReg :: Int -> Maybe Reg
mkReg n
  | n >= 0 && n <= 31 = Just (Reg n)
  | otherwise = Nothing

r0, r1, r2, r3, r4, r5, r6, r7 :: Reg
r0 = Reg 0
r1 = Reg 1
r2 = Reg 2
r3 = Reg 3
r4 = Reg 4
r5 = Reg 5
r6 = Reg 6
r7 = Reg 7

r8, r9, r10, r11, r12, r13, r14, r15 :: Reg
r8 = Reg 8
r9 = Reg 9
r10 = Reg 10
r11 = Reg 11
r12 = Reg 12
r13 = Reg 13
r14 = Reg 14
r15 = Reg 15

r16, r17, r18, r19, r20, r21, r22, r23 :: Reg
r16 = Reg 16
r17 = Reg 17
r18 = Reg 18
r19 = Reg 19
r20 = Reg 20
r21 = Reg 21
r22 = Reg 22
r23 = Reg 23

r24, r25, r26, r27, r28, r29, r30, r31 :: Reg
r24 = Reg 24
r25 = Reg 25
r26 = Reg 26
r27 = Reg 27
r28 = Reg 28
r29 = Reg 29
r30 = Reg 30
r31 = Reg 31

-- | A PowerPC64 floating-point register @%f0@..@%f31@, holding one
-- IEEE-754 double-precision value as 64 raw bits.
newtype FReg = FReg { fregNum :: Int } deriving (Eq, Ord, Show)

-- | Fail-closed construction: only @0..31@ are valid.
mkFReg :: Int -> Maybe FReg
mkFReg n
  | n >= 0 && n <= 31 = Just (FReg n)
  | otherwise = Nothing

f0, f1, f2, f3, f4, f5, f6, f7 :: FReg
f0 = FReg 0
f1 = FReg 1
f2 = FReg 2
f3 = FReg 3
f4 = FReg 4
f5 = FReg 5
f6 = FReg 6
f7 = FReg 7

f8, f9, f10, f11, f12, f13, f14, f15 :: FReg
f8 = FReg 8
f9 = FReg 9
f10 = FReg 10
f11 = FReg 11
f12 = FReg 12
f13 = FReg 13
f14 = FReg 14
f15 = FReg 15

f16, f17, f18, f19, f20, f21, f22, f23 :: FReg
f16 = FReg 16
f17 = FReg 17
f18 = FReg 18
f19 = FReg 19
f20 = FReg 20
f21 = FReg 21
f22 = FReg 22
f23 = FReg 23

f24, f25, f26, f27, f28, f29, f30, f31 :: FReg
f24 = FReg 24
f25 = FReg 25
f26 = FReg 26
f27 = FReg 27
f28 = FReg 28
f29 = FReg 29
f30 = FReg 30
f31 = FReg 31

-- | A POWER9\/10 VSX vector register @VS0@..@VS63@: a 6-bit register
-- holding one 128-bit quadword (See Note [PowerPC64 VSX quadword
-- SIMD]).
newtype VReg = VReg { vregNum :: Int } deriving (Eq, Ord, Show)

-- | Fail-closed construction: only @0..63@ are valid.
mkVReg :: Int -> Maybe VReg
mkVReg n
  | n >= 0 && n <= 63 = Just (VReg n)
  | otherwise = Nothing

-- | 'True' for hardware-valid VSX register numbers.
validVReg :: VReg -> Bool
validVReg (VReg n) = n >= 0 && n <= 63

-- | Stack pointer (callee kernels spill against @%r1@).
regSP :: Reg
regSP = r1

-- | TOC base pointer (preserved by every kernel; never written).
regTOC :: Reg
regTOC = r2

-- | Slice 1 instruction subset. @Reg@ operands are validated by
-- 'encodeInstr'; immediates carry their hardware ranges.
data PpcInstr
  = PADDI !Reg !Reg !Int -- ^ @RT,RA,SI@: @RT <- (RA|0)+EXTS(SI)@
  | PADDIS !Reg !Reg !Int -- ^ @RT,RA,SI@: @RT <- (RA|0)+EXTS(SI||0)@
  | PLI !Reg !Int -- ^ @RT,SI@: @RT <- EXTS(SI)@ (@ADDI@ with @RA=0@)
  | PLIS !Reg !Int -- ^ @RT,SI@: @RT <- EXTS(SI||0)@ (@ADDIS@ with @RA=0@)
  | PORI !Reg !Reg !Int -- ^ @RA,RS,UI@: @RA <- RS|(0^48||UI)@
  | PORIS !Reg !Reg !Int -- ^ @RA,RS,UI@: @RA <- RS|(0^32||UI||0^16)@
  | PADD !Reg !Reg !Reg -- ^ @RT,RA,RB@: @RT <- RA+RB@
  | PSUBF !Reg !Reg !Reg -- ^ @RT,RA,RB@: @RT <- RB-RA@
  | PMULLD !Reg !Reg !Reg -- ^ @RT,RA,RB@: low 64 of signed product
  | PDIVD !Reg !Reg !Reg -- ^ @RT,RA,RB@: truncated signed quotient
  | PAND !Reg !Reg !Reg -- ^ @RT,RS,RB@: @RT <- RS&RB@
  | POR !Reg !Reg !Reg -- ^ @RT,RS,RB@: @RT <- RS|RB@
  | PXOR !Reg !Reg !Reg -- ^ @RT,RS,RB@: @RT <- RS^RB@
  | PSLD !Reg !Reg !Reg -- ^ @RA,RS,RB@: @RA <- RS << (RB&63)@
  | PSRD !Reg !Reg !Reg -- ^ @RA,RS,RB@: @RA <- RS >> (RB&63)@, zero fill
  | PSRAD !Reg !Reg !Reg -- ^ @RA,RS,RB@: arithmetic shift, saturates
  | PLD !Reg !Int !Reg -- ^ @RT,D(RA)@: 8-byte load, @D@ multiple of 4
  | PSTD !Reg !Int !Reg -- ^ @RS,D(RA)@: 8-byte store, @D@ multiple of 4
  | PCMPD !Int !Reg !Reg -- ^ @BF,RA,RB@: signed compare into @CR[BF]@
  | PBC !Int !Int !String -- ^ @BO,BI,label@: conditional branch
  | PB !String -- ^ branch to a label
  | PBL !String -- ^ branch-and-link (call) a label
  | PADDIS_TOC !Reg !String -- ^ @RT,%r2,0 + RK_TOC16_HA@: TOC slot high
  | PLD_TOC !Reg !String -- ^ @RT,0(%r2) + RK_TOC16_LO_DS@: TOC slot load
  | PADDIS_TPREL !Reg !String -- ^ @RT,%r13,0 + RK_TPREL16_HA@: LE high
  | PADDI_TPREL !Reg !String -- ^ @RT,RT,0 + RK_TPREL16_LO@: LE low
  | PLD_GOTTPREL !Reg !String -- ^ @RT,0(%r13) + RK_GOT_TPREL16_DS@: IE slot
  | PADDIS_GOT_TLSGD !Reg !String -- ^ @RT,%r2,0 + RK_GOT_TLSGD_HA@: GD slot high
  | PADDI_GOT_TLSGD !Reg !String -- ^ @RT,RT,0 + RK_GOT_TLSGD_LO@: GD slot low
  | PBL_TLSGD !String -- ^ branch-and-link to @__tls_get_addr@ with @RK_TLSGD@
  | PADDIS_GOT_TPREL !Reg !String -- ^ @RT,%r2,0 + RK_GOT_TPREL_HA@: IE GOT high
  | PLD_GOT_TPREL !Reg !String -- ^ @RT,0(RT) + RK_GOT_TPREL_LO_DS@: IE GOT low
  | PPLD_PC !Reg !String -- ^ @RT,sym + RK_PCREL34@: PC-relative prefixed doubleword load (8 bytes)
  | PPSTD_PC !Reg !String -- ^ @RS,sym + RK_PCREL34@: PC-relative prefixed doubleword store (8 bytes)
  | PPLQ_PC !Reg !String -- ^ @RTp,sym + RK_PCREL34@: PC-relative prefixed quadword load, @RTp@ even (8 bytes)
  | PPSTQ_PC !Reg !String -- ^ @RSp,sym + RK_PCREL34@: PC-relative prefixed quadword store, @RSp@ even (8 bytes)
  | PPLWZ_PC !Reg !String -- ^ @RT,sym + RK_PCREL34@: PC-relative prefixed word load, sign-extended (8 bytes)
  | PXVBF16GER2 !VReg !VReg !VReg -- ^ @XT,XA,XB@: @bf16@ outer-product rank update over @XT@ @f32@ accumulators
  | PXVCVBF16SPN !VReg !VReg -- ^ @XT,XB@: convert two @bf16@ lanes of @XB@ to @f32@ lanes of @XT@
  | PPLWA_PC !Reg !String -- ^ @RT,sym + RK_PCREL34@: prefixed word-algebraic load, sign-extended (8 bytes)
  | PPLD_GOTPC !Reg !String -- ^ @RT,sym + RK_GOT_PCREL34@: PC-relative prefixed GOT-slot doubleword load (8 bytes)
  | PPSTD_GOTPC !Reg !String -- ^ @RS,sym + RK_GOT_PCREL34@: PC-relative prefixed GOT-slot doubleword store (8 bytes)
  | PXXPERM !VReg !VReg !VReg -- ^ @XT,XA,XB@: byte permute of @XA@ controlled by @XB@
  | PSTDU !Reg !Int !Reg -- ^ @RS,D(RA)@: 8-byte store with update, @D@ multiple of 4, @RA@ nonzero
  | PLWSYNC -- ^ lightweight barrier (@SYNC L=1@)
  | PHWSYNC -- ^ heavyweight barrier (@SYNC L=0@)
  | PLWARX !Reg !Reg !Reg -- ^ @RT,RA,RB@: load word and reserve indexed
  | PLDARX !Reg !Reg !Reg -- ^ @RT,RA,RB@: load doubleword and reserve indexed
  | PSTWCX !Reg !Reg !Reg -- ^ @RS,RA,RB@: store word conditional (@Rc=1@)
  | PSTDCX !Reg !Reg !Reg -- ^ @RS,RA,RB@: store doubleword conditional (@Rc=1@)
  | PLXV !VReg !Int !Reg -- ^ @XT,DQ(RA)@: 16-byte quadword load, @DQ@ multiple of 16
  | PSTXV !VReg !Int !Reg -- ^ @XS,DQ(RA)@: 16-byte quadword store, @DQ@ multiple of 16
  | PXVADDDP !VReg !VReg !VReg -- ^ @XT,XA,XB@: lane-wise @XT <- XA+XB@ (double-precision pairs)
  | PXVMULDP !VReg !VReg !VReg -- ^ @XT,XA,XB@: lane-wise @XT <- XA*XB@ (double-precision pairs)
  | PXXLXOR !VReg !VReg !VReg -- ^ @XT,XA,XB@: @XT <- XA^XB@ (128-bit patterns)
  | PXXPERMDI !VReg !VReg !VReg !Int -- ^ @XT,XA,XB,DM@: lane permute, @DM@ 2-bit source mask
  | PXVMADDADP !VReg !VReg !VReg -- ^ @XT,XA,XB@: lane-wise @XT <- XA*XB+XT@ (double-precision pairs)
  | PXVCMPGEDP !VReg !VReg !VReg -- ^ @XT,XA,XB@: lane-wise @XT <- (XA>=XB) ? -1 : 0@ (ordered double compare)
  | PMTVSRWS !VReg !Reg -- ^ @XT,RA@: splat @RA[32:63]@ into every word of @XT@
  | PFRSP !FReg !FReg -- ^ @FRT,FRB@: round double to single precision
  | PFCTIWZ !FReg !FReg -- ^ @FRT,FRB@: convert double to 32-bit int, round to zero
  | PMFVSRD !Reg !FReg -- ^ @RT,XS@: move VSX scalar double bits to GPR
  | PMTVSRD !FReg !Reg -- ^ @XT,RS@: move GPR bits to VSX scalar register
  | PMTCTR !Reg -- ^ move to count register
  | PBCTR -- ^ branch to count register (PIC indirect tail)
  | PBCTRL -- ^ branch-and-link to count register (PIC indirect call)
  | PBLR -- ^ branch to link register (return)
  | PMFLR !Reg -- ^ move from link register
  | PMTLR !Reg -- ^ move to link register
  | PLFD !FReg !Int !Reg -- ^ @FRT,D(RA)@: 8-byte double load
  | PSTFD !FReg !Int !Reg -- ^ @FRS,D(RA)@: 8-byte double store
  | PFADD !FReg !FReg !FReg -- ^ @FRT,FRA,FRB@: IEEE-754 @FRT <- FRA+FRB@
  | PFSUB !FReg !FReg !FReg -- ^ @FRT,FRA,FRB@: IEEE-754 @FRT <- FRA-FRB@
  | PFMUL !FReg !FReg !FReg -- ^ @FRT,FRA,FRB@: IEEE-754 @FRT <- FRA*FRB@
  | PFDIV !FReg !FReg !FReg -- ^ @FRT,FRA,FRB@: IEEE-754 @FRT <- FRA\/FRB@
  | PFCMPU !Int !FReg !FReg -- ^ @BF,FRA,FRB@: unordered compare into @CR[BF]@
  | PFCFID !FReg !FReg -- ^ @FRT,FRB@: @FRT <- (double)(int64)FRB@
  | PFCTIDZ !FReg !FReg -- ^ @FRT,FRB@: @FRT <- (int64)FRB@, round to zero
  | PLQARX !Reg !Reg !Reg -- ^ @RTp,RA,RB@: load quadword and reserve, @RTp@ even
  | PSTQCX !Reg !Reg !Reg -- ^ @RSp,RA,RB@: store quadword conditional, @RSp@ even (@Rc=1@)
  | PISYNC -- ^ instruction-synchronisation barrier
  | PNOP -- ^ no-op (@ORI 0,0,0@), the ELFv2 cross-DSO call nop slot
  | PPOPCNTD !Reg !Reg -- ^ @RT,RA@: population count doubleword
  | PCNTTZD !Reg !Reg -- ^ @RT,RA@: count trailing zeros doubleword
  | PCNTTZW !Reg !Reg -- ^ @RT,RA@: count trailing zeros word (low 32 bits)
  | PBPERMD !Reg !Reg !Reg -- ^ @RT,RA,RB@: bit permute doubleword
  | PLabel !String
  | PComment !String
  deriving (Eq, Ord, Show)

-- | An encoded instruction: raw little-endian bytes, or a placeholder
-- plus a relocation resolved by the oracle\/linker. 'PRelocPref' carries
-- a POWER10-style prefix\/suffix template pair (8 bytes).
data PEnc
  = PWord ![Word8]
  | PReloc !PRelocKind !String !Word32
  | PRelocPref !PRelocKind !String !Word32 !Word32
  deriving (Eq, Ord, Show)

-- | ELFv2 relocation kinds used by Slices 1--4.
data PRelocKind
  = RK_REL24 -- ^ @R_PPC64_REL24@: 26-bit branch displacement
  | RK_TOC16_HA -- ^ @R_PPC64_TOC16_HA@: TOC-relative high adjusted
  | RK_TOC16_LO_DS -- ^ @R_PPC64_TOC16_LO_DS@: TOC-relative low, DS-form
  | RK_PCREL34 -- ^ @R_PPC64_PCREL34@: PC-relative 34-bit prefixed pair
  | RK_GOT_PCREL34 -- ^ @R_PPC64_GOT_PCREL34@: GOT-slot PC-relative 34-bit prefixed pair
  | RK_TPREL16_HA -- ^ @R_PPC64_TPREL16_HA@: TP-relative high adjusted
  | RK_TPREL16_LO -- ^ @R_PPC64_TPREL16_LO@: TP-relative low, D-form
  | RK_GOT_TPREL16_DS -- ^ @R_PPC64_GOT_TPREL16_DS@: TP GOT slot, DS-form
  | RK_REL24_NOTOC -- ^ @R_PPC64_REL24_NOTOC@: 26-bit branch without TOC use
  | RK_TLSGD -- ^ @R_PPC64_TLSGD@: General-Dynamic call to @__tls_get_addr@
  | RK_GOT_TLSGD_HA -- ^ @R_PPC64_GOT_TLSGD16_HA@: GD GOT slot high adjusted
  | RK_GOT_TLSGD_LO -- ^ @R_PPC64_GOT_TLSGD16_LO@: GD GOT slot low
  | RK_GOT_TPREL_HA -- ^ @R_PPC64_GOT_TPREL16_HA@: IE GOT slot high adjusted
  | RK_GOT_TPREL_LO_DS -- ^ @R_PPC64_GOT_TPREL16_LO_DS@: IE GOT slot low, DS-form
  | RK_IRELATIVE -- ^ @R_PPC64_IRELATIVE@: GNU IFUNC resolver slot
  | RK_JMP_SLOT -- ^ @R_PPC64_JMP_SLOT@: dynamic @.got@ binding to a symbol
  | RK_RELATIVE -- ^ @R_PPC64_RELATIVE@: dynamic @.got@ rebase by the load base
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | 'True' for hardware-valid register numbers.
validReg :: Reg -> Bool
validReg (Reg n) = n >= 0 && n <= 31

-- | Little-endian bytes of a 32-bit word.
le32 :: Word32 -> [Word8]
le32 w =
  [ fromIntegral (w .&. 0xFF)
  , fromIntegral ((w `shiftR` 8) .&. 0xFF)
  , fromIntegral ((w `shiftR` 16) .&. 0xFF)
  , fromIntegral (w `shiftR` 24)
  ]

-- | D-form skeleton with a signed 16-bit immediate (@-32768..32767@).
encD :: Word8 -> Reg -> Reg -> Int -> Maybe PEnc
encD op t a si
  | not (validReg t) || not (validReg a) = Nothing
  | si < -32768 || si > 32767 = Nothing
  | otherwise =
      let u = fromIntegral (fromIntegral si :: Word16) :: Word32
      in Just (PWord (le32
           (fromIntegral op `shiftL` 26
             .|. fromIntegral (regNum t) `shiftL` 21
             .|. fromIntegral (regNum a) `shiftL` 16
             .|. u)))

-- | D-form skeleton with an unsigned 16-bit immediate (@0..65535@).
encU :: Word8 -> Reg -> Reg -> Int -> Maybe PEnc
encU op t s ui
  | not (validReg t) || not (validReg s) = Nothing
  | ui < 0 || ui > 65535 = Nothing
  | otherwise = Just (PWord (le32
      (fromIntegral op `shiftL` 26
        .|. fromIntegral (regNum t) `shiftL` 21
        .|. fromIntegral (regNum s) `shiftL` 16
        .|. fromIntegral ui)))

-- | X-form skeleton with an explicit record bit: @PO=31@, @XO@
-- 10 bits, @Rc@ as given (load-reserve uses @Rc=0@, store-conditional
-- uses @Rc=1@).
encXRc :: Word16 -> Reg -> Reg -> Reg -> Bool -> Maybe PEnc
encXRc xo t a b rc
  | not (validReg t) || not (validReg a) || not (validReg b) = Nothing
  | otherwise = Just (PWord (le32
      (31 `shiftL` 26
        .|. fromIntegral (regNum t) `shiftL` 21
        .|. fromIntegral (regNum a) `shiftL` 16
        .|. fromIntegral (regNum b) `shiftL` 11
        .|. fromIntegral xo `shiftL` 1
        .|. (if rc then 1 else 0))))

-- | X-form skeleton: @PO=31@, @XO@ 10 bits, @Rc=0@.
encX :: Word16 -> Reg -> Reg -> Reg -> Maybe PEnc
encX xo t a b = encXRc xo t a b False

-- | Quadword X-form skeleton: like 'encXRc' but the target must be an
-- even register (@RTp@\/@RSp@ names the pair @T:T+1@); an odd target
-- fails closed (See Note [PowerPC64 quadword atomics and barriers]).
encXEven :: Word16 -> Reg -> Reg -> Reg -> Bool -> Maybe PEnc
encXEven xo t a b rc
  | regNum t `mod` 2 /= 0 = Nothing
  | otherwise = encXRc xo t a b rc

-- | Single-source X-form skeleton (@POPCNTD@\/@CNTTZD@\/@CNTTZW@): the
-- @RB@ field reads zero and @Rc=0@
-- (See Note [PowerPC64 bit-count and permute]).
encX1 :: Word16 -> Reg -> Reg -> Maybe PEnc
encX1 xo t s
  | not (validReg t) || not (validReg s) = Nothing
  | otherwise = Just (PWord (le32
      (31 `shiftL` 26
        .|. fromIntegral (regNum t) `shiftL` 21
        .|. fromIntegral (regNum s) `shiftL` 16
        .|. fromIntegral xo `shiftL` 1)))

-- | DS-form with-update skeleton (@STDU@: @XO=1@): 14-bit signed
-- offset, low two bits must be zero, and the update register must be
-- nonzero (there is no register to update at @RA=0@).
-- (See Note [PowerPC64 ELFv2 variadic save area].)
encDSU :: Word8 -> Reg -> Int -> Reg -> Maybe PEnc
encDSU op t d b
  | not (validReg t) || not (validReg b) = Nothing
  | regNum b == 0 = Nothing
  | d < -32768 || d > 32767 || d `mod` 4 /= 0 = Nothing
  | otherwise =
      let ds = fromIntegral (fromIntegral (d `div` 4) :: Word16) :: Word32
      in Just (PWord (le32
           (fromIntegral op `shiftL` 26
             .|. fromIntegral (regNum t) `shiftL` 21
             .|. fromIntegral (regNum b) `shiftL` 16
             .|. ((ds .&. 0x3FFF) `shiftL` 2)
             .|. 1)))

-- | DS-form skeleton: 14-bit signed offset, low two bits must be zero.
encDS :: Word8 -> Reg -> Int -> Reg -> Maybe PEnc
encDS op t d b
  | not (validReg t) || not (validReg b) = Nothing
  | d < -32768 || d > 32767 || d `mod` 4 /= 0 = Nothing
  | otherwise =
      let ds = fromIntegral (fromIntegral (d `div` 4) :: Word16) :: Word32
      in Just (PWord (le32
           (fromIntegral op `shiftL` 26
             .|. fromIntegral (regNum t) `shiftL` 21
             .|. fromIntegral (regNum b) `shiftL` 16
             .|. ((ds .&. 0x3FFF) `shiftL` 2))))

-- | 'True' for hardware-valid floating-point register numbers.
validFReg :: FReg -> Bool
validFReg (FReg n) = n >= 0 && n <= 31

-- | D-form floating-point skeleton (@LFD@\/@STFD@): full 16-bit signed
-- displacement, no DS split.
encDF :: Word8 -> FReg -> Reg -> Int -> Maybe PEnc
encDF op fr a d
  | not (validFReg fr) || not (validReg a) = Nothing
  | d < -32768 || d > 32767 = Nothing
  | otherwise =
      let u = fromIntegral (fromIntegral d :: Word16) :: Word32
      in Just (PWord (le32
           (fromIntegral op `shiftL` 26
             .|. fromIntegral (fregNum fr) `shiftL` 21
             .|. fromIntegral (regNum a) `shiftL` 16
             .|. u)))

-- | @PO=63@ three-operand floating-point skeleton (@Rc=0@).
encF3 :: Word16 -> FReg -> FReg -> FReg -> Maybe PEnc
encF3 xo t a b
  | not (validFReg t) || not (validFReg a) || not (validFReg b) = Nothing
  | otherwise = Just (PWord (le32
      ((63 :: Word32) `shiftL` 26
        .|. fromIntegral (fregNum t) `shiftL` 21
        .|. fromIntegral (fregNum a) `shiftL` 16
        .|. fromIntegral (fregNum b) `shiftL` 11
        .|. fromIntegral xo `shiftL` 1)))

-- | POWER10-style prefix template: @PO=1@ with the PC-relative @R@
-- bit; the low 20 bits are a zero high-displacement placeholder filled
-- by 'resolvePrefReloc' (See Note [PowerPC64 PC-relative prefixed
-- loads and stores]).
prefPCWord :: Word32
prefPCWord = 0x06000000

-- | DS-form suffix template for a prefixed load or store: the @LD@ or
-- @STD@ opcode plus the target register; the 14-bit @DS@ field is a
-- zero low-displacement placeholder.
suffLDWord, suffSTDWord :: Reg -> Word32
suffLDWord t = (58 `shiftL` 26) .|. (fromIntegral (regNum t) `shiftL` 21)
suffSTDWord s = (62 `shiftL` 26) .|. (fromIntegral (regNum s) `shiftL` 21)

-- | D-form suffix template for a prefixed word-algebraic load (@plwa@):
-- the @LWZ@ opcode plus the target register; the 16-bit @D@ field is a
-- zero low-displacement placeholder
-- (See Note [PowerPC64 GOT PCREL34 large model]).
suffLWZWord :: Reg -> Word32
suffLWZWord t = (32 `shiftL` 26) .|. (fromIntegral (regNum t) `shiftL` 21)

-- | XFX-form move-to-special-register skeleton: @PO=31@, @XO=467@.
encMTSPR :: Word16 -> Reg -> Maybe PEnc
encMTSPR spr s
  | not (validReg s) = Nothing
  | otherwise = Just (PWord (le32
      ((31 :: Word32) `shiftL` 26
        .|. fromIntegral (regNum s) `shiftL` 21
        .|. fromIntegral spr `shiftL` 11
        .|. (467 :: Word32) `shiftL` 1)))

-- | DQ-form VSX quadword skeleton (@PO=61@): @isSt@ selects @STXV@
-- over @LXV@. The 6-bit @XT@ contributes its low 5 bits to the @RT@
-- field and its high bit to word bit 3; the signed @DQ@ offset must be
-- a multiple of 16 in @-32768..32767@ and is stored as @DQ `div` 16@
-- in the 12-bit field at bits 4--15; bits 0 and 2 stay reserved zero
-- (See Note [PowerPC64 VSX quadword SIMD]).
encVQ :: Bool -> VReg -> Int -> Reg -> Maybe PEnc
encVQ isSt (VReg v) dq ra
  | not (validVReg (VReg v)) || not (validReg ra) = Nothing
  | dq < -32768 || dq > 32767 || dq `mod` 16 /= 0 = Nothing
  | otherwise = Just (PWord (le32 word))
  where
    field = fromIntegral ((dq `div` 16) .&. 0xFFF) :: Word32
    word = (61 `shiftL` 26)
      .|. (fromIntegral (v .&. 31) `shiftL` 21)
      .|. (fromIntegral (regNum ra) `shiftL` 16)
      .|. (field `shiftL` 4)
      .|. (fromIntegral ((v `shiftR` 5) .&. 1) `shiftL` 3)
      .|. (if isSt then 1 `shiftL` 1 else 0)

-- | @PO=60@ VSX arithmetic skeleton: 7-bit @XO@ at bits 2--8, the three
-- low 5-bit register fields in the X-form slots, the three high bits at
-- word bits 1\/9\/10, @Rc@ at bit 0 (See Note [PowerPC64 VSX quadword
-- SIMD]).
encVA :: Word32 -> VReg -> VReg -> VReg -> Maybe PEnc
encVA xo (VReg t) (VReg a) (VReg b)
  | not (validVReg (VReg t)) = Nothing
  | not (validVReg (VReg a)) = Nothing
  | not (validVReg (VReg b)) = Nothing
  | xo > 127 = Nothing
  | otherwise = Just (PWord (le32 word))
  where
    word = ((60 :: Word32) `shiftL` 26)
      .|. (fromIntegral (t .&. 31) `shiftL` 21)
      .|. (fromIntegral (a .&. 31) `shiftL` 16)
      .|. (fromIntegral (b .&. 31) `shiftL` 11)
      .|. ((xo .&. 0x7F) `shiftL` 2)
      .|. (fromIntegral ((t `shiftR` 5) .&. 1) `shiftL` 1)
      .|. (fromIntegral ((a `shiftR` 5) .&. 1) `shiftL` 9)
      .|. (fromIntegral ((b `shiftR` 5) .&. 1) `shiftL` 10)

-- | @PO=60@ VSX permute skeleton: the 2-bit @DM@ mask at bits 1--2, the
-- 6-bit @XO@ remainder (@2@) at bits 3--8, the @XA@\/@XB@ high bits at
-- word bits 9\/10, and the @XT@ high bit at word bit 0 (there is no
-- record form: a set bit 0 selects @VS32@..@VS63@, never @Rc@)
-- (See Note [PowerPC64 VSX permute/compare/FMA]).
encVAp :: VReg -> VReg -> VReg -> Int -> Maybe PEnc
encVAp (VReg t) (VReg a) (VReg b) dm
  | not (validVReg (VReg t)) = Nothing
  | not (validVReg (VReg a)) = Nothing
  | not (validVReg (VReg b)) = Nothing
  | dm < 0 || dm > 3 = Nothing
  | otherwise = Just (PWord (le32 word))
  where
    word = ((60 :: Word32) `shiftL` 26)
      .|. (fromIntegral (t .&. 31) `shiftL` 21)
      .|. (fromIntegral (a .&. 31) `shiftL` 16)
      .|. (fromIntegral (b .&. 31) `shiftL` 11)
      .|. ((2 :: Word32) `shiftL` 3)
      .|. (fromIntegral dm `shiftL` 1)
      .|. (fromIntegral ((t `shiftR` 5) .&. 1))
      .|. (fromIntegral ((a `shiftR` 5) .&. 1) `shiftL` 9)
      .|. (fromIntegral ((b `shiftR` 5) .&. 1) `shiftL` 10)

-- | @PO=63@ conversion skeleton (@FCFID@\/@FCTIDZ@): the middle @FRA@
-- field reads zero.
encFCVT :: Word16 -> FReg -> FReg -> Maybe PEnc
encFCVT xo t b
  | not (validFReg t) || not (validFReg b) = Nothing
  | otherwise = Just (PWord (le32
      ((63 :: Word32) `shiftL` 26
        .|. fromIntegral (fregNum t) `shiftL` 21
        .|. fromIntegral (fregNum b) `shiftL` 11
        .|. fromIntegral xo `shiftL` 1)))

-- | Encode one instruction. 'Nothing' means out of contract
-- (bad register, out-of-range immediate\/displacement\/field).
encodeInstr :: PpcInstr -> Maybe (Maybe PEnc)
encodeInstr i = case i of
  PADDI t a si -> fmap Just (encD 14 t a si)
  PADDIS t a si -> fmap Just (encD 15 t a si)
  PLI t si -> fmap Just (encD 14 t (Reg 0) si)
  PLIS t si -> fmap Just (encD 15 t (Reg 0) si)
  PORI t s ui -> fmap Just (encU 24 t s ui)
  PORIS t s ui -> fmap Just (encU 25 t s ui)
  PADD t a b -> fmap Just (encX 266 t a b)
  PSUBF t a b -> fmap Just (encX 40 t a b)
  PMULLD t a b -> fmap Just (encX 233 t a b)
  PDIVD t a b -> fmap Just (encX 489 t a b)
  PAND t s b -> fmap Just (encX 28 t s b)
  POR t s b -> fmap Just (encX 444 t s b)
  PXOR t s b -> fmap Just (encX 316 t s b)
  PSLD t s b -> fmap Just (encX 27 t s b)
  PSRD t s b -> fmap Just (encX 539 t s b)
  PSRAD t s b -> fmap Just (encX 794 t s b)
  PLD t d b -> fmap Just (encDS 58 t d b)
  PSTD s d b -> fmap Just (encDS 62 s d b)
  PCMPD bf a b
    | bf < 0 || bf > 7 -> Nothing
    | not (validReg a) || not (validReg b) -> Nothing
    | otherwise -> Just (Just (PWord (le32
        (31 `shiftL` 26
          .|. fromIntegral bf `shiftL` 23
          .|. (1 :: Word32) `shiftL` 21
          .|. fromIntegral (regNum a) `shiftL` 16
          .|. fromIntegral (regNum b) `shiftL` 11))))
  PBC bo bi l
    | bo < 0 || bo > 31 || bi < 0 || bi > 31 -> Nothing
    | otherwise -> Just (Just (PReloc RK_REL24 l
        (16 `shiftL` 26
          .|. fromIntegral bo `shiftL` 21
          .|. fromIntegral bi `shiftL` 16)))
  PB l -> Just (Just (PReloc RK_REL24 l (18 `shiftL` 26)))
  PBL l -> Just (Just (PReloc RK_REL24 l ((18 `shiftL` 26) .|. 1)))
  PADDIS_TOC t sym
    | not (validReg t) -> Nothing
    | otherwise -> Just (Just (PReloc RK_TOC16_HA sym
        (15 `shiftL` 26
          .|. fromIntegral (regNum t) `shiftL` 21
          .|. (2 :: Word32) `shiftL` 16)))
  PLD_TOC t sym
    | not (validReg t) -> Nothing
    | otherwise -> Just (Just (PReloc RK_TOC16_LO_DS sym
        (58 `shiftL` 26
          .|. fromIntegral (regNum t) `shiftL` 21
          .|. (2 :: Word32) `shiftL` 16)))
  PADDIS_TPREL t sym
    | not (validReg t) -> Nothing
    | otherwise -> Just (Just (PReloc RK_TPREL16_HA sym
        (15 `shiftL` 26
          .|. fromIntegral (regNum t) `shiftL` 21
          .|. (13 :: Word32) `shiftL` 16)))
  PADDI_TPREL t sym
    | not (validReg t) -> Nothing
    | otherwise -> Just (Just (PReloc RK_TPREL16_LO sym
        (14 `shiftL` 26
          .|. fromIntegral (regNum t) `shiftL` 21
          .|. fromIntegral (regNum t) `shiftL` 16)))
  PLD_GOTTPREL t sym
    | not (validReg t) -> Nothing
    | otherwise -> Just (Just (PReloc RK_GOT_TPREL16_DS sym
        (58 `shiftL` 26
          .|. fromIntegral (regNum t) `shiftL` 21
          .|. (13 :: Word32) `shiftL` 16)))
  PADDIS_GOT_TLSGD t sym
    | not (validReg t) -> Nothing
    | otherwise -> Just (Just (PReloc RK_GOT_TLSGD_HA sym
        (15 `shiftL` 26
          .|. fromIntegral (regNum t) `shiftL` 21
          .|. (2 :: Word32) `shiftL` 16)))
  PADDI_GOT_TLSGD t sym
    | not (validReg t) -> Nothing
    | otherwise -> Just (Just (PReloc RK_GOT_TLSGD_LO sym
        (14 `shiftL` 26
          .|. fromIntegral (regNum t) `shiftL` 21
          .|. fromIntegral (regNum t) `shiftL` 16)))
  PBL_TLSGD l -> Just (Just (PReloc RK_TLSGD l ((18 `shiftL` 26) .|. 1)))
  PADDIS_GOT_TPREL t sym
    | not (validReg t) -> Nothing
    | otherwise -> Just (Just (PReloc RK_GOT_TPREL_HA sym
        (15 `shiftL` 26
          .|. fromIntegral (regNum t) `shiftL` 21
          .|. (2 :: Word32) `shiftL` 16)))
  PLD_GOT_TPREL t sym
    | not (validReg t) -> Nothing
    | otherwise -> Just (Just (PReloc RK_GOT_TPREL_LO_DS sym
        (58 `shiftL` 26
          .|. fromIntegral (regNum t) `shiftL` 21
          .|. fromIntegral (regNum t) `shiftL` 16)))
  PBLR -> Just (Just (PWord (le32 0x4E800020)))
  PMFLR t
    | not (validReg t) -> Nothing
    | otherwise -> Just (Just (PWord (le32
        ((31 :: Word32) `shiftL` 26
          .|. fromIntegral (regNum t) `shiftL` 21
          .|. (256 :: Word32) `shiftL` 11
          .|. (339 :: Word32) `shiftL` 1))))
  PMTLR s
    | not (validReg s) -> Nothing
    | otherwise -> Just (Just (PWord (le32
        ((31 :: Word32) `shiftL` 26
          .|. fromIntegral (regNum s) `shiftL` 21
          .|. (256 :: Word32) `shiftL` 11
          .|. (467 :: Word32) `shiftL` 1))))
  PLFD t d b -> fmap Just (encDF 50 t b d)
  PSTFD s d b -> fmap Just (encDF 54 s b d)
  PFADD t a b -> fmap Just (encF3 21 t a b)
  PFSUB t a b -> fmap Just (encF3 20 t a b)
  PFMUL t a b -> fmap Just (encF3 25 t a b)
  PFDIV t a b -> fmap Just (encF3 18 t a b)
  PFCMPU bf a b
    | bf < 0 || bf > 7 -> Nothing
    | not (validFReg a) || not (validFReg b) -> Nothing
    | otherwise -> Just (Just (PWord (le32
        ((63 :: Word32) `shiftL` 26
          .|. fromIntegral bf `shiftL` 23
          .|. fromIntegral (fregNum a) `shiftL` 16
          .|. fromIntegral (fregNum b) `shiftL` 11))))
  PFCFID t b -> fmap Just (encFCVT 846 t b)
  PFCTIDZ t b -> fmap Just (encFCVT 815 t b)
  PPLD_PC t sym
    | not (validReg t) -> Nothing
    | otherwise -> Just (Just (PRelocPref RK_PCREL34 sym prefPCWord (suffLDWord t)))
  PPLQ_PC t sym
    | not (validReg t) || regNum t `mod` 2 /= 0 -> Nothing
    | otherwise -> Just (Just (PRelocPref RK_PCREL34 sym prefPCWord (suffLDWord t)))
  PPSTQ_PC s sym
    | not (validReg s) || regNum s `mod` 2 /= 0 -> Nothing
    | otherwise -> Just (Just (PRelocPref RK_PCREL34 sym prefPCWord (suffSTDWord s)))
  PPLWZ_PC t sym
    | not (validReg t) -> Nothing
    | otherwise -> Just (Just (PRelocPref RK_PCREL34 sym prefPCWord (suffLWZWord t)))
  PPSTD_PC s sym
    | not (validReg s) -> Nothing
    | otherwise -> Just (Just (PRelocPref RK_PCREL34 sym prefPCWord (suffSTDWord s)))
  PPLWA_PC t sym
    | not (validReg t) -> Nothing
    | otherwise -> Just (Just (PRelocPref RK_PCREL34 sym prefPCWord (suffLWZWord t)))
  PPLD_GOTPC t sym
    | not (validReg t) -> Nothing
    | otherwise -> Just (Just (PRelocPref RK_GOT_PCREL34 sym prefPCWord (suffLDWord t)))
  PPSTD_GOTPC s sym
    | not (validReg s) -> Nothing
    | otherwise -> Just (Just (PRelocPref RK_GOT_PCREL34 sym prefPCWord (suffSTDWord s)))
  PXXPERM t a b -> fmap Just (encVA 100 t a b)
  PSTDU s d b -> fmap Just (encDSU 62 s d b)
  PLWSYNC -> Just (Just (PWord (le32 0x7C2004AC)))
  PHWSYNC -> Just (Just (PWord (le32 0x7C0004AC)))
  PLWARX t a b -> fmap Just (encX 20 t a b)
  PLDARX t a b -> fmap Just (encX 84 t a b)
  PSTWCX s a b -> fmap Just (encXRc 150 s a b True)
  PSTDCX s a b -> fmap Just (encXRc 214 s a b True)
  PLQARX t a b -> fmap Just (encXEven 276 t a b False)
  PSTQCX s a b -> fmap Just (encXEven 182 s a b True)
  PISYNC -> Just (Just (PWord (le32 0x4C00012C)))
  PNOP -> Just (Just (PWord (le32 0x60000000)))
  PPOPCNTD t s -> fmap Just (encX1 506 t s)
  PCNTTZD t s -> fmap Just (encX1 570 t s)
  PCNTTZW t s -> fmap Just (encX1 538 t s)
  PBPERMD t a b -> fmap Just (encX 252 t a b)
  PLXV t dq b -> fmap Just (encVQ False t dq b)
  PSTXV s dq b -> fmap Just (encVQ True s dq b)
  PXVADDDP t a b -> fmap Just (encVA 33 t a b)
  PXVBF16GER2 t a b -> fmap Just (encVA 107 t a b)
  PXVCVBF16SPN t b -> fmap Just (encVA 109 t b b)
  PXVMULDP t a b -> fmap Just (encVA 49 t a b)
  PXXLXOR t a b -> fmap Just (encVA 97 t a b)
  PXXPERMDI t a b dm -> fmap Just (encVAp t a b dm)
  PXVMADDADP t a b -> fmap Just (encVA 39 t a b)
  PXVCMPGEDP t a b -> fmap Just (encVA 78 t a b)
  PMTVSRWS (VReg t) s
    | t < 0 || t > 63 || not (validReg s) -> Nothing
    | otherwise -> Just (Just (PWord (le32
        ((31 :: Word32) `shiftL` 26
          .|. fromIntegral t `shiftL` 21
          .|. fromIntegral (regNum s) `shiftL` 16
          .|. (2 :: Word32) `shiftL` 11
          .|. (178 :: Word32) `shiftL` 1))))
  PFRSP t b -> fmap Just (encFCVT 12 t b)
  PFCTIWZ t b -> fmap Just (encFCVT 15 t b)
  PMFVSRD t f
    | not (validReg t) || not (validFReg f) -> Nothing
    | otherwise -> Just (Just (PWord (le32
        ((31 :: Word32) `shiftL` 26
          .|. fromIntegral (regNum t) `shiftL` 21
          .|. fromIntegral (fregNum f) `shiftL` 11
          .|. (179 :: Word32) `shiftL` 1))))
  PMTVSRD f s
    | not (validFReg f) || not (validReg s) -> Nothing
    | otherwise -> Just (Just (PWord (le32
        ((31 :: Word32) `shiftL` 26
          .|. fromIntegral (fregNum f) `shiftL` 21
          .|. fromIntegral (regNum s) `shiftL` 16
          .|. (178 :: Word32) `shiftL` 1))))
  PMTCTR s -> fmap Just (encMTSPR 9 s)
  PBCTR -> Just (Just (PWord (le32 0x4E800420)))
  PBCTRL -> Just (Just (PWord (le32 0x4E800421)))
  PLabel _ -> Just Nothing
  PComment _ -> Just Nothing

-- | Length of an encoded instruction in bytes: 4, except the 8-byte
-- POWER10-style prefixed pair; meta instructions contribute no bytes.
instrLen :: PpcInstr -> Int
instrLen i = case i of
  PLabel _ -> 0
  PComment _ -> 0
  PPLD_PC _ _ -> 8
  PPSTD_PC _ _ -> 8
  PPLQ_PC _ _ -> 8
  PPSTQ_PC _ _ -> 8
  PPLWZ_PC _ _ -> 8
  PPLWA_PC _ _ -> 8
  PPLD_GOTPC _ _ -> 8
  PPSTD_GOTPC _ _ -> 8
  PADDIS_TPREL _ _ -> 4
  PADDI_TPREL _ _ -> 4
  PLD_GOTTPREL _ _ -> 4
  _ -> 4

-- Note [B3 Multi-Arch NCG Perf]
-- Single-pass O(N log N) multi-arch NCG emission: every encoder in this
-- slice replaces quadratic @(++)@\/'nub'\/'elem' scans and repeated chunk
-- copying with 'Data.ByteString.Builder' single-pass folds and strict
-- 'Map'\/'IntMap'\/'Set' indexes. Here 'encodeProc' and 'collectLabels'
-- use a strict tail-recursive accumulator (constant stack, one final
-- 'reverse') instead of the right-nested @fmap ((n, w) :)@ \/ @(:)@
-- shape, which holds O(N) stack and O(N) pending thunks on large
-- procedures; and 'checkPltR2Save' resolves its external-call set once
-- into 'pltExtSet' instead of scanning the list per instruction.
--
-- | Encode a procedure: byte-offset stream with relocations.
-- Meta instructions contribute no bytes.
encodeProc :: [PpcInstr] -> Maybe [(Int, PEnc)]
encodeProc = go 0 []
  where
    go :: Int -> [(Int, PEnc)] -> [PpcInstr] -> Maybe [(Int, PEnc)]
    go _ acc [] = Just (reverse acc)
    go n acc (x : xs) = case encodeInstr x of
      Nothing -> Nothing
      Just Nothing -> go n acc xs
      Just (Just w) -> go (n + instrLen x) ((n, w) : acc) xs

-- | Map code labels to byte offsets. Mirrors 'encodeProc': an
-- instruction contributes bytes exactly when 'encodeInstr' yields
-- 'Just (Just _)'.
collectLabels :: [PpcInstr] -> [(String, Int)]
collectLabels = go 0 []
  where
    go :: Int -> [(String, Int)] -> [PpcInstr] -> [(String, Int)]
    go _ acc [] = reverse acc
    go n acc (x : xs) = case x of
      PLabel l -> go n ((l, n) : acc) xs
      _ -> case encodeInstr x of
        Just (Just _) -> go (n + instrLen x) acc xs
        _ -> go n acc xs

-- | 64-bit materialisation with 'PLI', 'PORI' and 'PSLD' only; at most
-- nine instructions. Signed-16 values are a single 'PLI'; values below
-- @2^32@ use @LI\/ORIS\/ORI@ without shifts; wider values shift each
-- non-leading chunk into place (see Note [PowerPC64 LI\/ORI\/SLD
-- materialisation]). A shift needs an amount register
-- (See Note [PowerPC64 shift-amount scratch]).
matConst :: Reg -> Word64 -> [PpcInstr]
matConst r w
  | sw >= -32768 && sw <= 32767 = [PLI r (fromIntegral sw)]
  | w < 0x100000000 = matLow r w
  | otherwise = matFull r w
  where
    sw :: Int64
    sw = fromIntegral w

-- | Materialise a sub-32-bit value (guaranteed @w < 2^32@ here, and not
-- a signed-16 value, so at least one of the two chunks is non-trivial).
matLow :: Reg -> Word64 -> [PpcInstr]
matLow r w = PLI r 0 : hi ++ lo
  where
    h, l :: Int
    h = fromIntegral ((w `shiftR` 16) .&. 0xFFFF)
    l = fromIntegral (w .&. 0xFFFF)
    hi = if h == 0 then [] else [PORIS r r h]
    lo = if l == 0 && h /= 0 then [] else [PORI r r l]

-- | Materialise a full 64-bit value (@w >= 2^32@ here). Leading zero
-- chunks (at least the top one) are skipped together with their shifts;
-- trailing zero chunks leave the shifted-in zero hole in place.
matFull :: Reg -> Word64 -> [PpcInstr]
matFull r w = pre ++ concatMap emit [top, top - 1 .. 1] ++ final
  where
    chunk :: Int -> Int
    chunk k = fromIntegral ((w `shiftR` (16 * k)) .&. 0xFFFF)
    -- Highest non-zero chunk; @w >= 2^32@ forces @top >= 2@.
    top :: Int
    top = if chunk 3 /= 0 then 3 else 2
    amt :: Reg
    amt = if regNum r == 0 then r12 else r0
    pre :: [PpcInstr]
    pre = [PLI amt 16, PLI r 0]
    emit :: Int -> [PpcInstr]
    emit i = (if chunk i == 0 then [] else [PORI r r (chunk i)])
      ++ [PSLD r r amt]
    final :: [PpcInstr]
    final = if chunk 0 == 0 then [] else [PORI r r (chunk 0)]

-- | TOC slot read through @%r2@: @ADDIS@ high adjust plus @LD@ low
-- (See Note [PowerPC64 TOC access sequence]).
tocPair :: Reg -> String -> [PpcInstr]
tocPair r sym = [PADDIS_TOC r sym, PLD_TOC r sym]

-- | Local-Exec TLS address through @%r13@: @ADDIS@ high adjust plus
-- @ADDI@ low (See Note [PowerPC64 TLS thread-pointer sequences]).
tprelPair :: Reg -> String -> [PpcInstr]
tprelPair r sym = [PADDIS_TPREL r sym, PADDI_TPREL r sym]

-- | General-Dynamic GOT slot address through @%r2@: @ADDIS@ high adjust
-- plus @ADDI@ low (See Note [PowerPC64 ELFv2 TLS General-Dynamic and
-- Initial-Exec]).
gdTlsPair :: Reg -> String -> [PpcInstr]
gdTlsPair r sym = [PADDIS_GOT_TLSGD r sym, PADDI_GOT_TLSGD r sym]

-- | Initial-Exec GOT slot address through @%r2@: @ADDIS@ high adjust
-- plus @LD@ low (whose @RA@ names the destination itself, since the
-- slot address is already materialised there) loads the TP offset from
-- the GOT slot; the kernel adds @%r13@ to reach the variable
-- (See Note [PowerPC64 ELFv2 TLS General-Dynamic and Initial-Exec]).
ieTlsPair :: Reg -> String -> [PpcInstr]
ieTlsPair r sym = [PADDIS_GOT_TPREL r sym, PLD_GOT_TPREL r sym]

-- | ELFv2 dynamic call with caller-side @%r2@ save and restore: @STD
-- %r2,24(%r1)@, the external @PBL@, the cross-DSO @PNOP@ slot and @LD
-- %r2,24(%r1)@
-- (See Note [PowerPC64 ELFv2 dynamic PLT calls and TOC save]).
dynPltCall :: String -> [PpcInstr]
dynPltCall sym = [PSTD r2 24 r1, PBL sym, PNOP, PLD r2 24 r1]

-- | Call variant for an ELFv2 callee local-entry offset: @0@
-- (GOTless) takes @R_PPC64_REL24_NOTOC@, @8@ (TOC prologue) takes
-- @R_PPC64_REL24@; anything else is out of contract
-- (See Note [PowerPC64 ELFv2 dynamic PLT calls and TOC save]).
rel24VariantForLocalEntry :: Int -> Either String PRelocKind
rel24VariantForLocalEntry off
  | off == 0 = Right RK_REL24_NOTOC
  | off == 8 = Right RK_REL24
  | otherwise = Left ("ppc64: illegal .localentry for REL24 variant " ++ show off)

-- | Enforce the caller-side @%r2@ contract on one kernel: every @PBL@
-- whose target names an external in @exts@ must appear as the
-- 'dynPltCall' shape (@STD %r2,24(%r1)@ immediately before, @PNOP@
-- then @LD %r2,24(%r1)@ immediately after, past labels and comments).
-- Anything else fails closed
-- (See Note [PowerPC64 ELFv2 dynamic PLT calls and TOC save]).
checkPltR2Save :: [String] -> [PpcInstr] -> Either String ()
checkPltR2Save exts is = go (stripMeta is)
  where
    -- Single O(N log N) index shared by every call site below.
    pltExtSet :: Set.Set String
    pltExtSet = Set.fromList exts
    stripMeta :: [PpcInstr] -> [PpcInstr]
    stripMeta xs = case xs of
      [] -> []
      (PLabel _ : rest) -> stripMeta rest
      (PComment _ : rest) -> stripMeta rest
      (x : rest) -> x : stripMeta rest
    go :: [PpcInstr] -> Either String ()
    go xs = case xs of
      [] -> Right ()
      (PSTD s d b : PBL t : PNOP : PLD s2 d2 b2 : rest)
        | regNum s == 2 && d == 24 && b == r1 && t `Set.member` pltExtSet
        , regNum s2 == 2 && d2 == 24 && b2 == r1 -> go rest
      (PBL t : rest)
        | t `Set.member` pltExtSet ->
            Left ("ppc64: missing r2 save across R_PPC64_REL24 external call " ++ t)
        | otherwise -> go rest
      (_ : rest) -> go rest

-- | Validate a link-base-0 GNU IFUNC resolver offset against the
-- @.text@ length: an empty image or a resolver outside @.text@ fails
-- closed (See Note [PowerPC64 ELFv2 GNU IFUNC resolvers]).
checkIfuncResolver :: Word64 -> Word64 -> Either String ()
checkIfuncResolver resOff textLen
  | textLen == 0 = Left "ppc64: IFUNC .text is empty"
  | resOff >= textLen = Left "ppc64: IFUNC resolver outside .text"
  | otherwise = Right ()

-- | Validate a TLS slot byte offset: negative or unaligned offsets fail
-- closed (See Note [PowerPC64 ELFv2 TLS General-Dynamic and
-- Initial-Exec]).
checkTlsSlotAlign :: String -> Int -> Either String ()
checkTlsSlotAlign name off
  | off < 0 = Left ("ppc64: TLS slot with negative offset: " ++ name)
  | off `mod` 8 /= 0 = Left ("ppc64: unaligned TLS slot: " ++ name)
  | otherwise = Right ()

-- | ELFv2 variadic parameter save area: @stdu %r1,-frame(%r1)@ opens a
-- @frame@-byte frame (writing the backchain at @0(new %r1)@) and the
-- eight argument registers @%r3@..@%r10@ spill at the ABI save offsets
-- @8, 16, .., 64@ above the new backchain. @frame@ must be a multiple
-- of 16 (ELFv2 stack alignment) with room for the backchain plus the
-- eight saves; anything else is out of contract
-- (See Note [PowerPC64 ELFv2 variadic save area]).
variadicSaveArea :: Int -> [PpcInstr]
variadicSaveArea frame
  | frame `mod` 16 /= 0 = []
  | frame < 80 = []
  | otherwise =
      PSTDU r1 (-frame) r1
        : [ PSTD r (8 * (regNum r - 2)) r1
          | r <- [r3, r4, r5, r6, r7, r8, r9, r10] ]

-- | Encode a work-order local-entry offset as an @st_other@ byte: @0@
-- (single entry, GOTless callee) maps to @0x00@ and @8@ (two-instruction
-- TOC prologue skip) maps to @0x60@; anything else is out of contract
-- (See Note [PowerPC64 ELFv2 local entry points]).
localEntryStOther :: Int -> Maybe Word8
localEntryStOther off = case off of
  0 -> Just 0x00
  8 -> Just 0x60
  _ -> Nothing

-- | Slice 6 work-order local-entry check: only @0@ and @8@ are legal;
-- anything else (unaligned values like @4@, oversized prologues like
-- @16@, or reserved encodings) fails closed as an illegal @.localentry@
-- (See Note [PowerPC64 ELFv2 local entry points]).
checkLocalEntry6 :: Int -> Either String Word8
checkLocalEntry6 off = case localEntryStOther off of
  Just b -> Right b
  Nothing -> Left ("ppc64: illegal .localentry " ++ show off)

-- | Slice 6 TOC-to-PCREL relaxation predicate: 'True' exactly when the
-- word-aligned @target - site@ delta fits the signed 34-bit PCREL34
-- window, i.e. precisely when 'resolvePrefReloc' would accept the same
-- pair (See Note [PowerPC64 TOC-to-PCREL relaxation]).
canRelaxTocToPcrel :: Word64 -> Word64 -> Bool
canRelaxTocToPcrel site target =
  let d = toInteger target - toInteger site
  in d `mod` 4 == 0
    && let q = d `div` 4
       in q >= -(2 ^ (33 :: Integer)) && q <= 2 ^ (33 :: Integer) - 1

-- | Decode an @st_other@ byte to a local-entry offset. The top three
-- bits select the offset; @Val 1@ and @Val 7@ are reserved and fail
-- closed (See Note [PowerPC64 ELFv2 local entry points]).
stOtherLocalEntry :: Word8 -> Maybe Int
stOtherLocalEntry other = case (other `shiftR` 5) .&. 7 of
  0 -> Just 0
  2 -> Just 4
  3 -> Just 8
  4 -> Just 16
  5 -> Just 32
  6 -> Just 64
  _ -> Nothing

-- Note [PowerPC64 ELFv2 tail-call sibcalls]:
-- A Slice 10 tail call is an unconditional link-less @B@ to a sibling
-- function (@sibcall@) after the caller has torn its ELFv2 frame down:
-- the @LD %r0@\/@ADDI %r1@\/@MTLR %r0@ tear-down restores @%r1@ (and
-- @LR@) before the @B@ transfers control, so the callee returns
-- directly to the caller's caller and the stack height stays bounded
-- no matter how many iterations run. The @B@ carries a 24-bit @LI@
-- field, so 'checkSibcallRange' fails closed unless the word-aligned
-- @target - site@ delta fits the signed 26-bit branch displacement;
-- this is the same window 'resolveReloc' enforces for @RK_REL24@ and
-- the two agree on every input. TOC consistency is carried by the
-- ELFv2 @.localentry 0@\/@8@ bytes ('checkLocalEntry6'): a sibcall
-- within one TOC domain keeps @%r2@ untouched and is always safe, while
-- a sibcall across different TOC domains must go through a TOC-switch
-- stub (which re-establishes @%r2@) and 'checkSibcallToc' fails closed
-- without one. The @%r2@ safety invariant is pinned differentially:
-- the Slice 10 oracle kernels preset @%r2@ and assert it survives every
-- sibcall edge.
-- (See Note [PowerPC64 ELFv2 local entry points].)
--
-- Note [PowerPC64 stack probes and guard pages]:
-- A Slice 10 frame larger than one page must be probed on entry: the
-- kernel touches one word per 4096-byte page from the current @%r1@
-- downwards so a guard page fires before the frame is committed.
-- 'stackProbePage' is that page size; 'checkStackProbeStep' fails
-- closed on a non-positive step and on any step above one page (a
-- wider step could skip a guard page entirely), and 'stackProbeSeq'
-- builds the unrolled @LD %r0@ touch sequence for a 16-aligned nonzero
-- frame, failing closed otherwise. The stack-limit check itself is an
-- ordinary signed @CMPD@ of @%r1@ against the limit with a @BC@ to the
-- overflow path; both outcomes are pinned by differential oracle runs.
-- (See Note [PowerPC64 ELFv2 tail-call sibcalls].)
--
-- Note [PowerPC64 GHC STG register convention]:
-- Slice 10 pins the GHC STG multi-register mapping used by every
-- sibcall kernel. The heap pointer, stack pointer and STG base pointer
-- are pinned to callee-saved GPRs (@Hp = %r29@, @Sp = %r30@,
-- @BaseReg = %r31@) inside the ELFv2 callee-saved set @%r14@..@%r31@,
-- so a sibcall preserves them without spills; the six virtual STG
-- argument registers ride the volatile ELFv2 argument registers
-- (@R1..R6 = %r3@..@%r8@), and four STG float registers ride the
-- callee-saved FPRs (@F1..F4 = %f14@..@%f17@). 'stgGpr'\/'stgFpr' map
-- each virtual register to its real number ('Nothing' outside the
-- pinned ranges), 'stgRegClass' reports 'StgPinned' versus
-- 'StgVolatileArg', and 'stgPinnedGprs'\/'stgPinnedFprs' name the exact
-- sets every sibcall edge must preserve (checked differentially).
-- (See Note [PowerPC64 ELFv2 tail-call sibcalls].)
--
-- Note [PowerPC64 ELFv2 dynamic PLT calls and TOC save]:
-- An ELFv2 cross-DSO call keeps the caller's TOC base pointer @%r2@
-- intact across the transfer: 'dynPltCall' emits @STD %r2,24(%r1)@,
-- @PBL sym@, @PNOP@ (the cross-DSO nop slot the linker rewrites on a
-- local bind) and @LD %r2,24(%r1)@, and 'checkPltR2Save' fails closed
-- unless every external @PBL@ carries exactly that shape. The call
-- variant follows the callee local entry
-- (See Note [PowerPC64 ELFv2 local entry points]):
-- 'rel24VariantForLocalEntry' selects @R_PPC64_REL24_NOTOC@ (number
-- @116@) for @.localentry 0@ GOTless callees and @R_PPC64_REL24@
-- (number @10@) for @.localentry 8@ TOC-using callees. Every @.plt@
-- stub loads its slot address into the global-entry register @%r12@
-- and transfers control through the count register, so @%r12@ is the
-- cross-stub entry invariant. Relocation numbers follow
-- @binutils\/include\/elf\/ppc64.h@.
-- (See Note [PowerPC64 ELFv2 TLS General-Dynamic and Initial-Exec].)
--
-- Note [PowerPC64 ELFv2 TLS General-Dynamic and Initial-Exec]:
-- Slice 11 models the two remaining ELFv2 thread-local sequences
-- through @%r13@ alongside the Slice 5 Local-Exec pair. General-Dynamic
-- is 'gdTlsPair' (@PADDIS_GOT_TLSGD@\/@PADDI_GOT_TLSGD@ through @%r2@
-- with @R_PPC64_GOT_TLSGD16_HA=82@\/@R_PPC64_GOT_TLSGD16_LO=80@)
-- followed by @PBL_TLSGD@ (@R_PPC64_TLSGD=107@) to @__tls_get_addr@,
-- which resolves the link-base-0 slot value exactly like
-- @R_PPC64_RELATIVE@ rebasing. Initial-Exec is 'ieTlsPair'
-- (@PADDIS_GOT_TPREL@\/@PLD_GOT_TPREL@ through @%r2@ with
-- @R_PPC64_GOT_TPREL16_HA=90@\/@R_PPC64_GOT_TPREL16_LO_DS=88@): the pair
-- loads the TP offset from the GOT slot and the kernel adds @%r13@ to
-- reach the variable, exactly like the Slice 5 single-instruction form.
-- Relocation numbers follow
-- @binutils\/include\/elf\/ppc64.h@.
-- (See Note [PowerPC64 ELFv2 dynamic PLT calls and TOC save].)
--
-- Note [PowerPC64 ELFv2 GNU IFUNC resolvers]:
-- A GNU IFUNC symbol resolves at load time to the address its resolver
-- returns. The static link emits one @SHT_RELA@ @.rela.plt@ entry per
-- IFUNC slot with @R_PPC64_IRELATIVE@ (number @248@), symbol zero and
-- the link-base-0 resolver address as addend; the loader writes
-- @base + addend@ into the GOT slot after 'checkIfuncResolver'
-- validates the resolver range against @.text@. A zero @sh_info@, a
-- nonzero symbol, or a resolver outside @.text@ fails closed.
-- Relocation numbers follow @binutils\/include\/elf\/ppc64.h@.
-- (See Note [PowerPC64 ELFv2 dynamic PLT calls and TOC save].)
--
-- Note [PowerPC64 Slice 12 prefixed quadword pairs]:
-- Slice 12 models the remaining POWER10 PC-relative prefixed load\/store
-- shapes as 8-byte @PO=1@ pairs through the same split the Slice 4 and
-- Slice 9 forms use: the word-aligned @target - site@ delta (@q@) must
-- fit signed 34 bits and splits into a 20-bit high part ORed into the
-- prefix and a 14-bit low part ORed into the suffix, resolved by
-- 'resolvePrefReloc'. @PPLQ_PC@\/@PPSTQ_PC@ are the ML-type quadword
-- forms (16-byte effective addresses, even register pairs: an odd @RT@
-- or @RS@ fails closed at encode time), @PPLWZ_PC@ is the 8RR word form
-- (sharing the @LWZ@ suffix split with @plwa@, hence the same
-- sign-extending word traffic in the simulator), and @PPSTD_PC@
-- (Slice 4) is the 8-byte
-- store. Every pair carries the PC-relative @R@ bit with a zero @RA@
-- suffix field, and no pair may cross a 64-byte boundary: a pair
-- starting at @site mod 64 == 60@ fails closed with
-- @cannot cross 64B page@, enforced at link time by 'checkPref64B',
-- at parity-decode time by 'decodePrefPair', and at fetch time for
-- word-suffix pairs (the Slice 9 @plwa@ rule, which @PPLWZ_PC@ inherits;
-- established doubleword layouts keep their link-time-only contract)
-- (See Note [PowerPC64 PC-relative prefixed loads and stores],
-- See Note [PowerPC64 GOT PCREL34 large model]).
--
-- Note [PowerPC64 Slice 12 VSX BF16 SIMD]:
-- Slice 12 models the POWER10 VSX @bf16@ pair over @VS0@..@VS63@ as
-- @PO=60@ lane instructions decoded by the same 7-bit @XO@ split the
-- Slice 6\/7 forms use: @PXVBF16GER2@ (@XO=107@) is the outer-product
-- rank update (@XT@ holds four @f32@ accumulators across the full
-- quadword; the low four @bf16@ lanes of @XA@\/@XB@ accumulate lane
-- @k@ as @XT[k] <- XT[k]+a[k]*b[k]@), and @PXVCVBF16SPN@ (@XO=109@)
-- converts the two @bf16@ lanes of @XB@'s low doubleword into the two
-- @f32@ lanes of @XT@'s low doubleword (high doubleword zeroed,
-- @NaN@ inputs staying @NaN@). The simulator executes both lane-exact
-- through 'bf16BitsToFloat'\/'floatToBf16Bits'
-- (See Note [PowerPC64 VSX quadword SIMD],
-- See Note [PowerPC64 VSX permute/compare/FMA]).
--
-- Note [PowerPC64 Slice 12 split-CIE unwinding]:
-- A Slice 12 @.eh_frame@ section carries two CIE personalities instead
-- of one: CIE 0 (the plain Slice 3 personality, augmentation @zR@)
-- covers even-index functions and CIE 1 (augmentation @zRP@ with a
-- personality-pointer slot) covers odd-index functions, so consecutive
-- functions alternate personalities. Every Slice 12 FDE program carries
-- a @DW_CFA_restore@ for the callee-saved register it re-establishes
-- and a @DW_CFA_val_expression@ describing a spilled value, which
-- 'Ppc64Elf64Writer.ehFrameFor12' emits and
-- 'Ppc64Elf64Writer.verifyEhFrame12' pins byte-exactly, including the
-- FDE-to-CIE back pointers and the per-personality coverage
-- (See Note [PowerPC64 eh_frame layout]).
--
-- | The executable @PBPERMD@ contract: output bit @k@ (0 = least
-- significant) takes input bit @n@, where @n@ is the value of byte
-- @(k `div` 8)@ of the selector (byte 0 = least significant byte), and
-- reads zero when @n >= 64@
-- (See Note [PowerPC64 bit-count and permute]).
bpermdRef :: Word64 -> Word64 -> Word64
bpermdRef rs rb = goBits 0 0
  where
    -- | Total strict bit loop replacing the former 'Data.List.foldl''
    -- site; identical output on every input.
    goBits :: Word64 -> Int -> Word64
    goBits acc k
      | k > 63 = acc
      | otherwise =
          let acc' = setIf acc k
          in acc' `seq` goBits acc' (k + 1)
    setIf :: Word64 -> Int -> Word64
    setIf acc k =
      let n = fromIntegral ((rb `shiftR` (8 * (k `div` 8))) .&. 0xFF) :: Int
      in if n < 64 && ((rs `shiftR` n) .&. 1) == 1
        then acc .|. (1 `shiftL` k)
        else acc

-- | Slice 10 stack-probe page size: a probe sequence must touch at
-- least one word per 4096-byte page (See Note [PowerPC64 stack probes
-- and guard pages]).
stackProbePage :: Int
stackProbePage = 4096

-- | Slice 10 sibcall displacement check: an ELFv2 tail-call @B@ carries
-- a 24-bit @LI@ field, so the word-aligned @target - site@ delta
-- divided by 4 must fit the signed 24-bit window (26 bits with the two
-- implicit zero bits). Anything else fails closed (See Note
-- [PowerPC64 ELFv2 tail-call sibcalls]).
checkSibcallRange :: Word64 -> Word64 -> Either String ()
checkSibcallRange site target =
  let d = toInteger target - toInteger site
  in if d `mod` 4 /= 0
    then Left "ppc64: sibcall target not word-aligned"
    else let q = d `div` 4
      in if q < -(2 ^ (23 :: Integer)) || q > 2 ^ (23 :: Integer) - 1
        then Left "ppc64: sibcall target out of range (26-bit branch displacement)"
        else Right ()

-- | Slice 10 TOC-domain consistency for an ELFv2 tail-call sibcall.
-- @callerLE@\/@calleeLE@ are the @.localentry@ offsets (only @0@ and
-- @8@ are legal), @sameToc@ says caller and callee share one TOC
-- domain, and @hasStub@ says a TOC-switch stub re-establishes @%r2@
-- on the edge. A same-domain sibcall keeps @%r2@ untouched and is
-- always safe; a cross-domain sibcall without a stub fails closed
-- (See Note [PowerPC64 ELFv2 tail-call sibcalls]).
checkSibcallToc :: Int -> Int -> Bool -> Bool -> Either String ()
checkSibcallToc callerLE calleeLE sameToc hasStub = do
  _ <- checkLocalEntry6 callerLE
  _ <- checkLocalEntry6 calleeLE
  if sameToc || hasStub
    then Right ()
    else Left "ppc64: sibcall across different TOC domains without stub"

-- | Slice 10 frame tear-down check: at an unconditional @B@ tail exit
-- the stack pointer must equal the function-entry value; any live
-- frame left behind fails closed (See Note [PowerPC64 ELFv2 tail-call
-- sibcalls]).
checkTailFrameEmpty :: Word64 -> Word64 -> Either String ()
checkTailFrameEmpty spEntry spAtBranch =
  if spEntry == spAtBranch
    then Right ()
    else Left "ppc64: non-empty frame left at tail-call branch"

-- | Slice 10 probe-step check: the step must be positive and must not
-- exceed 'stackProbePage' (a wider step could skip a guard page
-- entirely). Anything else fails closed (See Note [PowerPC64 stack
-- probes and guard pages]).
checkStackProbeStep :: Int -> Either String ()
checkStackProbeStep step
  | step <= 0 = Left "ppc64: stack-probe step must be positive"
  | step > stackProbePage = Left "ppc64: stack-probe step exceeds page size"
  | otherwise = Right ()

-- | Slice 10 unrolled guard-page probe sequence: one @LD %r0@ touch per
-- @step@ bytes from the current stack pointer downwards, covering a
-- 16-aligned nonzero @frame@. The scratch is @%r0@ (the ELFv2 volatile
-- scratch, never live across the sequence). Anything outside the
-- contract fails closed (See Note [PowerPC64 stack probes and guard
-- pages]).
stackProbeSeq :: Reg -> Word64 -> Int -> Either String [PpcInstr]
stackProbeSeq sp frame step = do
  _ <- checkStackProbeStep step
  if frame == 0
    then Left "ppc64: stack-probe frame is empty"
    else if frame `mod` 16 /= 0
      then Left "ppc64: stack-probe frame not 16-aligned"
      else Right
        [ PLD r0 (negate off) sp
        | k <- [0 .. (toInteger frame - 1) `div` toInteger step]
        , let off = fromInteger (k * toInteger step) :: Int
        ]

-- | Slice 10 GHC STG virtual registers pinned to PowerPC64 real
-- registers (See Note [PowerPC64 GHC STG register convention]).
data StgReg
  = StgHp
  | StgSp
  | StgBase
  | StgR Int
  | StgF Int
  deriving (Eq, Ord, Show)

-- | Map a pinned STG GPR to its real register number: @Hp = 29@,
-- @Sp = 30@, @BaseReg = 31@ (all ELFv2 callee-saved) and
-- @R1..R6 = 3..8@ (volatile argument registers). Anything else is not
-- a pinned GPR.
stgGpr :: StgReg -> Maybe Int
stgGpr StgHp = Just 29
stgGpr StgSp = Just 30
stgGpr StgBase = Just 31
stgGpr (StgR n)
  | n >= 1 && n <= 6 = Just (n + 2)
  | otherwise = Nothing
stgGpr (StgF _) = Nothing

-- | Map a pinned STG FPR to its real register number:
-- @F1..F4 = 14..17@ (all ELFv2 callee-saved). Anything else is not a
-- pinned FPR.
stgFpr :: StgReg -> Maybe Int
stgFpr (StgF n)
  | n >= 1 && n <= 4 = Just (n + 13)
  | otherwise = Nothing
stgFpr StgHp = Nothing
stgFpr StgSp = Nothing
stgFpr StgBase = Nothing
stgFpr (StgR _) = Nothing

-- | Whether an STG register rides a callee-saved pin or a volatile
-- argument slot (See Note [PowerPC64 GHC STG register convention]).
data StgClass = StgPinned | StgVolatileArg deriving (Eq, Show)

-- | Classify an STG register: the @Hp@\/@Sp@\/@BaseReg@ pins and
-- @F1..F4@ are callee-saved pins, @R1..R6@ are volatile argument
-- slots. Anything outside the pinned ranges is out of contract.
stgRegClass :: StgReg -> Maybe StgClass
stgRegClass StgHp = Just StgPinned
stgRegClass StgSp = Just StgPinned
stgRegClass StgBase = Just StgPinned
stgRegClass (StgR n)
  | n >= 1 && n <= 6 = Just StgVolatileArg
  | otherwise = Nothing
stgRegClass (StgF n)
  | n >= 1 && n <= 4 = Just StgPinned
  | otherwise = Nothing

-- | The pinned callee-save GPR set every sibcall edge must preserve.
stgPinnedGprs :: [Int]
stgPinnedGprs = [29, 30, 31]

-- | The pinned callee-save FPR set every sibcall edge must preserve.
stgPinnedFprs :: [Int]
stgPinnedFprs = [14, 15, 16, 17]

-- | @EM_PPC64@ machine number.
emPPC64 :: Word32
emPPC64 = 21

-- | @ELFDATA2LSB@: little-endian object.
elfDataLSB :: Word8
elfDataLSB = 1

-- | @ELFCLASS64@: 64-bit object.
elfClass64 :: Word8
elfClass64 = 2

-- | ELFv2 ABI selection flag (@e_flags@), per the work-order contract.
eFlagsPPC64ABI :: Word32
eFlagsPPC64ABI = 2

-- | Relocation numbers (see the module header for provenance).
relocNumber :: PRelocKind -> Word32
relocNumber k = case k of
  RK_REL24 -> 10
  RK_TOC16_HA -> 50
  RK_TOC16_LO_DS -> 52
  RK_PCREL34 -> 132
  RK_GOT_PCREL34 -> 133
  RK_TPREL16_HA -> 72
  RK_TPREL16_LO -> 70
  RK_GOT_TPREL16_DS -> 87
  RK_REL24_NOTOC -> 116
  RK_TLSGD -> 107
  RK_GOT_TLSGD_HA -> 82
  RK_GOT_TLSGD_LO -> 80
  RK_GOT_TPREL_HA -> 90
  RK_GOT_TPREL_LO_DS -> 88
  RK_IRELATIVE -> 248
  RK_JMP_SLOT -> 21
  RK_RELATIVE -> 22

-- | Resolve a PC-relative prefixed relocation against its prefix and
-- suffix templates, returning the full patched 8-byte little-endian
-- pair. @site@ is the address of the prefix word. The word-aligned
-- @target - site@ delta (@q = d `div` 4@) must fit in signed 34 bits
-- and splits into a 20-bit high part (@(q `shiftR` 14)@) ORed into the
-- prefix low 20 bits and a 14-bit low part ORed into the suffix @DS@
-- field (or the low 16-bit @D@ field of an @LWZ@ @plwa@ suffix, where it
-- lands scaled by 4)
-- (See Note [PowerPC64 PC-relative prefixed loads and stores] and
-- See Note [PowerPC64 GOT PCREL34 large model]).
-- Fails closed on misaligned or out-of-range targets, on a prefix
-- without the PC-relative @R@ bit, on a suffix with a nonzero @RA@
-- field (@R=1@ PC-relative pairs address relative to the prefix
-- itself), on a non-@LD@\/@STD@\/@LWZ@ suffix, and on templates whose
-- placeholder fields are already occupied.
resolvePrefReloc :: Word32 -> Word32 -> Word64 -> Word64 -> Either String [Word8]
resolvePrefReloc pref suff site target = do
  if pref `shiftR` 26 /= 1
    then Left "ppc64: PCREL34 prefix is not a PO=1 prefix"
    else Right ()
  if (pref `shiftR` 25) .&. 1 /= 1
    then Left "ppc64: PCREL34 prefix lacks the PC-relative R bit"
    else Right ()
  if pref .&. 0xFFFFF /= 0
    then Left "ppc64: PCREL34 patch overlaps prefix placeholder bits"
    else Right ()
  let sop = suff `shiftR` 26
  if sop /= 58 && sop /= 62 && sop /= 32
    then Left "ppc64: PCREL34 suffix is not LD/STD/LWZ"
    else Right ()
  if (suff `shiftR` 16) .&. 31 /= 0
    then Left "ppc64: PCREL34 suffix with nonzero RA (want RA=0 for R=1 PC-relative)"
    else Right ()
  if sop == 32
    then do
      if suff .&. 0xFFFF /= 0
        then Left "ppc64: PCREL34 patch overlaps suffix placeholder bits"
        else Right ()
    else do
      if suff .&. 3 /= 0
        then Left "ppc64: PCREL34 suffix has nonzero XO bits"
        else Right ()
      if (suff `shiftR` 2) .&. 0x3FFF /= 0
        then Left "ppc64: PCREL34 patch overlaps suffix placeholder bits"
        else Right ()
  let d = toInteger target - toInteger site
  if d `mod` 4 /= 0
    then Left "ppc64: PCREL34 target not word-aligned"
    else Right ()
  let q = d `div` 4
      qLo = -(2 ^ (33 :: Integer))
      qHi = 2 ^ (33 :: Integer) - 1
  if q < qLo || q > qHi
    then Left "ppc64: PCREL34 target out of range"
    else Right ()
  let masked = q .&. (2 ^ (34 :: Integer) - 1)
      hi20 = fromInteger ((masked `shiftR` 14) .&. 0xFFFFF) :: Word32
      loField = fromInteger ((masked .&. 0x3FFF) `shiftL` 2) :: Word32
  Right (le32 (pref .|. hi20) ++ le32 (suff .|. loField))

-- | Resolve a GOT-relative PC-relative prefixed relocation: enforce the
-- Slice 9 64-byte containment contract, then resolve exactly like
-- 'resolvePrefReloc'. A pair starting at @site mod 64 == 60@ would
-- fetch its suffix across the boundary and fails closed here, at link
-- time (See Note [PowerPC64 GOT PCREL34 large model]).
resolveGotPrefReloc :: Word32 -> Word32 -> Word64 -> Word64 -> Either String [Word8]
resolveGotPrefReloc pref suff site target = do
  _ <- checkPref64B site
  resolvePrefReloc pref suff site target

-- | Slice 12 64-byte containment check for 8-byte prefixed pairs: a
-- pair starting at @site mod 64 == 60@ would fetch its suffix across
-- the 64-byte boundary and fails closed (See Note [PowerPC64 Slice 12
-- prefixed quadword pairs]).
checkPref64B :: Word64 -> Either String ()
checkPref64B site =
  if site `mod` 64 == 60
    then Left "ppc64: prefixed instruction crosses 64B boundary (cannot cross 64B page)"
    else Right ()

-- | Slice 12 prefix-suffix parity decode: recover the suffix class
-- (@58 = LD@, @62 = STD@, @32 = LWZ@), the suffix register, and the
-- signed 34-bit word offset @q@ from a prefix\/suffix word pair at
-- @site@. Fails closed on a non-@PO=1@ prefix, a missing PC-relative
-- @R@ bit, nonzero reserved prefix bits, a non-@LD@\/@STD@\/@LWZ@
-- suffix, a nonzero suffix @RA@, nonzero suffix @XO@ bits, or a 64-byte
-- boundary crossing (See Note [PowerPC64 Slice 12 prefixed quadword
-- pairs]).
decodePrefPair :: Word32 -> Word32 -> Word64 -> Either String (Word32, Int, Integer)
decodePrefPair pref suff site = do
  if pref `shiftR` 26 /= 1
    then Left "ppc64: PCREL34 prefix is not a PO=1 prefix"
    else Right ()
  if (pref `shiftR` 25) .&. 1 /= 1
    then Left "ppc64: PCREL34 prefix lacks the PC-relative R bit"
    else Right ()
  if (pref `shiftR` 20) .&. 0x1F /= 0
    then Left "ppc64: prefix with nonzero reserved bits"
    else Right ()
  let sop = suff `shiftR` 26
  if sop /= 58 && sop /= 62 && sop /= 32
    then Left "ppc64: PCREL34 suffix is not LD/STD/LWZ"
    else Right ()
  if (suff `shiftR` 16) .&. 31 /= 0
    then Left "ppc64: PCREL34 suffix with nonzero RA (want RA=0 for R=1 PC-relative)"
    else Right ()
  if sop /= 32 && suff .&. 3 /= 0
    then Left "ppc64: PCREL34 suffix has nonzero XO bits"
    else Right ()
  _ <- checkPref64B site
  let hi20 = toInteger (pref .&. 0xFFFFF)
      lo14 = toInteger ((suff `shiftR` 2) .&. 0x3FFF)
      qraw = (hi20 `shiftL` 14) .|. lo14
      q = if qraw >= 2 ^ (33 :: Integer) then qraw - 2 ^ (34 :: Integer) else qraw
      rt = fromIntegral ((suff `shiftR` 21) .&. 31) :: Int
  Right (sop, rt, q)

-- | Slice 12 @bf16@ lane value as an IEEE-754 single: sign and exponent
-- reinterpreted, mantissa zero-filled (See Note [PowerPC64 Slice 12
-- VSX BF16 SIMD]).
bf16BitsToFloat :: Word16 -> Float
bf16BitsToFloat b = castWord32ToFloat (fromIntegral b `shiftL` 16)

-- | Slice 12 round-to-nearest-even @f32@-to-@bf16@ conversion: the low
-- 16 bits round the kept high half up on @> 0x8000@ or on a tie with
-- an odd kept bit; @NaN@ inputs stay @NaN@ (See Note [PowerPC64 Slice
-- 12 VSX BF16 SIMD]).
floatToBf16Bits :: Float -> Word16
floatToBf16Bits f =
  let w = castFloatToWord32 f
  in if isNaN f
    then 0x7FC0
    else
      let lo = w .&. 0xFFFF
          hi = w `shiftR` 16
          bump = if lo > 0x8000 || (lo == 0x8000 && hi .&. 1 == 1) then 1 else 0
      in fromIntegral ((hi + bump) .&. 0xFFFF)

-- | Resolve a relocation against a 32-bit instruction template,
-- returning the full patched little-endian word. @site@ is the address
-- of the referencing instruction for 'RK_REL24' (PC-relative branch),
-- the TOC base for the @RK_TOC16_*@ kinds and the thread pointer value
-- for the @RK_TPREL16_*@\/@RK_GOT_TPREL16_DS@ kinds
-- (See Note [PowerPC64 TLS thread-pointer sequences]). Fails closed on
-- misaligned or out-of-range targets. 'RK_PCREL34' needs a prefix\/suffix
-- pair and is resolved by 'resolvePrefReloc' instead.
-- | One dynamic @.got@ relocation of a shared object: the slot byte offset
-- within @.got@, the dynamic class, the symbol (empty for @RK_RELATIVE@)
-- and the addend (@RK_RELATIVE@: the link-base-0 slot value;
-- @RK_JMP_SLOT@: unused zero)
-- (See Note [PowerPC64 dynamic JMP_SLOT/RELATIVE relocations]).
data DynRela = DynRela
  { dynRelaOff :: !Int
  , dynRelaKind :: !PRelocKind
  , dynRelaSym :: !String
  , dynRelaAddend :: !Word64
  } deriving (Eq, Show)

-- | Apply a dynamic relocation at load time: @RK_RELATIVE@ rebases the
-- link-base-0 slot value by adding the load @base@, @RK_JMP_SLOT@
-- resolves to the @target@ symbol address. Every static class fails
-- closed: static links never carry dynamic relocations and vice versa
-- (See Note [PowerPC64 dynamic JMP_SLOT/RELATIVE relocations]).
resolveDynReloc :: PRelocKind -> Word64 -> Word64 -> Either String Word64
resolveDynReloc kind base val = case kind of
  RK_RELATIVE -> Right (base + val)
  RK_JMP_SLOT -> Right val
  RK_IRELATIVE -> Right (base + val)
  RK_REL24 ->
    Left "ppc64: REL24 is not a dynamic relocation (see resolveReloc)"
  RK_REL24_NOTOC ->
    Left "ppc64: REL24_NOTOC is not a dynamic relocation (see resolveReloc)"
  RK_TLSGD ->
    Left "ppc64: TLSGD is not a dynamic relocation (see resolveReloc)"
  RK_GOT_TLSGD_HA ->
    Left "ppc64: GOT_TLSGD_HA is not a dynamic relocation (see resolveReloc)"
  RK_GOT_TLSGD_LO ->
    Left "ppc64: GOT_TLSGD_LO is not a dynamic relocation (see resolveReloc)"
  RK_GOT_TPREL_HA ->
    Left "ppc64: GOT_TPREL_HA is not a dynamic relocation (see resolveReloc)"
  RK_GOT_TPREL_LO_DS ->
    Left "ppc64: GOT_TPREL_LO_DS is not a dynamic relocation (see resolveReloc)"
  RK_TOC16_HA ->
    Left "ppc64: TOC16_HA is not a dynamic relocation (see resolveReloc)"
  RK_TOC16_LO_DS ->
    Left "ppc64: TOC16_LO_DS is not a dynamic relocation (see resolveReloc)"
  RK_PCREL34 ->
    Left "ppc64: PCREL34 is not a dynamic relocation (see resolvePrefReloc)"
  RK_GOT_PCREL34 ->
    Left "ppc64: GOT_PCREL34 is not a dynamic relocation (see resolvePrefReloc)"
  RK_TPREL16_HA ->
    Left "ppc64: TPREL16_HA is not a dynamic relocation (see resolveReloc)"
  RK_TPREL16_LO ->
    Left "ppc64: TPREL16_LO is not a dynamic relocation (see resolveReloc)"
  RK_GOT_TPREL16_DS ->
    Left "ppc64: GOT_TPREL16_DS is not a dynamic relocation (see resolveReloc)"

resolveReloc :: PRelocKind -> Word32 -> Word64 -> Word64 -> Either String [Word8]
resolveReloc kind tmpl site target = case kind of
  RK_PCREL34 ->
    Left "ppc64: PCREL34 needs a prefixed template pair (see resolvePrefReloc)"
  RK_GOT_PCREL34 ->
    Left "ppc64: GOT_PCREL34 needs a prefixed template pair (see resolvePrefReloc)"
  RK_JMP_SLOT ->
    Left "ppc64: JMP_SLOT needs a dynamic loader (see resolveDynReloc)"
  RK_RELATIVE ->
    Left "ppc64: RELATIVE needs a dynamic loader (see resolveDynReloc)"
  RK_IRELATIVE ->
    Left "ppc64: IRELATIVE needs a dynamic loader (see resolveDynReloc)"
  RK_REL24_NOTOC ->
    resolveReloc RK_REL24 tmpl site target
  RK_TLSGD -> do
    if tmpl `shiftR` 26 /= 18
      then Left "ppc64: TLSGD needs a BL template"
      else Right ()
    resolveReloc RK_REL24 tmpl site target
  RK_GOT_TLSGD_HA ->
    resolveReloc RK_TOC16_HA tmpl site target
  RK_GOT_TLSGD_LO ->
    resolveReloc RK_TPREL16_LO tmpl site target
  RK_GOT_TPREL_HA ->
    resolveReloc RK_TOC16_HA tmpl site target
  RK_GOT_TPREL_LO_DS ->
    resolveReloc RK_TOC16_LO_DS tmpl site target
  RK_REL24 -> do
    let d = toInteger target - toInteger site
    if d `mod` 4 /= 0
      then Left "ppc64: REL24 target not word-aligned"
      else Right ()
    -- The template opcode selects the displacement width: the B-form
    -- (@BC@) carries a 14-bit @BD@, the I-form (@B@\/@BL@) a 24-bit @LI@.
    -- A far @BC@ target is out of range for hardware and fails closed.
    width <- case tmpl `shiftR` 26 of
      16 -> Right (14 :: Integer)
      18 -> Right (24 :: Integer)
      _ -> Left "ppc64: REL24 template is not a branch"
    let q = d `div` 4
        lo = -(2 ^ (width - 1))
        hi = 2 ^ (width - 1) - 1
    if q < lo || q > hi
      then Left "ppc64: REL24 target out of range"
      else Right ()
    -- The patch ORs into a zero displacement placeholder, preserving
    -- @AA@\/@LK@ as well as @BO@\/@BI@. Any overlap fails closed.
    let dmask = 2 ^ width - 1 :: Integer
        field = fromInteger (q .&. dmask) :: Word32
        patch = field `shiftL` 2
        occupied = fromInteger (dmask `shiftL` 2) :: Word32
    if tmpl .&. occupied /= 0
      then Left "ppc64: REL24 patch overlaps placeholder bits"
      else Right ()
    Right (le32 (tmpl .|. patch))
  RK_TOC16_HA -> do
    ha <- tocHA site target
    Right (le32 ((tmpl .&. 0xFFFF0000) .|. fromInteger ha))
  RK_TOC16_LO_DS -> do
    ha <- tocHA site target
    let d = toInteger target - toInteger site
        lo = d - ha * 65536
    if lo `mod` 4 /= 0
      then Left "ppc64: TOC16_LO_DS offset not a multiple of 4"
      else Right ()
    let field = fromInteger ((lo `div` 4) .&. 0x3FFF) :: Word32
    Right (le32 ((tmpl .&. 0xFFFF0003) .|. (field `shiftL` 2)))
  RK_TPREL16_HA -> do
    ha <- tprelHA site target
    Right (le32 ((tmpl .&. 0xFFFF0000) .|. fromInteger ha))
  RK_TPREL16_LO -> do
    ha <- tprelHA site target
    let d = toInteger target - toInteger site
        lo = d - ha * 65536
    Right (le32 ((tmpl .&. 0xFFFF0000) .|. fromInteger (lo .&. 0xFFFF)))
  RK_GOT_TPREL16_DS -> do
    ha <- tprelHA site target
    let d = toInteger target - toInteger site
        lo = d - ha * 65536
    if lo `mod` 4 /= 0
      then Left "ppc64: GOT_TPREL16_DS offset not a multiple of 4"
      else Right ()
    let field = fromInteger ((lo `div` 4) .&. 0x3FFF) :: Word32
    Right (le32 ((tmpl .&. 0xFFFF0003) .|. (field `shiftL` 2)))
  where
    -- | High adjusted 16 bits of a TOC-relative delta, floor division
    -- on the signed delta (carries @0x8000..0xFFFF@ low halves up).
    tocHA :: Word64 -> Word64 -> Either String Integer
    tocHA base sym = do
      let d = toInteger sym - toInteger base
          ha = (d + 32768) `div` 65536
      if ha < -32768 || ha > 32767
        then Left "ppc64: TOC16 offset out of range"
        else Right (ha .&. 0xFFFF)
    -- | High adjusted 16 bits of a thread-pointer-relative delta, floor
    -- division on the signed delta
    -- (See Note [PowerPC64 TLS thread-pointer sequences]).
    tprelHA :: Word64 -> Word64 -> Either String Integer
    tprelHA tp sym = do
      let d = toInteger sym - toInteger tp
          ha = (d + 32768) `div` 65536
      if ha < -32768 || ha > 32767
        then Left "ppc64: TPREL16 offset out of range"
        else Right (ha .&. 0xFFFF)
