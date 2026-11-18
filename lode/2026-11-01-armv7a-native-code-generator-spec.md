# ARMv7-A Native Code Generator for GHC — Spec

Nov 1, 2026 · @Moritz

## Summary and goals

Add an ARMv7-A native code generator (NCG) to the stable-haskell/ghc `stable-ghc-9.14` branch, emitting ARM-mode (A32) code, with hard-float, softfp and soft-float ABIs selectable per target, and correct interworking with Thumb-2 C code at link time. Thumb-2 code generation is deferred to a later phase.

Today every ARM32 target falls back to LLVM: `nativeCodeGen` panics with "No NCG for ARM" (`compiler/GHC/CmmToAsm.hs:173`). That makes ARM32 GHC slow to build, tied to a matching LLVM version, and harder to ship as a cross compiler.

Success criteria:

1. `armv7a-*-linux-gnueabihf` builds with `-fasm` by default and passes the testsuite at parity with the LLVM backend (no new unexpected failures beyond a short, triaged list).
2. The same NCG produces working code for `gnueabi` targets configured as SOFTFP and as SOFT, selected purely by the target's `ArmABI`.
3. Haskell objects link against Thumb-2 C libraries (glibc, musl, the RTS itself) with both the system linker and the RTS linker (GHCi), with no manual flags.
4. The NCG can compile a stage-2 GHC for armv7a-linux-gnueabihf.
5. Compile time with `-fasm` is at least 2x faster than `-fllvm` on the same modules; runtime performance within 15% of LLVM on nofib geomean (initial target, revisited after Phase 5).

## Scope and non-goals

The NCG targets ARMv7-A in ARM state only; Thumb-2 matters in v1 solely as the instruction set of the C code we link against.

| Area | In scope (v1) | Deferred | Out of scope |
| --- | --- | --- | --- |
| ISA | ARMv7-A, A32 encoding | Thumb-2 (T32) codegen | ARMv5/v6, ARMv7-M/R, ARMv8 AArch32 extras |
| Float ABI | HARD, SOFTFP, SOFT, from target config | Per-module ABI override | Mixed-ABI linking |
| FPU | VFPv3-D16 baseline; VFPv3-D32 when present | NEON / SIMD primops | VFPv2-only cores |
| Integer divide | `__aeabi_idiv` libcalls; `SDIV`/`UDIV` behind `idiv` ext |  |  |
| Interworking | ARM code calling and being called by Thumb-2 code; system linker and RTS linker | Thumb-generated Haskell objects |  |
| OS | Linux (glibc, musl) | Android | iOS (armv7 is dead), Windows on ARM32 |
| Register allocators | Linear | Graph colouring |  |
| Debug info | `.cfi` unwinding, basic DWARF | Full DWARF source notes |  |

Thumb-2 codegen is deferred because it is substantially more work, not just a different encoding. Under tables-next-to-code, an info table sits immediately before its entry code and GHC computes one address from the other. Thumb entry points need bit 0 set for `BX`/`BLX`, so every info-pointer to entry-address conversion, every computed jump and every closure entry would need masking or tagging. Add IT-block constraints, 16/32-bit size selection for branch ranges, and different literal-pool rules, and Thumb is a second backend in practice. See *ARM/Thumb interworking and linking* for what v1 still has to get right.

## Background: what already exists

Most of the platform plumbing for ARM32 is already in the tree; the missing pieces are the backend modules themselves and the switch points that currently panic. Checked against `stable-ghc-9.14` at commit `7eb9fec` (2026-10-18).

| Piece | Location | State |
| --- | --- | --- |
| `ArchARM ArmISA [ArmISAExt] ArmABI` | `libraries/ghc-platform/src/GHC/Platform/ArchOS.hs:42` | Done. ISA `ARMv5/6/7`; exts `VFPv2, VFPv3, VFPv3D16, NEON, IWMMX2`; ABI `SOFT, SOFTFP, HARD` |
| STG register map | `rts-headers/include/stg/MachRegs/arm32.h` | Done. Base r4, Sp r5, Hp r6, R1–R4 r7–r10, SpLim r11; F1–F4 s16–s19, D1–D2 d10–d11 |
| `freeReg`, `callerSaves`, `globalRegMaybe` | `compiler/CodeGen.Platform.h`, `GHC/Platform/ARM.hs` | Done, wired in `GHC/Platform/Regs.hs` |
| `StgRun` / `StgReturn` | `rts/StgCRun.c:858` | Done; enters Haskell via `bx`, already Thumb-aware |
| liblink ELF backend (was rts/linker), ARM relocs | `liblink/src/linker/elf_reloc_arm.c`, `elf_plt_arm.c` | Done, incl. BL→BLX rewriting and Thumb veneers. The liblink branch fixed two veneer bugs (81d83a9dbd, fc78f3703d). ARM-state MOVW/MOVT addends are still decoded unsigned (see PIC) |
| Toolchain ARM detection | `utils/ghc-toolchain/src/GHC/Toolchain/CheckArm.hs` | Exists, **ABI detection is wrong** (below) |
| Linux ARM defaults PIC | `GHC/Driver/DynFlags.hs:1390` | `Opt_PIC`, `Opt_ExternalDynamicRefs` on |
| 64-bit pair helpers | `GHC/CmmToAsm/Monad.hs:303` (`Reg64`, `RegCode64`, `getNewReg64`, `localReg64`) | Shared; used by x86-32 `iselExpr64` |
| NCG dispatch | `GHC/CmmToAsm.hs:173` | `panic` |
| Linear allocator | `GHC/CmmToAsm/Reg/Linear.hs:237` | `panic` |
| Graph allocator | `Reg/Graph/TrivColorable.hs:132` | `panic` |
| Reg target | `Reg/Target.hs:238` | `UnavailableRegTarget` |
| Register class layout | `GHC/Platform/Reg/Class.hs` | ARM falls into `NoVectors` default |
| NCG gate | `GHC/Driver/Backend.hs:204`, `compiler/ghc.cabal.in:160` | No `HAVE_ARM_NCG` flag |
| PIC, DWARF tables | `GHC/CmmToAsm/PIC.hs`, `Dwarf/Constants.hs` | No ARM cases |

**Linker split.** The runtime object linker has moved out of `rts/linker/` into the `liblink` package (`liblink/stage2-wp28-unified-candidate-20261027`, `583d49dc66`). Only the forwarders `rts/LinkerCompat.c` and `rts/LinkerGlue.c` stay in the RTS. ARM relocations are applied by `apply_arm` in `liblink/src/linker/elf_reloc_arm.c`, registered as `ll_elf_arm_reloc_ops`; stubs live in `liblink/src/linker/elf_plt_arm.c`. `stable-ghc-9.14` at `7eb9fec` has no liblink, so all linker work in this spec targets liblink, and "RTS linker" below means liblink. Only GHCi and TemplateHaskell depend on it: ld.bfd and lld already handle every relocation the NCG emits, so the NCG lanes are not blocked on liblink landing.

**Bug found while checking: SOFT and SOFTFP are swapped in toolchain detection.** `CheckArm.checkAbi` maps `__SOFTFP__` to `SOFTFP`. Verified with clang for `armv7a-linux-gnueabi`: `-mfloat-abi=soft` defines `__SOFTFP__`; `-mfloat-abi=softfp` defines `__ARM_FP` but neither `__SOFTFP__` nor `__ARM_PCS_VFP`. So a soft target is detected as SOFTFP and a softfp target as SOFT. Separately, `__VFP_FP__` is defined under all three ABIs (it describes double word order, not FPU presence), so `VFPv2` is wrongly reported on soft targets. Both must be fixed before an NCG can trust `ArmABI`; `__ARM_FP` is the correct FPU-presence test.

**Second gap: `arm32.h` always maps F1–F4 and D1–D2 to VFP registers**, and `StgRun` saves `d8–d11` with `vstmdb`, guarded only by `arm_HOST_ARCH_PRE_ARMv6`. On a true soft-float target without an FPU this faults. That RTS path has evidently never been exercised; it is the LLVM backend's problem today and becomes ours.

## Configuration model

The float ABI, FPU and integer-divide support are properties of the target, fixed in the target's `ArchARM` value, and the NCG reads them from `Platform`; there is no per-module ABI switch. The RTS and boot libraries are compiled for one ABI, and EABI objects with different `Tag_ABI_VFP_args` cannot be linked together, so a per-module override would only produce link errors. Users who need both HF and SF build two target configurations, which fits Stable Haskell's multi-target setup.

**Source of truth.** `ghc-toolchain` detects the values from the C compiler and writes them into the target file as `ArchARM ARMv7 [exts] abi`. New explicit overrides let a packager pin them rather than trust detection:

- `--arm-float-abi=hard|softfp|soft`
- `--arm-fpu=none|vfpv3-d16|vfpv3|neon`
- `--arm-idiv` / `--no-arm-idiv`

Overrides that contradict the C compiler's macros are an error, not a warning.

**Type changes** in `GHC.Platform.ArchOS` (Show/Read stay compatible because only constructors are added):

- Add `IDIV` to `ArmISAExt`. ARMv7-A makes `SDIV`/`UDIV` optional: Cortex-A7/A15/A17 have them, A8/A9 do not. Detect via `__ARM_FEATURE_IDIV`.
- Treat `VFPv3` as 32 D-registers and `VFPv3D16` as 16. Detect via `__ARM_FP` plus `__ARM_NEON` / D32 macros.

**NCG view.** `GHC.CmmToAsm.ARM32.Config` derives a small record once per module, so CodeGen never pattern-matches on `ArchARM` directly:

```haskell
data FloatMode = FPHard | FPSoftFP | FPSoft
data ArmTarget = ArmTarget
  { atFloat   :: !FloatMode
  , atDRegs   :: !Int    -- 0, 16 or 32
  , atIdiv    :: !Bool
  , atMovwt   :: !Bool   -- always True on v7
  }
```

**What each ABI changes.**

|  | HARD | SOFTFP | SOFT |
| --- | --- | --- | --- |
| VFP instructions in Haskell code | Yes | Yes | No |
| Float/Double values held in | S/D registers | S/D registers | GPRs (Double as a GPR pair) |
| STG F1–F4, D1–D2 | s16–s19, d10–d11 | s16–s19, d10–d11 | Unmapped (live in `BaseReg` table) |
| C call float arguments | s0–s15 / d0–d7 (AAPCS-VFP, back-filling) | r0–r3 then stack | r0–r3 then stack |
| C call float result | s0 / d0 | r0 / r0:r1 | r0 / r0:r1 |
| `MO_F_Add` etc. | `vadd.f32/.f64` | `vadd.f32/.f64` | `bl __aeabi_fadd` / `__aeabi_dadd` |
| Float compare | `vcmp` + `vmrs APSR_nzcv, fpscr` | same | `__aeabi_fcmplt`, `__aeabi_dcmpeq`, … |
| Conversions | `vcvt` | `vcvt` | `__aeabi_i2d`, `__aeabi_d2iz`, … |
| Asm header | `.fpu vfpv3-d16`, `.eabi_attribute 28, 1` | `.fpu vfpv3-d16` | `.fpu softvfp` |

SOFT needs a matching RTS change: guard the F/D mappings in `arm32.h` and the `vstmdb/vldmia` in `StgRun` on `__ARM_FP` instead of `arm_HOST_ARCH_PRE_ARMv6`. In SOFT mode the NCG treats `FF64` exactly like `II64`, reusing `Reg64` pairs and the same load/store/move paths, so soft-float adds library calls, not a third register file.

## Architecture

The backend follows the AArch64 layout module for module, with one extra module for the 64-bit and soft-float lowering that AArch64 never needed. Roughly 7,100 new lines plus about 300 lines of plumbing; AArch64 sizes from the same commit are given for calibration.

**New modules** under `compiler/GHC/CmmToAsm/`:

| Module | Responsibility | Est. lines | AArch64 equivalent |
| --- | --- | --- | --- |
| `ARM32/CodeGen.hs` | Cmm → `Instr`: `getRegister`, `getAmode`, stores, branches, switch tables, dispatch to the lane modules below | 1,800 | 2,941 |
| `ARM32/CodeGen64.hs` | `iselExpr64` on `RegCode64` | 700 | — (x86 `iselExpr64` ≈ 300) |
| `ARM32/CodeGenFloat.hs` | VFP lowering for HARD/SOFTFP; SOFT-mode FF32/FF64 via \_\_aeabi\_\* on GPR pairs | 700 | (in CodeGen) |
| `ARM32/CodeGenCall.hs` | Foreign calls, AAPCS marshalling per FloatMode, callish MOs, division libcalls | 600 | (in CodeGen) |
| `ARM32/CodeGenAtomic.hs` | Barriers, LDREX/STREX loops for RMW, CAS and exchange | 300 | (in CodeGen) |
| `ARM32/Instr.hs` | Instruction ADT, `regUsageOfInstr`, `patchRegsOfInstr`, spill/reload, jumps | 1,100 | 1,008 |
| `ARM32/Ppr.hs` | GNU `as` unified syntax, directives, EABI attributes | 800 | 660 |
| `ARM32/Regs.hs` | Real regs, `Operand2`, addressing modes, immediate encoding | 300 | 153 |
| `ARM32/Imm.hs` | Modified-immediate encoder, constant materialisation | 150 | (in Regs) |
| `ARM32/Cond.hs` | Condition codes, inversion | 90 | 103 |
| `ARM32/RegInfo.hs` | Jump destinations, shortcutting | 40 | 29 |
| `ARM32/Config.hs` | `ArmTarget` from `Platform` | 60 | — |
| `ARM32/Peephole.hs` | Phase 5: redundant moves, `ldm/stm` merging, compare/branch fusion | 250 | 228 |
| `ARM32.hs` | `NcgImpl` record + `Instruction` instance | 70 | 62 |
| `Reg/Linear/ARM32.hs` | `FreeRegs` bitmap: GPRs + D-registers | 130 | 136 |

Instruction selection is split across five modules, not one 3,000-line `CodeGen.hs`, so the parallel lanes in the *Phased plan* rarely touch the same file. `Instr.hs`, `Ppr.hs` and the `CodeGen` dispatch are written first and complete, which fixes the contract the lanes code against.

**Existing files to modify:**

| File | Change |
| --- | --- |
| `GHC/CmmToAsm.hs:173` | Dispatch `ArchARM` to `ncgARM32` |
| `Reg/Linear.hs:237`, `Reg/Target.hs:238` | Wire `Linear.ARM32` and the reg target |
| `Reg/Graph/TrivColorable.hs:132` | Phase 5; stays `panic` until graph colouring is enabled |
| `GHC/Platform/Reg/Class.hs` | ARM → `Separate` classes (GPR, D-reg), no vectors in v1 |
| `GHC/CmmToAsm/PIC.hs` | ARM `howToAccessLabel`, GOT-relative PIC base |
| `Dwarf/Constants.hs`, `Dwarf/Types.hs` | ARM DWARF register numbers (r0–r15 = 0–15, d0–d31 = 256–287), return reg r14 |
| `GHC/Driver/Backend.hs:204` | `ArchARM ARMv7 _ _ -> True` under `HAVE_ARM_NCG` |
| `compiler/ghc.cabal.in:160` | New `arm-ncg` flag, `-DHAVE_ARM_NCG` |
| `utils/ghc-toolchain/.../CheckArm.hs` | Fix ABI/FPU detection, add `IDIV`, overrides |
| `rts-headers/.../arm32.h`, `rts/StgCRun.c` | Guard VFP regs on `__ARM_FP` |
| `libraries/ghc-platform/.../ArchOS.hs` | `IDIV` constructor |

ARMv5/v6 targets keep using LLVM: `platformNcgSupported` only accepts `ARMv7`, so nothing changes for them.

&#91;embedded content: ARM32 NCG pipeline · Cmm to linked object\]

Only instruction selection branches on the configuration; everything from register allocation down is shared by all three ABIs.

## Detailed design

### Registers and allocation

The allocator starts with four GPRs (r0–r3) and 12 or 28 D-registers; r14 joins once the Phase 0 audit confirms no RTS code relies on lr; r12 is reserved as the codegen scratch register, the role x16 plays on AArch64.

| Register | Role in Haskell code | Allocatable | Survives C calls |
| --- | --- | --- | --- |
| r0–r3 | Scratch, C args/results | Yes | No |
| r4–r11 | STG Base, Sp, Hp, R1–R4, SpLim | No | Yes |
| r12 (ip) | Codegen scratch: large offsets, constants, spill addressing | No | No |
| r13 (sp) | C stack; spill area | No | — |
| r14 (lr) | Free between calls; Haskell never returns through lr | After the audit | No (clobbered by `bl`) |
| r15 (pc) | — | No | — |
| d0–d7 | Scratch, HARD C args | Yes | No |
| d8–d11 | STG F1–F4 (s16–s19), D1–D2 | No | Yes |
| d12–d15 | Free | Yes | **Yes** (AAPCS callee-saved) |
| d16–d31 | Free, D32 FPUs only | Yes | No |

The register file is modelled at D-register granularity. A `Float` vreg is assigned a D-register and lives in its even S half (`s2k` of `dk`). This wastes half of each register but avoids S/D aliasing in the linear allocator, which has no notion of overlapping registers. Packing two floats per D-register is a Phase 5 option.

The spill area is `RESERVED_C_STACK_BYTES` = 8,192 bytes on 32-bit. `LDR`/`STR` reach ±4,095 and `VLDR`/`VSTR` only 0–1,020 in steps of 4, so most D-register spills need `add ip, sp, #off` first. `mkSpillInstr` and `mkLoadInstr` therefore return two instructions where needed, which is why ip stays reserved.

### Instruction set (`Instr`)

The ADT covers only what CodeGen emits, grouped as:

- **ALU:** `ADD/ADC/SUB/SBC/RSB/RSC` with an `S` flag, `AND/ORR/EOR/BIC/MVN`, `MOV`, `MOVW`, `MOVT`, shifts as `Operand2` (`reg, lsl #n` / `reg, lsl reg`)
- **Multiply/divide:** `MUL`, `MLA`, `MLS`, `UMULL`, `SMULL`, `UMLAL`; `SDIV`/`UDIV` (idiv only)
- **Bit ops:** `CLZ`, `RBIT`, `REV`, `REV16`, `UXTB/UXTH/SXTB/SXTH`, `UBFX/SBFX`, `BFI`
- **Memory:** `LDR/STR` with `B/H/SB/SH/D` variants, pre/post-index, `LDM/STM` (Phase 5), `PLD`
- **Control:** `B<cond>`, `BL`, `BLX reg`, `BX reg`, `CMP/CMN/TST/TEQ`, conditional `MOV<cond>` for predicated selects
- **Atomics:** `LDREX/STREX` (B/H/D variants), `CLREX`, `DMB ish`
- **VFP:** `VLDR/VSTR`, `VMOV` (core↔S, core pair↔D, D↔D), `VADD/VSUB/VMUL/VDIV/VNEG/VABS/VSQRT`, `VCMP/VCMPE`, `VMRS APSR_nzcv, fpscr`, `VCVT` all forms
- **Meta:** `COMMENT`, `DELTA`, `LOCATION`, `NEWBLOCK`, `LDATA`

Conditional execution is supported in the ADT via a `Cond` field on `MOV` and the ALU ops, used only where it simplifies lowering (selects, 64-bit shifts, min/max). General if-conversion is not in scope.

### Immediates and constants

ARM's modified immediate is an 8-bit value rotated right by an even amount, so `Imm.encode :: Word32 -> Maybe Operand2` tries the value, then its complement (switching `MOV`↔`MVN`, `AND`↔`BIC`) or negation (`ADD`↔`SUB`, `CMP`↔`CMN`). Anything else is materialised with `MOVW` + `MOVT` (one instruction when the top half is zero). There are no literal pools in v1: every ARMv7-A core has `MOVW/MOVT`, which removes pool placement and its range limits entirely.

`getAmode` is width-aware because offset ranges differ: word/byte ±4,095; halfword, signed byte and `LDRD` ±255; `VLDR` 0–1,020 (×4). Out-of-range offsets go through ip.

### 64-bit integers

Cmm `W64` values live in `Reg64` pairs using the shared `GHC.CmmToAsm.Monad` helpers, and `CodeGen64.iselExpr64` follows the x86-32 shape (`X86/CodeGen.hs:539`).

| Cmm op | ARM sequence |
| --- | --- |
| `MO_Add` / `MO_Sub` | `adds lo` + `adc hi` / `subs` + `sbc` |
| `MO_Mul` | `umull lo, hi, a.lo, b.lo` + `mla hi, a.lo, b.hi, hi` + `mla hi, a.hi, b.lo, hi` |
| `MO_S_Neg` | `rsbs lo, #0` + `rsc hi, #0` |
| `MO_And/Or/Xor/Not` | Per half |
| `MO_Shl` by constant | Two-way split on n < 32 / n ≥ 32, 2–3 instructions |
| `MO_Shl/S_Shr/U_Shr` by register | 6-instruction sequence with predicated `movpl/movmi` |
| `MO_Eq` / `MO_Ne` | `cmp hi` + `cmpeq lo` |
| Signed/unsigned `<`, `>=` | `subs ip, a.lo, b.lo` + `sbcs ip, a.hi, b.hi`, then `lt/ge` or `lo/hs` |
| `MO_UU_Conv` / `MO_SS_Conv` | `mov hi, #0` / `asr hi, lo, #31` |
| `MO_W64_Quot/Rem`, `MO_S_MulMayOflo W64`, pop/clz/ctz W64 | Existing callish MOs → `hs_*` in ghc-prim, as on x86-32 |

64-bit loads and stores use `LDRD/STRD` only when 8-byte alignment is known (Sp/Hp-relative slots); otherwise two `LDR`/`STR`. `CmmToC` already flags ARM as alignment-sensitive (`bewareLoadStoreAlignment`).

### Integer division

With `IDIV`, `MO_S_Quot/U_Quot W32` are `sdiv/udiv`, and rem is `sdiv` + `mls`. Without it, quot calls `__aeabi_idiv`/`__aeabi_uidiv`, and rem calls `__aeabi_idivmod`/`__aeabi_uidivmod` and takes r1. These live in libgcc / compiler-rt and are always linked.

### Calling conventions

**Haskell to Haskell** uses no ARM call instructions: arguments are in STG registers and on the STG stack, and control transfer is `b label` for known targets and `bx reg` for computed ones. `bx` is used over `mov pc, reg` so the jump interworks; see the next section.

**Foreign calls** follow AAPCS: r0–r3 then stack, stack 8-byte aligned at the call, 64-bit arguments in an even/odd pair (r0:r1 or r2:r3, skipping r1 when needed) or 8-aligned on the stack. Results come back in r0 or r0:r1. Float arguments follow the configured `FloatMode` (Configuration table). Direct calls use `bl sym` (R\_ARM\_CALL), indirect calls `blx reg`. Because C preserves r4–r11 and d8–d15, STG registers survive calls and nothing needs saving around them beyond live allocatable registers.

### Floating point

HARD and SOFTFP generate identical code inside Haskell functions and differ only at the C call boundary, where SOFTFP inserts `vmov r0, s0` / `vmov r0, r1, d0` and the reverse for results. `MO_F_Sqrt` → `vsqrt`, `MO_F_Fabs` → `vabs`. Fused multiply-add needs VFPv4, which ARMv7-A does not guarantee, so `MO_FMA` calls `fma`/`fmaf` unless a VFPv4 extension is added later. SOFT lowering is described under Configuration.

### Memory ordering and atomics

`MO_ReadBarrier`, `MO_WriteBarrier` and the seq-cst fences emit `dmb ish`. Atomic read-modify-write, `MO_Cmpxchg` and `MO_Xchg` are `ldrex`/`strex` retry loops for W8/16/32 and `ldrexd`/`strexd` for W64, bracketed by `dmb ish` for seq-cst. Each loop needs two scratch vregs, which is acceptable even with four allocatable GPRs because the loops are short.

### PIC and data access

Linux ARM defaults to PIC with external dynamic refs, so this is the main path, not an option. The PIC base is computed once per proc with `movw/movt ip, #:lower16:(_GLOBAL_OFFSET_TABLE_ - (.Lpic + 8))` + `.Lpic: add rX, pc, ip`. Local labels use the same `movw/movt` PC-relative form with no GOT entry; external data goes through the GOT.

liblink supports `MOVW_ABS_NC`, `MOVT_ABS`, `GOT_PREL`, `GOT_BREL`, `REL32` and `BASE_PREL`, but **not `R_ARM_MOVW_PREL_NC` / `R_ARM_MOVT_PREL`**. Adding those two is a small change (\~40 lines) and keeps the NCG free of literal pools, so v1 adds them to liblink's apply\_arm in Phase 0.

Two details matter for the new cases. P must come from `site.exec`, not `site.work`, because liblink keeps separate write and execute addresses. The addend must be sign-extended from 16 bits, as AAELF32 §5.6.1.1 requires: `sym - (.Lpic+8)` yields negative addends. The ARM-state `MOVW_ABS_NC`/`MOVT_ABS` cases currently decode it unsigned (`elf_reloc_arm.c:151–158`, same in `rts/linker/Elf.c:1453` on 9.14), while the Thumb path sign-extends (`elf_reloc_arm.c:251`) and the oracle on `codex/arm-oracle-wp28d` (`bfe0f74dbc`) expects signed. Phase 0 fixes the ABS cases in the same change.

### Switch tables and branches

Jump tables use the PIC-safe branch-table form: `cmp idx, #n` + `addls pc, pc, idx, lsl #2` + `b .Ldefault`, followed by one `b .Lcase_i` per entry. This needs no relocations in the table and works identically with and without PIC.

`B` and `B<cond>` reach ±32 MB, which no single module approaches, so `ncgMakeFarBranches` is the identity. Cross-module branches that exceed range are the linker's job (veneers in GNU ld / lld / the RTS linker).

## ARM/Thumb interworking and linking

v1 needs no Thumb code generation to link correctly: all Haskell code, including the RTS `.cmm` files, is emitted in ARM state, and every crossing into C uses an instruction or linker mechanism that switches mode on bit 0 of the target address. This is required anyway: `liblink/src/linker/elf_plt_arm.c` (Note \[The ARM/Thumb Story\]) states that a mode-switching veneer between two pieces of Haskell code breaks tables-next-to-code, because the pointer then lands on the veneer instead of the info table. **All Haskell objects in one program must be in the same state.**

The C side will usually be Thumb-2. Debian and Ubuntu armhf GCC default to `-mthumb`, so glibc, libffi, the RTS's C files and GHC's own foreign export stubs are Thumb. `StgRun` already handles this: it is marked `THUMB_FUNC` when built Thumb and enters Haskell with `bx` (`rts/StgCRun.c:890`).

### Crossings and how each is handled

| Crossing | Example | Mechanism | Status |
| --- | --- | --- | --- |
| Haskell → C, direct call | `ccall` to `memcpy` | `bl sym` with R\_ARM\_CALL; the linker rewrites to `blx` when `sym` is a Thumb `STT_FUNC` | Works in ld.bfd, gold, lld; liblink does it in `elf_reloc_arm.c (apply_arm)` |
| Haskell → C, indirect call | `FunPtr`, `dynamic` imports | `blx reg`; bit 0 of the pointer selects the mode | NCG must never use `mov lr, pc; mov pc, reg` |
| Haskell → C, tail jump | Jump to `StgReturn` | `b sym` (R\_ARM\_JUMP24) needs a linker veneer to reach Thumb | Avoided: NCG emits `movw/movt ip, sym` + `bx ip` for any non-Haskell label |
| C → Haskell | `StgRun` entering a closure | `bx` with an even (ARM) address | Works today |
| C → Haskell via callback | `foreign import "wrapper"` | libffi closure → C stub → `rts_evalIO` → `StgRun` | No change |
| Haskell → Haskell | Known and unknown calls | `b` / `bx`, both ARM state | No veneers possible within one state |
| Return from C | After `bl` / `blx` | Thumb code returns with `bx lr` or `pop {pc}`, both interworking on v7 | No change |

The tail-jump row is a deliberate choice. GNU ld, lld and the RTS linker can all insert JUMP24→Thumb veneers, but making the NCG independent of that removes a class of linker-specific failures. Labels are classified with existing `CLabel` predicates: foreign labels and RTS C symbols get the `bx ip` form; Haskell and Cmm labels get `b`.

### Rules for the scratch register

Linker veneers and the RTS linker's stubs (`movw/movt r12` + `bx r12`) clobber ip, exactly as AAPCS permits. So ip must never be live across a branch, call or jump. This is the same rule that makes ip safe as the codegen scratch register, and it is checked by an assertion in `regUsageOfInstr` under `-dasm-lint`.

### What the assembler output must contain

- `.syntax unified` and `.arm` at the top of every file, so the result does not depend on the assembler's default mode. Debian's default is Thumb.
- `.arch armv7-a` and the `.fpu` directive from Configuration.
- `.eabi_attribute` tags: `Tag_ARM_ISA_use 1`, `Tag_ABI_VFP_args 1` for HARD, `Tag_ABI_align_needed 1`, so the linker rejects mixed-ABI objects instead of producing a broken binary.
- `.type sym, %function` on entry code labels and `%object` on data and info tables. This sets the T bit to 0 in `st_value` and is what lets a Thumb caller reach Haskell through a `blx`-rewriting linker.
- Mapping symbols (`$a`, `$d`) are emitted by the assembler when `.word` data follows code, which is the case for every info table. Nothing to generate, but tests should check `objdump -d` output stays readable.

### liblink work (GHCi, TemplateHaskell)

1. Add `R_ARM_MOVW_PREL_NC` and `R_ARM_MOVT_PREL` to `apply_arm` (\~40 lines), needed by the PIC scheme, with sign-extended addends and P from `site.exec`. Fix the unsigned addend decode in the ARM-state `MOVW_ABS_NC`/`MOVT_ABS` cases in the same change.
2. Verify that `elf_makeStubArmThm` in `liblink/src/linker/elf_plt_arm.c` sets bit 0 for Thumb targets on the JUMP24 path. `makeArmSymbolExtra` no longer exists (`SymbolExtras.c:267`); ARM stubs are built by `elf_makeStubArmArm` and `elf_makeStubArmThm`. The unmerged `liblink/arm-thumb-live` branch already adds live ARM→Thumb call capture and `R_ARM_THM_CALL` oracle coverage; land it and extend it rather than starting over.
3. Add a test loading a Haskell object that calls into a Thumb-compiled C object, both direct and via `FunPtr`, built on the live-capture harness from `liblink/arm-thumb-live`.

### Deferred: Thumb-2 Haskell code

A Thumb backend becomes worthwhile if code size dominates, for example on Cortex-A7 boards with small caches. Under the rule above it would be all-or-nothing per program: RTS `.cmm` and every library compiled Thumb. It needs entry addresses tagged with bit 0, info-table offsets computed from the untagged address, IT blocks for predication, 16/32-bit encoding choice in branch relaxation, and `R_ARM_THM_*` relocations end to end. liblink already applies those relocations, so the work is in the NCG. Estimate 1.5–2.5k additional lines; scoped as Phase 6.

## Phased plan

v1 lands in about six calendar weeks by running up to seven lanes in parallel; the only serial step is a two-week skeleton that fixes the `Instr` ADT, the printer and the `CodeGen` dispatch.

&#91;embedded content: parallel lanes · weeks from kickoff\]

Total effort through v1 is about 20 engineer-weeks, against 10–13 for one engineer working serially. The difference pays for coordination, the explicit test-harness lane and two people on integration, and buys a six-week rather than thirteen-week calendar.

Three lanes need no NCG code and start in week 0: the toolchain and RTS fixes (ABI detection, `arm32.h`/`StgRun`, the two PREL relocations and the signed MOVW/MOVT addend fix, both in liblink), the lr audit, and the test harness with the qemu CI matrix and the 64-bit differential generator. Interworking tests start in week 1 against LLVM-built objects and switch to NCG output once it exists.

After the skeleton gate, each codegen lane owns one module from the Architecture table: 32-bit core in `CodeGen.hs`, 64-bit in `CodeGen64.hs`, VFP and SOFT in `CodeGenFloat.hs` (two people, split by ABI), calls in `CodeGenCall.hs`, atomics in `CodeGenAtomic.hs`. A lane that needs an instruction the skeleton lacks adds it to `Instr.hs` and `Ppr.hs` in a small, separately reviewed patch, so the shared files change rarely.

**Gates**

1. Week 2, skeleton: hello world runs under qemu; RTS `.cmm` links.
2. Week 4, lanes: each lane's tier 2–3 tests pass for its ABI; `ghc-prim` and `base` build with `-fasm`.
3. Week 6, v1: testsuite parity on all three ABIs, GHCi works, `-fasm` becomes the ARMv7 default. `platformNcgSupported` returns `False` for ARM until this gate. GHCi here also requires liblink's ARM backend to pass qualification.
4. Week 9, performance: nofib within 15% of LLVM; stage-2 GHC builds.

After v1, performance splits into three independent lanes (peephole and `ldm/stm` merging, the graph-colouring allocator, float packing in D-registers) next to the bootstrap lane. Thumb-2 codegen (Phase 6, 4–6 weeks) remains deferred and can start as its own lane any time after v1.

Phase numbers used elsewhere in this spec map onto the lanes as follows: Phase 0 is the week-0 prerequisite lanes; Phase 1 the skeleton and 32-bit core; Phase 2 64-bit and atomics; Phase 3 VFP; Phase 4 SOFT, interworking and integration; Phase 5 the post-v1 performance lanes.

## Testing and validation

Correctness is established by differential testing against the LLVM backend on the same target, run under qemu-user in CI and confirmed on two real boards chosen to cover the IDIV split.

### Environments

| Environment | Covers | Use |
| --- | --- | --- |
| `qemu-arm` user mode + binfmt on x86\_64 CI | All ABIs, fast iteration | Every MR |
| Raspberry Pi 2/3 on 32-bit OS (Cortex-A7 / A53) | HARD, IDIV present | Nightly, nofib timings |
| BeagleBone Black (Cortex-A8) | HARD/SOFTFP, **no IDIV** | Nightly |
| Cross-built Thumb-2 C libraries (`-mthumb`) and ARM ones (`-marm`) | Interworking both ways | Every MR |

### Test matrix

The CI matrix is float ABI (HARD, SOFTFP, SOFT) × IDIV (on, off) × PIC (on, off) × linker (ld.bfd, lld, liblink). Not every cell runs on every MR: HARD/no-IDIV/PIC/ld.bfd is the per-MR default, and the full cross product runs nightly.

### Tiers

1. **Unit properties.** `Imm.encode` is checked with QuickCheck against a brute-force search over all 16 rotations, both for found encodings and for correctly rejecting unencodable values. `getAmode` range checks are tested per width.
2. **64-bit differential tests.** A generator produces random expression trees over `Int64`/`Word64` (arithmetic, shifts by constants and variables, comparisons, conversions). Each is compiled with `-fasm` and `-fllvm` for ARM and run under qemu; results must match each other and an x86\_64 reference.
3. **ABI conformance.** Foreign calls with every argument shape (`Float`/`Double`/`Int64` mixed, more than four arguments, odd-register alignment for 64-bit values) into a C library compiled per ABI, checked against values returned by C.
4. **No-VFP check for SOFT.** User-mode qemu cannot disable the FPU, so a stray VFP instruction in SOFT output would go unnoticed at run time. Instead, a test disassembles every object in a SOFT build and fails on any VFP opcode.
5. **GHC testsuite** in the `normal` and `optasm` ways with `-fasm`, plus a run with `-dasm-lint`, compared against an LLVM baseline to produce the expected-failure list.
6. **GHCi / liblink.** TemplateHaskell-heavy packages and the interworking tests from the previous section.
7. **Bootstrap.** Stage-2 GHC built by the NCG, which then builds `cabal-install`.
8. **Performance.** nofib and compile-time benchmarks against `-fllvm` on the Raspberry Pi.

## Risks and open questions

| Risk | Impact | Mitigation |
| --- | --- | --- |
| Spill quality with 4–5 GPRs under the linear allocator | Slower code than LLVM, mostly in tight numeric loops | Measure from Phase 3; graph colouring and peephole in Phase 5. x86-32 shows 3 registers is workable |
| RTS code turns out to rely on lr | Crashes in rarely used RTS paths | Audit RTS `.cmm` for lr use in Phase 0; v1 starts with 4 GPRs, and enabling lr is a one-line change in `freeReg` |
| 64-bit shift and compare edge cases (n = 0, 32, ≥ 64) | Silent wrong results | Differential tier 2 with boundary values weighted |
| Alignment faults from `LDRD`/`VLDR` on unaligned addresses | `SIGBUS` on some kernels | Use them only on known-aligned slots; two `LDR`s otherwise |
| SOFT RTS path has never run | Phase 4 uncovers more RTS issues than planned | `arm32.h`/`StgRun` fix lands in Phase 0 so the LLVM backend exercises it early |
| Toolchain ABI fix changes existing configurations | Previously "SOFT" builds become "SOFTFP" | Low impact today: `ArmABI` has no consumer in the compiler beyond re-export. Call it out in release notes |
| Wasted half of each D-register for `Float` | More FP spills in float-heavy code | Float packing in Phase 5 if nofib shows it matters |
| liblink's ARM backend is not yet qualified; its README says complete checks cover only x86\_64 Linux and Windows | Week-6 GHCi gate slips; linker bugs surface late in TemplateHaskell builds | Run the ARM oracle and live-capture tests in CI from Phase 0; make liblink ARM qualification part of the week-6 gate |
| liblink not yet on the base branch when Phase 0 starts | PREL relocations land in rts/linker and conflict with the split | Land linker changes only in liblink. The NCG lanes don't wait for it, since ld.bfd and lld handle PREL; only GHCi does |

**Open questions**

- [x] Decided: start with r0–r3; enable lr after the RTS audit in Phase 0.
- [x] PIC addressing: add `MOVW/MOVT_PREL` to liblink, or use the `GOT_PREL` literal words? Decided: amend the linker, now liblink.
- [ ] Is Android (Bionic, `armv7a-linux-androideabi`) a v1 target or Phase 5+?
- [ ] Land in Stable Haskell first and upstream later, or open the upstream MR from Phase 1?
- [ ] Is VFPv4 (`VFMA`, half-precision conversion) worth an `ArmISAExt` constructor now, given Cortex-A7/A15 have it?
