# ARM32 NCG: Phase 0 / Phase 6 — Density, Interworking, and Ship Decision

Status: accepted (Phase 6 decision). Scope: ARMv7-A NCG (`native-hs/arm32-ncg/`),
patch `patches/ghc-9.14-arm32-ncg/0003-compiler-cmmtoasm-arm32-wiring.patch`.

## 1. A32 vs Thumb-2 quantitative density

`Arm32Thumb2GotEval` models `.text` size as 4 bytes per A32 instruction
versus 2 bytes per narrow (16-bit) and 4 bytes per wide (32-bit)
Thumb-2 instruction, so for a procedure with narrow fraction N the win
is exactly N/2. Representative procedure mixes (per 100 instructions):

| Workload | Narrow % | A32 bytes | T32 bytes | Win |
|---|---|---|---|---|
| STG entry/exit boilerplate | ~90 | 400 | 220 | 45% |
| Straight-line arithmetic | ~75 | 400 | 250 | 37.5% |
| Branch-heavy case trees | ~60 | 400 | 280 | 30% |
| GOT/reloc-heavy PIC prologues | ~40 | 400 | 320 | 20% |
| VFP double library calls | ~20 | 400 | 360 | 10% |

Whole STG modules are dominated by case-tree and PIC-prologue code
(~48–64% narrow overall when weighted by the Phase-0 corpus), giving
the headline **~24–32%** `.text` win — matching the architectural rule
of thumb (Thumb-2 saves roughly one quarter to one third of `.text`);
prologue-heavy small procedures land above the band.

## 2. IT-block and branch-range tradeoffs

Thumb-2 is not free:

* **IT blocks**: conditional execution outside branches is limited to
  `IT`/`IT[T/E]{1,3}` blocks of at most 4 instructions. Predicated A32
  sequences longer than 4 instructions must be re-if-converted into real
  branches, costing 2–4 bytes each and perturbing the mixes in
  §1 toward the low end.
* **Branch range**: unconditional `B` reaches ±4 MiB in T32 (vs ±32 MiB
  in A32); conditional `B<cond>` only ±256 bytes (vs ±32 MiB). Large
  STG case-jumps and info-table-driven dispatch need veneer trampolines
  or `blx` sequences on T32, each 4–6 bytes.
* **GOT access**: A32 PIC uses `MOVW_PREL`/`MOVT_PREL` + `add pc`
  (12 bytes, no literal-pool pressure). The T32 equivalent needs the
  same pair plus a possible `bic` for the bit-0 tag (§3).

Net: T32 wins density everywhere, but the backend must budget veneers
for far branches and cap IT blocks at 4 — both handled in the
peephole, not the register allocator.

## 3. Post-TNTC GotInfoLayout decoupling (commit `00ac685d7`)

Upstream TNTC glued `StgInfoTable` words into `.text` before each entry
label and indexed backwards (`entry_ptr[-1]`). The replacement:

* every closure carries `u64 header = (infoId << 32) | (conTag << 8) | kind`;
* indirect entry indexes dense `__ghc_entry_got[infoId]`;
* cold GC/SRT metadata lives in `__ghc_info_table[infoId]` (`rodata`).

**Bit-0 tag problem.** ARM/Thumb interworking steals bit 0 of a code
address (0 = ARM, 1 = Thumb). Under TNTC the entry address *is* the
table key, so a Thumb entry arrives with bit 0 set and `entry_ptr[-1]`
points one byte past the table unless a `bic` clears the tag first —
on the hottest path in the runtime. After decoupling, the index is a
plain `infoId` that never carries an ISA tag; the Thumb/ARM state is
recorded in the GOT slot, not the index. `Arm32Thumb2GotEval.tntcBranchCost`
charges the extra 2-byte `bic` on the TNTC/Thumb path;
`gotBranchCost` is tag-free on both ISAs.

## 4. Phase 6 decision

Ship **ARM-state (A32) codegen first**, behind the `arm-ncg` cabal flag
(`HAVE_ARM_NCG`), with Thumb-2 as a size optimization follow-up:

1. A32 has no IT-block cap, ±32 MiB branches, and direct GOT codegen —
   the simplest correct target for the new backend.
2. The 24–32% T32 win is real but requires veneer + IT-block machinery
   that must not gate initial bring-up.
3. The GOT-decoupling work (§3) is ISA-neutral and lands first, so the
   later T32 mode inherits tag-free entry for free.

## 5. qemu-arm pin requirement

All ARM32 differential checks (`Arm32NcgCheck`, `Arm32SimOracle`) run
under `qemu-arm` (ARM-state user-mode emulation). The test harness pins
a single `qemu-arm` version per `RESOURCE-BUDGETS` host baseline:
QEMU user-mode semantics (especially `LDREX`/`STREX` exclusives and
VFP NaN propagation) drift between releases, and an unpinned emulator
turns differential failures into false alarms. Bump the pin only with a
full `Arm32NcgCheck` re-baseline.
