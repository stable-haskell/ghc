<!-- SPDX-License-Identifier: Apache-2.0 -->
# Stage1 Mach-O locus trace (003000Z)

Read-only: Message.o DATA reloc swap + NoRegs.o unique-label spelling on preserved outs,
traced into bootstrap GHC 9.8.4 sources (the compiler that emits stage1 `.o`).

## Facts
1. Preserved bootstrap wrapper invokes `ghc-9.8.4` with `--no-object-determinism`.
2. Message.o residual is a transposition of two external IdLabel targets in an `stg_SRT_16` payload (`af50`/`af58`).
3. Owning pipeline: `GHC.Cmm.Info.Build.oneSRT` → `Set.toList filtered` → `buildSRT` / `buildSRTChain` → `mkStaticClosure` DATA fields.
4. GHC 9.8.4 `Ord CLabel` for `IdLabel` uses `Ord Name` = `nonDetCmpUnique` (not `stableNameCmp`).
5. GHC 9.14 (pinned tree) uses `stableNameCmp` for external `IdLabel` (contrast only; not the emitting compiler).
6. NoRegs.o: section payloads identical; all differing bytes in strtab; labels `_L`+`showUnique` forms (`_bytes`/`_srt`/`_closure`).
7. Unique printing API: `GHC.Types.Unique.showUnique` / `pprUniqueAlways`. SRT labels: `mkSRTLabel` ← `getUniqueM` in `buildSRT` (`UniqSM`).

## Shared lever (decision)
Both residuals are manifestations of **bootstrap GHC 9.8.4 Unique nondeterminism** during stage1 codegen:
- ordering: `nonDetCmpUnique` via `Ord Name` in SRT `Set.toList`
- spelling: `pprUniqueAlways`/`showUnique` into asm symbol names

`single_causal_lever_proven=true` for that shared root class. Fix/heavy build still require independent review (`implementation_permitted` unset here).
