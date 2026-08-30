<!-- SPDX-License-Identifier: Apache-2.0 -->
# Locus trace — facts vs inference

## Facts
### Emitting compiler
- Baseline out `w83jjgvy…` wrapper `e4-bootstrap-ghc/bin/ghc` → real `ghc-9.8.4` + `--no-object-determinism`.
- Host wrapper `e4-host-ghc/bin/ghc` injects `-fobject-determinism` for later stages; it is **not** the compiler that produced stage1 `Message.o` / `NoRegs.o`.
- Source of emitting compiler: nix store tarball `mf58pfglk9x43zz6zzhmdyylzhgqz9rj-ghc-9.8.4-src.tar.xz` (excerpts under `ghc-9.8.4-excerpts/`).

### Message.o (`GHCi/Message.o`)
- Section payloads identical across outs.
- Exactly two differing bytes: reloc `symbolnum` at `__DATA,__data` offsets `0xaf50` and `0xaf58`.
- Window `0xaf20` reloc target is `_stg_SRT_16_info`; sixteen payload slots follow; only slots `0xaf50`/`0xaf58` transpose
  `_ghcizm…BinaryRemoteRef_closure` ↔ `_ghcizm…BinaryFFIType_closure`.
- Local `_Lr11w*_closure` names in that SRT window are **identical** across outs.
- Writer of payload list: `buildSRT` fields ← `[ CmmLabel lbl | SRTEntry lbl <- refs ]` with `refs` from `Set.toList filtered` in `oneSRT` (`GHC.Cmm.Info.Build`).
- GHC 9.8.4 `Ord (IdLabel n _ _)` uses `compare n` → `cmpName` → `nonDetCmpUnique`.
- GHC 9.14 `Ord` for two external `IdLabel`s uses `stableNameCmp` (pinned `vxm9dwf6…` tree).

### NoRegs.o (`GHC/Platform/NoRegs.o`)
- Section payloads identical; `n_diff_bytes=9`, all in string table.
- Differing symbols are same `(sect,value)` with different `_L…_bytes` / `_L…_srt` / `_L…_closure` spellings.
- Printing: Darwin `asmTempLabelPrefix` = `L`; `SRTLabel` pretty = `L` <> `pprUniqueAlways u` <> `_srt`; Unique text = `showUnique`.
- Allocation for SRT object labels in 9.8.4: `buildSRT` → `id <- getUniqueM` (`UniqSM`) → `mkSRTLabel id`.

## Inferences (not facts)
- Interface-load Unique assignment order (Note [Unique Determinism]) is the usual reason `nonDetCmpUnique` on external Names flips between rebuilds despite equal `.hi` bytes.
- Enabling only label-name normalization would not remove Message.o’s SRT payload transposition; enabling only SRT sort-by-stableName would not remove NoRegs strtab spelling drift — both need Unique determinism (or 9.14-style Ord + detRename/UniqDSM) in the **emitting** compiler.

## Shared causal lever
`bootstrap_ghc_9_8_4_unique_nondeterminism_in_stage1_codegen`

## Not claimed
- A permitted implementation patch.
- That stage2/host `-fobject-determinism` already closes stage1 residuals.
- AC6.
