<!-- SPDX-License-Identifier: Apache-2.0 -->
# Cabal-syntax make semantic wire — falsified (730000Z)

## Verdict (FACT)

**Falsifier met.** Supervised NEW-drv `xbidmzzz…` (~1868s; nix exit 1) wired
helper `9fab9f39…` reverted to live `de900dd4…` post-build.

## Package progression

| Phase | Cabal-syntax-3.17.0.0 | Result |
|-------|----------------------|--------|
| stage1 build+host | both | **Completed** |
| stage2 **build** | lib | **Completed** (140/140 modules in package log) |
| stage2 **host** | lib configure | `OptPOutStableError` still logged |
| stage2 **host** | lib build | **Failed** exit 2 (`[Cabal-7125]`); no host module compiles |

## vs 700000Z capture (FACT)

| Item | 700000Z (de900dd4) | 730000Z (9fab9f39 wired) |
|------|-------------------|--------------------------|
| Host configure | `OptPOutStableError` + capture; halted | `OptPOutStableError` logged; **Preprocessing/Building started** |
| Host compile | none | none (failed before `[1 of 140]`) |
| stage2 build | not reached | **Completed** 140 modules |

## Falsifier assessment (FACT)

710000Z/720000Z falsifier: stage2 host Cabal-syntax configure still
`OptPOutStableError` at same site **or** overall host failure.

- Host package log line 2: `OptPOutStableError` (**met**)
- Host package build: exit 2, no `Completed` (**met**)

**INFERENCE:** Writable `-outputdir` shadow unblocks stage2 **build** path and
allows configure to advance past the prior hard stop, but does **not** fully
clear host configure OptP failure or host library compile.

## Next downstream failure (FACT)

`[Cabal-7125]` after `Building Cabal-syntax-3.17.0.0 (lib)` at stage2 host;
builder exit 2. No further semantic change in this slice.

## Hygiene

Live helper restored `de900dd4…`. No nix/flake/capture/oracle edits.
Incomplete out `d3402mv6…` preserved (not rebuilt).

## Unknowns

- Exact message behind host `OptPOutStableError` (capture off; no `OptPCaptureExc`)
- Why host configure logs OptP error yet reaches Preprocessing/Building
- Root cause of host build exit 2 before first module compile line
