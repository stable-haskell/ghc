<!-- SPDX-License-Identifier: Apache-2.0 -->
# Haskell2010 semantic wire — falsified (830000Z)

## Verdict (FACT)

**Falsifier met.** Supervised NEW-drv `m024pyq0b5bd7gpbcqcpgyb7irgq6kw8` (~1647s;
nix exit 1) wired helper `a95fd399…` reverted to live `de900dd4…` post-build.

## Package progression

| Phase | Cabal-syntax-3.17.0.0 | Result |
|-------|----------------------|--------|
| stage1 build+host | both | **Completed** |
| stage2 **build** | lib | **Completed** (140/140 in package log; **not OptP-wrapped**) |
| stage2 **host** | lib configure | `OptPOutStableError` logged (line 2) |
| stage2 **host** | lib build | **Failed** exit 2; no `[1 of 140]` |

## 740000Z build-path fact (FACT)

**stage2 build Cabal-syntax does not use the `e4-host-ghc` OptP wrapper.** Build
package log has zero `OptPOutStableError` lines on every supervised realization
(730000Z, 830000Z, and prior). **140/140 build completion is therefore not
evidence that Haskell2010 or NIP semantic probes clear, affect, or unblock the
stage2 build path.** Only stage2 **host** invocations are in scope for these
probes.

## vs 790000Z path trace (FACT)

| Item | 790000Z (de900dd4 + capture) | 830000Z (a95fd399 wired) |
|------|------------------------------|--------------------------|
| Haskell2010 probe | absent | **present in wired helper** |
| stage2 build Cabal-syntax | orthogonal (not OptP-wrapped) | **140/140; zero OptP lines** |
| Host configure OptP | `dest_root_not_writable` trace | `OptPOutStableError` (capture off) |
| Host module compile | none | none |

## vs 730000Z NIP make probe (FACT)

| Item | 730000Z (9fab9f39) | 830000Z (a95fd399) |
|------|-------------------|-------------------|
| Probe class | `-XNoImplicitPrelude` | `-XHaskell2010` only |
| stage2 build 140/140 | yes (not probe evidence) | yes (not probe evidence) |
| Host OptPOutStableError | yes (same 4-line log hash) | yes (`9bf3ccec…`) |
| Host module compile | none | none |
| Next failure | Cabal-7125 at host build | Cabal-7125 at host build |

**INFERENCE:** Wired Haskell2010 probe does **not** satisfy the falsifier: host
configure still logs `OptPOutStableError` and host library compile does not
start. Build-path 140/140 is **neutral** (pre-existing 740000Z fact).

## Falsifier assessment (FACT)

810000Z/820000Z falsifier: stage2 **host** Cabal-syntax compiles modules with
no `OptPOutStableError`.

- Host package log line 2: `OptPOutStableError` (**met**)
- Host package log: no `[1 of 140]` (**met**)
- Overall nix exit 1 / Cabal-7125 (**met**)

## Next downstream failure (FACT)

After stage2 host `process-1.6.29.0` **Completed**, `host:Cabal-syntax-3.17.0.0`
failed with builder exit 2 (`[Cabal-7125]`). No further semantic change in this
slice.

## Hygiene

Live helper restored `de900dd4…`. No nix/flake/capture/oracle edits.
Incomplete out `346c8c7…` preserved (not rebuilt).

## Unknowns

- Exact OptPOutStableError branch on host (capture off; no path trace)
- Why host configure logs OptP error yet reaches Preprocessing/Building
- Root cause of host build exit 2 before first module compile line
