<!-- SPDX-License-Identifier: Apache-2.0 -->
# STG hook probe — 2026-09-14

Evidence for ADR 0010 (proposed). This is a bounded feasibility probe, not a
deliverable. It changed no repository source.

## Question

Can a GHC API driver, linked against the Goal 0020 oracle's `ghc` library,
capture codegen-input STG (`[CgStgTopBinding]`) through `stgToCmmHook` without
changing what GHC produces?

## Setup

- **Oracle:** `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14`
  (`ghc --version`: 9.14, Stable Haskell Edition), run inside `nix develop`.
- **Driver:** `Probe.hs`. It installs `stgToCmmHook` unless `PROBE_HOOK=0`,
  prints a binding summary per module, then calls `StgToCmm.codeGen` unchanged.
- **Inputs:** copies of `oracle/0002/corpus/C1Prim.hs` to `C6Xmod.hs`, at `-O0`
  and `-O1`, with `-no-link`.
- **Fresh outputs:** every run wrote into an output directory that did not exist
  or had just been deleted. GHC skips codegen, and so the hook, for an
  up-to-date module; the probe never measured that case.
- **Scripts:** all ran from a scratch directory, never from this directory.
  - `probe.sh` builds the driver, runs it and makes byte comparisons.
  - `probe2.sh` compares STG dumps and interface text. It ran inline as the body
    of `nix develop -c bash -c`.
  - `probe3.sh` compares interfaces and objects within one output directory.
    Its first run was inline and transcribed; a re-run of the script inside
    `nix develop`, with output redirected, produced a byte-identical
    `probe3.out`.
  - `probe.sh` sets `REPO` to an absolute path; change it before a rerun.

## Results

All rows are facts from the output files named.

| Measurement | Result | Output |
|---|---|---|
| Driver build | rc=0, 5 s | `probe.out` |
| Every compile (driver with and without hook, `ghc` binary) | rc=0 | `probe.out`, `probe2.out` |
| `.o`, hook vs no hook, different output directories | same, 12 of 12 | `probe.out` |
| `.hi`, hook vs no hook, different output directories | differ, 12 of 12 | `probe.out` |
| `.hi`, two hooked runs, different output directories | differ, 12 of 12 | `probe.out` |
| Interface text (`--show-iface`) of those pairs | 4 lines differ: interface hash and flags fingerprint | `probe2.out` |
| `.hi`, two hooked runs, same output directory | same, 6 of 6 | `probe2.out` |
| `.hi` and `.o`, hook vs no hook, same output directory | same, 12 of 12 | `probe3.out` |
| `-ddump-stg-final` with `-dsuppress-uniques`, driver vs `ghc` binary | only the timestamp line differs, 12 of 12 | `probe3.out` |
| Binding summaries, two hooked runs | same at `-O0` and `-O1` | `probe.out` |

From the summaries in `probe.out`:

- At `-O1`, every module has local binders whose `OccName` another binder also
  uses: 1 (C1Prim, C5Unar) to 11 (C3Clos) such names.
- At `-O0`, at least two top-level binders in `C3Clos` share one `OccName`.
- Every module carries `$trModule…` Typeable bindings, including string
  literals. At `-O1`, only `C2Data`, which defines a type, also carries `$tc…`
  and `$krep…`.

**Not examined:** why `.hi` bytes differ across output directories. The
interface text shows that only the interface hash and the flags fingerprint
differ.

## Limits

- Six corpus modules, one host (aarch64-darwin).
- No `-O2`, `-prof`, `-g`, `-fhpc` or `-fobject-determinism`.
- `-no-link` only; one home unit; no package build; no up-to-date modules.
- No perturbation of GHC's unique allocation.
- Determinism rests on two runs.
- The summaries count names; they do not serialize bodies. Serialization is
  Goal 0022 work.
