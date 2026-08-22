<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 shadow-relative semantic wire — falsified (890000Z)

## Verdict (FACT)

**Falsifier met.** Supervised NEW-drv `c4c6fqg5cjxi20a2qgihdjln41vn4gcc` (~1591s;
nix exit 1) wired helper `47d14740…` reverted to live `de900dd4…` post-build.

## Package progression

| Phase | Cabal-syntax-3.17.0.0 | Result |
|-------|----------------------|--------|
| stage1 build+host | both | **Completed** |
| stage2 **build** | lib | **Completed** (140/140; **not OptP-wrapped**) |
| stage2 **host** | lib configure | `OptPOutStableError` logged (line 2) |
| stage2 **host** | lib build | **Failed** exit 2; no `[1 of 140]` |

## Host package log (FACT)

4-line skeleton (SHA `9bf3ccec…`) **byte-identical** to falsified 830000Z
(`a95fd399` wire). No module compile lines.

## Shadow materialization (FACT)

Incomplete out `kv818iqsz…` contains materialized header at:

`stage2/build/host/…/build/.p-det-optp-out-stable/…/autogen/cabal_macros.h`

No `ghc.*.rsp` under shadow dir. **INFERENCE:** `transform` reached
`materialize_one` but host invocation still failed before successful rsp
rewrite / GHC module compile (capture off; exact `OptPOutStableError` branch
unknown).

## vs 860000Z capture (FACT)

| Item | 860000Z (capture on) | 890000Z (47d14740 wired) |
|------|----------------------|--------------------------|
| Probe match | `h2010_probe=1` | unknown (capture off) |
| Capture exc | `shadow relative path escapes cwd` | n/a |
| Host log | 4-line + OptP | **same hash as 830000Z** (`9bf3ccec…`) |
| Module compile | none | none |

**INFERENCE:** Shadow-relative semantic alone does not satisfy falsifier;
observable host outcome unchanged from 830000Z despite partial shadow header
materialization.

## vs 830000Z Haskell2010 probe wire (FACT)

| Item | 830000Z (`a95fd399`) | 890000Z (`47d14740`) |
|------|---------------------|----------------------|
| Host log SHA | `9bf3ccec…` | **`9bf3ccec…` (identical)** |
| Build log SHA | `2d62970b…` | `995db01c…` (both 140/140) |
| Host module compile | none | none |
| Next downstream | process Completed | process Completed |

## Falsifier assessment (FACT)

870000Z/880000Z falsifier: stage2 **host** Cabal-syntax compiles modules;
no `OptPOutStableError`; rewritten `-optP` under approved shadow subtree.

- Host package log line 2: `OptPOutStableError` (**met**)
- Host package log: no `[1 of 140]` (**met**)
- Overall nix exit 1 / Cabal-7125 (**met**)

## Next downstream failure (FACT)

After stage2 host `process-1.6.29.0` **Completed**, `host:Cabal-syntax-3.17.0.0`
failed with builder exit 2 (`[Cabal-7125]`).

## Hygiene

Live helper restored `de900dd4…`. No nix/flake/capture/oracle edits.
Incomplete out `kv818iqsz…` preserved (not rebuilt).

## Unknowns

- Exact `OptPOutStableError` branch without capture (host log scrubs message)
- Whether `approved_shadow_relative_optp` passed but `unique_rsp_path` failed on
  read-only cwd (880000Z coverage gap)
- Why shadow header exists without rsp file
