<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-H2010-PROBE-TRACE diagnostic proposal (840000Z)

Bounded diagnostic layered on reviewed `a95fd399…` semantic helper (810000Z) plus
existing v2/path-trace capture (`8436b95e…` lineage embedded in a95fd399).

## Problem (830000Z corrected)

830000Z falsified Haskell2010 semantic wire: host `OptPOutStableError` persists
with identical 4-line host package log (`9bf3ccec…`). 740000Z FACT: stage2
**build** 140/140 is not OptP-wrapped and is **not probe evidence**.

**Unknown:** On stage2 **host** ord=1, does `is_cabal_library_make_haskell2010_optp_probe`
match the captured 215-token rsp (`-XHaskell2010`, 140 modules), and if so does
failure occur in `library_make_shadow_root` or elsewhere? 790000Z path trace
(de900dd4) showed `identify_source_dirs` / `dest_root_not_writable` with probe
absent — predicate mismatch vs post-match failure remains unproven on the wired
`a95fd399` helper class.

## Proposal

New capture-only flag `GHC_JVM_OPTP_CAPTURE_H2010_PROBE_TRACE=1` (requires
`GHC_JVM_OPTP_CAPTURE=1` and `GHC_JVM_OPTP_CAPTURE_V2=1`). Emits deterministic
`OptPH2010ProbeTrace v1` lines (64 cap):

| phase | fields |
|-------|--------|
| `predicate` | sanitized booleans per clause + `mod` + `rsp` + `n` + `h2010_probe` + `fail_clause` |
| `branch` | `name` + `order` (mirror transform elif chain) |
| `shadow` | `role` + `branch` + sanitized `topo`/`topo_h`/`w_ok` |

Optional `GHC_JVM_OPTP_CAPTURE_PATH_TRACE=1` for correlated `OptPPathTrace v1`.

**No semantic change** when flags off; live `de900dd4…` unchanged.

## Falsifier (capture wire only)

Supervised capture must emit for host Cabal-syntax ord=1 either:

- `h2010_probe=0` with explicit `fail_clause=…` and `branch=identify_source_dirs`, or
- `h2010_probe=1` with `branch=h2010_library_make` and post-match `shadow` branch

## Stop

MAY/MUST-NOT-WIRE. No build in this slice.
