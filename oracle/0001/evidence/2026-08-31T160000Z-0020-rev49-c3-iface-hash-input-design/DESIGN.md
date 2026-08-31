<!-- SPDX-License-Identifier: Apache-2.0 -->
# Design: interface-hash inputs for C3 det-src host-shadow residual

## 1. Fingerprint formula (FACT — pinned GHC excerpt)

From `stable-ghc-9.14` `GHC.Iface.Recomp` (evidence
`2026-08-21T085000Z-…/GHC.Iface.Recomp.iface_hash.hs`; verified against
live `.cache/ghc-native/src/compiler/GHC/Iface/Recomp.hs` L1213–1224 at
`2c2ebfa8…`):

```text
iface_hash = computeFingerprint putNameLiterally
               ( mi_abi_mod_hash abiHashes
               , mi_self_recomp_info iface0
               , mi_deps iface0 )
```

Write-site: `completePartialModIface` stores `mi_iface_hash_`; show-iface
prints `interface hash:`.

Accessor note: `mi_mod_hash = mi_abi_mod_hash` (ModIface); printed `ABI hash`
equality already implies the fingerprinted ABI component matches between outs
for these modules (candidate demoted below).

## 2. Observed residual (FACT — 150000Z + 160000Z census)

On preserved outs `hm27f8b1…` vs `1zczfqng…`, for the 200 prior
“semantic-equal” set (corrected class
`iface_hash_differs_abi_src_opt_equal`):

| Observation | Status |
|---|---|
| Printed ABI/src/opt/flags/orphan/hpc/plugin equal (deep sample 50/50) | FACT |
| Import-usage fingerprint **sets** equal | FACT |
| Normalized show-iface text equal **except** the `interface hash` line (50/50) | FACT |
| Printed `addDependentFile` path/hash equal under store-norm (50/50) | FACT — **projection of `mi_sr_usages`**, not `mi_deps` |
| Check show-iface mentions **baseline** `$out` in 50/50; check `$out` in 0/50 | FACT |
| Store-path byte-norm of `.hi` closes 0/199 | FACT (150000Z) |
| Offset-13 / BE32±65536 | **INFERENCE only** (not a lever) |

**Non-claim (mandatory):** printed equality does **not** prove equality of
fingerprint-tuple components `mi_self_recomp_info` or `mi_deps`. Gaps:

- `UsageFile`/`addDependentFile` ∈ `mi_sr_usages` ⊆ **`mi_self_recomp_info`**
- `pprUsage UsageFile` omits Binary field `usg_file_label`
- `pprDeps` omits `dep_sig_mods_`
- Flag detail under self-recomp is fingerprint-only without
  `-fwrite-if-self-recomp-flags`

Implication: the differing `interface hash` is **unexplained by currently
printed show-iface projections**. The delta may still sit inside unprinted
structure of `mi_self_recomp_info` and/or `mi_deps` (or fingerprint
serialization). It is **not** “outside the fingerprint inputs.”

## 3. Relation to 114900Z UsageFile/$out edge (INFERENCE)

114900Z proved, for a **different** residual class, that check
`mi_iface_hash` matches a recompute only after substituting baseline→check
`$out` inside UsageFile paths.

For this C3 host-shadow set, printed UsageFile lines already show baseline
`$out` on **both** outs and match pairwise. So a naïve printed
UsageFile/`$out` spelling story does **not** reproduce this residual.

## 4. Candidate input classes (HYPOTHESIS — ranked for falsification)

Not proven levers:

1. **Unprinted `mi_self_recomp_info`** — including `usg_file_label`, flag
   payloads, ordering/annotations beyond printed usages.
2. **Unprinted `mi_deps`** — including `dep_sig_mods_` and other fields
   `pprDeps` omits; home/external package tables.
3. **Fingerprint `putNameLiterally` serialization nondeterminism** — same
   logical structures, different put streams (needs API recompute).
4. **`mi_abi_mod_hash` accessor sanity** — largely moot here (printed ABI
   equal and `mi_mod_hash = mi_abi_mod_hash`); keep only as decode check.
5. **Header offset-13 field** — inference/symptom only, not an input class.

## 5. Proposed falsifying read-only experiments

| ID | Experiment | Role |
|---|---|---|
| **E4** | Decode and structurally diff `mi_self_recomp_info` vs `mi_deps` (deep sample) | **Preferred first input-class falsifier** |
| **E2** | Recompute `computeFingerprint` from decoded `ModIface` (small N); compare to stored `mi_iface_hash` | Consistency / which tuple arm moves |
| E1 | Binary scoping: diffs beyond printed-hash header slots | Optional scope probe (not an input class) |
| E3 | Recompute after UsageFile path rewrite | Only if E2/E4 implicate usages |
| E5 | Propagation vs true roots via printed iface hashes of imports | Cheap triage; does not name tuple component |

**Stop condition for a lever:** exact differing fingerprint-tuple component
or production input proven necessary under recompute, then independent review.
Until then: `causal_lever_proven=false`; impl/retry/fix/build forbidden.

## 6. Explicit non-authorization

- `implementation_permitted`: false
- `retry_permitted`: false
- `fix_permitted`: false
- `build_permitted`: false
- `push`: false
- `ac6`: false
