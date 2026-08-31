<!-- SPDX-License-Identifier: Apache-2.0 -->
# Design: interface-hash inputs for C3 det-src host-shadow residual

## 1. Fingerprint formula (FACT — pinned GHC excerpt)

From `stable-ghc-9.14` `GHC.Iface.Recomp` (evidence
`2026-08-21T085000Z-…/GHC.Iface.Recomp.iface_hash.hs`):

```text
iface_hash = computeFingerprint putNameLiterally
               ( mi_abi_mod_hash abiHashes
               , mi_self_recomp_info iface0
               , mi_deps iface0 )
```

Comment in-tree: depends on ABI hash, self-recomp-affecting info
(including module-level annotations), and deps (home/external packages,
dependent files).

Write-site: `completePartialModIface` stores `mi_iface_hash` into the
`.hi` header that show-iface prints as `interface hash`.

## 2. Observed residual (FACT — 150000Z + 160000Z census)

On preserved outs `hm27f8b1…` vs `1zczfqng…`, for the 200 prior
“semantic-equal” set (corrected class
`iface_hash_differs_abi_src_opt_equal`):

| Observation | Status |
|---|---|
| Printed ABI/src/opt/flags/orphan/hpc/plugin equal (deep sample 50/50) | FACT |
| Import-usage fingerprint **sets** equal | FACT |
| Normalized show-iface text equal **except** the `interface hash` line (50/50) | FACT (160000Z census) |
| `addDependentFile` path sequence equal under store-norm; content hashes equal (50/50) | FACT |
| Check show-iface mentions **baseline** `$out` hash in 50/50; check `$out` in 0/50 | FACT |
| Store-path byte-norm of `.hi` closes 0/199 | FACT (150000Z) |
| Offset-13 / BE32±65536 | **INFERENCE only** (not a lever) |

Implication: the differing `interface hash` is **not explained** by any
field show-iface currently prints for these modules. Either
`mi_self_recomp_info` / `mi_deps` contain unprinted structure that
enters `computeFingerprint`, or `mi_abi_mod_hash` is not identical to
the printed `ABI hash` line, or fingerprint serialization differs for
equal-looking printed values.

## 3. Relation to 114900Z UsageFile/$out edge (INFERENCE)

114900Z proved, for a **different** residual class (opaque stage1
Platform/Layout roots), that check `mi_iface_hash` matches a recompute
only after substituting baseline→check `$out` inside UsageFile paths,
while written paths still embedded baseline `$out`.

For this C3 host-shadow set, printed UsageFile/`addDependentFile` lines
already show baseline `$out` on **both** outs and still match pairwise.
So a naïve “check `$out` spelling in printed UsageFile” story does **not**
reproduce the 200-file residual. Treat 114900Z as related prior art, not
as a proven lever here.

## 4. Candidate input classes (HYPOTHESIS — ranked for falsification)

These are **not** proven levers. Order is for cheapest falsifying
read-only probes:

1. **Unprinted `mi_deps` / UsageFile structure** — home-mod / external-pkg
   tables, ordering, or fields show-iface collapses; binary compare of
   dep sections between baseline/check `.hi`.
2. **Unprinted `mi_self_recomp_info`** — annotations, flag detail beyond
   the printed fingerprint line, plugin/hpc payloads not shown without
   `-fwrite-if-self-recomp-flags`.
3. **`mi_abi_mod_hash` vs printed ABI hash** — confirm whether the
   fingerprinted ABI component equals the printed `ABI hash` field for
   these modules.
4. **Fingerprint put-name / serialization nondeterminism** — same logical
   deps, different `putNameLiterally` streams (name cache order). Requires
   instrumented or API-level recompute.
5. **Header offset-13 field** — correlated byte symptom of the stored
   iface hash / length; keep as inference, not an input class.

## 5. Proposed falsifying read-only experiments (design only)

No build. No wiring. Each experiment must leave AC6 false and produce
FACT/INFERENCE/HYPOTHESIS labels.

| ID | Experiment | Would prove / falsify |
|---|---|---|
| E1 | Binary section diff of `.hi` after stripping known printed-hash slots; map which bytes change beyond the printed iface-hash field | Whether residual is only the stored hash vs additional payload |
| E2 | One-off GHC API / existing 114900Z-style probe: recompute fingerprint from decoded `ModIface` for 5 sample modules; compare to printed iface hash on each out | Consistency of stored hash with decoded inputs |
| E3 | Same recompute after store-norm / path rewrite of UsageFile on both outs | Whether unprinted path bytes (not shown, or shown-normalized) drive the delta |
| E4 | Decode and structurally diff `mi_deps` and `mi_self_recomp_info` for the 50 deep-sample modules | Narrow to deps vs self-recomp vs abi_mod_hash |
| E5 | Cross-check whether any of the 200 modules import a `.hi` whose **printed** interface hash already differs (propagation) vs true roots with equal import fp sets | Root vs propagation within the 200 |

**Stop condition for a lever:** one experiment yields a single named input
class that (a) differs on preserved outs, (b) is necessary for the
fingerprint delta under recompute, and (c) survives independent review.
Until then: `causal_lever_proven=false`; impl/retry/fix forbidden.

## 6. Explicit non-authorization

- `implementation_permitted`: false
- `retry_permitted`: false
- `fix_permitted`: false
- `build_permitted`: false
- `push`: false
- `ac6`: false

This package is a design map and a printed-deps census. It does not
authorize Rule-14 or any compiler/nix change.
