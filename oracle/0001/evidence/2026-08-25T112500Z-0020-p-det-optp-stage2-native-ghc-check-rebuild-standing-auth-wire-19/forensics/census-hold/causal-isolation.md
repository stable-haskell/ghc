<!-- SPDX-License-Identifier: Apache-2.0 -->
# Wire-19 hold — causal isolation note (read-only)

Goal 0020 remains **active**. AC6 **false**. `fix_permitted` **false**.
No recipe edit. No wire 20. No retry.

## Question

Which **stable build input** changes the flags fingerprint across the two
same-drv realizations (`1jsdhs6s…` vs `vpfkzw57…` of drv `4wma2186…`)?

## Facts available without a third build

1. `lib/settings` is **byte-identical** across baseline and check.
2. Sample lib modules (`Dummy.hi`, `Prelude.hi`): **ABI** and **src** and
   **opt** hashes match; **flags fingerprint** and **interface hash** differ.
3. `Paths_Cabal.hi`: ABI, src, flags fingerprint, and interface hash all
   differ (Paths_* class distinct from Dummy/Prelude).
4. Both `bin/ghc` binaries embed **zero** `/nix/var/nix/builds/` nonces and
   the same registered out path `1jsdhs6s…` (323×). Sandbox-nonce OptP is
   **not** the observed class.
5. Recipe still sets `THREADS=1` (E5); `SOURCE_DATE_EPOCH` /
   `debug-prefix-map` are **absent** from `nix/native-ghc.nix` (confirmed
   by prior rebuild-nondeterminism characterization; not re-opened here).
6. Wire-19 stderr proves nondeterminism of the **same** drv but does not
   name a flags-fingerprint input.

## Isolation attempts (this hold)

| Candidate input | Status | Note |
|-----------------|--------|------|
| Absolute OptP / sandbox nonce paths | **Falsified as present class** | `hi_with_nonce_count=0`; no nonce in `bin/ghc` |
| `lib/settings` / toolSettings drift | **Falsified as differing** | settings identical |
| Parallelism (`THREADS`) | **Not isolated** | both builds used recipe `THREADS=1`; cannot explain cross-realization delta alone |
| `SOURCE_DATE_EPOCH` / prefix-map | **Absent from recipe** | not a controlled differing input between the two realizations |
| Unit-id / Paths_* path embedding | **Partial observation** | Paths_* ABI/src differ; Dummy does not — not a single global input |
| IfaceDynFlags / flags fingerprint members | **Unknown which member** | need `-fwrite-if-self-recomp-flags` or equivalent capture across both builds |

## Verdict

**UNKNOWN.** No single stable build input is falsifiably isolated as the
cause of flags-fingerprint drift between the two realizations of
`4wma2186…`. Symptom class (flags fingerprint + interface hash with ABI
often equal on non-Paths modules) is characterized; **cause is not**.

## Explicit AC6 rejections (FACT for scoping)

1. **LC_UUID / adhoc codesign-only remediation is not sufficient for AC6**
   on this evidence: even a uuid/codesig-only `bin/ghc` leaves 11367
   differing `.hi` files (and differing `.o`/archives).
2. **Sandbox-nonce OptP remediation is not sufficient for AC6** on this
   evidence: that class is absent from the wire-19 pair (zero nonces).
