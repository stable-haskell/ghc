<!-- SPDX-License-Identifier: Apache-2.0 -->
# 031500Z — Rev42 check-rebuild preflight hold adversarial review

Cleared-context read-only review of the 030000Z HOLD_NO_LAUNCH
preflight against 021500Z permission, CHECK-SEMANTICS, and Goal 0020
standing-auth discipline. No recipe/nix/helper/oracle edit. No Nix
build. No AUTHORIZED. No wire 20. No push.

## Verdict

**HOLD_NO_LAUNCH accepted.** Rev42 out `qr3aa9a41…` is not valid, so
`nix-build DRV --check` cannot be the next launch. Coordinator may run
**exactly one** supervised **first realization** of drv `jcw89klg…`
under existing caps. The unused 021500Z check-rebuild permission
remains **deferred**. After a **successful valid** first realization
only, **one** supervised `--check` may follow without another review;
failure requires fresh diagnosis/review. `wire20_permitted` stays
false.

| Gate | Value |
|------|--------|
| `hold_no_launch_accepted` | **true** |
| `retry_permitted` (021500Z deferred) | **true** |
| `first_realization_permitted` | **true** |
| `check_rebuild_after_first_realization_permitted` | **true** (after valid first realization only) |
| `wire20_permitted` | **false** |
| AC6 | **false** |
| Goal complete | **false** |

## Independent checks (FACT)

- HEAD `b9f7ea4` (descendant of 030000Z `3055597`)
- Helper `nix/optp_out_stable.py` SHA-256 `8bfec1bb…` (Rev42)
- `nix path-info --derivation --offline .#native-ghc` →
  `/nix/store/jcw89klg9mpvn1zmaip55ln5kb2x6850-ghc-jvm-native-oracle-9.14.drv`
- `nix-store -q --outputs` →
  `/nix/store/qr3aa9a41iaycbj4ggrjfsmjy00n1mad-ghc-jvm-native-oracle-9.14`
- `nix-store --check-validity` on Rev42 out → rc 1, not valid; path absent
- Wire-18 out `1jsdhs6s…` still valid

## Adversarial Q&A

1. **HOLD correct/required?** Yes — `--check` needs valid outs; Rev42
   out invalid; launch would be first realization outside 021500Z
   exact permission.
2. **`first_realization_permitted`?** Yes — one supervised first
   realization of `jcw89klg…` / `qr3aa9a41…` under existing caps; no
   `--check` on that attempt.
3. **Check after first realization without another review?** Yes only
   if first realization succeeds with valid out; that consumes the
   deferred 021500Z one-shot check; failure → stop and re-review.
4. **`wire20_permitted`?** Must remain **false**.
5. **Preflight P0/P1?** 0 P0; 1 P1 (50-commit REVIEW REQUIRED not
   discharged by this operational gate; non-blocking for first
   realization).

## Finding counts

- P0 / critical: **0**
- P1 / high: **1** (non-blocking for first realization; keeps wire20 false)

## Constraints honored

Recipe, flake, helper, `test_optp_out_stable.py`, accepted ADRs, and
oracle expected results untouched. Wrote only this evidence directory
and the new characterization test. No push. No wire 20. No standing-auth
launch.
