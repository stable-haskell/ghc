<!-- SPDX-License-Identifier: Apache-2.0 -->
# 033500Z — Rev42 first realization failure adversarial review

Cleared-context read-only review of the 032000Z **FAILED** Rev42 first
realization (`oracle/0001/evidence/2026-08-26T032000Z-0020-rev42-first-realization-standing-auth`).
No recipe/nix/helper/oracle edit. No Nix build. No AUTHORIZED. No wire
20. No push.

## Verdict

**032000Z failure accepted.** Supervision hygiene acceptable. Bounded
**fix_permitted** for Rev43 materializing configure-generated
`build/include` headers on the `include_dir` stabilize path (HsCpp
delivery), with **mandatory characterization** before any production
retry. **No** standing-auth retry, check-rebuild, or wire 20 from this
review alone.

| Gate | Value |
|------|--------|
| `fix_permitted` | **true** (bounded Rev43 + characterization first) |
| `retry_permitted` | **false** |
| `first_realization_retry_permitted` | **false** |
| `check_rebuild_permitted` | **false** |
| `wire20_permitted` | **false** |
| AC6 | **false** |
| Goal complete | **false** |

## Independent checks (FACT)

- HEAD `43b81b8` (descendant of 032000Z `94a2248`)
- Helper `nix/optp_out_stable.py` SHA-256 `8bfec1bb…` (Rev42)
- Drv `jcw89klg…`; out `qr3aa9a41…` exists on disk, **not valid** (rc=1)
- Forensics: `HsBaseConfig.h` under `build/include`; empty
  `.p-det-optp-out-stable` under stage2 `libffi-clib` source
- 032000Z: `done exit=1`, wall≈1291.6s, no `--check`, not wire 20

## Adversarial Q&A

1. **Supervision hygiene?** **FACT:** acceptable — launch verification
   ok, caps honored, incomplete out preserved, no wire 20.
2. **Failure class / Rev42 causal strength?** Class correct. **FACT:**
   HsCpp missing headers; headers exist under real `build/include`.
   **FACT:** Rev42 `include_dir` maps to empty SHADOW without
   `materialize_include_tree`. **INFERENCE (strong):** Rev42 diverted
   HsCpp `-I` away from delivered headers; not FACT without argv capture.
3. **`fix_permitted`?** **true** for bounded Rev43 include_dir
   materialization + characterization; does not authorize production retry.
4. **Another attempt / check-rebuild?** **false** — need fix, tests, fresh
   review; deferred 021500Z check-rebuild still unused.
5. **`wire20_permitted`?** Must remain **false**.
6. **P0/P1?** 1 P0 (production failure blocks AC6); 4 P1 (code gap,
   micro-suite gap, argv isolation, gate/ABI-src carry-forward).

## Finding counts

- P0 / critical: **1**
- P1 / high: **4**

## Constraints honored

Recipe, flake, helper, `test_optp_out_stable.py`, accepted ADRs, and
oracle expected results untouched. Wrote only this evidence directory
and the new characterization test. No push. No wire 20. No standing-auth
launch.
