<!-- SPDX-License-Identifier: Apache-2.0 -->
# 143500Z — Rev46 first-realization failure adversarial review

Fresh cleared-context read-only review of 140000Z supervised failure. **No build launched.**

## Verdict

| Gate | Value |
|------|-------|
| `failure_accepted` | **true** |
| `rev46_partial_success` | **true** |
| `hsdirectoryconfig_production_cleared` | **true** |
| `fix_permitted` | **true** (bounded Rev47) |
| `fix_permitted_scope` | extend same six-part package dist `build/` materializer to top-level regular `.hs-incl` (not named-only 3 files) |
| `retry_permitted` | **false** |
| `check_rebuild_permitted` | **false** |
| `wire20_permitted` | **false** |
| `standing_auth_attempt_consumed` | **true** |

## Findings

1. **Supervision (PASS):** `done exit=1` wall=1604.5s authoritative; launch verification ok; process cleanup verified; forensics ~3.9G preserved.

2. **Rev46 production clearance (PASS):** `host:directory-1.3.10.0` Completed; `HsDirectoryConfig.h` at real build root (sha `8637973883…`); Rev46 replay materializes header in shadow. Also cleared: hpc, hpc-bin, process, runghc, hsc2hs, ghci, and prior Rev45 classes.

3. **New class isolated (PASS):** `host:ghc-9.14` HsCpp missing three primop `.hs-incl` at same six-part topology; 20 top-level `.hs-incl` on real `$out`; Rev46 shadow empty by `.h`-only filter.

4. **Named-only unsafe (PASS):** Three-file allowlist insufficient; bounded fix must use topology + top-level regular `.hs-incl` extension, not package-specific primop names.

5. **P0/P1:** 1 P0 (failed realization); 3 P1 (new `.hs-incl` class; named-only rejected; ABI-src residual).

**Next permitted action:** bounded Rev47 design + adversarial review + operator authorization for one supervised first realization. No retry/check-rebuild/wire20.
