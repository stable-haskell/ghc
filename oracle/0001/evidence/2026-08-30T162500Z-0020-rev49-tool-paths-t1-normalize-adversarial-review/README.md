<!-- SPDX-License-Identifier: Apache-2.0 -->
# T1 tool-Paths normalize — adversarial review (162500Z)

## Verdict

**ACCEPT** (T1 only). Implement permitted after unit gates; Rule-14 then.
0 P0. Do **not** broaden Option A. Do **not** alter L1.

## Why accept

1. **162000Z subst-md5 proof** explains sticky `.hi` (`src_hash` = md5 of
   scratch-hash Paths; Nix rewrites path *strings* but not the fingerprint).
2. **T1 is datadir-safe vs 090000Z:** rewrite target is the drv-**declared**
   store path (real alex/happy share exists during Darwin `--check`), not
   `eeee`.
3. **Scope is disjoint:** new allowlist
   `{Paths_alex,Paths_happy,Paths_hsc2hs,Paths_happy_lib}.hs` only;
   `paths_out_placeholder.PLACEHOLDER_PATHS_BASENAMES` stays Cabal-only;
   L1 rts-headers inject untouched.
4. **Declared-out resolution is concrete (binding):** parse official `out`
   from the oracle `.drv` via `GHC_JVM_ORACLE_DRV` (eval-baked
   `unsafeDiscardStringContext drvPath`). Forbidden: `$out`,
   `placeholder "out"`, or any env/script embedding of the raw declared out
   hash — Nix `--check` `inputRewrites` would turn those into the scratch
   hash.

## Top reasons (short)

| Gate | Result |
|------|--------|
| subst-md5 if outs present | holds |
| Option A Cabal-only | must stay |
| Disjoint L1 / Option A | yes |
| datadir P0 like 090000Z | avoided (real declared path) |
| declared-out hand-wavy | closed by mandatory drv-parse |

## Exact file allowlist

- `nix/tool_paths_out_normalize.py` (new)
- `nix/optp_out_stable.py` (separate pre-shadow hook near Option A only)
- `nix/native-ghc.nix` (`GHC_JVM_ORACLE_DRV` + helper path export)
- `nix/cabal-e1-storedir-wrapper.py` (E4 sibling copy / src resolver)
- `tests/provenance/test_tool_paths_sticky_hi_162000Z.py`

## Non-goals

- Expand `PLACEHOLDER_PATHS_BASENAMES`
- `eeee` for tools
- L1 / UsageFile changes
- Heavy build / push / AC6 claims before gates
