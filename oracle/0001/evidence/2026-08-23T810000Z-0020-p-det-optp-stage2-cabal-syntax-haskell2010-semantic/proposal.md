<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-CABAL-SYNTAX-HASKELL2010 semantic proposal (810000Z, not wired)

## Trigger (FACT)

790000Z path trace on single host `Cabal-syntax-3.17.0.0` invocation (`ord=1`):

- v2 argv: `modes=--make leftover=140 rsp=1 n=215 err=other`
- Language: `-XHaskell2010` only (no `-XNoImplicitPrelude`)
- Rejection: `materialize_one` / `branch=dest_root_not_writable` on primary source
  dir topo `…/syntax/src/Distribution` (`w_ok=0`)
- No `library_make_shadow_root` trace lines (probe class did not match)

## Hypothesis (falsifiable)

Add `is_cabal_library_make_haskell2010_optp_probe` — separate from
`is_cabal_library_make_optp_probe` (-XNoImplicitPrelude). On match, route to
`library_make_shadow_root` (writable `-outputdir`/`-odir` shadow) and **do not**
materialize into read-only primary source dirs from `identify_source_dirs`.

**Falsifier:** After semantic wire, stage2 host Cabal-syntax still logs
`OptPOutStableError` at configure, or configure proceeds but zero modules compile.

## Probe definition (bounded)

Match **all**:

| Requirement | Rationale |
|-------------|-----------|
| `--make` | captured mode |
| `-fbuilding-cabal-package` | Cabal library class |
| `-XHaskell2010` | 790000Z verified extension |
| **not** `-XNoImplicitPrelude` | defers to existing probe |
| **not** `-no-hs-main` | exe class stays separate |
| `-hide-all-packages` | Cabal-syntax capture flags |
| `-optP-include` + `$out` `-optP` macro | optP shadow trigger |
| `-outputdir` or `-odir` | shadow-root candidates |
| ≥1 module-name leftover | 140 in capture |
| no compile/query forbidden modes | same as library-make probe |

## MAP (not wired; requires fresh `820000Z` MAY)

1. Copy `proposed_optp_out_stable.py` (`a95fd399…`) over `nix/optp_out_stable.py` only.
2. One supervised NEW-drv `.#native-ghc` (not capture drv; no diagnostic env).
3. Falsifier check: host Cabal-syntax compiles modules; no `OptPOutStableError`.
4. Revert helper to `de900dd4…` if falsified.

## MUST NOT

- Wire before `820000Z` MAY
- Weaken `-XNoImplicitPrelude` probe or merge the two probes
- Match ordinary `--make`, executables, queries, or Haskell2010 without Cabal flags
- `--rebuild` incomplete outs (`12kacb1j`, `d4x8nwk`, etc.)
- E6/E7, Goal completion, oracle/expected change, push

## Tests

`tests/provenance/test_optp_stage2_cabal_syntax_haskell2010_semantic.py`
