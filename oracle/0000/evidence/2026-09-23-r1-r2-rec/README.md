<!-- SPDX-License-Identifier: Apache-2.0 -->
# R-1 / R-2 — recursive let (thunk↔fun-value, mutual fun-values)

**WP:** R-1/R-2 compiler recursion gaps  
**Base tip (RED):** `4856e61c` (pre-rebase); fix tip rebased onto `6ff6f66a`  
**Programs:** `src/RecMix.hs` (mixed rec thunk + fun-value), `src/RecFun.hs`
(mutual escaping fun-values; always-1, not RL-2-discriminating),
`src/RecFunOdd.hs` (asymmetric mutual fun-values; args 5 → 58)

**Corpus:** `conformance/letrec/` (RecMix, RecFunOdd) +
`tests/goal0000/test_r1_r2_rec_let.py` (failing-first driver).
Wrong-sibling mutant: `conformance/mutants/letrec/` (see
`oracle/0000/evidence/2026-09-24-r1-r2-letrec-mutation/`).

## RED (parent, unfixed)

```
python3 scripts/ghc_jvm.py build -O0 --out scratch/RecMix-O0 --entry RecMix.entry src/RecMix.hs
# exit=5: free variable g#0 of thunk t#0 is not in scope

python3 scripts/ghc_jvm.py build -O0 --out scratch/RecFun-O0 --entry RecFun.entry src/RecFun.hs
# exit=5: free variable ev#0 of function value od#0 is not bound
```

See `red/RecMix-O0.log`, `red/RecFun-O0.log`.

## GREEN (tip)

Both programs build at `-O0` and `-O1` (`green/*-build.log`). JVM run vs native
oracle match (`compare/*.ok`):

| Program   | arg | expected | -O0 | -O1 |
|-----------|-----|----------|-----|-----|
| RecMix    | 7   | 12       | OK  | OK  |
| RecFun    | 3   | 1        | OK  | OK  |
| RecFunOdd | 5   | 58       | OK  | OK  (conformance/letrec) |

## Fix

- **R-1 Codegen:** pre-register all rec thunk/fun-value slots; allocate every
  Thunk and Pap before filling environments.
- **R-2 Admission:** two-pass let — register all binder `localReps` before
  `funValueCapacity`.
