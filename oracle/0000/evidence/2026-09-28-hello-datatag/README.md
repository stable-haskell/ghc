<!-- SPDX-License-Identifier: Apache-2.0 -->
# HELLO-DATATAG dataToTag primops — gate evidence

Base `540ee06b`. Branch `agent/grok/hello-datatag`. Tip at READY time is
recorded in the READY draft (`HELLO-DATATAG-<tip8>-READY.md`).

## Scope delivered

- Spec rows for `dataToTagSmall#` / `dataToTagLarge#` (saturated shape
  (1,1), `a_levpoly` representative LIFTED + `argRepPoly`) under the
  current hand Spec block (D13, migrate later).
- Codegen-owned lowering shared by both names (DTW5: no pointer tagging
  on the JVM target): ENTER the argument (native H3 evaluates it), then
  read `info.tag - 1` as `Int#` (`Con.tag()` is 1-based `dataConTag`).
- `primops/families/tag.json` claims (A1-3 pattern) + serialized
  `implemented-names.txt` / `implemented-specs.tsv` (382→384; governor
  re-cuts at integration). A1 `PIN_COUNT`/`PIN_DIGEST` re-pinned in its
  own commit.
- Corpus under `conformance/tag/` (16 cases, -O0/-O1, threaded) +
  `conformance/mutants/tag/` (2 single-hunk mutants, MIN=2).
- Admission tests under `tests/primops/test_datatag_admission.py`.

## Census confirmation (gate to start)

SHARD-1 (`2026-09-28-hello-census-2/SHARD-1.md`, shard 1 of 2):
governor-named verdicts `dataToTagSmall#` 6 + `dataToTagLarge#` 1
(family 7) > `noDuplicate#` 6 > `keepAlive#` 1 + `touch#` 2 (3);
STG scan 6 + 1 docs. No merged `README.md` existed at start, so no
demotion check applied. Rank confirmed before any code was written.

## Corpus

Same-entry native/JVM twins; each case observes one tag value.

| Case | Expected | Notes |
|---|---|---|
| DataTagFalse | 0 | small, C0 |
| DataTagTrue | 1 | small, C0 |
| DataTagOrdEq | 1 | small, middle of 3 |
| DataTagOrdGt | 2 | small, last of 3 |
| DataTagNothing | 0 | small, Maybe |
| DataTagJust | 1 | small, Maybe applied (R1) |
| DataTagLeft | 0 | small, Either (census type) |
| DataTagRight | 1 | small, Either |
| DataTagBig0 | 0 | large, first of 10 |
| DataTagBig6 | 6 | large, first native info-fallback |
| DataTagBig9 | 9 | large, last of 10 |
| DataTagThunk | 1 | H3: -O0 arg is an updatable thunk |
| DataTagEvaled | 1 | -O1 arg is case-bound (evaluated) |
| DataTagBoxed | 0 | small, I# (W1 single-con) |
| DataTagConN | 1 | small, 3-word ConN shape |
| DataTagPair | 1 | small, custom R2 pair |

Lists and boxed tuples have no native `DataToTag` instance in GHC 9.14
(verified against the pinned oracle); the R2 shape is covered by the
custom pair type instead.

## Gate results

| Gate | Result | Log |
|---|---|---|
| validate / census (tag) | exit 0 | `validate.log`, `census.log` |
| check-native (tag) | 32 same, exit 0 | `check-native.log` |
| check-jvm (tag) | 32 same, exit 0 | `check-jvm-green.log` |
| mutation-check (tag) | 2 RED-ok (32 + 6 DIFFERENT) | `conformance-mutation-check-tag.log` |
| admission tests | 6/6 OK | `datatag-admission.log` |
| goal0005-negative | OK (no negative flipped) | `goal0005-negative.log` |
| A1 gate | 27 pass; 2 residual reds (D5 flags, :341 literal) | `spec-gen-a1.log` |
| primops table/check | red on D2/D3 pins only (382→384) | `primops-table.log`, `check-primops.log` |
| CompilerAbiCheck | AR-6 green; failed `[digest, 382 rows]` (D4/D6) | `CompilerAbiCheck.log` |
| failing-first on aa2f6892 | refusal→admission flip; 5/6 red pre | `failing-first.log` |
| JSTG primop presence | 32/32 execute the primop | `jstg-primop-presence.log` |

D-pin reds are the expected, evidenced AR-6 count move 382→384
(D1: adding rows is not an ABI change; D2–D9 land in S4/S5). No test,
oracle, threshold, or normalizer was weakened.
