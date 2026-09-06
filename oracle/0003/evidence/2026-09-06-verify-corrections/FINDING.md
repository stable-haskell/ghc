<!-- SPDX-License-Identifier: Apache-2.0 -->
# Audit of the four numeric corrections (read-only)

The periodic review found four wrong numbers in governor-owned documents.
Those four were corrected in `b6108c8b`. This file checks the corrections
against the tree, and scans the same documents for any fifth wrong number.

**Result, in one sentence:** the four *headline* corrections hold at this
worktree (`0ad43a6e`); the same files still contain wrong numbers, including
one arithmetic error *inside the correction itself*.

No tracked file was edited. `make ready` was not run.

## Scope and method

**FACT.** Worktree `agent/grok/0003-verify-corrections` at
`0ad43a6e8e299acb338f1086be355b0ec7eee70e`. Canonical `master` moved during
the audit to `0607d690` (two commits ahead; see below).

Documents read, not written:

- `oracle/0003/AC-STATUS.md`
- `oracle/0003/evidence/2026-09-06-ac1-ac9-evidence/EVIDENCE.md`
- `oracle/0003/evidence/2026-09-06-ungated-provenance-suites/FINDING.md`

`PYTHONDONTWRITEBYTECODE=1` everywhere. Exit codes were read from the process
return value (Python `subprocess.returncode`, or `rc=$?` on the next line).
No pipeline sat between a command and its status. Test totals were obtained
by *running* suites, not by grepping `def test_`.

The 12 AC modules and the four suites were also counted with `def test_` at
cited SHAs as a *cross-check only*; those counts are labelled as such.

## The four corrections

### 1. "12 modules, 204 tests, 0 failures" — CONFIRMED at `0ad43a6e`

Each named module was run as `python3 -m unittest <module>` from its package
directory.

| package    | module                | rc | tests |
|------------|-----------------------|----|------:|
| jstg       | test_spec_coverage    | 0  |    16 |
| jstg       | test_canonical        | 0  |     8 |
| jstg       | test_validate         | 0  |    52 |
| identity   | test_boundary         | 0  |     8 |
| adapter    | test_bundle           | 0  |    21 |
| jstg       | test_cli              | 0  |    34 |
| jstg       | test_features         | 0  |     7 |
| jstg       | test_view             | 0  |    24 |
| sentinel   | test_observe          | 0  |    18 |
| jstg       | test_single_model     | 0  |     4 |
| jstg       | test_properties       | 0  |     8 |
| jstg       | test_schema           | 0  |     4 |
| **12**     |                       | **0 failures** | **204** |

### 2. "four suites, 267 tests" / adapter 63, identity 29, sentinel 18, jstg 157 — CONFIRMED at `0ad43a6e`

`make adapter-tests` in this worktree, `MAKE_ADAPTER_TESTS_RC=0`:

```
Ran 63 tests   patches/ghc/adapter
Ran 29 tests   patches/ghc/identity
Ran 18 tests   patches/ghc/sentinel
Ran 157 tests  patches/ghc/jstg
```

63 + 29 + 18 + 157 = **267**. The sum equals the total, and both equal what
`make adapter-tests` ran.

(An independent `unittest discover` loop, the Makefile body, produced the
same four counts and four zero exit codes.)

### 3. "drifted into TEN distinct values" — CONFIRMED

`check_live_sha.py .` printed 33 `STALE` lines and `checked=33 stale=33`,
then `CHECK_LIVE_SHA_RC=1`.

Independent census of the same `LIVE` / `LIVE_SHA` regex pair over
`git ls-files tests/provenance/test_*.py`:

```
21x de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14
 3x 8e49b028d10595fe9f91bda06b0fdba9a389988567e90a38aca8d2327f2819fe
 2x e7282a3d6ab975028b281392c0a05f478661b3041fbd4fffd977242d3927912e
 1x ef2a80fb9eed1c117238bc7dfdf8bb172332581a27697e3e5c2c5b8818ea5c33
 1x 77d5aae845cf9a8c360e58f50e8d3835aa2cd6c61285af42e56134a88860955c
 1x 11071dc8f12ee9b3e9ee9a64cd4beea5eafcd940f202612410d71c3b6ba0999e
 1x b8c58f6f51ce0d61cfb1b5fc59432d181fe9dadd0bf8b3be25bb09b1576b2d86
 1x 3d09332cd7f36a873fc149d7ce7adf834bb8e18e06f10b7e83596df4ebdf249d
 1x a8dcd96fe22657a9830e39fc63be8f9864ad471a0dacb734057a1d665e81e291
 1x 8bfec1bbdfad7630e993472b25e328809180770e846c480ea179e6f7c3604ba3
```

**10** distinct full hashes. All 33 name `nix/optp_out_stable.py`. Live file
sha256 = `4dc4e509e351af66ccfcf952a5dfbaa3e135cb3fff1eb13cef4fd4dfca77ae35`.
Zero pins match it.

### 4. "33 modules bind LIVE_SHA against a file they name, and 33 are stale." — CONFIRMED

`checked=33 stale=33 missing=0`. Guard regex miss = 0. Twelve further
modules bind `LIVE = ROOT / "…"` with no `LIVE_SHA`; the guard skips them
by design and they are not in the 33.

## Still wrong (this is the useful outcome)

A null is not the result. The headline totals were updated; several nearby
numbers were not, and one number *in the third correction* does not add up.

### W1. AC-STATUS Reproduce comment is the pre-correction breakdown

`oracle/0003/AC-STATUS.md` lines 57–63:

```
    four suites, 267 tests                make adapter-tests -> EXIT 0
      adapter 63, identity 29, sentinel 18, jstg 157  (sums to the 267 above)
…
    make adapter-tests            # adapter 62, identity 29, sentinel 18, jstg 152
```

62 + 29 + 18 + 152 = **261**, not 267. The comment is the number the
periodic review already called wrong. The line two rows above it is the
correction. Both cannot be true of the same tree.

**WRONG.** True values at `0ad43a6e`: 63 / 29 / 18 / 157.

### W2. EVIDENCE.md still says 261 above a breakdown that sums to 267

`EVIDENCE.md` after `b6108c8b` (the correction changed only the parenthetical
counts, not the 261):

```
Full suites at the same commit: `make adapter-tests` EXIT=0, 261 tests across
adapter (63), identity (29), sentinel (18), jstg (157).
```

63 + 29 + 18 + 157 = **267**, not 261. Same class of error the correction
claimed to close: a total that does not equal its breakdown.

**WRONG.** True total at `0ad43a6e`: **267**.

### W3. EVIDENCE.md per-module rows still sum to 198, not 204

The TOTAL line was changed 198 → 204. The twelve rows were not.

| module            | EVIDENCE.md | measured now | at collection SHA `27b91f17` (`def test_`) |
|-------------------|------------:|-------------:|------------------------------------------:|
| test_bundle       |          20 |           21 |                                        20 |
| test_cli          |          30 |           34 |                                        30 |
| test_features     |           6 |            7 |                                         6 |
| (nine others)     |     match   |        match |                                     match |
| **row sum**       |     **198** |      **204** |                                   **198** |

16+8+52+8+20+30+6+24+18+4+8+4 = **198**. The table contradicts its own
TOTAL. The rows are the `27b91f17` collection; the TOTAL is HEAD.

**WRONG** as a document at HEAD. Historically the rows were right *at
`27b91f17`*.

### W4. FINDING third correction: "six singletons" does not add to 33

The correction that fixed "eleven" to "TEN" says:

> 21x `de900dd4`, 3x `8e49b028`, 2x `e7282a3d`, and six singletons.

21 + 3 + 2 + 6 = **32**, not 33. Measured: **seven** singletons (list in
§3). 21 + 3 + 2 + 7 = **33**. Distinct-value count TEN is still right
(3 clustered prefixes + 7 singletons).

**WRONG** (the "six"). This is an error *in the correction*, not a leftover
from before it.

### W5. FINDING: "`9611418d..cce7fdb9f` holds 675 commits" is 75

```
git rev-list --count 9611418d..cce7fdb9f   =>  75
```

The same document later says "a correct bisect over the **75-commit**
range" and that later sentence is the one that matches `rev-list`. A
second "unnoticed for 675 commits" is the same figure reused; from
`510e8193..HEAD` at this worktree is **656**, from `510e8193..601d99efe`
(the commit that filed the finding) is **629**. Neither is 675.

**WRONG.** True size of the named range: **75**.

### W6. AC-STATUS "Measured … at `cfa64022`" does not match the corrected totals

`def test_` cross-check (not a run; the runs above are at `0ad43a6e`):

| SHA        | 12 AC modules | adapter+identity+sentinel+jstg |
|------------|--------------:|-------------------------------:|
| `27b91f17` |           198 | 62+29+18+152 = 261             |
| `cfa64022` |           203 | 63+29+18+156 = 266             |
| `0ad43a6e` |           204 | 63+29+18+157 = 267             |

The corrected 204 / 267 are true *now*. They were not true at the SHA the
document still names as the measurement point. `b6108c8b` also added a
`test_cli` case in the same commit as the number fix, so 204 includes a
test that did not exist at `cfa64022`.

**WRONG** as a measurement-SHA claim. The *counts at HEAD* are right.

### W7. Already stale on current `master`

This worktree is `0ad43a6e`. Canonical `master` at audit end is `0607d690`
(`f9639bee` then `0607d690`). `f9639bee` added two tests to
`patches/ghc/adapter/test_refuse.py`. Ran at `f9639bee`:

```
Ran 65 tests in 0.337s
OK
MASTER_ADAPTER_RC=0
```

Identity / sentinel / jstg test files did not change in that range, so
four-suite total at current `master` is 65+29+18+157 = **269**.

The 12 AC-labelled modules are still 204 (the new tests are in
`test_refuse`, which is not one of the twelve).

**WRONG at current `master`:** "adapter 63" and "267". True: **adapter 65**,
**269**. This is new drift after the correction, not a failure of the
correction at `0ad43a6e`.

## Other quantitative claims

Labelled CONFIRMED / WRONG / UNVERIFIABLE. "Both documents" plus FINDING.md
(the third correction lives there).

### CONFIRMED

| claim | measured |
|---|---|
| 12 named AC modules exist and all pass | 12, all rc=0 |
| `make adapter-tests` EXIT 0 at `0ad43a6e` | `MAKE_ADAPTER_TESTS_RC=0` |
| tracked `tests/provenance/test_*.py` = 215 | `git ls-files` = 215 |
| named anywhere in the Makefile = 97 | unique `tests.provenance.test_*` refs = 97; 0 ghosts |
| NOT named = 118 | 215 − 97 = 118 |
| of those 118, failing = 46 | ran each individually; 72 rc=0, **46** nonzero, 0 timeouts |
| live digest `4dc4e509…` | full `4dc4e509e351af66ccfcf952a5dfbaa3e135cb3fff1eb13cef4fd4dfca77ae35` |
| sampled `test_optp_stage2_base_semantic` fails on hashes + missing-source | rc=1, those two FAILs, Ran 15 tests |
| `BaseSemanticNegativeTests` fails 1 of 6 | class has 6 tests; only `test_library_probe_false_without_x_no_implicit_prelude` fails |
| historical guard samples | `d35e58a8` checked=0 stale=0 rc=0; `c8691d04` checked=24 stale=22 rc=1; `88a25070` / `22e9074c` / `019dc32f` / `1259a0b1` checked=33 stale=33 rc=1 |
| 22 of 24 stale on 2026-08-24 | `c8691d04` = 22/24 |
| `check_live_sha.py` unwired | not in `Makefile`; no test imports it |
| CLI `validate` on golden bundle | rc=0, `bundle.txt: valid; 32 records, 5 headers` |
| CLI `hash` | rc=0, `9917dd52302baa8f5ed277397ce494d7b45d7d8c22c48c5e995e098615f631e1` |
| CLI `canonicalize` first line | rc=0, `GHC-JVM-ADAPTER-BUNDLE-v0` |
| CLI `pretty` / `feature-inventory` / `diff` self | rc=0; pretty/inventory `bundle bundle.txt`; diff `no change` |
| negative magic | rc=2, names `NOT-THE-MAGIC` vs `GHC-JVM-ADAPTER-BUNDLE-v0` |
| golden bundle carries seven `stg` records | 7 tab-separated `stg\tC1…C7` lines |
| `bundle-run1.txt` carries none | 0 `stg` lines; `.build` sidecar still prints `NO_LEAK` |
| Goal 0002 AC-STATUS cites `9917dd52` | present |
| Goal 0002 "thirteen" AC10 rounds | 13 review directories (bare + 2–13) |
| cited SHAs exist | `cfa64022`, `27b91f17`, `510e8193`, `0b15e3df3`, `9611418d`, `cce7fdb9`, `1f8f90b8`, `7eff9726`, `58011cc7`, `f333eebd`, and the six guard-sample SHAs |
| `510e8193` parent is `0b15e3df` | `git log -1 510e8193^` |
| files containing `de900dd4` = 34 | grep over tracked provenance tests = 34 (only **21** of those are `LIVE_SHA` pins) |
| third-correction qualitative claim on `594d9b63` | the two named modules do not use it as `LIVE_SHA` of `optp_out_stable.py` |

### WRONG or leftover (beyond W1–W7)

| claim | true value / note |
|---|---|
| FINDING title and body still say **47** tracked tests fail | this worktree: **46** nonzero of 118 unnamed. Title was not updated when the archive count was. |
| "pinning NEW (594d9b63): 2 modules" (unretracted earlier paragraph) | **4** tracked provenance files contain `594d9b63`. The third correction retracts the "2 LIVE_SHA pins" reading but leaves the grep-count paragraph in place. |
| "Fixing the 34 pins" / "none of these 34 modules is named" | LIVE_SHA population is **33**. 34 is the grep hit-count for `de900dd4`, which mixes LIVE_SHA pins with other mentions. |
| "All 36 pins are stale" (second correction) | retracted by the third correction's 33; leftover text. |
| Makefile help text `(190 tests)` | not in the three documents; still **267** at this worktree / **269** on `master`. Noted only so it is not mistaken for confirmation. |

### Flake (FINDING third correction, 46-vs-47)

Named module
`test_optp_stage2_rts_unique_rsp_shadow_mkdir_race_070800Z`.

8 runs this session: **2 failures in 8** (runs 5 and 7), both
`test_base_unique_rsp_path_raises_under_concurrent_cleanup`. The 118-module
sweep saw it PASS, which is how a 46-count happens on a tree that can also
print 47.

**CONFIRMED flaky, same test.** The "3 in 8 / ~40%" figure is that earlier
sample; this sample is 2 in 8. Eight runs bound nothing about the other 117.
I did **not** re-run all 118 inside a `git archive` extraction, so the
archive-vs-clone split is UNVERIFIABLE here; the flake is enough to make
46 and 47 both expected outcomes of one measurement.

### UNVERIFIABLE (not run, or not a number I can cheaply close)

| claim | why |
|---|---|
| `make ready -> EXIT 0` | not run. Heavy (spikes). H8 is recorded open; sentinel 18 passed here *because* `patches/ghc/sentinel/build/` is present. A clean clone is a different machine. |
| "Ten rounds have run" | review-* directories present: 1–7 and 10 (eight dirs). Rounds 8 and 9 are cited in other evidence files. Directory count alone does not falsify "ten rounds". |
| CLI "all six registered" | those six *are* registered. A seventh, `fuzz`, is also registered. The goal deliverable lists six. Not a falsification of "the six exist". |
| "six samples across roughly 900 commits" | span `d35e58a8..1259a0b1` = **750**; `d35e58a8..0ad43a6e` = **768**. "Roughly 900" is high. I am not calling this WRONG as a rounded bound; the 675/75 error above is the one that is exact. |
| schema "GENERATED from live modules" | `test_schema` passed (4 tests). I did not re-diff the committed JSON against a fresh generate outside that test. |
| Goal 0002 AC10 "thirteen rounds" *content* | directory count 13 CONFIRMED; I did not re-read thirteen verdicts. |

## What this does not say

It does not say the four headline corrections were a bad idea. 204, 267,
TEN, and 33/33 are the right headline numbers *for `0ad43a6e`*.

It does say the correction was incomplete in the same way the original
error was: a total was updated without the nearby figures that have to
equal it (Reproduce comment, EVIDENCE 261, EVIDENCE rows, "six singletons"
vs 33).

Current `master` has already moved the four-suite total again (269). Any
fix of W1–W3 that lands after `f9639bee` must use 65/269, not 63/267, or
the same class of stale total will be back in the file.

## Commands (copyable)

12 modules + four suites: `python3 -m unittest <mod>` from each package
dir; `make adapter-tests` in the worktree.

```
PYTHONDONTWRITEBYTECODE=1 python3 \
  oracle/0003/evidence/2026-09-06-ungated-provenance-suites/check_live_sha.py .
# next line:
rc=$?
```

Do not name the status variable `status` in zsh; it is read-only.
)
