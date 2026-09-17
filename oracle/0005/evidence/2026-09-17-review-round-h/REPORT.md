<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0005 — review round H, pin `a8ff2f4f`

Freeze §5's further round. Round G (`c2e983b5`) returned no CRITICAL and no HIGH
over every acceptance criterion, and round F (`2cbfeedb`) was clean before it, so
G and F were the pair. Then `a8ff2f4f` — recording round G and disposing of its
four findings — changed `scripts/goal0005_classify.py` **and** `tests/goal0005/`,
two §5 source paths above G's pin. **Round H is that round, and with round G it
is now the pair.**

A fresh read-only agent with the adversarial-reviewer role and the validated task
file beside this report (`task.json`, `base_commit: a8ff2f4f`, key set identical
to rounds C through G).

**Verdict as reported: CRITICAL 0, HIGH 0, MEDIUM 2, LOW 0.** Both MEDIUMs are
defects the governor introduced in `a8ff2f4f` itself, and the governor reproduced
both by measurement before repairing them; their dispositions are in
`oracle/0005/AC-STATUS.md`, which is authoritative over this file.

**This round closed a gap every previous round left open**: it read
`jvm/rts/src` line by line — all 11 files, 1,690 lines — and found no CRITICAL
and no HIGH. `jvm/compiler/src` remains covered only by round D's reading.

**It also falsified a claim `a8ff2f4f` made for itself.** That commit asserted its
new `tests/goal0005/test_declared_floors.py` ended a four-round sequence of
hand-written errors in one docstring paragraph. It did not: the instrument
checked the table, while two of those four corrections had landed in the prose
and the headline beside it, both unchecked. Round G's own finding could be
restored verbatim in the prose with all six tests green. That is H-1, and the
governor reproduced it before repairing it.

**Provenance.** The harness blocked the agent's own write to its report path, so
it returned the report as text and the governor saved it verbatim on arrival.
The agent also stalled once mid-round, having armed a background watcher and
ended its turn with no live children — the hazard its own prompt named — and was
resumed by the governor; its suite and cleanup were unaffected. What follows is
its text unaltered.

**One correction the reviewer issued itself, after delivering the report.** Its
cleanup section below states that the main tree carried no tracked
modifications. That was true every time it measured, and when it removed its
worktree, but it ceased to be true afterwards: the governor staged the
dispositions of H-1 and H-2 — `MANIFEST.json`, `SHA256SUMS`, this file's
directory, `oracle/0005/AC-STATUS.md`, `scripts/goal0005_classify.py` and
`tests/goal0005/test_declared_floors.py`. **Those are the governor's, not the
reviewer's.** The reviewer re-checked and confirmed it had run no `git add` and
no commit, that `HEAD` never moved from `a8ff2f4f`, and that the newest reflog
entry remained the round G commit; the ten pre-existing untracked entries are
unchanged, 106 worktrees remain, and there is no round-h branch or stash. It
also declined to review those staged edits, on the ground that reviewing the
repairs to its own findings would not be an independent round — which is correct,
and is why round I is owed. This note is recorded here because an auditor who
sees seven modified files beside a read-only round's report should not have to
work out whose they were.

---

# Goal 0005 — review round H, pin `a8ff2f4f`

Freeze §5's further round, required because `a8ff2f4f` changed `scripts/goal0005_classify.py` **and** `tests/goal0005/`, two §5 source paths above round G's pin `c2e983b5`. Coverage: **every acceptance criterion, AC1–AC9**. `a8ff2f4f` is the only commit above G's pin.

**Verdict: 0 CRITICAL, 0 HIGH.** 2 MEDIUM.

Read-only throughout. Detached worktree at `/private/tmp/goal0005-round-h/wt`, since removed. No edit, commit, branch, stash, tag, push or agent. Preflight per the hard rule: `nix path-info --impure --offline .#ghc-jvm-frontend` printed `/nix/store/w70i03aim3y24xfm5zr4yywvfi2inab3-ghc-jvm-frontend-0.1` — already built. No GHC derivation built. One heavy job at a time.

## The claim this round exists to test

`a8ff2f4f` asserts that `tests/goal0005/test_declared_floors.py` **ends** a four-round sequence of hand-written errors in one docstring paragraph. **It does not.** It closes the *table* and leaves unchecked both the prose that interprets the table and the headline sentence three lines above it — and round G's own finding lives in the prose, while round D's lives in the headline. That is H-1.

Everything else about the instrument holds up: the measurement is right, the arithmetic is right, and the controls reproduce.

### The measurement, reproduced independently

From the committed `verdicts-after.json`, using the pin's own `within_category` over all same-category pairs at both levels:

```
within_category census: {'named': 240, 'primops': 118}
fallback per category: {'P04': 30, 'P05': 20, 'P06': 2, 'P09': 4, 'P10': 14, 'P11': 18, 'P12': 30}
same pairs: []
```

`now` summed over both levels equals the primop-fallback count exactly, because `same` is 0. The commit's argument is sound, and the assertion it leans on (`test_corpus_differential.py:187-189`) runs in the same gate.

Balanced-split arithmetic, row by row, with the split measured at each level:

```
cat     n split-O0     split-O1      now floor
P04     7 [6, 1]       [6, 1]         30    18
P05     5 [5]          [5]            20    20
P06     3 [2, 1]       [2, 1]          2     2
P09     4 [2, 2]       [2, 2]          4     4
P10     6 [4, 2]       [4, 2]         14    12
P11     7 [4, 3]       [4, 3]         18    18
P12     6 [6]          [6]            30    30
P01 9, P02 6, P03 7, P07 5, P08 4: split all 1s, now 0
```

All seven declared rows exact. P04 twelve above (`[6,1]` → 15/level → 30, against balanced `[4,3]` → 9/level → 18), P10 two above, P06/P09/P11 at floor, P05/P12 at floor on one value. The five categories with `now` 0 are correctly absent, so "the table names exactly the categories that have a nonzero `now`" holds.

### The record is trustworthy at this pin

- `named-components.json` reproduces **exactly** from `verdicts-after.json` plus each program's `CATEGORY` file.
- `verdict-digest.json` recomputes **exactly** from the same file with the pin's own `canonical()` (138 entries).
- Every `category` field matches its corpus `CATEGORY` file today (0 mismatches).
- All four classifier commits in the sequence are docstring-only, proved by `ast.dump` equality after removing the module docstring: `e8d30cc9`, `2cbfeedb`, `c2e983b5`, `a8ff2f4f` — all `docstring_only=True`.

## H-1 — MEDIUM — the instrument checks the table, not the prose; round G's own finding can be reintroduced verbatim and no gate fails

- **Criterion** AC1 / AC9; freeze §7.5, §2, §4.
- **Location** `tests/goal0005/test_declared_floors.py:58-61` (the `ROW` regex), `:125-142` (`disagreements`), its claim at `:13` ("so the fifth such error fails a gate") and its "Not covered" list at `:32-38`. The unchecked text is `scripts/goal0005_classify.py:80-98` (prose) and `:32-33` (headline).
- **Input** On a **copy**, edit the classifier docstring's prose to read "P04, P06, P09 and P11 sit exactly at their observed floors", "**P10 does not.**", and "**P04 cannot be moved at all**", leaving all seven table rows byte-identical.
- **Observable** All 6 tests pass. That sentence is G-1 restored — "P04 and P11 are at their observed floors" — the exact defect this commit says the instrument ends. The `verdict` column the test checks is one token at the end of each row; the paragraph below may contradict it freely.
- **Second reproduction, same gap** Perturbing the headline at `:32-33` from "118 pair-levels" to "119", and "(P04 30, P05 20" to "(P04 31, P05 21", also leaves all 6 green. That headline is the declared-bound figure **round D's finding 3 raised** — the first of the four corrections the commit enumerates. So the instrument covers the locus of neither correction 1 nor correction 4.
- **A third, uncovered copy** The same figures are restated in `oracle/0005/AC-STATUS.md`'s G-1 disposition row. No instrument reads it: `test_ac6_count.py` takes only the line starting `| 6 |`, and `tests/foundation/test_documented_suite_counts.py` never mentions goal0005. Three copies of these numbers exist; one is machine-checked.
- **Smallest check** Parse the verdict sentences as well as the rows — require the categories named in "sit exactly at their observed floors" to be exactly those with `now == floor` — and parse the `(P04 30, P05 20, …)` headline list as rows against the same measurement.
- **Reproduced** Yes, on a copy under `/private/tmp/goal0005-round-h/perturb`; the tracked file was never modified.
- **Grading** MEDIUM per §1 — an **undeclared instrument gap** in a record; no shipped result moves (I reproduced `same` 0, fallback 118, 240 separated, all vectors pairwise distinct). The "Not covered" list names the constructed floors, the cost question and `named-components.json` freshness; it does not name the prose or the headline, which is where two of the four corrections actually landed.

## H-2 — MEDIUM — `named-components.json` can go stale in its `category` field with no gate failing, and the declaration that the digest guards its freshness is false for that field

- **Criterion** AC1 / AC9; freeze §7.5, §2.
- **Location** `tests/goal0005/test_declared_floors.py:32-38` (the claim), `:95-122` (`measured()` groups by the record's own `category`), `:149-157` (the program-set guard).
- **Input** On a **copy**, change one P04 program's corpus `CATEGORY` file to `P07`, leaving `named-components.json` saying `P04`.
- **Observable** All 6 tests pass. `measured()` keeps grouping that program under P04, so every `split`, `now` and `floor` is measured against a grouping the corpus no longer has, and the declared table still matches it. The program-set guard compares **names only**; the `named_components` assertion picks its key list *from the stale category*, so it is self-consistent and structurally cannot catch this.
- **Why the declaration is false** The docstring says freshness "beyond its program set" is guarded by "the digest in `test_corpus_differential.py` … by failing whenever any feature vector moves". A program's category is **not in the feature vector** — `scripts/goal0005_classify.py:549-565` lists the vector's components, and the primary category comes from the corpus `CATEGORY` file — so a category move changes no vector and no digest. The two records are not tied to each other at all: `test_declared_floors.py` never reads `verdict-digest.json`, and `test_corpus_differential.py` never reads `named-components.json` (both greps: 0).
- **Weaker in the value dimension too** A moved component *does* fail the digest, but the failure names only `verdict-digest.json` and tells the author to update that file; nothing points at `named-components.json`, which then keeps the floor table green against superseded numbers.
- **Smallest check** In `test_corpus_differential.py`, where every vector is already computed, assert the named-component projection equals `named-components.json` (two lines); or have `test_declared_floors.py` read each category from its corpus `CATEGORY` file rather than from the record it is validating.
- **Reproduced** Yes, on a copy.
- **Grading** MEDIUM per §1 — an instrument gap that is not merely undeclared but **mis-declared**. No shipped result is wrong today.

## The other repairs, checked against the artifact

**G-2 — complete, and moves no number.** Freeze §5 parses to 18 paths, nine bare. `SCRIPTS` routes the six scripts to `scripts/` and leaves `Makefile`, `flake.nix`, `flake.lock` bare. Every one of the 18 has ≥1 commit (`Makefile` 130, `flake.nix` 25, `docs/spec/` 12, `flake.lock` 1, `procgroup.py` 1), so `test_every_path_it_counts_over_has_existed` passes and would have failed on the old routing. Counts with the corrected list:

```
c1092769..6cceccc9 : 12     c1092769..2cbfeedb : 16
c1092769..554ce346 : 13     c1092769..c2e983b5 : 17
c1092769..f0b8965d : 14     c1092769..a8ff2f4f : 18
c1092769..e8d30cc9 : 15
```

The row's headline 15 and controls 12/13/14 all reproduce, unchanged by the repair. The commit's "130" and "eleven of them since activation" both reproduce (`c25ab89c..a8ff2f4f -- Makefile` gives 11).

**G-3 — verified.** `test_corpus_differential.py`'s executable lines are unchanged in `a8ff2f4f`: two hunks, 14 lines, both wholly inside the module docstring.

**G-4 — sound.** P12's inline argument is a genuine proof from the predicate (`categories()` admits P12 only when `len(modules_used) >= 2`; `bucket` returns `many` above one). P05's is now correctly labelled a measurement. The wording claims only what it can support.

## Verified by running

| Run | Criterion | Result |
|---|---|---|
| `make goal0005-tests`, 38 suites | AC1–AC5, AC7, AC8, §7.1–§7.5, §12 | **180 tests, OK, 776.7 s**, 0 FAIL/ERROR/Traceback |
| `make validate` | integrity | rc 0, 23 goals, **8,929 files** |
| `test_declared_floors.py` + 6 perturbations | §7.5, §2, §4 | 6/6; 4 controls reproduce; 2 gaps found (H-1, H-2) |
| `test_ac6_count.py` | AC6 / §5 | 7/7, counts reproduced at 7 pins |
| independent 69×2 census from `verdicts-after.json` | §7.5 | `same` 0, fallback 118, separated 240 |

180 tests = round G's 173 + 6 new declared-floors + 1 new AC6 control, matching my independent AST census of 38 suites / 180 methods exactly, so the count-drift class (B2-6, D-6) does not recur. 8,929 files = round G's 8,925 + the four files `a8ff2f4f` adds. The only "skip" string in the log is a test *name*. Six lines printed after `OK` are `goal0005_expected.py:170` output from `test_expected`'s synthetic temp corpus (programs named `P1`/`N1`, not the real `P01…`) — benign.

Corpus census: 69 positive (P01 9, P02 6, P03 7, P04 7, P05 5, P06 3, P07 5, P08 4, P09 4, P10 6, P11 7, P12 6), 37 negative (N01 4, N02 4, N03 3, N04 3, N05 7, N06 3, N07 2, N08 3, N09 2, N10 4, N11 2). Every §7.2/§7.3 minimum met, and `test_counted_corpus` confirms each is met by **counted** programs alone. P11 carries exactly the two unboxed-sum sources §7.2 requires. All nine files `a8ff2f4f` touches hash-match `SHA256SUMS` and appear in `MANIFEST.json`.

## `jvm/rts/src`, read line by line — coverage newly closed

**No round D, E, F or G read this; I did.** All 11 files, 1,690 lines (`Abi`, `Code`, `Con`, `Dispatcher`, `Fiber`, `Info`, `Json`, `Linker`, `Loader`, `Main`, `Stop`). **No CRITICAL or HIGH.** Sound on the points the reviewer role names:

- `Dispatcher.run` is a flat loop; `ENTER`, `BLOCK`, `RAISE`, `FOREIGN`, `TRACE` fall to `default` and fault — fail-closed (INV-STACK-004).
- `Fiber.liveExtentViolation` scans registers from `i.refArgs` and stack slots `rsp`→`rhw`, then lowers `rhw` (the F7 cost fix); every push raises `rhw` past what it writes, so no slot is skipped. `popR`/`takeR` null the slot they read, so live extent is maintained, not merely asserted.
- `Main` converts `StackOverflowError` into a typed fault naming ADR 0012, exit 4 — host overflow is not Haskell overflow (INV-STACK-005).
- `Loader.check` rejects any `<clinit>` before defining a class (INV-RTS-003: no CAF evaluation in class initialisation), verifies via the Class-File API, allowlists pool references, and `findClass` always throws so nothing is defined on demand.
- `Linker` completes every check in `plan()` before `instance()` constructs anything, so a refused program never runs a generated constructor; the static-constructor chain uses an explicit stack (periodic H1).
- `Json` accepts only canonical JSON and bounds manifest nesting at 128 (the N09 fix); `Con` fields are final and `ConN` clones its arrays.

## Notes, not findings

- `floor` is computed from the `-O0` split and doubled — sound only while both levels have the same value count, which I measured to hold for all 12 categories, but which is not asserted.
- `MINIMUM_ROWS = 7` turns a legitimate improvement (a category rebalanced to zero collisions, row removed) into "the table moved", pressuring a future author to keep a stale row.
- `test_declared_floors.py` has no notion of `"same"`; it is sound only because `test_corpus_differential.py` asserts `same == 0` in the same gate.
- The AC6 row still says **15** over `c1092769..e8d30cc9`; at this pin the count is **18**. Pin-qualified, so true as written, and currency is declared out of scope — but that is the sixth round running in which a reader must re-derive it.
- Goal 0005 suite/test counts in `AC-STATUS.md` are all pin-qualified, so today's 38/180 contradicts nothing. D-6 already declares that no instrument covers that class.

## What I did not cover

- **`make check` as a whole.** Not run: `tests/e2e/`, `backend-tests`, `foundation-tests`, `adapter-tests`, `jstg2-tests`, `source-verify`, the provenance targets, `d9c-attribution-probe-check` (known 25% flake, not my finding).
- **AC6 at §10's full strength.** I ran **no** determinism builds. I did establish by measurement that `e8d30cc9..a8ff2f4f` changes only oracle records, `scripts/goal0005_classify.py` (docstring-only, proved by `ast.dump`) and `tests/goal0005/` — no corpus, expected output, `frontend/`, `jvm/`, `jstg2/`, `Makefile`, `flake*`, `profiles/`, `schemas/` or `docs/spec/` change — so no build digest can have moved since round E's 3 clones × 212 builds at `e8d30cc9`. **The owed rerun at the completion pin remains open; I did not discharge it.**
- **§12 clause 2**, the whole-corpus `make goal0005-bundles` (138 bundles); I ran `test_bundle`'s 6 tests inside the suite.
- **The probe6 construction** behind P04's constructed 10 and P11's 6 — the gap F-3 declared and this commit keeps declared.
- **`jvm/compiler/src` line by line** — round D's reading, not repeated.
- **Native re-runs**; stderr not compared; one host, one JDK, one frontend build; macOS only.

## What I relied on rounds F and G for

- **Round G** (`c2e983b5`): its enumeration of `c2e983b5`'s 13-insertion/0-deletion test change. I re-derived the digest, the floor measurement and the AC6 counts at my own pin.
- **Round F** (`2cbfeedb`): the 84-build determinism subset and the first execution of 13 suites. I re-ran the whole Goal 0005 suite at my own pin.
- **Round E** (`e8d30cc9`): AC6 at full strength (3 clones × 212 builds) and §12 clause 2 (138/138 bundles) — not re-run by F, G or me.
- **Round D** (`554ce346`): the line-by-line reading of the compiler proper.
- The union of round G's coverage (AC1–AC9) and mine (AC1–AC9) names every acceptance criterion, as §5's last paragraph requires of the pair.

## Cleanup

Worktree removed (`remove_rc=0`); **106 worktrees left behind**, the pre-launch baseline, with no round-h entry. No other worktree pruned. Main tree at `a8ff2f4f`, no tracked modifications, the same 10 pre-existing untracked entries, 0 stashes, no round-h branch.

## Verdict

**CRITICAL 0, HIGH 0**, bounded by the coverage above: every acceptance criterion, AC1 through AC9, at `a8ff2f4f`. **2 MEDIUM** (H-1, H-2), 0 LOW. Neither restarts freeze §5 clause 1.

Two cautions for the governor, not verdicts. First, both MEDIUMs sit in `tests/goal0005/`, which §5 names, so **repairing either commissions yet another round** — both are candidates to declare rather than repair if the aim is to close the pair at this pin. Second, H-1 means the four-round sequence is *not* ended as the commit claims: the instrument covers the table, while two of the four corrections landed in the prose and headline beside it, which remain hand-written and unchecked.
