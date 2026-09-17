<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0005 — review round F, pin `2cbfeedb`

Freeze §5's **further** round. Rounds D (`554ce346`) and E (`e8d30cc9`) each
returned no CRITICAL and no HIGH, and their stated coverage unions to every
acceptance criterion, so clause 1 was met by that pair. Then `2cbfeedb`, which
records round E and corrects the four records it found wrong, changed
`scripts/goal0005_classify.py` — a §5 source path above E's pin. §5's last
paragraph: "A source commit after B's pin needs one more round that covers it
against every acceptance criterion; that round and B are then the pair." Round
F's coverage is therefore **AC1 through AC9**, and F and E are now the pair.

A fresh read-only agent with the adversarial-reviewer role and the validated
task file beside this report (`task.json`, `base_commit: 2cbfeedb`, key set
identical to rounds C, D and E). It reported making no edit, commit, branch,
stash, tag, push or agent, and removing its worktree; the governor verified that
independently — the worktree is deregistered and its `wt/` gone, the worktree
count is back to its pre-launch 106, no `agent/grok/goal0005-round-f` branch
exists, and there are no stashes.

**Verdict as reported: CRITICAL 0, HIGH 0, MEDIUM 1, LOW 2**, bounded by the
coverage stated below. All three findings are the governor's own and lie in
records or in a declared bound, not in the artifact; none restarts clause 1.
Their dispositions are in `oracle/0005/AC-STATUS.md`, which is authoritative
over this file.

**Provenance.** The harness refused the agent's own write to its report path, so
it returned the report as text in its final message and the governor saved it
verbatim on arrival — the practice round E adopted after round D's report had to
be recovered from a session transcript. What follows is that text unaltered.

---

# Goal 0005 — review round F, pin `2cbfeedb`

Freeze §5's further round, required because `2cbfeedb` changed `scripts/goal0005_classify.py`, a §5 source path above round E's pin. Coverage: **every acceptance criterion, AC1–AC9**, by execution.

**Verdict: 0 CRITICAL, 0 HIGH.** 1 MEDIUM, 2 LOW.

Read-only. Detached worktree at `/private/tmp/goal0005-round-f/wt`, removed. No edit, commit, branch, stash, tag, push or agent. Main tree verified at `2cbfeedb` with the same 10 pre-existing untracked entries, 0 stashes, no `goal0005-round-f` branch, my worktree deregistered and the other 106 untouched. No stray process.

## The central claim, verified rather than accepted

`2cbfeedb`'s classifier edit is **documentation-only, 0 executable lines**. Proved three independent ways, not read off the diff:

- `git diff -U0` gives one hunk, parent lines 36–43 → pin lines 36–60; the pin's module docstring spans lines 3–61, so the hunk lies wholly inside it.
- Parsing both files and removing **only the module docstring** (every function and class docstring kept) gives byte-identical `ast.dump`. Every later top-level statement is shifted by exactly +17 lines — one offset, no exceptions.
- Recompiling both with the module docstring stripped gives an equal `marshal.dumps` SHA-256 (`320bee03629a4250`). `NAMED_COMPONENTS`, `bucket` and `within_category` are identical by source and by value.

So no program's verdict can move, and that is a theorem here, not an assertion. (An early check of mine reported three functions with "differing bytecode"; that was a repr artefact — memory addresses inside nested code objects — and I chased it down rather than leave it.)

## Verified by running

Preflight per the hard rule: `nix build --dry-run --impure --offline .#ghc-jvm-frontend` **alone** printed nothing; the dev-shell dry-run listed only its own `ghc-jvm.drv` stub. No GHC derivation built. One heavy job at a time, each under a wall-clock timeout.

| Run | Criterion | Result |
|---|---|---|
| `make goal0005-tests` — all 35 suites | AC1–AC5, AC7, AC8, §7.1–§7.5, §12 | **167 tests, OK, 377.6 s** |
| `make validate` | integrity manifest | passed, 8,817 files |
| `goal0005_determinism.py subset --builds 3` | **AC6** §10 | 84 builds, `differences: {}` |
| independent 69×2 classifier sweep | §7.5 / D-3 / E-3 | `same` 0, fallback 118, separated 240 |

Zero `FAIL`, `ERROR` or `Traceback` lines. Nothing skipped — the single "skip" string in the log is a test *name* (`test_a_clean_corpus_is_written_and_negatives_are_skipped`).

**AC1.** All 69 positive programs built through the pinned frontend, emitted JSTG the validator accepted, linked, ran, and printed output byte-identical to the 138 frozen outputs at `-O0` and `-O1`; each also exited 0 under `-Xverify:all`; primary category confirmed at both levels, feature vectors pairwise distinct, audit clean. **AC2** all 37 negative cases (selector verified: 37 directories whose `CATEGORY` starts with `N`). **AC3** stack, local loops, static chain. **AC4** allocation scan. **AC5** P12 through AC1 plus `test_r2_counted`, `test_interface_hashes`, `test_stale_{interface,constructor,document}`. **AC7** `test_audit` and the audit inside the runner. **AC8** `test_sandbox` (17), `test_sandbox_reach` (7), `test_sandbox_cleanup`, `test_deep_manifest`, `test_build_env`. **§12** `test_bundle` (6).

**AC6, independently at the pin.** 14 programs × 3 builds × 2 levels = 84 builds, varying working directory, module rotation and reversal, `TMPDIR`, `PYTHONHASHSEED`, `LC_ALL`, `TZ`, umask and `-dinitial-unique`/`-dunique-increment`. `differences: {}`. I did not take that at face value: 64 s for 84 builds looked too fast, so I read `subset-records.json` — 28 keys (14 programs × 2 levels), each a list of 3 builds, each build carrying real SHA-256 digests of the JSTG document, the class, the link manifest and `program.jar`. The run is genuine. Three builds is a **count**, not a rate bound (§3), and weaker than §10's 20.

**The independent sweep.** 69 programs exported afresh at both levels straight from the frontend and classified outside the runner: `same` **0**, fallback **118** — P04 30, P05 20, P06 2, P09 4, P10 14, P11 18, P12 30 — separated **240**, all 69 primary categories hold at both levels, **0** well-formedness errors. Every figure `2cbfeedb` states reproduces exactly.

## The four record corrections, checked against the artifact

| Correction | Checked how | Result |
|---|---|---|
| AC6: **15** source commits `c1092769..e8d30cc9` | recounted over §5's 18-path list | **15** ✓, controls **12** at `6cceccc9`, **13** at `554ce346`, **14** at `f0b8965d` ✓ |
| AC6: **106** programs, **212** builds per clone | `git ls-tree -d` at five pins | 98 / 102 / 106 / 106 / 106 ✓; 106 × 2 = 212 ✓ |
| AC9 row agrees with AC6 on 15 | read both rows | agree ✓, and AC9 states this commit is itself a source commit ✓ |
| D-3 floors from observed values | my own sweep | **all five table rows exact** ✓ |

D-3 row by row, mine against the docstring (`:44-48`): P05 N=5, one reachable value, 20, floor 20 — at floor; P12 N=6, one value, 30, floor 30; P06 N=3, `{1×2, many×1}`, 2, floor 2; P09 N=4, `{1×2, many×2}`, 4, floor 4; P10 N=6, `{1×4, many×2}`, 14, floor 12 — **two above**. Both copies of the claim (the docstring and AC-STATUS's D-3 row) agree with each other and with measurement.

## Findings

### F-1 — MEDIUM — the E-4 disposition says the commit carries a record it does not carry

- **Criterion** AC9; freeze §7.5, §5 clause 2.
- **Location** `oracle/0005/AC-STATUS.md:149` at `2cbfeedb`.
- **State** Freeze §7.5 (`docs/testing/GOAL-0005-FREEZE.md:236-238`): "Any other classifier change records, **in its commit**, the verdicts before and after on every committed program at both levels." The E-4 disposition says: "closed in this commit, which **carries the record the rule asks for** rather than an argument in its place."
- **Observable** It does not. `2cbfeedb` changes six files: `MANIFEST.json`, `SHA256SUMS`, `oracle/0005/AC-STATUS.md`, the classifier, and the two files of `oracle/0005/evidence/2026-09-16-review-round-e/` — which are `REPORT.md` and `task.json` and nothing else. The report's entire record of the sweep is one sentence: "my sweep confirms all 69 primary categories at both levels and reproduces the fallback analysis unchanged." No per-program verdict, no before-side. The repository holds the precedent for what the rule's record looks like — `oracle/0005/evidence/2026-09-15-classifier-round-a/verdicts-before.json` and `verdicts-after.json`, 68 entries each with `levels`, `categories_at_both_levels` and `r2_at_both_levels` — so the shape is established and was not produced. Round E's sweep is also one-sided: it ran one classifier, so it is an "after", and the "before" is still the diff argument E-4 said the rule does not accept. Second consecutive classifier commit without the record.
- **Smallest check** A test asserting that a commit touching `scripts/goal0005_classify.py` adds a verdicts file under `oracle/0005/evidence/`; or, as E-4's own declared clause proposes, have the classifier's test emit the 69×2 verdict digest so such a commit cites one line.
- **Reproduced** by reading the tree and listing the evidence directory. I then produced the missing artefact myself in about six minutes: 69 programs × both levels, all primary categories holding, 0 well-formedness errors.
- **Grading** MEDIUM per freeze §1 — a defect in a record that does not make a shipped result wrong. No shipped result moves: I proved the code identical and re-derived the verdicts. Read as a recurrence of E-4 it would be LOW; either way it does not restart §5 clause 1.

### F-2 — LOW — the AC6 source-commit count is stale at its own commit for the fifth round running

- **Criterion** AC6; freeze §5. **Location** `oracle/0005/AC-STATUS.md:22`.
- **State** "**15** source commits post-date the records, measured over freeze §5's source-path list at `c1092769..e8d30cc9`".
- **Observable** At this commit it is **16**: `2cbfeedb` itself changes `scripts/goal0005_classify.py`, which §5 names. The reader who wants the number at HEAD must re-derive it, five rounds after the first time (B2-5 11, C-4 12, D-5 13, E-1 14, this 15).
- **Reproduced** Over §5's path list: `..6cceccc9` 12, `..554ce346` 13, `..f0b8965d` 14, `..4fa3216a` 14, `..e8d30cc9` **15**, `..2cbfeedb` **16**.
- **Why only LOW** Unlike E-1, the row names its measurement pin, and the AC9 row (`:25`) states that this commit is itself a source commit. The two rows do not contradict each other — which was E-1's actual defect. This is staleness, not a falsified reason.
- **Smallest check** The one E-1 proposed and that was not built: a test comparing the row's number with `git log` over §5's path list at HEAD. Five rounds have found this by hand; no instrument covers it.

### F-3 — LOW — the corrected declared bound proves P12's "forced" inline but not P05's, and mixes observed with constructed reachability in one table

- **Criterion** AC1/§7.5; freeze §2. **Location** `scripts/goal0005_classify.py:38-57`.
- **State** The paragraph defines the floor over "the values its named component **actually reaches**" (`:39-40`), tabulates **observed** values (`:44-48`), then at `:50-53` turns two observations into an unreachability claim: P05 and P12 are "forced … every same-category pair collides **however the corpus is written**". For P12 the reason is inline and sound — a P12 program spans two or more modules and `modules` buckets to `many` above one; I confirmed all six P12 programs carry three or more `.hs` files. For P05 no reason is given inline; the supporting probe lives only in AC-STATUS's D-3 row, which the docstring does cite at `:59-60`. Then `:55-57` states P04 (30 → 10) and P11 (18 → 6) as narrowable — floors that need **constructed** reachability, not the observed reachability the table uses.
- **Observable** Over observed values alone, P04's floor is **18**, not 10, and P11 is **at** its observed floor of 18, not 18 → 6. Both record figures rest entirely on the probe6 construction (three `alt_types` sets for P04, four combinations for P11), which I did not reproduce. The sentence does say "after their reachable values were measured by construction", so it is flagged — but the table is unmarked, and a reader applying the table's rule to P04 and P11 gets different numbers.
- **Why it matters** A weakened instance of exactly the shape E-3 corrected: an unreachability claim resting on an observation. E-3 removed it for P10; for P05 the inline support is still an observation.
- **Smallest check** Mark each floor in the table as observed or constructed, and give P05's constructed argument inline as P12's is given.
- **Found by reading**; the observed-value floors are reproduced by my sweep. **LOW** — clarity in a declared bound. `same` is 0, vectors stay pairwise distinct, no criterion moves.

## Does a sweep cited from the previous round satisfy §7.5's "in its commit"?

**No, on three grounds.** (1) The rule says "in its commit", and the governor's own precedent artefact shows how that was read the first time the rule bound. (2) Round E's sweep is one-sided — one classifier run, an "after" — so the "before" is still the diff argument E-4 rejected. (3) The cited artefact contains no verdicts, only a sentence asserting them, so even as a citation it points at nothing checkable.

**But the substance is not in doubt.** The code is provably identical and I re-derived all 69 verdicts at both levels independently. The rule is unmet in form while its purpose is met in fact. That is why this is MEDIUM, not HIGH.

## Clean checks, recorded so they are not re-run

- **§7.4 order at HEAD.** `test_order.py` 7/7 with HEAD = `2cbfeedb`. This matters: C-1 showed the pre-commit gate cannot observe the commit it gates, so `2cbfeedb`'s own trailer had never been tested. Its `Goal-0005-Category: none (…)` with a reason is what §7.4 permits, and the order predicate accepts it. **The C-1 class does not recur.**
- **Integrity.** `make validate` passed — `MANIFEST.json` and `SHA256SUMS` correctly cover the two new evidence files.
- **§7.2/§7.3 counts.** 69 positive, 37 negative; counted 68 and 35; every category at or above its minimum with counted programs alone (counted N10 is 2, exactly its minimum; counted P10 is 5). P11 has exactly the 2 unboxed-sum sources §7.2 requires.
- **D-1's repair holds.** 138 expected `.out` files, exactly **69** distinct contents, each appearing exactly twice — a program's own `-O0`/`-O1` pair. No two programs share an output.
- **The count-drift class (B2-6, D-6) does not recur.** Counting test methods by AST: `test_sandbox.py` 17 ✓, `test_sandbox_reach.py` 7 ✓, `test_bundle.py` 6 ✓. The 35 suites sum to exactly the 167 tests the run reported.
- **A coverage gap in the D+E pair, now closed.** Neither round ran 13 of the 35 Goal 0005 suites — among them `test_state_and_extent` and `test_live_extent_scan` (freeze §11, F7), `test_expected`, `test_negative_tooling`, `test_round_a_instruments`, `test_register_capacity`, `test_driver_run_paths`, `test_frontend_options`, `test_polymorphic_result`, `test_reader_interface_order`, `test_deep_document_named`, `test_continuation_capacity`, `test_stale_constructor`. I ran all 35. The pair's claim is about criteria, not suites, so this is not a finding — but F7's instrument had not been executed by either round of the pair.

## What I did not cover

- **`make check` as a whole.** I ran `make validate` and `make goal0005-tests` only. Not run: `tests/e2e/`, `backend-tests`, `foundation-tests`, `adapter-tests`, `jstg2-tests`, `source-verify`, the provenance targets. A red `d9c-attribution-probe-check` is a known defect, not a finding of mine.
- **AC6 at §10's full strength.** My `subset` used 3 builds per level, not 20, and I did **not** run `whole` (3 fresh clones × 212 builds). For that I rely on round E at `e8d30cc9`; the executable tree at `2cbfeedb` is identical to it, so no build digest can move. Separately, AC6's *records* in `oracle/0005/evidence/2026-09-15-determinism/` remain stale by 16 source commits and by `6509ac68`'s document-format change. **The rerun AC6 owes is still open**; my 84 builds do not discharge it.
- **§12 clause 2.** The whole-corpus `make goal0005-bundles` (138 bundles) — round E's 138/138. I ran `test_bundle`'s 6 tests including the planted-mismatch replay.
- **The compiler and RTS sources line by line.** Round D read `Admission.java`, `Codegen.java`, `Primops.java`, `LocalFunctions.java`, `Reader.java`, `Main.java`; I did not repeat it, and neither round nor I read `jvm/rts/src`.
- **The probe6 construction** behind P04's floor of 10 and P11's floor of 6 (see F-3).
- **Native re-runs** — the expected outputs were captured once by `goal0005_expected.py`; I compared against them. **Standard error**, which the runner declares it does not compare. One host, one JDK, one frontend build, macOS only; the sandbox's declared bounds stand.

## What I relied on rounds D and E for

- **Round D**: the line-by-line reading of the compiler proper. Its AC1/AC2 execution at `554ce346` I did **not** rely on — I re-ran both at this pin, which matters because the positive corpus changed after D's pin (`2ea49f62`, `58c55358`, `02842bb9`, `ff45d107`) and round E states it did not re-run the differential corpus. **No round had executed AC1 above those corpus edits until this one.**
- **Round E**: AC6's full-strength `whole` measurement (3 clones × 212 builds) and §12 clause 2 (138/138 bundles) at `e8d30cc9`; and the "before" side of the §7.5 verdict record for `e8d30cc9`.

## Note for the governor on the regress

§5's last paragraph triggers again for any disposition commit touching a §5 source path. F-1 can be closed by adding a verdicts file under `oracle/0005/evidence/`, which §5 does **not** name — no new round. F-3 is in `scripts/goal0005_classify.py`'s docstring, which §5 **does** name — closing it restarts the requirement. If the aim is to close the pair at this pin, F-3 is the one to declare rather than edit.

## Verdict

**CRITICAL 0, HIGH 0**, bounded by the coverage above: every acceptance criterion AC1–AC9, by execution, at `2cbfeedb`. 1 MEDIUM, 2 LOW, none of which restarts freeze §5 clause 1.
