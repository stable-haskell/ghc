<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0005 — review round D, pin `554ce346`

Freeze §5's first round of a **new** consecutive pair. Round C reported a HIGH
(C-1, the governor's own `Goal-0005-Category:` trailer), which restarted clause
1: rounds A3 and B2 no longer stand as the clean pair, and the count begins
again here.

Coverage: **the corpus and the lowering path** — AC1, AC2, AC5, AC7 and
§7.1–§7.5 **by execution**, plus the first line-by-line reading of the compiler
proper (`Admission.java`, `Codegen.java`, `Primops.java`, `LocalFunctions.java`,
`Reader.java`, `Main.java`) in this goal. Round C could run no build, so it left
AC1's core claim unverified; closing that gap was this round's purpose. It
deliberately does **not** cover AC3, AC4, AC6, AC8 or §12 — round B2's coverage
— so the second round of the pair must name those.

A fresh read-only agent with the adversarial-reviewer role and the validated
task file beside this report (`task.json`, `base_commit: 554ce346`, key set
identical to round C's). It reported making no edit, commit, stash, push or
branch, spawning no agents, removing its worktree, and leaving the main tree
unchanged: "all measurements are complete, the worktree is removed, and the main
tree is verified unchanged (same 10 pre-existing untracked entries, HEAD still
`554ce346`, no branch, commit or stash by me)."

**Verdict as reported: CRITICAL 0, HIGH 0, MEDIUM 4, LOW 3**, bounded by the
coverage stated below. This is the first clean round of the new pair. One
further round, carrying round B2's coverage and also clean, is owed before AC9
can be satisfied — and each source commit made to dispose of these findings
restarts clause 1 again, so the pair must close above the last of them.

**Provenance, disclosed.** The round prompt made the reviewer's final message
the report, so the task file's `report_path` was never written, as in round C.
Unlike round C, this file was **not** recorded at the time: the report survived
only in the session transcript and was recovered from it verbatim (record 17514
of `8f96e9a9-ca25-4bda-a1c3-ed25b1b63841.jsonl`, task-id `a117b9fdc30ebc4d8`,
9,741 characters). Everything below the next heading is that message unaltered,
from its second line — its own title has been merged with this file's. No
finding, severity, count or caveat was edited or summarised. The governor's
dispositions are recorded in `oracle/0005/AC-STATUS.md`, which is authoritative
over this file; a finding is not closed by appearing here.

## The reviewer's report, as returned

Read-only adversarial review, run_id `goal0005-round-d`, detached worktree at `554ce346`, range `c25ab89c..554ce346` (46 commits), with every source commit since round C's pin `6cceccc9` read line by line.

**Verdict: 0 CRITICAL, 0 HIGH**, bounded by the coverage below. 4 MEDIUM, 3 LOW.

## Verified by running, not by reading

Preflight per the hard rule: `nix build --dry-run --impure --offline .#ghc-jvm-frontend` printed **nothing**; the dev-shell dry-run listed only its own `ghc-jvm.drv` stub. No GHC derivation was built. One detached job, then a second; zero `FAIL`/`ERROR`/`Traceback` lines.

| Suite | Result | Wall |
|---|---|---|
| `test_corpus_differential.py` (**AC1**, AC5, §7.1, §7.5, AC7) | 2/2 ok | 296.5 s |
| `test_corpus_negative.py` (**AC2**) | 1/1 ok | 72.5 s |
| `test_negative_leftovers.py` (AC2) | 2/2 ok | 8.8 s |
| `test_counted_corpus.py` (§7.2, §7.3) | 3/3 ok | 101.1 s |
| `test_order.py` (§7.4) | 7/7 ok | 37.6 s |
| `test_r2_counted.py` (AC5/R2) | 2/2 ok | 1.9 s |
| `test_classify.py` (§7.1, §7.5, §7.6, §9) | 19/19 ok | 7.0 s |
| `test_audit.py` (**AC7**) | 3/3 ok | 2.7 s |

**AC1 is verified for the first time in this goal.** All 69 positive programs built through the pinned frontend, emitted JSTG the validator accepted, linked, ran, and printed output byte-identical to the 138 frozen outputs at `-O0` and `-O1`; each also exited 0 under `-Xverify:all`; the classifier confirmed every primary category at both levels with no well-formedness error and pairwise-distinct feature vectors; the audit found no unrefused out-of-scope form. **AC2 verified**: 33/33 negative cases refused at the phase, status and diagnostic `EXPECT` names, at both levels, no partial artifact.

A second job re-derived classifier verdicts for all 69 programs from fresh frontend exports, independently of the runner: well-formedness errors **none**; primary category holds at both levels for **all 69**; R2 at both levels = **P12R2Pick, P12R2Result, P12R2Shape**; all 7 P11 programs have ≥1 multi-value return at both levels, and the two unboxed-sum sources (P11SumTwo, P11SumThree) show `many` at both.

## Findings

**D-1 — MEDIUM — the differential runner's control cannot fail, and the property it claims is false.** AC1; freeze §2, §4. `tests/goal0005/test_corpus_differential.py:20-21` and `:165-168` claim "a JAR that printed another program's output would fail the comparison." But `oracle/0005/expected/P04DoubleLitCase-O{0,1}.out` and `P04FloatLitCase-O{0,1}.out` are **byte-identical** — all four sha256 `0680e763…f13e`, content `343333211` — and are in the same category. For that pair the claim is false at both levels. The control asserts only `len(outputs) &gt; 1` over 69 programs, so 68 distinct values satisfy it; it cannot fail for any non-degenerate corpus. The pair for which it is weakest is exactly the pair frozen (`ad843fe5`) to close inherited finding A6. Smallest check: `assertEqual(len(outputs), len(positives()))` — fails today naming the pair. Reproduced by `shasum`/`cmp`.

**D-2 — MEDIUM — freeze §6 says four named forms are exercised as negative cases; none is in the corpus.** AC2/AC7; freeze §6 (`docs/testing/GOAL-0005-FREEZE.md:87-90`), §2. The freeze states those forms "are exercised as negative cases (§7.3)", naming `raise#`, `catch#`, `fork#`, `mkWeak#`, `atomically#`. N05's three cases are `getMaskingState#`, `newMutVar#`, `raise#`. Reproduced: `grep -rl` over every corpus `.hs` for `catch`, `fork`, `Weak`, `atomically`, `STM`, `MVar`, `throw`, `mask` → **zero files** for every pattern; no `EXPECT` diagnostic mentions them. §7.3's N05 minimum of 3 is met, so no count breaks — the coverage claim is what is wrong, and no "not covered" list declares it.

**D-3 — MEDIUM — `within_category` applies the primop fallback in every category; freeze §7.5 grants it only where a predicate names primops.** AC1; freeze §7.5 (`:228-233`), §2. `scripts/goal0005_classify.py:537-546` returns `"primops"` whenever primop sets differ, for all twelve categories; only P01 and P02 have `NAMED_COMPONENTS == ("primops",)`. `tests/goal0005/test_classify.py:184-186` pins the broad reading for P05. Measured over the whole corpus at both levels: **126 pair-levels** are accepted *only* by the fallback in categories whose predicate does not name primops — P04 30, P05 20, P06 2, P07 4, P08 2, P09 6, P10 14, P11 18, P12 30. In **P05, P06, P08, P09 and P12 every** same-category pair is in that set: not one pair in those five categories differs in a component its own predicate names, at either level. Severity is bounded at MEDIUM because no outcome moves — full feature vectors remain pairwise distinct and no pair is `"same"`. Smallest check: restrict the fallback to `NAMED_COMPONENTS[category] == ("primops",)` and re-run the sweep.

**D-4 — MEDIUM — the round C repair claims its new test pins the `process-table` rule; it makes no process-table observation.** AC8; freeze §2, §4 — introduced by the commit under review. `tests/goal0005/test_sandbox_reach.py:154-162`: "so a later narrowing of the `root`, `coreservices` or **`process-table`** rules fails here first" (module docstring `:36-39` says it "pins both"). The body runs only `/bin/ls /`, `/bin/cat …SystemVersion.plist`, `/bin/ls $HOME`. Reproduced by re-running those three calls with `omit={'process-table'}`: the `kern.proc` deny is absent from the profile, yet `ls /` → status 0, 18 lines; `cat plist` → status 0, `ProductVersion` present; `ls $HOME` → status 1 — **all three assertions hold identically**. This is the very gap round C's finding 3 identified (a JDK-API test is not a measurement of the profile), reported as closed for that rule. Dropping the rule is still caught by `test_the_process_table_is_denied`, so no shipped result is affected; only the new test's stated scope is wrong.

**D-5 — LOW — the AC6 row's source-commit count omits its own commit, for the third time.** `oracle/0005/AC-STATUS.md:22` says "**12** source commits post-date the records … that count omitted its own commit." `554ce346` is itself a source commit under freeze §5 (it changes `scripts/jvm_sandbox.py` and `tests/goal0005/`), so at this pin it is **13**. Reproduced: `git log` over freeze §5's source paths, `c1092769..554ce346` → 13; `..6cceccc9` → 12. Same off-by-one as B2-5 (11) and C-4 (12). Graded LOW, as the governor graded C-4 for the identical claim.

**D-6 — LOW — the AC8 row states a test count this commit made stale.** `oracle/0005/AC-STATUS.md:24` says `test_sandbox_reach.py` "(**6 tests**)"; it has **7**, the 7th added by this commit. Same class as B2-6, graded LOW. A historical reading of the clause is available ("the commit that adds…"), but the verb is present tense and the row is the authoritative current AC8 evidence.

**D-7 — LOW — the goal's frontend invocations outside the driver inherit the environment.** AGENTS.md security rule ("strip … from build/**test** environments"); periodic M2's scope. `scripts/ghc_jvm.py:78-88,99` sanitizes every driver build step, but `scripts/goal0005_negative.py:115` and fifteen `tests/goal0005/*.py` call sites invoke the same pinned frontend through `procgroup.run([...])` with no `env=`; `scripts/procgroup.py:17-20` defaults `env=None`, so the child inherits. Two committed corpus programs do use Template Haskell (`P04DoubleLitCase`, `P04FloatLitCase`). Exposure is limited to governor-owned sources, hence LOW; `test_build_env.py`'s "not covered" list does not name these paths. Found by reading.

## Not covered

AC3 (stack depth/fuel: `test_stack.py`, `test_local_loops.py`, `test_static_chain.py`); AC4 allocation scan; AC6 determinism (`goal0005-heavy`, §10); AC8's sandbox suite (`test_sandbox.py` 17 tests, `test_sandbox_cleanup.py`, the rest of `test_sandbox_reach.py`) — I exercised only the profile text directly, for D-4; §12 bundles; live-extent and state scan; `make check` as a whole and every suite outside `tests/goal0005/`; the RTS (`jvm/rts/`). My compiler reading covered `Admission.java`, `Codegen.java`, `Primops.java`, `LocalFunctions.java`, `Reader.java`, `Main.java`. Also unexercised: `sqrtFloat#` is in the classifier's P02 vocabulary with no lowering (`Primops.java:481`), and `double2Word#`/`float2Int#`/`float2Word#` are in its literal-only set with no `SPECS` entry — a program using one is refused, not miscompiled, but I did not build one to confirm the phase. One host, one JDK, one frontend build; macOS only.

**Coverage for freeze §5:** AC1, AC2, AC5, AC7, §7.1–§7.5 by execution, plus the first line-by-line review of the compiler proper in this goal. It does not cover AC3, AC4, AC6, AC8 or §12 — the coverage round B2 named.

No edits, commits, stashes, pushes or agents. Worktree removed; main tree verified unchanged.
