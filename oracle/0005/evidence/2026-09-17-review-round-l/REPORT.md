<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0005 — review round L, pin `938ac3fb`

Freeze §5's further round, and the **eleventh** of this chain. Round K
(`fd892d35`) returned no CRITICAL and no HIGH over every acceptance criterion, and
round J (`9e1f027f`) was clean before it, so K and J were the pair. Then
`938ac3fb` — recording round K and disposing of its findings — changed
`tests/goal0005/`, a §5 source path above K's pin. **Round L is that round, and
with round K it is now the pair.**

A fresh read-only agent with the adversarial-reviewer role and the validated task
file beside this report (`task.json`, `base_commit: 938ac3fb`, key set identical to
rounds C through K).

**Verdict as reported: CRITICAL 0, HIGH 0, MEDIUM 4, LOW 3.** All seven findings
are the governor's own. The governor reproduced L-1 and L-2 directly, confirmed
L-3, L-4 and L-6 by reading, and commissioned an independent verification of L-5
and L-7. Dispositions are in `oracle/0005/AC-STATUS.md`, which is authoritative
over this file.

**This is the first round in the chain whose predecessor's repair survived
attack.** Round L could not make any of the three controls `938ac3fb` repaired pass
with its guard removed, and it reproduced all five of K-3 through K-7's
declarations as true. That had not happened in ten previous rounds.

**What it found instead is the same defect one layer out.** The repaired commit
gave three guards controls and left the *other half* of one of them uncontrolled
(L-2: the exactly-once guard covers `HEADLINE_TOTAL` and `HEADLINE_LIST`; only the
total was controlled). And the five gaps that commit declared are all in the
**prose**, while the route that actually restores round G's finding 1 — for the
fifth time — runs through the **table**: an `at floor` verdict cell accepted
arbitrary trailing text, so `at floor, forced; P04 sits at its observed floor`
passed with every test green, inside the one column both the instrument and the
classifier tell a reader is checked (L-1).

**One correction to this report, recorded because acting on it unamended would
have been wrong.** Its closing advice states that of `tests/goal0005/`,
`scripts/goal0005_classify.py` and `oracle/0005/AC-STATUS.md`, "only the first of
those three is a §5 source path", and concludes that repairing L-3 would need no
further round. Freeze §5 names `goal0005_classify.py` **explicitly**, among the six
scripts it lists, and `tests/goal0005/test_ac6_count.py` parses that same list out
of the freeze. So L-3 is not free: only L-4 and L-6, both in `oracle/`, avoid
commissioning a further round. The operator was given the corrected cost and chose
to fix all seven findings.

**Provenance.** The harness refused the agent's own write to its report path, so it
returned the report as text and the governor saved it verbatim on arrival. Nothing
below is altered.

---

# Goal 0005 — review round L, pin `938ac3fb`

**Verdict: 0 CRITICAL, 0 HIGH.** 4 MEDIUM, 3 LOW. Bounded by the coverage below: every acceptance criterion AC1–AC9 at `938ac3fb`, with AC1–AC5, AC7, AC8 and §12-in-suite **by execution** (`Ran 194 tests in 509.276s`, `OK`), and **AC6 inherited, not closed**.

## The claim I was sent to test

Both halves of the pin's substance survive, but incompletely.

**The three repaired controls are real controls.** Each one now fails when its guard is removed, and each pins its guard tightly rather than at a single point. Mutation matrix over a copy (baseline green first):

```
M1  duplicate-row guard  (:200) neutralised -> red  test_a_duplicated_table_row_is_reported
M2  MINIMUM_ROWS guard   (:213) neutralised -> red  test_a_table_that_stops_parsing_is_reported
M3  headline-once guard  (:220) neutralised -> red  test_a_duplicated_headline_is_reported
    duplicates weakened n>1 -> n>2                -> red (caught)
    headline weakened hits!=1 -> hits>2           -> red (caught)
    duplicates raise -> print                     -> red (caught)
```
The in-place perturbation does reach the guard: with the duplicate-row control I confirmed `declared()` raises at `:200` and not somewhere earlier, and the message names `P05`.

**`ast.parse(doubled)` masks nothing.** It sits *outside* `assertRaises`, so a syntax error surfaces as an ERROR and can never be swallowed as a refusal; removing it leaves the suite green (it is inert on the current text); and even with it removed, `declared()`'s own `ast.parse` at `:232` raises anyway. Reconstructing the pre-repair appended form gives `IndentationError` in **both** directions — guard present *and* guard neutralised — so that form never discriminated at all (the AC-STATUS narrative at `:186` says it died "once the guard was neutralised", which understates it; I mark this as a reconstruction of a draft I cannot see, not a finding).

**All five declarations K-3 through K-7 are true, and I reproduced every one.** K-3: `P04 sits at its observed floor, forced.`, the two `GAP`-evading wordings, the falsified `same` count and a reworded second headline are each GREEN with the table byte-identical. K-4: `\bP\d\d\b` matches neither `P3` nor `P07s` (nor `P004`, `p04`), and a `# comment` floor claim is GREEN. K-5: both committed gap tokens are words (`two`, `twelve`), the numeric branch never runs, and `12` accepted / `١٢`, `¹²`, `12th`, `-12` reported is exactly right. K-6: a **true** P01 row in a multi-line function docstring is GREEN and then licenses `P01 sits at its observed floor` in the module docstring; a **false** decoy row is CAUGHT. K-7: the row-level unknown-category branch at `:266` is bare (the gap-level one at `:300` is controlled).

What the declarations do **not** cover is L-1 below.

---

## L-1 — MEDIUM — AC9 (freeze §2) — an `at floor` verdict cell accepts arbitrary trailing text, so round G's finding 1 is restorable **inside the parsed table**, and the gap is undeclared

**file:line at `938ac3fb`** `tests/goal0005/test_declared_floors.py:274` — `at_floor = row["verdict"].startswith("at floor")`. The claims it contradicts: `:29-30` ("every table row's `split`, `now`, `floor obs`, **its at-floor/ABOVE polarity**…") and `scripts/goal0005_classify.py:80-83` — "Which categories sit at their observed floor is the table's verdict column… **The column is checked; a sentence is not.**" The declared list at `:73-121` contains no mention of the verdict field, trailing text or `startswith`.

**Concrete input** Change the P05 row's verdict cell from `at floor, forced` to `at floor, forced; P04 and P10 sit at their observed floors too`.

**Observable wrong result** 20/20 green. The cell is parsed straight into the row and never validated:

```
parsed P05 verdict cell : 'at floor, forced; P04 and P10 sit at their observed floors too'
disagreements()         : []
measured: P04 now 30 floor 18 (twelve above);  P10 now 14 floor 12 (two above)
```

so the table now asserts, in the checked column, something the same table's own P04 and P10 rows contradict. Also GREEN: `; and P04 is at its floor, forced` on P05, `; P04 sits at its observed floor` on P12, and replacing the cell with `at floorish nonsense` — the label is not validated as a recognised verdict at all, only as a prefix.

**Bound, stated so the finding is not read wider than it is** the accounting invariant confines it to categories the table already states: `; P07 sits at its floor` in the same cell is CAUGHT. That is the same bound K-3 carries. The difference, and the reason I grade it separately, is that K-3's hole is in prose the instrument declares unread, while this one is in the column both the instrument and the classifier say is read — and `VERDICT_ABOVE` at `:149` is anchored (`^([\w-]+) ABOVE$`), so the identical clause on an ABOVE row **is** caught. Round K's report names the asymmetry at `REPORT.md:112` ("worth naming"); the disposition declared five gaps and not this one.

**Smallest check** Anchor the at-floor arm the way the ABOVE arm already is: require the cell to match `^at floor(, forced)?$`.

**Reproduced** Yes — five perturbations of a classifier copy under `/private/tmp/goal0005-round-l/mirror`, outputs above.

---

## L-2 — MEDIUM — AC9 (freeze §4) — the `HEADLINE_LIST` arm of the exactly-once guard has no control, and the J-2 row corrected *in this commit* still records the guard as controlled

**file:line at `938ac3fb`** the guard at `:218-224` covers **two** patterns; the control at `:421-440` (`test_a_duplicated_headline_is_reported`) doubles only `HEADLINE_TOTAL`. The records: `:32-33` ("the **headline** total and per-category list, **each** required to occur **exactly once**"), `:49-55` ("Controls, each seen failing **through the path it guards**: … a duplicated headline"), and `oracle/0005/AC-STATUS.md:186` — "**Closed.** `declared()` counts `HEADLINE_TOTAL` **and** `HEADLINE_LIST` and raises unless each occurs exactly once. Control `test_a_duplicated_headline_is_reported`… Measured with the guard neutralised: **FAIL: AssertionError not raised**."

**State** Drop `(HEADLINE_LIST, "headline list")` from the tuple at `:218` — half the guard the row says was measured — and all 20 tests stay green.

**Observable wrong result** With that arm dropped, round J's own finding 2 reopens for the list. Insert a true copy of the headline list *before* the real one and falsify the real one (`P04 30` → `P04 99`):

```
decoy + falsified real list, guard as shipped  -> CAUGHT (14 tests red)
decoy + falsified real list, LIST arm DROPPED  -> GREEN  ** false headline list accepted **
```

`HEADLINE_LIST.search` takes the first match, so the earlier true copy satisfies the comparison while the real list stays false. This is precisely the defect J-2 exists to close, on the half of the guard no control travels.

**Smallest check** A second control that doubles `HEADLINE_LIST` in place and asserts `the headline list occurs 2 times`.

**Reproduced** Yes — command and output above.

---

## L-3 — MEDIUM — AC9 (freeze §2) — the classifier's own docstring still asserts, falsely, that it states no category's floor position and that the verdict column is checked

**file:line at `938ac3fb`** `scripts/goal0005_classify.py:80-83` and `:113-114`, against `:85-86` in the same docstring.

```
:81   is deliberately not restated in prose here: six rounds of corrections landed in
:83   evaded through it (H-1, I-1, J-1). The column is checked; a sentence is not.
:85   P10 is two pair-levels above its observed floor, on a `[4,2]` split against a
:86   balanced `[3,3]`. **P04 is twelve above**, …
:113  What remains unchecked is the prose itself, and it no longer states any category's
:114  floor position.
```

**Observable** Two sentences, four lines apart, contradicted by the two lines between them. This is the identical falsehood round K found as K-3 — "**Both halves were false**" — and the disposition corrected only the *test's* copy of it: `scripts/goal0005_classify.py` is byte-identical to its parent, so the false claim ships unchanged in the file a reader of the classifier actually opens. "The column is checked" is false in the further, precise way L-1 demonstrates.

**Smallest check** K-3's own proposed check — no floor-position vocabulary outside the parsed table rows and the `GAP` sentences — fires on these two sentences today.

**Found by** reading, with the second half reproduced by L-1.

---

## L-4 — MEDIUM — AC9 — `AC-STATUS.md:32` describes an instrument `fd892d35` deleted, in a paragraph already labelled as twice corrected

**file:line at `938ac3fb`** `oracle/0005/AC-STATUS.md:32`: "**Scope, corrected after rounds H and I falsified the earlier wording of this sentence twice:** it reads the table's rows … and **the whole sentence containing each of three named phrases, requiring each phrase to occur exactly once**."

**Observable** No such parser exists at this pin. `sentence_containing`, `FORCED_PHRASE`, `AT_FLOOR_PHRASE` and `ABOVE_PHRASE` occur in **no code** at `938ac3fb`; `fd892d35` deleted them, which is the whole point of that commit. The row is byte-identical at `9e1f027f`, `fd892d35` and `938ac3fb` — the commit that deleted the parsers did not revisit it, and neither did the commit that corrected the J-2, J-3 and J-4 rows beside it. This is the third falsification of a sentence whose own text announces it has been falsified twice.

**Smallest check** The test-name/identifier diff the J-4 disposition adopted, extended to AC-STATUS's description of the instrument's scope.

**Found by** reading, confirmed with `git show` across the three pins.

---

## L-5 — LOW — AC9 (freeze §4) — four of the five row-field comparisons have no control

`:270` — narrowing `for field in ("programs", "values", "split", "now", "floor")` to `("now",)` leaves 20/20 green. Only `now` has a control (`:353`). Undeclared, but LOW: the loop body as a whole is controlled, no record claims more, and the shipped table is verified true by the positive test. Round K's matrix counted this as one caught branch ("row field mismatch"); it is five, of which one is controlled.

## L-6 — LOW — AC9 — "all now at zero occurrences" is false as written

`AC-STATUS.md:188` (J-4 row) and `oracle/0005/evidence/2026-09-17-review-round-k/REPORT.md:172` both state the five absent names are at zero occurrences "across the tree". At `938ac3fb`, `sentence_containing` occurs in three tracked files, `prose_only` in four, `AT_FLOOR_PHRASE` in two — including the two files making the claim. LOW because the load-bearing claim (no *code* references, so each absent control's subject really was deleted) holds, and I verified it independently.

## L-7 — LOW — AC9 — the stops-parsing control pins "no table at all", not `MINIMUM_ROWS`

`MINIMUM_ROWS` 7 → 6, 3 or 1 each leaves 20/20 green; only 7 → 0 is caught. The repair's own description ("calls `declared()` on text with no table at all") is honest about this, and it is defended in depth: all seven rows have `now > 0`, so any lost row is caught at `:285-287` whatever the constant. Recorded, not a defect in a record.

---

## On the scratch perturbation harness behind K-3's declared bound

**Acceptable, with one caveat, and I would not ask for it to be committed.** Freeze §2 requires each instrument to *state* what it does not cover; a declared gap is by definition outside the gate, so a committed harness that re-proves a gap on every run is incoherent as a gate and would be one more surface to evade. The declaration is re-derivable from the text alone: I reproduced all five of K-3 through K-7 this round from a clean mirror in under a minute, without the governor's harness. The caveat is real and is not hypothetical here — an uncommitted measurement leaves nothing to detect the *declaration* going stale as the instrument moves, which is exactly L-4, where a scope description outlived the parsers it describes by two commits and three review rounds.

## What else I checked that holds

- **The whole Goal 0005 gate by execution at my pin.** `nix develop --impure --offline -c timeout 7200 make goal0005-tests` → `Ran 194 tests in 509.276s`, `OK`; 38 suites; **0** occurrences of `FAIL:`/`ERROR:`/`Traceback`/`Terminated`/`make: ***`. All 20 `test_declared_floors` tests ran, plus `test_corpus_differential`, `test_corpus_negative`, `test_counted_corpus` (3), `test_order` (7), `test_stack` (3), `test_no_abi_tuple` (2), `test_audit` (3), `test_sandbox` (17), `test_sandbox_cleanup` (2), `test_r2_counted` (2), `test_bundle` (6), `test_ac6_count` (7). Load 2.2–7.6 throughout, well below the 35–40 at which the recorded infrastructure failure occurred.
- **The commit's scope claims.** Six files changed; `scripts/goal0005_classify.py` byte-identical to its parent; the rest records and the manifest. The test-name **sets** at `fd892d35` and `938ac3fb` are identical (20 and 20, `diff` empty) — none lost, none added, so the suspicion the brief raised about a commit that changes test counts does not apply here.
- **AC6, re-derived at my own pin rather than taking round J's or round K's word.** `git diff e8d30cc9..938ac3fb` over `frontend/ jstg2/ jvm/ nix/ flake.nix flake.lock Makefile profiles/ schemas/ docs/spec/ scripts/ghc_jvm.py scripts/jvm_sandbox.py scripts/procgroup.py scripts/goal0005_expected.py oracle/0005/corpus/ oracle/0005/expected/ tests/e2e/` is **empty**. The 27 files changed in that range are records, manifests, the classifier docstring, `named-components.json`, `verdict-digest.json` and three files under `tests/goal0005/`. No digest can have moved since round E measured them. **The owed rerun at the completion pin remains open** — I did not close it.
- **The measurement, re-derived from the corpus.** `measured()` gives fallback **118** (P04 30, P05 20, P06 2, P09 4, P10 14, P11 18, P12 30) and all seven floor rows exactly as the table states. Corpus census from the `CATEGORY` files: P01 9, P02 6, P03 7, P04 7, P05 5, P06 3, P07 5, P08 4, P09 4, P10 6, P11 7, P12 6 = **69** positive; N01 4, N02 4, N03 3, N04 3, N05 7, N06 3, N07 2, N08 3, N09 2, N10 4, N11 2 = **37** negative. Every §7.2 and §7.3 minimum is met, and `test_counted_corpus` asserts the counted-only form in my run.
- **Every test name AC-STATUS cites** resolves to a definition at the pin, except `test_a_paragraph_that_stops_parsing_is_reported`, which `AC-STATUS.md:188` itself identifies as a rename to `test_a_table_that_stops_parsing_is_reported` — so that citation is correct as written.
- **§7.4 order** — `test_order`'s seven tests pass at the pin; `938ac3fb` carries `Goal-0005-Category: none (…)` with a reason.

## What I did not cover

- **AC6 at §10's full strength.** No determinism builds; 3 clones × 212 builds still rest on round E at `e8d30cc9`. I re-derived only that nothing build-affecting has changed since.
- `make check` as a whole — `tests/e2e/`, `backend-tests`, `foundation-tests`, `adapter-tests`, `jstg2-tests`, `source-verify`, the provenance targets, `d9c-attribution-probe-check`.
- §12 clause 2, the whole-corpus `make goal0005-bundles` (`test_bundle`'s six tests ran inside the suite).
- `jvm/rts/src` and `jvm/compiler/src` — neither re-read line by line.
- probe6's constructed floors (declared; not derivable from this corpus). I confirmed only that the column is parsed and never compared.
- Native re-runs; stderr not compared; one host, one JDK, one frontend build; macOS only.
- A systematic sweep of all 348 AC-STATUS rows. I swept the K and J disposition rows, the instrument-scope rows, the AC1–AC8 rows and every cited test name; L-4 and L-6 came out of that. A row-by-row audit of the older dispositions is not done.

## What I relied on rounds J and K for

- **Round K** (`fd892d35`): its line-by-line verification of J-7's byte claim, and its `verdicts-after.json` provenance argument. I re-derived `measured()`, the 118, all seven rows and the census independently rather than accept them, and I re-ran its mutation matrix rather than accept it — which is how L-2 and L-5 surfaced, both inside branches K's matrix recorded as caught or as a single branch.
- **Round J** (`9e1f027f`): its re-derivation of `named-components.json` from `verdicts-after.json` — not repeated.
- **Round H** (`a8ff2f4f`) and **round I** (`e95489f4`): their line-by-line readings of `jvm/rts/src` and `jvm/compiler/src` — not repeated.
- **Round E** (`e8d30cc9`): AC6 at full strength and §12 clause 2 — not re-run by F through K or by me.
- The union of round K's coverage (AC1–AC9) and mine (AC1–AC9) names every acceptance criterion, as §5's last paragraph requires of the pair.

## Cleanup

Worktree removed, `remove_rc=0`; **106 worktrees left behind**, the baseline. Main tree at `938ac3fb`, 0 tracked modifications, the same 10 pre-existing untracked entries, 0 stashes, no round-l branch. The gate worktree had 0 tracked modifications after the suite. No tracked file was written; every perturbation was applied to copies under `/private/tmp/goal0005-round-l/mirror`, now deleted (32 KB of log remains there). `nix path-info --impure --offline .#ghc-jvm-frontend` printed `/nix/store/w70i03aim3y24xfm5zr4yywvfi2inab3-ghc-jvm-frontend-0.1` before and after; no derivation was built. No `nix-store --query --roots`; `.cache/` and `.gcroots/` untouched. My liveness predicate was shown discriminating in both directions on every poll — `ps -o pid= -p 88327` → alive, exit 0; `ps -o pid= -p 999998` → exit 1. All my processes are ended (`pgrep` count 0); I killed nothing that was not mine.

## Verdict

**CRITICAL 0, HIGH 0**, bounded by the coverage above: every acceptance criterion AC1–AC9 at `938ac3fb`. **4 MEDIUM** (L-1, L-2, L-3, L-4), **3 LOW** (L-5, L-6, L-7). Nothing restarts freeze §5 clause 1, so on this round's evidence **round L and round K are the pair**.

Two things for the governor, not verdicts. First, the structural one: **all four MEDIUMs are in `tests/goal0005/`, `scripts/goal0005_classify.py` or `oracle/0005/AC-STATUS.md`**, and only the first of those three is a §5 source path — so repairing L-3 and L-4 alone would need no further round, while repairing L-1 or L-2 commissions a twelfth. L-3 and L-4 are the two I would not leave standing, because both are false sentences rather than missing coverage, and both are cheap. L-1 is the one that matters most on the merits. Second, the substantive point: this pin's strategy was right and its execution was one layer short. The three controls it repaired are now genuine controls, and I could not make any of them pass with its guard removed — that is a real advance, and the first round in this chain where the previous round's repair survived attack. But the same commit left the other half of one of those very guards uncontrolled (L-2), and the five gaps it declared are all in the *prose*, while the route that actually restores round G's finding 1 now runs through the **table** (L-1) — the one place both the instrument and the classifier tell a reader is checked. The pattern across eleven rounds has been that each repair states its own scope slightly wider than it delivers; L-1 through L-4 are four instances of exactly that, and none of them touches a shipped result: `same` 0, fallback 118, 69 positive and 37 negative programs, every §7.2 and §7.3 minimum met, all re-derived here.
