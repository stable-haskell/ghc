<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0005 — review round J, pin `9e1f027f`

Freeze §5's further round. Round I (`e95489f4`) returned no CRITICAL and no HIGH
over every acceptance criterion, and round H (`a8ff2f4f`) was clean before it, so
I and H were the pair. Then `9e1f027f` — recording round I and disposing of its
findings — changed `scripts/goal0005_classify.py` **and** `tests/goal0005/`, two
§5 source paths above I's pin. **Round J is that round, and with round I it is
now the pair.**

A fresh read-only agent with the adversarial-reviewer role and the validated task
file beside this report (`task.json`, `base_commit: 9e1f027f`, key set identical
to rounds C through I).

**Verdict as reported: CRITICAL 0, HIGH 0, MEDIUM 4, LOW 3.** All seven findings
are the governor's own. The governor reproduced all four MEDIUMs before repairing
them. Dispositions are in `oracle/0005/AC-STATUS.md`, which is authoritative over
this file.

**This round recorded the fact that changed the strategy.** For six rounds the
error lay in the hand-written paragraph and the instrument chased it. At this pin
the paragraph is **correct in every checked figure** — table, headline, prose sets
and gaps all match the measurement exactly — and all four MEDIUMs are defects in
the **instrument**: a sentence splitter that is not a sentence splitter, an
exactly-once guard applied to one parser of three, a table whose last duplicate
row silently wins, and a control deleted from the very check the previous round's
repair was built around. In round J's words, the sequence has "**still not ended,
and it has now inverted**". The operator's disposition of 2026-09-17 therefore
**shrinks** the instrument rather than extending it a fourth time.

**J-4 is a rule-2 breach by the governor.** The wholesale rewrite in `9e1f027f`
dropped `test_a_gap_stated_in_words_is_checked`, the only control over the
gap-magnitude comparison, while that commit's message said the gap check had been
strengthened. Round J found it by mutation testing and proved the loss in both
directions. It is restored in the commit that disposes of this round, and the
lesson — *diff the test-name list before and after any test-file rewrite* — is
recorded in the instrument's own docstring.

**Provenance.** The harness refused the agent's own write to its report path, so
it returned the report as text and the governor saved it verbatim on arrival.
What follows is that text unaltered.

---

# Goal 0005 — review round J, pin `9e1f027f`

**Verdict: 0 CRITICAL, 0 HIGH.** 4 MEDIUM, 3 LOW. Bounded by the coverage below: every acceptance criterion, AC1–AC9, at `9e1f027f`, with AC1–AC5, AC7, AC8 and §12 **by execution** and AC6 **inherited, not closed**.

## The claim I was sent to test — falsified a third time, in the same paragraph

`9e1f027f` claims `test_declared_floors.py` reads "the **whole sentence** containing each of three fixed phrases … so a clause appended after a phrase cannot contradict the sentence it is attached to", and that requiring each phrase to occur **exactly once** closes the decoy route. Neither holds. The span is not a sentence — it is the text between two occurrences of *period-followed-by-whitespace*, so an abbreviation inside the sentence truncates it and the trailing clause becomes invisible again. And the exactly-once guard was applied to the three prose phrases only: the **headline** is still taken by first match and the **table** by last match, so both remain decoy-able. That is I-1's two routes, one repaired in form and both still open in substance.

All perturbations were applied to **copies** under `/private/tmp/goal0005-round-j/probe/`, never to a tracked file. Every result below was re-measured with `PYTHONDONTWRITEBYTECODE=1` and `__pycache__` cleared between runs — my first matrix was polluted by stale bytecode and reported one branch wrongly, which I caught and discarded rather than report.

---

## J-1 — MEDIUM — AC9 (freeze §2, §4, §7.5) — the "whole sentence" is a period-space span, so an abbreviation restores round G's finding 1 with every test green

**file:line at `9e1f027f`** `tests/goal0005/test_declared_floors.py:158` — `holding = [s for s in re.split(r"(?<=\.)\s", prose) if phrase.search(s)]`; read at `:143-161`, compared at `:264-273`. The claim is at `tests/goal0005/test_declared_floors.py:30-32`, `scripts/goal0005_classify.py:100-107`, and `oracle/0005/AC-STATUS.md:32`.

**Concrete input** One line of `scripts/goal0005_classify.py:80`, table byte-identical:

```
- P06, P09 and P11 sit exactly at their observed floors: their programs are already
+ P06, P09 and P11 sit exactly at their observed floors, as do e.g. P04 and P10: their programs are already
```

`re.split` cuts after `e.g.`, so the span holding the phrase ends at `…as do e.g.` and `P04`/`P10` fall into the next fragment, which contains no phrase and is never examined.

**Observable wrong result** The paragraph asserts that P04 and P10 sit exactly at their observed floors. Its own table two lines below says `P04 … now 30, floor 18 obs … TWELVE ABOVE` and `P10 … now 14, floor 12 obs … TWO ABOVE`, and its own next sentence says `**P10 and P04 do not.**` That is round G's finding 1 verbatim in substance — the defect this instrument exists to end — and the gate is green.

**Reproduced** (clean harness, controls in the same matrix):

```
control: round I trailing clause         FAIL (caught)
EVADE at-floor via 'e.g.'                PASS (evaded)
EVADE at-floor via 'i.e.'                PASS (evaded)
EVADE at-floor via 'cf.'                 PASS (evaded)
EVADE forced via 'e.g.'                  PASS (evaded)
EVADE above via 'e.g.'                   PASS (evaded)
```

The control proves the instrument still catches the exact string round I used; the five evasions are the same defect with an abbreviation in the clause. It works on all three sentences.

**Smallest check** Stop splitting on punctuation. Assert instead that every `P\d\d` occurring in the declared-bound paragraph is accounted for by one of the three checked claims — i.e. compare `cats(paragraph)` against `forced ∪ at_floor ∪ above ∪ {ids in checked rows}` — so text no parser reads cannot contain a category id at all. Failing that, split only on a period followed by whitespace **and** a capital letter, and assert the span ends at the paragraph's real sentence end.

**Why MEDIUM, not HIGH** No shipped result moves. Freeze §1 grades an undeclared instrument gap MEDIUM and §2 makes it "at least MEDIUM"; H-1 and I-1, the identical defect class in the two preceding commits, were both MEDIUM.

---

## J-2 — MEDIUM — AC9 (freeze §2) — the decoy route is closed for the prose and left open for the headline

**file:line at `9e1f027f`** `tests/goal0005/test_declared_floors.py:181-182` — `total = HEADLINE_TOTAL.search(text)` / `listing = HEADLINE_LIST.search(text)`; used at `:190-191`, compared at `:253-258`. `sentence_containing` (`:152`) enforces exactly-one for the phrases; nothing does so for the headline.

**Concrete input** Falsify the real headline at `scripts/goal0005_classify.py:33-34` (118 → 119, `P04 30` → `P04 31`) and insert a true copy earlier in the same docstring, above `Uncovered dimensions` at `:22`.

**Observable wrong result** `.search()` returns the first match, which is the decoy:

```
declared headline_total : 118   headline P04 : 30
disagreements           : []
```

while the paragraph's actual headline reads 119 and `P04 31`. The headline is round D finding 3's locus and half of what H-1 was about.

**Reproduced**

```
control: false headline alone            FAIL (caught)
EVADE headline via earlier decoy         PASS (evaded)
```

**Smallest check** Apply the same exactly-once rule the phrases get: `assert len(HEADLINE_TOTAL.findall(text)) == 1` and likewise for `HEADLINE_LIST`, failing with the message `sentence_containing` already uses.

---

## J-3 — MEDIUM — AC9 (freeze §2) — the table has the mirror defect: last row wins, and a row's verdict field is blanked before the phrase count

**file:line at `9e1f027f`** `tests/goal0005/test_declared_floors.py:168-175` — `for … in ROW.findall(text): rows[category] = {…}`, a dict keyed by category, so a later duplicate silently replaces an earlier one. The blanking is at `:140`.

**Concrete input (a)** Corrupt the visible P04 row at `scripts/goal0005_classify.py:61` to `now 18, floor 18 obs, 10 constructed at floor` — G-1 verbatim — and append a correct duplicate P04 row lower in the docstring.

**Observable (a)** `declared rows['P04'] = {'now': 30, 'floor': 18, 'verdict': 'TWELVE ABOVE'}`, `disagreements: []`, 16/16 green, while the table a reader sees says P04 is at its floor.

**Concrete input (b)** Extend the P05 row's verdict field to `at floor, forced; P04, P06, P09 and P11 sit exactly at their observed floors`. `prose_only` blanks any `ROW`-matching line before the exactly-once count, so the phrase count stays 1 while a reader sees the false claim.

**Observable (b)** Phrase occurrences in the raw file: **2**; after `prose_only`: **1**. Gate green.

**Reproduced**

```
control: false table row alone               FAIL (caught)
EVADE table row via later decoy              PASS (evaded)
false at-floor claim inside a ROW verdict    PASS (evaded)
false above claim inside a ROW verdict       PASS (evaded)
```

**Smallest check** Fail when `ROW.findall` yields a category id twice; and count phrase occurrences over the **raw** text as well as over `prose_only`, failing if they differ.

**Not a finding, for the record.** The rest of the `prose_only` question my brief posed is fail-closed: a row that stops matching `ROW` is caught (`parsed to 6 rows, expected at least 7`); padding the count back to 7 with a decoy row is caught (`P06: 2 pair-levels on the fallback, named in no row`); and the broken row re-entering the `forced` span *adds* an id (`['P05','P06','P12']` against a measured `['P05','P12']`), which fails. Exactly the 7 table lines are blanked, no prose line among them.

---

## J-4 — MEDIUM — AC9 (freeze §4; AGENTS rule 2) — the pin deleted the only control for the gap-magnitude comparison, the check I-2's repair centred on

**file:line at `9e1f027f`** the branch at `tests/goal0005/test_declared_floors.py:291` (`if value != gap:`). The control that covered it, `test_a_gap_stated_in_words_is_checked`, existed at `e95489f4:287-291` and is absent at the pin.

**State** Mutation testing of `disagreements()` — neutralise one branch, run all 16 tests:

```
gap magnitude (value != gap)             PASS -> NO CONTROL
table word not in WORDS                  PASS -> NO CONTROL
verdict is not '<word> ABOVE'            PASS -> NO CONTROL
MINIMUM_ROWS guard                       PASS -> NO CONTROL
phrase occurs exactly once               PASS -> NO CONTROL
phrase spans exactly one sentence        PASS -> NO CONTROL
(nine other branches: FAIL -> controlled)
```

The same mutation applied to `e95489f4`'s file, against the same corpus (`oracle/0005/named-components.json` and the corpus are byte-identical across the two pins):

```
e95489f4 BASELINE: OK  ['Ran 10 tests in 0.075s']
e95489f4 with the gap-magnitude branch neutralised: FAIL -> THE CONTROL EXISTED
   which test: FAIL: test_a_gap_stated_in_words_is_checked
```

So a control was **lost**, not merely absent. Note `phrase occurs exactly once` (`:152`) appears uncontrolled because `test_a_duplicated_prose_phrase_is_reported` is satisfied by the *other* guard at `:159` — the duplicate raises either way, so the guard the commit added for I-1's decoy route is itself untrusted.

**Observable wrong result** None today: the branch is reachable and correct — `**P04 is eleven above**` gives `P04: prose says 11 above, measured 12`, and `twenty` gives `prose says 20 above, measured 12`. This is an untrusted check under freeze §4 ("a check is trusted only after its control is seen failing"), in the commit whose message says the gap check was strengthened.

**Smallest check** Restore a control that perturbs `stated["gaps"]` to a recognised token with the wrong value and asserts `"prose says"` is reported — `e95489f4`'s deleted test, adapted to the new list-of-pairs shape — and add controls for the four other bare branches.

**Found by** mutation testing; reproduced in both directions as shown.

---

## J-5 — LOW — AC9 — the gap token gate: one crash path, one silent acceptance, one false refusal

**file:line** `tests/goal0005/test_declared_floors.py:284-292` (`token.lower() in WORDS` / `token.isdigit()` / `int(token)`), regex at `:99`.

Measured against the real file (true P04 gap is 12):

| token in `**P04 is … above**` | result |
|---|---|
| `12` | accepted, correct |
| `١٢` (Arabic-Indic) | accepted as 12 — `isdigit()` is true and `int()` parses it |
| `¹²` (superscript) | `isdigit()` is true, `int()` raises **ValueError**: the test errors rather than reporting a disagreement |
| `12th` | reported — fail-closed |
| `-12` | reported — fail-closed |

Separately, a **true** sentence turns the gate red: inserting "P06 is not above its floor" gives `P06: gap token 'not' is neither a word this test knows nor a number` plus `word-gaps name ['P04','P06','P10'], but ['P04','P10'] are above their floor`. `GAP` matches any `(P\d\d) is (\w+) … above`, so ordinary negating prose is a false refusal. And `**P04 is twelve above** its constructed floor` **passes** while being false — 30 − 10 = 20 against the constructed floor — because the text after `above` is unconstrained.

LOW: every path except the ValueError is fail-closed, and the ValueError still fails the gate, just without a typed report.

---

## J-6 — LOW — AC9 (freeze §2) — `floor` rests on an unasserted precondition, stated in AC-STATUS but not in the instrument

**file:line** `tests/goal0005/test_declared_floors.py:213-220` — `split` is taken from `classify.LEVELS[0]` only and the balanced floor is doubled, while `now` sums both levels.

Round H recorded this as a note; the disposition did not act, and the instrument's own "Not covered" list (`:51-70`) does not name it, although `oracle/0005/AC-STATUS.md:173-183` does. That is exactly G-3's shape — declared in AC-STATUS but not where §2 says the statement belongs.

Measured at this pin, both levels agree everywhere, so the doubling is exact today:

```
cat  vals@-O0 vals@-O1  now-O0 now-O1  floor(-O0 doubled)  floor(per-level sum)
P04      2       2        15     15          18                  18
P05      1       1        10     10          20                  20
P06      2       2         1      1           2                   2
P09      2       2         2      2           4                   4
P10      2       2         7      7          12                  12
P11      2       2         9      9          18                  18
P12      1       1        15     15          30                  30
```

**Smallest check** Assert `len(counts)` is equal at both levels, or compute the floor per level and sum.

---

## J-7 — LOW — AC9 (freeze §7.5) — three consecutive classifier commits carry no verdicts record

§7.5: "Any other classifier change records, in its commit, the verdicts before and after on every committed program at both levels."

```
9e1f027f verdicts_files=0   e95489f4 verdicts_files=0   a8ff2f4f verdicts_files=0
c2e983b5 verdicts_files=2   78af6bf4 verdicts_files=2
```

All three are provably documentation-only — `ast.dump` equal after removing the module docstring:

```
c2e983b5..a8ff2f4f  docstring-only: True   bytes-equal: False
a8ff2f4f..e95489f4  docstring-only: True   bytes-equal: False
e95489f4..9e1f027f  docstring-only: True   bytes-equal: False
```

so no verdict can have moved, and each commit message argues exactly that. But E-4 graded that argument LOW and F-1 graded its repetition MEDIUM, and F-1's disposition said the requirement was closed "in record **and** in instrument" — while the instrument, the digest in `test_corpus_differential.py`, covers the **feature vector** only, which G-3 separately declared. The literal rule has now gone unmet for three commits with no statement that the digest is standing in its place. LOW, because the substitute genuinely covers what could move here.

---

## What I checked that holds

**The measurement itself, re-derived independently rather than against itself.** Every value in `oracle/0005/named-components.json` re-derives from `oracle/0005/evidence/2026-09-17-classifier-round-f/verdicts-after.json`: 170 values compared, **0 disagreements, 0 missing**; 0 records disagree with their own `CATEGORY` file; every record's corpus category appears in its verdict's `categories_at_both_levels`. Corpus census from the `CATEGORY` files: positive `P01 9, P02 6, P03 7, P04 7, P05 5, P06 3, P07 5, P08 4, P09 4, P10 6, P11 7, P12 6` = 69; negative `N01 4, N02 4, N03 3, N04 3, N05 7, N06 3, N07 2, N08 3, N09 2, N10 4, N11 2` = 37 — every §7.2 and §7.3 minimum met, and `test_counted_corpus` asserts the counted-only form in the gate.

**The whole Goal 0005 gate, by execution at my pin.** `nix develop --impure --offline -c timeout 7200 make goal0005-tests` → **`Ran 190 tests in 794.458s`, `OK`**, 38 suites, **0** occurrences of `FAIL:`/`ERROR:`/`Traceback`/`Terminated`/`make: ***` anywhere in 289 lines. 190 = round I's 184 + the 6 tests this pin adds (10 → 16), and all 16 `test_declared_floors` tests ran. The six lines after `OK` are `test_expected`'s synthetic `P1`/`P3`/`N1` temp corpus, benign as rounds H and I recorded. `d9c-attribution-probe-check` is in `make check`, not this target, so its known 25% defect could not affect this run.

**AC1 really was executed, not merely reported.** I distrusted the differential runner's ~3 minutes and checked rather than assumed: `positives()` returns **69** programs over `('-O0','-O1')` = 138 program-levels, and one real program-level costs `build 1.58s | run 0.29s | verify 0.43s` at -O0 and `1.08 | 0.31 | 0.39` at -O1 — so 138 × ~2 s ≈ 280 s is exactly the runner's share of 794 s. Round I's 2,978 s was measured at load 35–104; mine ran at load 6–11.

**Integrity.** `validate_handoff.py` → exit 0, "handoff validation passed", 23 goals, 8933 files. `MANIFEST.json` and `SHA256SUMS` carry the current hashes of all four files the pin changed. The 25 tracked files absent from the manifest are by design, not a hole: `MANIFEST_EXCLUDE` covers 3 and the mirrored `SUFFIXES = (".zip", ".hi", ".o")` in both `update_hashes.py` and `validate_handoff.py` covers the other 22.

**Rule 2, on the existing test this pin changed** (212 insertions, 86 deletions; the only test file touched). All ten `e95489f4` tests survive by name or successor except `test_a_gap_stated_in_words_is_checked`, which is J-4. The new file adds six. The old inline `MINIMUM_ROWS` re-implementation in `test_a_paragraph_that_stops_parsing_is_reported` was dropped, and the guard is now uncontrolled (also J-4); the same test gained `HEADLINE_LIST` and `GAP`, which I-2 asked for.

**§7.4 order** — `test_order.test_this_repository_meets_the_order_rule` passes at `HEAD` = the pin; `9e1f027f` carries `Goal-0005-Category: none (…)` with a reason, the form §7.4 allows, and §7.4 keeps classifier-only commits out of the order predicate.

**Only one instrument reads that docstring.** Nothing outside `tests/goal0005/test_declared_floors.py` references `disagreements`, `sentence_containing`, `prose_only` or `named-components` — so "this file has no control" means "nothing in `make check` has one".

---

## What I did **not** cover

- **AC6 at §10's full strength. I inherit the standing gap; I do not close it.** I ran no determinism builds. I did re-derive round I's argument at my own pin rather than accept it: `git diff e8d30cc9..9e1f027f` over `frontend/ jstg2/ jvm/ nix/ flake.nix flake.lock Makefile profiles/ schemas/ docs/spec/ scripts/ghc_jvm.py scripts/jvm_sandbox.py scripts/procgroup.py oracle/0005/corpus/ oracle/0005/expected/` is **empty**, and the only §5 paths changed in that range are `scripts/goal0005_classify.py` (docstring-only, proved above) and three files under `tests/goal0005/`. So no digest can have moved since round E's 3 clones × 212 builds at `e8d30cc9`. **The owed rerun at the completion pin remains open.**
- **`make check` as a whole** — not run: `tests/e2e/`, `backend-tests`, `foundation-tests`, `adapter-tests`, `jstg2-tests`, `source-verify`, the provenance targets, `d9c-attribution-probe-check`.
- **§12 clause 2**, the whole-corpus `make goal0005-bundles` (138 bundles); I ran `test_bundle`'s 6 tests inside the suite.
- **`jvm/rts/src` and `jvm/compiler/src`** — neither re-read line by line; I inherit rounds H and I.
- **The probe6 construction** behind P04's constructed 10 and P11's 6 — declared, not derivable from the corpus. I confirmed only that the `constructed` column is parsed and never compared (`10 → 99` and `6 → 99` both pass), consistent with its "declared, not checked" statement.
- **The rest of the paragraph's prose** beyond the three sentences — declared by the instrument; I did not re-perturb round I's finding-4 list.
- **Native re-runs**; stderr not compared; one host, one JDK, one frontend build; macOS only.
- Whether `named-components.json` would still reproduce after a *future* corpus change — verified at this pin only.

## What I relied on rounds H and I for

- **Round I** (`e95489f4`): its line-by-line reading of `jvm/compiler/src` (7 files, 3,794 lines) — not repeated. I re-derived I-1's and I-2's loci at my pin rather than accepting them, re-ran the whole suite at my pin, and re-verified `named-components.json` independently instead of inheriting its check.
- **Round H** (`a8ff2f4f`): its line-by-line reading of `jvm/rts/src` (11 files, 1,690 lines) — not repeated. Its note on the `floor` doubling I re-measured myself (J-6).
- **Round E** (`e8d30cc9`): AC6 at full strength and §12 clause 2 — not re-run by F, G, H, I or me.
- The union of round I's coverage (AC1–AC9) and mine (AC1–AC9) names every acceptance criterion, as §5's last paragraph requires of the pair.

## Cleanup

Worktree removed, `remove_rc=0`; **106 worktrees left behind**, the baseline, with no round-j entry. Main tree at `9e1f027f`, 0 tracked modifications, the same 10 pre-existing untracked entries, 0 stashes, no round-j branch. The worktree had 0 tracked modifications after the suite. No tracked file was written; every perturbation was applied to a copy under `/private/tmp/goal0005-round-j/probe/`. `nix path-info --impure --offline .#ghc-jvm-frontend` printed the store path and `nix build --dry-run` reported nothing to build — no derivation was built. No `nix-store --query --roots`; `.cache/` and `.gcroots/` untouched. All my processes are ended; I killed nothing that was not mine.

## Verdict

**CRITICAL 0, HIGH 0**, bounded by the coverage above: every acceptance criterion, AC1 through AC9, at `9e1f027f`. **4 MEDIUM** (J-1, J-2, J-3, J-4), **3 LOW** (J-5, J-6, J-7). None restarts freeze §5 clause 1, so on this round's evidence **round J and round I are the pair**.

Two things for the governor, not verdicts. First, **J-1 through J-4 all sit in `tests/goal0005/`**, which §5 names, so repairing any of them commissions a tenth round — the same trap this chain has walked into nine times. J-7 is the only finding repairable in `oracle/` alone. Second, the substantive point: the sequence has **still not ended, and it has now inverted**. For six rounds the error was in the hand-written paragraph and the instrument chased it. This round the paragraph is *correct in every checked figure* — table, headline, prose sets and gaps all match the measurement exactly — and the defects are in the instrument: a sentence splitter that is not a sentence splitter, an exactly-once guard applied to one of three parsers, and a control deleted from the very check the previous round's repair was built around.
