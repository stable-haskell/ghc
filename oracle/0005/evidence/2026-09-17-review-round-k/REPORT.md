<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0005 — review round K, pin `fd892d35`

Freeze §5's further round, and the **tenth** of this chain. Round J (`9e1f027f`)
returned no CRITICAL and no HIGH over every acceptance criterion, and round I
(`e95489f4`) was clean before it, so J and I were the pair. Then `fd892d35` —
recording round J and disposing of its findings — changed
`scripts/goal0005_classify.py` **and** `tests/goal0005/`, two §5 source paths above
J's pin. **Round K is that round, and with round J it is now the pair.**

A fresh read-only agent with the adversarial-reviewer role and the validated task
file beside this report (`task.json`, `base_commit: fd892d35`, key set identical to
rounds C through J).

**Verdict as reported: CRITICAL 0, HIGH 0, MEDIUM 3, LOW 4.** All seven findings
are the governor's own. The governor reproduced all three MEDIUMs before repairing
them. Dispositions are in `oracle/0005/AC-STATUS.md`, which is authoritative over
this file.

**Two of the three MEDIUMs are false claims in records the governor wrote.** K-1
found that the controls for the J-2 and J-3 repairs never call `declared()` — they
assert properties of `findall` and `Counter` — so both guards could be deleted with
all 20 tests green, while AC-STATUS recorded each control as "seen raising" a
specific message. Those messages came from the governor's own manual probes, not
from the committed tests. K-2 found `MINIMUM_ROWS` still bare, against a J-4
disposition claiming the remaining bare branches had been given controls. Both
records are corrected in the commit disposing of this round, and the correction is
stated as a correction rather than silently rewritten.

**K-3 is the finding that did not move.** Deleting the prose parsers removed every
false claim and the surface three rounds had attacked, but not the *ability* to
reassert them: `P04 sits at its observed floor, forced.` still passes with the
table byte-identical — round G's finding 1 for the fifth time. The operator's
disposition of 2026-09-17 declares it, with its measurement, in the instrument's
own docstring where freeze §2 says the statement belongs, rather than extending the
instrument an eleventh time.

**Provenance.** The harness refused the agent's own write to its report path, so it
returned the report as text and the governor saved it verbatim on arrival. Two
comparison operators arrived HTML-escaped from the transport (`&lt;`, `&gt;`) and
have been decoded to the characters they represent; nothing else was altered.

---

# Goal 0005 — review round K, pin `fd892d35`

**Verdict: 0 CRITICAL, 0 HIGH.** 3 MEDIUM, 4 LOW. Bounded by the coverage below: every acceptance criterion, AC1–AC9, at `fd892d35`, with AC1–AC5, AC7, AC8 and §12-in-suite **by execution**, and AC6 **inherited, not closed**.

## The claim I was sent to test — the deletion confines *which* categories, not *what is said* about them

`fd892d35` inverts the strategy: it deletes the three prose parsers and confines the remaining prose with an accounting invariant over category ids. The premise holds in exactly the form it states — **prose no parser reads cannot introduce a category** — and fails in the form that matters: prose no parser reads can still assert anything false about a category the table legitimately names, including the exact claim (round G's finding 1) that the last four instruments were built to catch. Separately, the two guards this commit adds to close J-2 and J-3 are **themselves uncontrolled**: their controls never call the function that holds them, so deleting either guard leaves all 20 tests green.

All perturbations were applied to copies under `/private/tmp/goal0005-round-k/`, never to a tracked file, with `PYTHONDONTWRITEBYTECODE=1` throughout.

---

## K-1 — MEDIUM — AC9 (freeze §2, §4) — the three guards inside `declared()` have no control that travels the guarded path, and two of them are this commit's own J-2/J-3 repairs

**file:line at `fd892d35`** `tests/goal0005/test_declared_floors.py:166` (`if duplicates:`), `:186` (`if hits != 1:`), `:179` (`if len(rows) < MINIMUM_ROWS:`). Their nominal controls are at `:387-400` and `:445-453`. The claim is at `:49-55` ("**Controls, each seen failing:** … a duplicated table row; a falsified headline; a duplicated headline; … and a table that stops parsing"), and in `oracle/0005/AC-STATUS.md`: "Control `test_a_duplicated_headline_is_reported` **seen raising** `the headline total occurs 2 times, expected exactly 1`" and "Control `test_a_duplicated_table_row_is_reported` **seen raising** `the floor table names ['P04'] more than once`".

**State** Neither test calls `declared()`. `test_a_duplicated_table_row_is_reported` asserts only that `Counter(ROW.findall(text + row))` contains a duplicate; `test_a_duplicated_headline_is_reported` asserts only that `HEADLINE_TOTAL.findall(text + hit)` has length 2; `test_a_table_that_stops_parsing_is_reported` re-implements the `MINIMUM_ROWS` arm inline. All three assert properties of the regexes, not that the production parser refuses.

**Observable wrong result** Neutralising each guard leaves the whole suite green:

```
declared-duplicate-rows          SUITE STILL GREEN -- BARE BRANCH
declared-headline-exactly-once   SUITE STILL GREEN -- BARE BRANCH
declared-minimum-rows            SUITE STILL GREEN -- BARE BRANCH
```

The guards themselves are correct — called directly, `declared()` does raise `the floor table names ['P05'] more than once`, `the headline total occurs 2 times, expected exactly 1`, and `the declared floor table parsed to 0 rows, expected at least 7` — so this is an untrusted check under freeze §4, not a broken one. But no committed test can produce the two messages AC-STATUS reports as having been "seen raising", because no committed test reaches them.

**Lost, not merely absent.** At `9e1f027f` the corresponding controls *did* travel the guarded path: `test_a_duplicated_prose_phrase_is_reported:388` calls `sentence_containing(doubled, AT_FLOOR_PHRASE, "at-floor")` inside `assertRaises`, and `test_a_paragraph_that_stops_parsing_is_reported:427` calls it likewise — and `sentence_containing` is what `declared()` used at `:192-194`. The pin replaced two path-travelling controls with three that do not travel the path.

This is the defect class the same file names at `:149-158` — "a check whose control could not fail through the path it guards" — recorded there as the reason the accounting invariant takes a `text` parameter.

**Smallest check** `with self.assertRaises(AssertionError): declared(text + "\n" + row.group(0))`, and the same for the doubled headline and for text with no table.

**Reproduced** Yes — mutation harness over a copy, 22 branches, output above.

---

## K-2 — MEDIUM — AC9 (freeze §4) — a bare branch round J named by name is recorded as repaired and is not

**file:line at `fd892d35`** `tests/goal0005/test_declared_floors.py:179`. The record is `oracle/0005/AC-STATUS.md`, J-4 disposition: "The control is restored against the new list-of-pairs `gaps` shape, and **the other bare branches named by the mutation table now have controls**." Round J's table named six, `MINIMUM_ROWS guard  PASS -> NO CONTROL` among them (round J's report, `oracle/0005/evidence/2026-09-17-review-round-j/REPORT.md:154`).

**Observable** Four of the six are genuinely closed at this pin — my matrix shows `gap-value-mismatch`, `row-verdict-word-unknown`, `row-verdict-not-word-above` each caught, and the two phrase branches had their subjects deleted. `MINIMUM_ROWS` is not: `declared-minimum-rows` is still green. Running the same mutation at `9e1f027f` is also green, so this one is **absent rather than lost** — but the disposition asserts it was repaired.

**Smallest check** The same `assertRaises(AssertionError): declared(...)` over junk text, replacing the inline re-implementation at `:450-453`.

**Reproduced** Yes — pin and parent matrices.

---

## K-3 — MEDIUM — AC9 (freeze §2) — the invariant confines which categories the prose may name, not what it says about them; round G's finding 1 is restorable with the table byte-identical

**file:line at `fd892d35`** the invariant at `tests/goal0005/test_declared_floors.py:282-289`; the declared bound at `:71-75`; the prose at `scripts/goal0005_classify.py:80-89` and `:113`.

**Concrete inputs and observables** Every one of these passes 20/20 with the table, the headline and every gap byte-identical:

| perturbation of the docstring | result |
|---|---|
| insert `P04 sits at its observed floor, forced.` | **GREEN** — round G's finding 1 in substance |
| insert `P06 sits two pair-levels above its observed floor.` | **GREEN** — `GAP` needs `is`, so `sits` evades |
| insert `P06 is, on the corpus as committed, two pair-levels above its floor.` | **GREEN** — `([\w-]+)` cannot cross the comma |
| extend the P05 row's verdict to `at floor, forced; P04 and P10 sit at their observed floors too` | **GREEN** — J-3(b) in substance |
| `No pair is "same"` → `Two pairs are "same"` | **GREEN** |
| insert `Across the corpus 202 pair-levels rest on that fallback alone.` | **GREEN** — a reworded second headline |
| swap the P12-proof and P05-measurement claims | **GREEN** |
| `constructed floors of 10 and 6` → `of 99 and 6` | **GREEN** — declared |

The verdict-field route is asymmetric and worth naming: `VERDICT_ABOVE` is anchored (`^([\w-]+) ABOVE$`), so the same trailing clause on an ABOVE row **is** caught; `at_floor = row["verdict"].startswith("at floor")` at `:240` accepts arbitrary trailing text, so only the at-floor rows carry the hole.

**Why this is undeclared rather than declared** The "Not covered" entry at `:71-75` reads "the prose that remains. **It states no category's floor position: that claim now lives only in the table.**" Both halves are wrong at this pin. `scripts/goal0005_classify.py:85-89` states P10's and P04's floor positions in prose — they are checked, but by `GAP`, not by the table — and the sentence is a statement about the current text, not a declaration that a future floor sentence would go unread. Freeze §2 makes an undeclared gap "at least MEDIUM".

**Smallest check** Assert that no floor-position vocabulary (`at (its|their) … floor`, `above (its|their) … floor`) occurs in the docstring outside the parsed table lines and the `GAP` sentences — the id-accounting invariant extended from *which categories* to *which claims*.

**Reproduced** Yes — 8 perturbations, each run against the full suite over a copy.

---

## K-4 — LOW — AC9 — the accounting invariant is evadable by spelling

**file:line** `tests/goal0005/test_declared_floors.py:116` (`CATEGORY_ID = re.compile(r"\bP\d\d\b")`), used at `:198`.

**Inputs/observables** `P3 sits at its observed floor.` and `The P07s in this corpus all sit at their floor.` both pass — neither matches `\bP\d\d\b`, so the invariant never sees the category. A floor claim in a code comment (`# P07 sits at its observed floor.`) also passes, because ids are read from the module docstring while every other parser reads the whole file.

**Fail-closed in the other directions, for the record** the plain form `P07 sits at its observed floor.` **is** caught; `P06 is not above its floor.` is caught (the declared false refusal, J-5); relocating the whole paragraph out of the module docstring into a module-level string is caught — though by `test_a_docstring_naming_an_unstated_category_is_reported`'s `assertIn(anchor, text)` at `:415`, not by the invariant.

**Smallest check** Match `P\d+\w*` and assert every hit is a well-formed id the table states.

---

## K-5 — LOW — AC9 (freeze §4) — J-5's repair ships without a control, and the numeric gap branch never runs in the gate

**file:line** `tests/goal0005/test_declared_floors.py:272` — `elif token.isdigit() and token.isascii():`.

**State** Both gaps in the committed docstring are words (`two`, `twelve`), so the numeric arm is never exercised. Removing `and token.isascii()` — this commit's entire J-5 code change — leaves the suite green, as does neutralising the whole numeric branch. Bare at `9e1f027f` too: absent, not lost.

**The shipped behaviour is correct**, which is why this is LOW: substituting the token in the real file gives `١٢`, `¹²`, `twelve_pair_levels` and a 23-digit number each reported without raising, and `12` accepted. `012` is accepted as 12 — a boundary, harmless because the value must still equal the measured gap.

**Smallest check** `stated["gaps"] = [(victim, "١٢")]` and assert the "neither a word this test knows nor a number" report.

---

## K-6 — LOW — AC9 — the table is read from the whole file, the invariant's ids from the module docstring only

**file:line** `:163` and `:184-190` parse `text` (the whole file); `:198` reads ids from `ast.get_docstring(...)`.

**Input/observable** A row-shaped line placed inside another string literal — I used the function docstring at `scripts/goal0005_classify.py:163` — is accepted as a table row (`decoy-true-row-in-function-docstring`: **GREEN**), and with it in place the prose sentence `P03 sits at its observed floor, forced.` also passes (`decoy-row-then-false-prose`: **GREEN**). A true row where no reader of the declared-bound table can see it silently widens the set of categories the prose may name. A `#` comment does not work — `ROW` anchors on `^\s*` — and a false decoy row, or a second headline anywhere, is caught.

**Smallest check** Parse `ROW`, `HEADLINE_TOTAL` and `HEADLINE_LIST` from the module docstring, the same text the invariant reads.

---

## K-7 — LOW — AC9 — the row-level unknown-category branch is bare

`:232` (`if category not in real:` in the row loop) — green when neutralised, at this pin and at `9e1f027f`; absent, not lost, and not among round J's six. For the record and not a finding: the `g["now"] and` conjunct at `:262` is redundant — `now == 0` already implies `now > floor` is false — and removing it changes nothing.

---

## Mutation matrix (22 branches at `fd892d35`, over a copy)

15 caught, 7 green. Caught: row field mismatch, at-floor polarity, verdict-not-word-above, verdict word unknown, verdict word value, missing row for a colliding category, headline total, headline list, gap unknown category, gap word token, gap value mismatch, gap set equality, accounting invariant, ids-empty, allowed-widened. Green: `row-unknown-category` (K-7), `gap-numeric-token` and `gap-numeric-isascii-conjunct` (K-5), `above-set-dead-conjunct` (redundant), `declared-duplicate-rows`, `declared-headline-exactly-once`, `declared-minimum-rows` (K-1, K-2). Parent-pin matrix at `9e1f027f`: `gap-value-mismatch` green there and caught here (J-4's repair verified); `row-unknown-category`, `gap-numeric-token` and `declared-minimum-rows` green at both.

## What I checked that holds

**The whole Goal 0005 gate, by execution at my pin.** `nix develop --impure --offline -c timeout 7200 make goal0005-tests` → **`Ran 194 tests in 524.020s`, `OK`**, 38 suites, **0** occurrences of `FAIL:`/`ERROR:`/`Traceback`/`Terminated`/`make: ***` in 291 lines. 194 = round J's 190 + the 4 this pin adds (16 → 20), and all 20 `test_declared_floors` tests ran. Load 5.1–6.2 throughout, so the infrastructure failure mode recorded at load 35–40 did not apply.

**The measurement, re-derived independently.** `measured()` over the corpus gives fallback **118** (P04 30, P05 20, P06 2, P09 4, P10 14, P11 18, P12 30) and all seven floor rows exactly as the table states, with `values_per_level` equal at both levels for all 12 categories. Corpus census from the `CATEGORY` files: positive P01 9, P02 6, P03 7, P04 7, P05 5, P06 3, P07 5, P08 4, P09 4, P10 6, P11 7, P12 6 = 69; negative N01 4, N02 4, N03 3, N04 3, N05 7, N06 3, N07 2, N08 3, N09 2, N10 4, N11 2 = 37 — every §7.2 and §7.3 minimum met, and `test_counted_corpus` asserts the counted-only form with both its controls passing in my run. `same` 0 is asserted in the gate by `test_corpus_differential:189`.

**The five absent test names.** `prose_only`, `sentence_containing`, `FORCED_PHRASE`, `AT_FLOOR_PHRASE` and `ABOVE_PHRASE` are each at **0** occurrences across the tree (3, 8, 4, 7 and 4 at `9e1f027f`), and the rename is real. The claim that each absent control's subject was deleted holds literally. What it does not say is that the surviving guard concept — exactly-once — was re-implemented with a control that no longer travels the path (K-1).

**J-7's byte claim.** Bytes outside the module docstring are identical at `9e1f027f` and `fd892d35`: 27,851 counting the delimiters, **27,844** once the docstring statement and its newline are removed, which is the commit's figure. No verdict can have moved.

**§7.4 order** — `test_order.test_this_repository_meets_the_order_rule` passes at `HEAD` = the pin; `fd892d35` carries `Goal-0005-Category: none (…)` with a reason, and §7.4 keeps classifier-only commits out of the order predicate.

**Integrity** — `validate_handoff.py` at the pin: "handoff validation passed", 23 goals, 8935 files.

**Only one instrument reads that docstring.** `ast.get_docstring` and `CLASSIFIER.read_text` occur only in `tests/goal0005/test_declared_floors.py`. `test_ac6_count.py` reads `AC-STATUS.md`, but its patterns target the §5 source paragraph and the AC6 headline, not the floor rows — so the "third copy is read by no instrument" bound holds as written.

## What I did not cover

- **AC6 at §10's full strength. I inherit the standing gap; I do not close it.** No determinism builds. Re-derived at my own pin rather than taking round J's word: `git diff e8d30cc9..fd892d35` over `frontend/ jstg2/ jvm/ nix/ flake.nix flake.lock Makefile profiles/ schemas/ docs/spec/ scripts/ghc_jvm.py scripts/jvm_sandbox.py scripts/procgroup.py oracle/0005/corpus/ oracle/0005/expected/ tests/e2e/` is **empty**; the 24 files changed in that range are records, manifests, the classifier docstring and three files under `tests/goal0005/`. The owed rerun at the completion pin remains open.
- `make check` as a whole — `tests/e2e/`, `backend-tests`, `foundation-tests`, `adapter-tests`, `jstg2-tests`, `source-verify`, the provenance targets, `d9c-attribution-probe-check`.
- §12 clause 2, the whole-corpus `make goal0005-bundles`; `test_bundle` ran inside the suite.
- `jvm/rts/src` and `jvm/compiler/src` — neither re-read line by line.
- probe6's constructed floors (declared, not derivable from the corpus); I confirmed only that the column is parsed and never compared.
- Native re-runs; stderr not compared; one host, one JDK, one frontend build; macOS only.

## What I relied on rounds I and J for

- **Round I** (`e95489f4`): its line-by-line reading of `jvm/compiler/src`, 7 files and 3,794 lines — not repeated.
- **Round J** (`9e1f027f`): its re-derivation of `named-components.json` from `verdicts-after.json` (170 values) — not repeated; I re-derived `measured()` from the corpus independently instead, reproducing 118 and all seven rows. Its mutation table I re-ran rather than accepted, which is how K-2 surfaced.
- **Round H** (`a8ff2f4f`): its line-by-line reading of `jvm/rts/src`, 11 files and 1,690 lines.
- **Round E** (`e8d30cc9`): AC6 at full strength and §12 clause 2 — not re-run by F, G, H, I, J or me.
- The union of round J's coverage (AC1–AC9) and mine (AC1–AC9) names every acceptance criterion, as §5's last paragraph requires of the pair.

## Cleanup

Worktree removed, `remove_rc=0`; **106 worktrees left behind**, the baseline, with no round-k entry. Main tree at `fd892d35`, 0 tracked modifications, the same 10 pre-existing untracked entries, 0 stashes, no round-k branch. The worktree had 0 tracked modifications after the suite. No tracked file was written; every perturbation was applied to a copy under `/private/tmp/goal0005-round-k/`, and the sandboxes are deleted (1.2 MB of logs and harness scripts remain there). `nix path-info --impure --offline .#ghc-jvm-frontend` printed `/nix/store/w70i03aim3y24xfm5zr4yywvfi2inab3-ghc-jvm-frontend-0.1`; no derivation was built. No `nix-store --query --roots`; `.cache/` and `.gcroots/` untouched. My liveness predicate was shown discriminating in both directions on every poll (`ps -o pid= -p 36660` → alive, exit 0; `ps -o pid= -p 999998` → exit 1). All my processes are ended; I killed nothing that was not mine.

## Verdict

**CRITICAL 0, HIGH 0**, bounded by the coverage above: every acceptance criterion, AC1 through AC9, at `fd892d35`. **3 MEDIUM** (K-1, K-2, K-3), **4 LOW** (K-4, K-5, K-6, K-7). None restarts freeze §5 clause 1, so on this round's evidence **round K and round J are the pair**.

Two things for the governor, not verdicts. First, **K-1 through K-7 all sit in `tests/goal0005/`**, so repairing any of them commissions an eleventh round — the trap this chain has now walked into ten times. K-2 and K-3 are the only two I would not leave undeclared; K-1 is the one that matters most, because it means J-2 and J-3 are recorded as closed on controls that cannot fail. Second, the substantive point: the strategy inverted correctly but incompletely. Deleting the parsers did delete the false claims and did remove the surface the last three rounds attacked — nothing false remains in the prose today, and I verified that independently. What it did not do is remove the *ability* to reassert them: a sentence saying P04 sits at its floor still passes, with the table byte-identical and every test green, which is round G's finding 1 for the fifth time. The declared bound says that claim "now lives only in the table". It does not; it lives wherever someone writes it, and only the table is read.
