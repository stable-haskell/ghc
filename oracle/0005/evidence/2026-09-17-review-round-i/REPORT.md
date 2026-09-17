<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0005 — review round I, pin `e95489f4`

Freeze §5's further round. Round H (`a8ff2f4f`) returned no CRITICAL and no HIGH
over every acceptance criterion, and round G (`c2e983b5`) was clean before it, so
H and G were the pair. Then `e95489f4` — recording round H and disposing of its
two findings — changed `scripts/goal0005_classify.py` **and** `tests/goal0005/`,
two §5 source paths above H's pin. **Round I is that round, and with round H it
is now the pair.**

A fresh read-only agent with the adversarial-reviewer role and the validated task
file beside this report (`task.json`, `base_commit: e95489f4`, key set identical
to rounds C through H).

**Verdict as reported: CRITICAL 0, HIGH 0, MEDIUM 3, LOW 1.** All four findings
are the governor's own; three are defects in `e95489f4` itself. The governor
reproduced every one before repairing it. Dispositions are in
`oracle/0005/AC-STATUS.md`, which is authoritative over this file.

**This round closed the last standing source-reading gap**: it read
`jvm/compiler/src` line by line — all 7 files, 3,794 lines — which only round D
had done, and found no CRITICAL and no HIGH. With round H's line-by-line reading
of `jvm/rts/src`, both halves of the JVM implementation have now been read
end to end by an independent reviewer.

**It was sent to attack the instrument, and it succeeded.** `e95489f4` claimed its
extended `test_declared_floors.py` checked "the sentences naming which categories
reach one value, sit at their observed floor, or stand above it". It checked a
**prefix** of each sentence: appending ", and so does P04" after the fixed phrase
restored round G's finding 1 in substance, with the table byte-identical and all
ten tests green. That is the second consecutive round in which the instrument
written to end this sequence was itself evadable, and round I's closing judgement
is worth preserving: the defect "has moved, not closed — from the table to the
headline to the prose to the tail of the prose sentence."

**Provenance.** The harness refused the agent's own write to its report path, so
it returned the report as text and the governor saved it verbatim on arrival.
What follows is that text unaltered.

---

# Goal 0005 — review round I, pin `e95489f4`

**Verdict: 0 CRITICAL, 0 HIGH.** 3 MEDIUM, 1 LOW. Bounded by the coverage below: every acceptance criterion, AC1–AC9, at `e95489f4`, with AC1–AC5, AC7, AC8 and §12 **by execution** and AC6 inherited.

## The claim I was sent to test — falsified again, in the same paragraph

`e95489f4` says its extended `test_declared_floors.py` "now checks all three parts against the measured corpus … the sentences naming which categories reach one value, sit at their observed floor, or stand above it". It does not check the sentences. It checks a **prefix** of each sentence, and the rest of the sentence is free to contradict it.

---

## I-1 — MEDIUM — AC9 (freeze §2, §7.5, §4) — the prose parsers constrain only the text before a fixed phrase, so round G's finding 1 can be restored in a trailing clause with every test green

**file:line at `e95489f4`** `tests/goal0005/test_declared_floors.py:86-88` (the three prose regexes), read at `:148-156` and compared at `:216-224`.

```
FORCED   = r"((?:P\d\d(?:,\s*| and )?)+) each reach one value here"
AT_FLOOR = r"((?:P\d\d(?:,\s*| and )?)+) sit exactly at their observed floors"
ABOVE    = r"\*\*((?:P\d\d(?:,\s*| and )?)+) do not\.\*\*"
```

Each captures only the run of category ids **immediately preceding** the literal phrase. `cats()` is then run over that group, never over the sentence. Anything after the phrase is invisible.

**Concrete input** One line of `scripts/goal0005_classify.py:80`, table untouched:

```
- P06, P09 and P11 sit exactly at their observed floors: their programs are already
+ P06, P09 and P11 sit exactly at their observed floors, and so does P04: their programs are already
```

**Observable wrong result** The paragraph now asserts P04 sits at its observed floor. Its own table two lines above says `P04 … now 30, floor 18 obs … TWELVE ABOVE` and its own next sentence says `**P10 and P04 do not.**` That is G-1 verbatim in substance — the defect the commit says the instrument ends — and the gate is green.

**Reproduced** Full unittest run on a copy tree (symlinked `oracle/`, byte-identical test file, the one-line classifier change above):

```
$ diff wt/scripts/goal0005_classify.py probe/tree/scripts/goal0005_classify.py
80c80
< P06, P09 and P11 sit exactly at their observed floors: their programs are already
---
> P06, P09 and P11 sit exactly at their observed floors, and so does P04: their programs are already
$ diff wt/tests/goal0005/test_declared_floors.py probe/tree/tests/... → test file IDENTICAL
$ (table rows) → TABLE IDENTICAL
$ cd probe/tree && python3 -m unittest discover -s tests/goal0005 -p 'test_declared_floors.py'
..........
Ran 10 tests in 0.193s
OK
```

The same mechanism passes on the other two sentences:

| perturbation | result |
|---|---|
| `… each reach one value here, and so does P04, but …` | **passes** |
| `**P10 and P04 do not.** P06 does not either.` | **passes** |
| `… observed floors, and so do P04, P10 and P12: …` | **passes** |
| G-1 restored *inside* the group (`P04, P06, P09 and P11 sit …`) | caught — H-1's control works |

**A second route to the same place.** `declared()` uses `.search()`, which takes the **first** match in the whole file. Inserting a correct decoy sentence earlier in the docstring disarms the check on the real one:

```
+ In short P06, P09 and P11 sit exactly at their observed floors.
  Two floors answer two different questions, …
```
with the real sentence falsified → **passes**.

**Smallest check** Extract the whole sentence, not the pre-phrase group: match from the phrase back to the previous sentence terminator and forward to the next one, and run `cats()` over that span; equivalently, assert no `P\d\d` occurs between the phrase and the terminator. Add an assertion that each prose regex matches **exactly once** in the file, which closes the decoy route.

**Why MEDIUM, not HIGH** No shipped result moves; freeze §1 grades an undeclared instrument gap MEDIUM, and §2 makes it "at least MEDIUM". H-1, the identical defect class one commit earlier, was graded MEDIUM. Nothing here is a wrong answer from a generated program or a refusal where an answer is due.

---

## I-2 — MEDIUM — AC9 (freeze §2, §4) — the "gap stated in words" check fails open four ways and is outside the raise-on-no-match guard

**file:line at `e95489f4`** `tests/goal0005/test_declared_floors.py:89-92` and `:155`; the guard that does not cover it is `:141-147`; the control that does not cover it is `:293-301`.

```
GAP   = re.compile(r"(P\d\d) is (\w+)(?: pair-levels)? above")
WORDS = {zero … twenty}
"gaps": {c: WORDS[w] for c, w in GAP.findall(text) if w in WORDS}
```

Four fail-open paths, each reproduced against the real file (measured P04 gap is 12):

| input at `scripts/goal0005_classify.py:83` | why it escapes | result |
|---|---|---|
| `**P04 is thirty above**` | `thirty` ∉ `WORDS`; `if w in WORDS` drops it | **passes** |
| `**P04 is 30 above**` | `\w+` matches digits; `"30"` ∉ `WORDS` | **passes** |
| `**P04 stands thirty pair-levels above the floor**` | `GAP` is absent from the required-to-parse list at `:141-147`, so no match raises nothing | **passes** |
| `**P04 is twelve above**, and P13 is nine above` | `if category in real` at `:226` drops unknown ids | **passes** |
| `**P04 is thirteen above**` / `zero above` | in range | caught (controls work) |

The table's own magnitude token is unchecked too: `:195-197` tests only the at-floor/ABOVE polarity, so `TWELVE ABOVE` → `TWO ABOVE` on `:61`, and `TWO ABOVE` → `TWELVE ABOVE` on `:60`, both **pass**.

`test_a_paragraph_that_stops_parsing_is_reported` (`:293-301`) exercises `HEADLINE_TOTAL`, `AT_FLOOR`, `ABOVE`, `FORCED`. `HEADLINE_LIST` and `GAP` are not in that loop.

**Smallest check** Match `(P\d\d) is ([\w-]+)(?: pair-levels)? above` and **fail** when the captured token is neither in `WORDS` nor a decimal, instead of dropping it; fail on a gap naming a category absent from the measurement; add `GAP` and `HEADLINE_LIST` to the `:141-147` list; compare the verdict column's magnitude word against `now - floor`.

**Reproduced** by the probe harness against the real file; every row above is an observed run.

---

## I-3 — MEDIUM — AC9 — two records claim coverage the instrument does not have; one is the sentence H-1 already falsified, left unrepaired

**(a)** `scripts/goal0005_classify.py:100-105`: "*`test_declared_floors.py` now checks all three parts against the measured corpus: … and the sentences naming which categories reach one value, sit at their observed floor, or stand above it*". Given I-1, the sentences are not checked; their prefixes are. This is the same species as H-1's "so the fifth such error fails a gate", one commit later.

**(b)** `oracle/0005/AC-STATUS.md:32` (the "named-component record" deliverable row) still reads: "*…checks the declared floor table in `scripts/goal0005_classify.py`'s docstring against them, so a **fifth hand-written error in that paragraph fails a gate** instead of waiting for a sixth reviewer (round G, finding 1).*" `e95489f4` did not touch that sentence:

```
$ git diff a8ff2f4f..e95489f4 -- oracle/0005/AC-STATUS.md | grep "fifth hand-written"
(no output)
$ git show e95489f4:oracle/0005/AC-STATUS.md | grep -n "fifth hand-written"
32: | named-component record | … so a fifth hand-written error in that paragraph fails a gate …
```

H-1 falsified that claim at the previous pin; the commit that disposed of H-1 corrected the classifier's copy and the test's copy and left this one standing. I-1 shows a sixth error in that paragraph still does not fail a gate. The test's "Not covered" list (`:51-54`) declares that AC-STATUS's **figures** are read by no instrument; it does not declare that AC-STATUS's **claim about the instrument** is stale, so this gap is undeclared.

**Why MEDIUM, not LOW** This is not a stale count. It asserts, in the file that states it "is authoritative over every other document in this goal", the exact property two consecutive rounds have now falsified — the E-1 precedent, which was graded MEDIUM "because the previous three were bare omissions while this one gave a reason its own diff refutes".

**Smallest check** For (a), correct the sentence or close I-1. For (b) no instrument is available (declared); the repair is to correct the row — or, since the same claim has now been written three times and falsified twice, to delete the claim and cite the AC9 row instead.

**Found by reading**, with the reproductions of I-1 and I-2 as the evidence.

---

## I-4 — LOW — AC9 — hand-written claims elsewhere in the paragraph that no parser reads and no "Not covered" entry names

`tests/goal0005/test_declared_floors.py:45-60` names four uncovered items (constructed floors, the operator's cost decision, the AC-STATUS copy, `named-components.json`'s values). It does not say that only three sentences of the paragraph are parsed. Each of these was perturbed to a false value and **passed**:

| claim | locus |
|---|---|
| `against a balanced \`[3,3]\`` / `\`[4,3]\`` | `:83`, `:84` |
| `moving two programs to the minority value would take it from 30 to 18` | `:84-85` |
| `six of its seven programs share one \`alt_types\` set` | `:83-84` |
| `no named component differs between the two levels except \`P01WordArith\`'s primop set` | `:48-50` |
| the P12-proof and P05-measurement sentences | `:66-78` |
| a false claim inserted into the uncovered-dimensions paragraph | `:22-27` |

LOW because the table, the headline and the three checked sentences between them pin every per-category number, so each of these is a restatement a reader can re-derive from checked figures.

---

## What I checked that holds

**The scoping decision is right and hides nothing.** The prose comparison is restricted to categories with a nonzero `now` (`:216`), but `stated[label]` is compared by **exact set equality**, so naming a zero-collision category inside a sentence is caught, and the headline-list check (`:206-208`) independently pins that P01, P02, P03, P07 and P08 have `now == 0`. Measured at the pin: P01 9 programs/0 collisions, P02 6/0, P03 7/0, P07 5/0, P08 4/0. The three prose sets partition the seven colliding categories exactly — forced {P05,P12} ∪ at_floor {P06,P09,P11} ∪ above {P04,P10} — so *within* a sentence the check is complete. The hole is the text after the sentence, not the scoping.

**The headline and table checks are sound.** 118 → 119 caught; P04 30 → 31 caught in both total and list; a bogus `P13 7` in the list caught; dropping the P04 row while adding a decoy P02 row to keep 7 rows caught (`P04: 30 pair-levels on the fallback, named in no row`). All five required parsers really do raise on rewording (five separate probes, each giving the intended message).

**H-2's repair is complete for the category field, and its declared half is honest.** `measured()` groups from each program's `CATEGORY` file; the new test keys `named_components` off the corpus. I verified the record independently rather than against itself: every value in `oracle/0005/named-components.json` re-derives **exactly** from `oracle/0005/evidence/2026-09-17-classifier-round-f/verdicts-after.json` (0 disagreements over 69 programs × 2 levels × their named keys), all 138 digests in `verdict-digest.json` recompute **exactly** from the same file with the pin's own `canonical()`, and 0 records disagree with their `CATEGORY` file. The gap is not larger than stated.

**The classifier edit is provably non-executable.** `ast.dump` equal after removing the module docstring; a line-number-insensitive census of all 37 code objects (name, argcount, flags, `co_code`, non-code consts, names, varnames) identical. `marshal.dumps` differs, but only because the docstring's line count changed — round F's marshal method does not generalise to a docstring that changes length, which is why I used the line-insensitive form.

**`jvm/compiler/src` read line by line — the standing gap only round D had covered.** All 7 files, 3,794 lines (`Jstg` 131, `LocalFunctions` 174, `Main` 224, `Reader` 348, `Primops` 519, `Admission` 628, `Codegen` 1,769). **No CRITICAL, no HIGH.** On the reviewer role's points: `Admission` fails closed everywhere (`reps`, `lit`, `expr`, alt types and rhs kinds all end in a `default -> refuse`; `ADDR` and `VEC` are refused), and a `let`-bound closure that is neither a join point nor a local known function is refused at `Admission.java:392-394`, which is §7.8's core. `LocalFunctions.of` is a shrinking fixed point, so it terminates and yields the largest §7.6 set; `walk` guards its recursion. `Codegen` leaves no live Haskell state in Java locals across a safe point: every non-tail call reserves, then pushes the continuation's live set words-then-refs (`:739-754`) and the return block pops refs-then-words in reverse (`:1102-1120`) — INV-STACK-003. A self tail call computes a parallel assignment into temps **before** the fuel poll (`:768-804`), so a zero-fuel yield writes the new arguments and re-enters at the loop label rather than growing the Java stack (INV-STACK-001/005). `run()`'s `tableswitch` default calls `Fiber.fault`. `Main` maps `StackOverflowError` to the frozen phrase and exit 3 at all three recursion sites, and `Main:184-199`'s F4 refuse-and-re-emit loop refuses strictly one more binding per round, so it terminates. `writeJar` sorts entries and fixes times — AC6's byte-identity precondition. One note, not a finding: `Codegen.repOf` (`:1581-1587`) reports a non-ref free variable as `Rep.INT` whatever its real representation, but its only consumers are `laneCountsOfReps` and `capacity`, which count lanes, so no observable effect.

**§7.4 order.** `e95489f4` carries `Goal-0005-Category: none (…)` with a reason, the form §7.4 allows; `test_order` passes 7/7 with `HEAD` = the pin.

## Verified by running

| Run | Criterion | Result |
|---|---|---|
| `nix develop --impure --offline -c timeout 7200 make goal0005-tests` | AC1–AC5, AC7, AC8, §7.1–§7.5, §12 | **184 tests, OK, 2,978.6 s, exit 0**, 38 suites, 0 FAIL/ERROR/Traceback/Terminated |
| `python3 scripts/validate_handoff.py` | integrity | rc 0, 23 goals, **8,830 files** |
| `test_declared_floors.py` + **32 perturbations** | §7.5, §2, §4 | 10/10 green; 7 controls reproduce; **13 false edits pass** |
| full-tree unittest on a perturbed copy | §2, §4 | 10/10 OK with G-1 restored in substance |
| `named-components.json` re-derived from `verdicts-after.json` | §7.5 | 0 disagreements; digest recomputes exactly |
| classifier `a8ff2f4f` vs `e95489f4` | §7.5 | docstring-only, 37/37 code objects identical |
| `nix path-info --impure --offline .#ghc-jvm-frontend` | rule 5 | store path printed; nothing built. `nix develop --impure --offline -c true` built nothing |

184 = round H's 180 + the 4 tests `e95489f4` adds to `test_declared_floors`. The six lines printed after `OK` are `goal0005_expected.py` output from `test_expected`'s synthetic temp corpus (`P1`/`N1`, not real programs) — benign, as round H recorded. `d9c-attribution-probe-check` did not run (it is in `make check`, not `goal0005-tests`).

## What I did **not** cover

- **`make check` as a whole.** Not run: `tests/e2e/`, `backend-tests`, `foundation-tests`, `adapter-tests`, `jstg2-tests`, `source-verify`, the provenance targets, `d9c-attribution-probe-check`.
- **AC6 at §10's full strength — I ran no determinism builds, and I inherit the standing gap rather than closing it.** I strengthened the argument: `e8d30cc9..e95489f4` changes **no** build-affecting path at all — the diff over `frontend/ jstg2/ jvm/ nix/ flake.nix flake.lock Makefile profiles/ schemas/ docs/spec/ scripts/ghc_jvm.py oracle/0005/corpus/ oracle/0005/expected/` is empty, and the only §5 source edits in that range are `tests/goal0005/` and the classifier's docstring, proved non-executable above. So no digest can have moved since round E's 3 clones × 212 builds at `e8d30cc9`. **The owed rerun at the completion pin remains open.**
- **§12 clause 2**, the whole-corpus `make goal0005-bundles` (138 bundles); I ran `test_bundle`'s 6 tests inside the suite.
- **`jvm/rts/src`** — round H's line-by-line reading, not repeated.
- **The probe6 construction** behind P04's constructed 10 and P11's 6 — declared, not derivable from the corpus.
- **Native re-runs**; stderr not compared; one host, one JDK, one frontend build; macOS only.
- Whether `named-components.json` would still reproduce after a *future* corpus change — I verified freshness at this pin only.

## What I relied on rounds G and H for

- **Round H** (`a8ff2f4f`): its line-by-line reading of `jvm/rts/src` (11 files, 1,690 lines) — I did not repeat it. I re-derived H-1 and H-2's own measurements at my pin rather than accepting them, and re-ran the whole suite at my pin.
- **Round G** (`c2e983b5`): its enumeration of `c2e983b5`'s 13-insertion/0-deletion existing-test change under rule 2.
- **Round E** (`e8d30cc9`): AC6 at full strength and §12 clause 2 — not re-run by F, G, H or me.
- **Round D** (`554ce346`): nothing — I re-read `jvm/compiler/src` line by line myself, closing that standing gap.
- The union of round H's coverage (AC1–AC9) and mine (AC1–AC9) names every acceptance criterion, as §5's last paragraph requires of the pair.

## Cleanup

Worktree removed, `remove_rc=0`; **106 worktrees left behind**, the baseline, with no round-i entry. Main tree at `e95489f4`, 0 tracked modifications, the same 10 pre-existing untracked entries, 0 stashes, no round-i branch. No tracked file was written; every perturbation was applied to a copy or to a rebound path. No `nix-store --query --roots`; no derivation built.

## Verdict

**CRITICAL 0, HIGH 0**, bounded by the coverage above: every acceptance criterion, AC1 through AC9, at `e95489f4`. **3 MEDIUM** (I-1, I-2, I-3), **1 LOW** (I-4). None restarts freeze §5 clause 1, so **round I and round H are the pair** and §5 clause 1 is met on this round's evidence.

Two cautions for the governor, not verdicts. First, **I-1 and I-2 both sit in `tests/goal0005/`**, which §5 names, so repairing either commissions a seventh round; I-3(b) is in `oracle/` alone and can be repaired without one. If the aim is to close the pair at this pin, the proportionate move is to repair I-3(b) (an `oracle/` edit) and **declare** I-1 and I-2 in the instrument's "Not covered" list — except that a declaration cannot be written there either, since that file is a §5 source path. That is the trap this chain keeps walking into, and it is now the seventh consecutive round in which the dispositions of the previous round contained the next round's finding. Second, the substantive point: the five-round sequence of hand-written errors in this paragraph is **still not ended**. It has moved, not closed — from the table to the headline to the prose to the tail of the prose sentence. The instrument now covers three sentence prefixes and a table; the paragraph remains hand-written everywhere else, and an author who appends a clause gets no signal.
