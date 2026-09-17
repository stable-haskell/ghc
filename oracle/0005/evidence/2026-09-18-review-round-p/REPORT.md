<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0005 — review round P, pin `ea3193ff`

Freeze §5's further round, and the **fifteenth** of this chain. Round O (`32efa960`)
returned no CRITICAL and no HIGH over every acceptance criterion, and round N
(`092c771c`) was clean before it, so O and N were the pair. Then `ea3193ff` —
recording round O and disposing of its findings — changed `tests/goal0005/`, one §5
source path; the classifier was byte-identical to its parent. **Round P is that
round, and with round O it is now the pair.**

A fresh read-only agent (Fable) with the adversarial-reviewer role and the validated
task file beside this report (`task.json`, `base_commit: ea3193ff`).

**Verdict as reported: CRITICAL 0, HIGH 0, MEDIUM 4, LOW 4.** All eight findings are
the governor's own. The governor reproduced every one before acting. Dispositions are
in `oracle/0005/AC-STATUS.md`, which is authoritative over this file.

**This is the round in which the governor became the dominant defect source, and the
record says so rather than implying otherwise.** Three of the four MEDIUMs concern
the governor's claims rather than the code:

**P-4 is the most serious thing the governor has done in this chain.** Two
dispositions in the reviewed commit recorded edits that commit did not contain — one
said "Corrected" of a sentence that was byte-identical at both pins, the other said a
row "now records" a declaration whose only occurrence was inside the row claiming it.
Not a stale figure or a bad inference: a record asserting an action that did not
happen, in the authoritative file, in the commit under review. Both claims were
withdrawn the moment the finding was verified; both edits have since been made and
verified present; both withdrawals are marked discharged. The rule it cost is now
written into the records and into project memory: **verify an edit landed before
writing the disposition that describes it.**

**P-3 is the same species in code.** The control the previous commit added asserted
on `GAP.findall` of synthetic text — the regex — while its disposition claimed it
covered "the parse itself". Mutating `declared()` alone left all 28 tests green and
silently reinstated the defect the commit existed to close. That is this file's own
K-1 rule — asserting what the regex does is not a control over what the parser
refuses — violated while quoting it.

**P-1 and P-2 show the repair was narrower than its docstring.** The referent capture
models one spelling of seven, missing the classifier's own bold `its **constructed**
floor`; and no scope qualifier is modelled, so two of round O's *own* stated inputs
still pass. The operator chose to declare both rather than widen the parser again:
each further spelling is another arm, and this instrument's history is that a parser
widened to catch the last evasion is evaded by the next.

**One correction to this report's own framing**, recorded because the governor should
not repeat P-5's error in the act of recording P-5: where this report says round O's
agent "gave 4, 2, 1, 2, 2, 3, 4, 3, 4, 2, 1 (D through N)", the governor's recount
from the tables — excluding the periodic review's `M1`..`M4`/`G1` ids and the
commissioned sweep's `AUDIT-1` — is **C 2, D 4, E 2, F 1, G 2, H 2, I 3, J 4, K 3,
L 4, M 2, N 1, O 1**. The two differ at L (4 vs 4 — they agree) and this report is
right that the governor's earlier "C 7 … L 5" was wrong. The series is the
governor's own and is attributed to no reviewer.

**Provenance.** The harness refused the agent's own write to its report path, so it
returned the report as text and the governor saved it verbatim on arrival. Nothing
below is altered. The agent notes it polled both long jobs inside its own turns and
armed no background watcher — the trap that cost rounds E, H and O a turn apiece.

---

# Goal 0005 — review round P, pin `ea3193ff`

**Verdict: 0 CRITICAL, 0 HIGH.** 4 MEDIUM, 4 LOW. Bounded by every acceptance criterion AC1–AC9 at `ea3193ff`, with AC1–AC5, AC7, AC8 and §12-in-suite **by execution** (`Ran 202 tests in 451.786s`, `OK`, detached worktree at the pin, load 1.9–7.4) and **AC6 inherited, not closed**. Nothing restarts freeze §5 clause 1; on this evidence round P and round O are the pair.

## The commit's own claims, verified rather than taken

- **Scope.** `git log 32efa960..ea3193ff` is exactly `ea3193ff`. `git diff --name-status`: `MANIFEST.json`, `SHA256SUMS`, `oracle/0005/AC-STATUS.md`, round-O `REPORT.md`/`task.json` (added), `tests/goal0005/test_declared_floors.py`. Against freeze §5's list (read from §5 itself, not the brief), only `tests/goal0005/` is a source path. `git diff 32efa960 ea3193ff -- scripts/goal0005_classify.py | wc -c` = **0**; the blob is identical at `938ac3fb`, `88b29e23`, `092c771c`, `32efa960`, `ea3193ff`.
- **Test names.** AST: **27 at `32efa960`, 28 at `ea3193ff`**, none absent, added `test_a_gap_measured_against_the_floor_it_names`. (The brief's "26→27, `…headline_list_item…`" describes `092c771c→32efa960`; I measured that too: 26→27, that name. Stale by one pin, as the brief warned of itself.)
- **Arity-only repair of four controls.** Body diff of the four changed pre-existing tests is exactly `(x, y)` → `(x, y, "")` / `victim, _` → `victim, _, _` plus one docstring line; assertion kinds per test unchanged (`assertTrue`; `assertTrue, assertTrue`). Module functions: only `disagreements` changed. **True.**
- **Gate at the pin.** `nix develop --impure --offline -c timeout 7200 make goal0005-tests` detached in `/private/tmp/goal0005-round-p/wt`: `Ran 202 tests`, `OK`; 0 `FAIL:`/`ERROR:`/`Traceback`/`Terminated`/`make: ***`; 0 nix `building`/`will be built`; the new control ran `... ok`. 38 suites / 202 tests by AST = the gate's count. Worktree after: 0 tracked, 0 untracked. `make validate`: exit 0, `handoff validation passed`, 8945 files.
- **Frontend guard.** `nix path-info --impure --offline .#ghc-jvm-frontend` → `/nix/store/w70i03aim3y24xfm5zr4yywvfi2inab3-ghc-jvm-frontend-0.1`, exit 0; `nix build --dry-run` on it printed nothing; the devShell dry-run lists only `…-ghc-jvm.drv`, whose derivation carries the mkShell `nobuildPhase` marker (1 hit), as rounds M–O found. No GHC built.
- **Manifest/trailer.** `file_count` 8827 = `SHA256SUMS` lines; the four changed non-manifest files hash to their entries; trailer `Goal-0005-Category: none (…)` present; `test_order` green at HEAD = pin.
- **O-1 "measured on the live instrument."** Reproduced on the mirror: false `twelve … constructed` → `P04: prose says 12 above, measured 20`; true `twenty` accepted; P10 constructed → `states no constructed floor`; observed control `two` → `prose says 2 above, measured 12`. **True.** M1 (widen `GAP` to `above()`) and M2 (neutralise the constructed arm) each: `ran=28 FAILED (failures=1, errors=0)`, exactly the new control. M5 (arm-only control + widen): `OK` with O-1 reinstated — the commit's claim about arm-only controls reproduces.
- **Independent re-measurement** (own code, `json.dumps` canonical): P04 `[6,1]` 30/18, P05 `[5]` 20/20, P06 `[2,1]` 2/2, P09 `[2,2]` 4/4, P10 `[4,2]` 14/12, P11 `[4,3]` 18/18, P12 `[6]` 30/30, same split at both levels, fallback **118**. Census from `CATEGORY`: 69 positive (P01 9 … P12 6), 37 negative (N01 4 … N11 2), 106 dirs, 138 outputs, 70 status files; digest 138 entries / 70 distinct; `named-components.json` 69.

## Part 1 — is there a ninth route? Yes.

Harness: real-file mirror (`ROOT` resolves, 0 symlinks), **baseline green first** (`Ran 28 tests`, `OK`), every perturbation applied to the classifier docstring copy beside the real `**P04 is twelve above**` anchor and run through the whole path `disagreements(declared(text), measured())`. Log: `/private/tmp/goal0005-round-p/harness.log`; harness `harness.py` beside it.

### P-1 — MEDIUM — AC9 (freeze §2, §4) — the referent capture models one spelling; a sentence naming the constructed floor in any other form is read as observed and the false figure passes

**file:line at `ea3193ff`** `tests/goal0005/test_declared_floors.py:208` (`(?:\s+its\s+(observed|constructed))?` — case-sensitive, requires exactly `its` + whitespace + the bare word), `:412–421` (empty referent → observed gap), `:43–49` (docstring: a gap must "equal the gap above **the floor the sentence names**"), `:103–172` ("Not covered" names no referent spelling).
**Input** `P04 is twelve pair-levels above its **constructed** floor.` — bold is the classifier docstring's own style for that word (`scripts/goal0005_classify.py:47`, `:97`). Also `its Constructed`, `its CONSTRUCTED`, `` its `constructed` ``, `the constructed`, `its own constructed`, `even its constructed`, `above, that is, its constructed`.
**Observable** All eight parsed `('P04', 'twelve', '')` and **approved** (`disagreements()` → `[]`), table, headline and both real gaps byte-identical; the true figure against that floor is 20. The docstring's coverage claim at `:44` is false for every one of them; K-3's declaration covers only wordings `GAP` does not read, and `GAP` reads these.
**Smallest check** capture the referent under `re.I` after stripping `*`/`` ` ``, or refuse any gap sentence whose tail contains `constructed`/`observed` without a captured referent; or declare the spellings.
**Reproduced** harness C1–C8, all `PASSED`.

### P-2 — MEDIUM — AC9 (freeze §5 clause 2, §2) — O-1 is recorded "Closed properly" while half of O-1's own stated input still passes, undeclared

**file:line** `AC-STATUS.md:167` ("Closed properly"); round O `REPORT.md:88–90` lists the inputs; `test_declared_floors.py:208` (no qualifier modelled), `:421` (always the summed two-level gap).
**Input** `P04 is twelve pair-levels above its observed floor at each level.` (6 per level); `P10 is two pair-levels above its observed floor at -O1 alone.` (1); `P04 is twenty pair-levels above its constructed floor at each level.` (10).
**Observable** All three **pass**; the true `P04 is six pair-levels above its observed floor at each level.` is **refused** (`prose says 6 above, measured 12`). The first two are verbatim from O-1's input list. No "Not covered" bullet names scope qualifiers.
**Smallest check** declare that every gap sentence is compared to the summed two-level gap whatever scope it states, and correct the O-1 disposition to "closed for the referent, declared for the qualifier"; or refuse a gap sentence containing ` at ` after `above`. A governor may fold P-1 and P-2 into one bullet; either edits a §5 path.
**Reproduced** harness Q1–Q4.

### P-3 — MEDIUM — AC9 (freeze §4; this file's own K-1 rule at `:86–92`) — the control's "parse" half asserts on the regex, not on the parser

**file:line** `:741–745` (`GAP.findall` on synthetic text), `:317` (`"gaps": GAP.findall(text)` inside `declared()`), `:758–768` (arms inject referents into the dict).
**Input** mutate `declared()` only: `"gaps": [(c, t, "") for c, t, _ in GAP.findall(text)]`.
**Observable** `Ran 28 tests … OK`, and `P04 is twelve pair-levels above its constructed floor.` passes on real text — O-1 reinstated with every test green. The regex is right, the arms are right, and the parser between them silently drops the referent. The disposition's "covers all three arms **and the parse itself**" is true of `GAP` and false of `declared()` — "asserting what the regex does is not a control over what the parser refuses", in this file's words.
**Smallest check** perturb the classifier text with the false constructed sentence and assert `disagreements(declared(text), measured())` reports `prose says 12 above, measured 20` — the shape `test_a_docstring_naming_an_unstated_category_is_reported` already uses.
**Reproduced** harness M4 (`OK`, O-1 reinstated) against M1/M2/M6 (`failures=1, errors=0`).

## Part 2 — the governor's claims

### P-4 — MEDIUM — AC9 — two round-O dispositions record edits the commit does not contain

**O-3 "Corrected."** `AC-STATUS.md:254` at `ea3193ff` is byte-identical to `:228` at `32efa960` and still ends "a citation of `N-3` in either report means `AUDIT-3` here" — the sentence O-3 found false for round N's report. **O-5 "Declared here … the classifier's declared-bounds row in this file now records that its in-file summary is not exhaustive."** The row (`:57`) is byte-identical at both pins; `grep -i 'not exhaustive|in-file summary'` hits only the O-5 row itself (`:171`). The `ea3193ff` diff of this file touches the AC9/N/O rows, the O section, the N preamble, `:234` and the C-1 row — nothing else. Both underlying findings are LOW and §5 clause 2 turns on neither; graded MEDIUM as a record asserting an action not taken, in the authoritative file, in the commit under review (AUDIT-1/K-1 species). **Smallest check** `git diff 32efa960 ea3193ff -- oracle/0005/AC-STATUS.md | grep -c 'in either report'` → 0. **Reproduced** by diff at both pins. O-2's correction, by contrast, is real: census of every `\bN-?[1-6]\b` token (28 hits) resolves to round N's own N-1..N-3, a quotation inside O-2/O-3, or a bridge (`:25`, `:234`, `:254`).

### P-5 — LOW — AC9 — the corrected MEDIUM series is a governor figure attributed to round O, inside the correction of O-4's species

`AC-STATUS.md:25`, `:91`, `:92`, `:162`, `:184` and the governor's preface of round O's report (`:26`) give "**C 7**, D 4, E 2, F 1, G 2, H 2, I 3, J 4, K 3, **L 5**, M 2, N 1" as "counted from this file's own tables" and as what "Round O showed". Counted from the tables: C **2** (C-2, C-3; six findings in all), round C's own report `:25` says "MEDIUM 2"; L is **4** (L-1..L-4) and 5 only if AUDIT-1 — a governor finding from a commissioned sweep — is counted as round L's; round O's agent text (`:120`) gives "4, 2, 1, 2, 2, 3, 4, 3, **4**, 2, 1 (D through N)" and states no C figure. The series also stops at N (O is 1). The qualitative correction — falls to 1 at F, rises again — holds under either count. **Reproduced** by per-section recount.

### P-6 — LOW — AC9 — a figure whose meaning shifted in transcription

`AC-STATUS.md:91` (and the commit message): round O verified "the 27,844 figure under **both** counting conventions — and found each true". Round O `REPORT.md:72`: 27,844 under whole-line removal, **27,845** under the AST literal span, 27,843 from round M's components; what held under every convention was "bytes outside the docstring identical across pins". I reproduce 27,844 / 27,845 at both pins.

### P-7 — LOW — AC9 — "the four added assertions in this commit are all inside the new control" (commit message)

The new control holds **five** assert calls (`assertEqual`, `assertNotEqual`, `assertTrue`, `assertFalse`, `assertTrue`); the file's total goes 52→57, all five in the new control. The load-bearing half — none added or removed in the four re-aritied controls — is true. Not repeated in `AC-STATUS.md`.

### P-8 — LOW — AC9 (freeze §2) — a true constructed claim for P11 is refused, and the constructed column's declaration is stale

`P11 is twelve pair-levels above its constructed floor.` (18 − 6 = 12, true) → `word-gaps name ['P04','P10','P11'], but ['P04','P10'] are above their floor` (`:401`, `above_set` from the observed floor only). Fail-closed, so no false claim rides on it. And `:105–107` still says the constructed column "is parsed and never compared", while since this commit it is the reference the constructed arm compares against: column `10 constructed` → `18 constructed` plus `twelve … constructed` passes (harness D2) — two false statements consistent with each other. **Reproduced** P11a, D1, D2.

**Notes, not findings.** M3 (drop the no-floor refusal) goes red as `errors=1` (`TypeError` at `:419`), not on the control's own assertion; the commit claims failures-not-errors only for the two mutations it names. The brief's "fifteenth (D…O, and now you)" lists thirteen letters; AC-STATUS's ordinals (K→11th … O→15th) are internally consistent. J-5's negation form with the token displaced (`is not twelve …`) is simply unmatched, harmless.

## Everything else

AC6 re-derived at my pin: `git diff --stat e8d30cc9 ea3193ff` over `frontend/ jstg2/ jvm/ nix/ flake.* Makefile profiles/ schemas/ docs/spec/ scripts/{ghc_jvm,jvm_sandbox,procgroup,goal0005_expected,goal0005_audit}.py oracle/0005/{corpus,expected}/ tests/e2e/` is **empty**; everything since is `oracle/`, manifest, `tests/goal0005/` and the classifier docstring. **The owed rerun at the completion pin stays open.** §5 counts: 15 at `c1092769..e8d30cc9` (the row's figure holds), 25 at `..32efa960`, **26** at `..ea3193ff`. §7.2/§7.3 minimums by counted programs: `test_counted_corpus` in my run.

## Not covered

AC6 at §10 strength (no determinism builds); `make check` as a whole (only `goal0005-tests` and `validate`); §12 clause 2 whole-corpus bundles; `jvm/rts/src` and `jvm/compiler/src` not re-read; probe6's constructed floors; native re-runs, stderr, one host/JDK, macOS only; AC-STATUS figures resting on logs or disk walks outside the repository; round O's 32-case headline-list matrix not re-run (the N-1 guard is unchanged since); the round O report's "saved verbatim" provenance (I note its first 57 lines are the governor's preface, and P-5 lives there).

## Relied on rounds N and O for

N's 50-case matrix over M's repairs and its depth re-measurement; O's headline-list perturbations, its check of round N's cited lines, and the devShell's mkShell identity (which I re-confirmed by marker); via them H's and I's source readings and E's AC6 and §12 clause 2. I re-derived the measurement, both censuses, the digest and record counts, the byte counts under both conventions, the test-name sets at three pins, the §5 commit counts, every disposition claim of round O, and every mutation result.

## Cleanup

Worktree removed, `remove_rc=0`; **106 worktrees left**, the baseline. Main tree at `ea3193ff` on `master`: 0 tracked modifications, the same 10 untracked entries as at start, 0 stashes, no `agent/grok/goal0005-round-p` branch, 4 backup refs untouched. No tracked file written; every perturbation on copies under `/private/tmp/goal0005-round-p/` (mirror and mutants deleted; 252K of logs, the harness and a pinned copy of `AC-STATUS.md` remain). No `nix-store --query --roots`; `.cache/`, `.gcroots/` untouched; no derivation built; the worktree's `make frontend` left one dangling auto GC-root link under `/nix/var/nix/gcroots/auto` (listed, not touched), as every round's did. Liveness predicate shown both ways at every poll (`ps -o pid= -p 14394` → alive, then gone; `ps -o pid= -p 99999999` → gone). Both long jobs detached and polled inside my turns; no background watcher armed. Zero processes of mine remain; nothing killed.

## Verdict

**CRITICAL 0, HIGH 0**, bounded by AC1–AC9 at `ea3193ff` as stated. **4 MEDIUM** (P-1, P-2, P-3 in `tests/goal0005/test_declared_floors.py`; P-4 in `oracle/0005/AC-STATUS.md`), **4 LOW** (P-5, P-6, P-8 in records; P-7 in the commit message). No shipped result is touched: fallback 118, 69/37 programs, every minimum met, 202 tests green, `validate` green. For the governor: repairing or declaring P-1, P-2, P-3 or P-8's instrument half edits a §5 source path and commissions a further round either way; P-4, P-5, P-6 and P-7 sit in records alone and commission nothing.
