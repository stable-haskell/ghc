<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0005 — review round O, pin `32efa960`

Freeze §5's further round, and the **fourteenth** of this chain. Round N
(`092c771c`) returned no CRITICAL and no HIGH over every acceptance criterion, and
round M (`88b29e23`) was clean before it, so N and M were the pair. Then `32efa960`
— recording round N and disposing of its findings — changed `tests/goal0005/`, one
§5 source path; the classifier was byte-identical to its parent. **Round O is that
round, and with round N it is now the pair.**

A fresh read-only agent (Fable) with the adversarial-reviewer role and the validated
task file beside this report (`task.json`, `base_commit: 32efa960`).

**Verdict as reported: CRITICAL 0, HIGH 0, MEDIUM 1, LOW 4.** All five findings are
the governor's own. The governor reproduced O-1 and verified O-2, O-3 and O-4
directly before acting. Dispositions are in `oracle/0005/AC-STATUS.md`, which is
authoritative over this file.

**Three of this round's five findings are corrections to the governor's own
claims**, and they are the reason this report matters beyond its severities.

The first is the sharpest. For three rounds the governor had been reporting that the
chain was *converging*, from MEDIUM counts of 4 at round L, 2 at M and 1 at N — in
this file three times, in project memory, and in every status report. Round O showed
that to be a three-point window: counted from this file's own tables the sequence is
**C 7, D 4, E 2, F 1, G 2, H 2, I 3, J 4, K 3, L 5, M 2, N 1**, which falls to 1 at F
and rises to 5 at L. The claim is withdrawn everywhere it was made. It is exactly the
species of defect this chain exists to catch — a reading asserted past its evidence —
committed by the governor rather than found in the artifact.

The second: the figure "two earlier sweeps found ten defects between them", carried
three times in this file, had **circular provenance**. It entered in the governor's
own brief to round N, was echoed back in round N's report, and was then cited as
round N's result. No counting rule over these tables yields ten — they hold 8
findings, or 11 corrected places. Withdrawn, with the arithmetic stated.

The third: the `AUDIT-n` rename, itself a repair for an id collision the governor had
created, left two **unhyphenated** stragglers that its own hyphen-anchored scan could
not match — so the C-1 row attributed a finding to the wrong id. Corrected, and
re-verified with a pattern matching both spellings.

**O-1, the one MEDIUM, is the signature defect's eighth route.** `GAP` captured no
floor referent, so a gap sentence was compared to the summed observed gap whatever
floor it named: `P04 is twelve pair-levels above its constructed floor` passed, where
the true figure against that floor is 20, while the true `twenty` claim was refused.
The operator chose to repair rather than declare it. The repair captures the referent
and measures against the matching column; its control covers all three arms **and the
parse itself**, which matters because widening the capture back to a group that always
yields the empty string silently reinstates O-1 and an arm-only control does not catch
it.

**Provenance.** The harness refused the agent's own write to its report path, so it
returned the report as text and the governor saved it verbatim on arrival. Nothing
below is altered. One note the agent recorded about itself, kept here because it is
the third occurrence in this chain: it armed a background waiter and ended its turn,
which orphans the waiter; the governor resumed it rather than relaunching, and its
gate — never dependent on the waiter — had already run to `OK`.

---

# Goal 0005 — review round O, pin `32efa960`

**Verdict: 0 CRITICAL, 0 HIGH.** 1 MEDIUM, 4 LOW. Bounded by the coverage below: every acceptance criterion AC1–AC9 at `32efa960`, with AC1–AC5, AC7, AC8 and §12-in-suite **by execution** (`Ran 201 tests in 458.250s`, `OK`, in a detached worktree at the pin, load 2.5–4.6) and **AC6 inherited, not closed**. Nothing restarts freeze §5 clause 1; on this evidence round O and round N are the pair.

## The commit's own claims, verified rather than taken

- **Scope.** `32efa960` is `master`'s HEAD and the only commit above N's pin (`092c771c` is its parent). `git diff --numstat 092c771c..32efa960`: `MANIFEST.json` 15/5, `SHA256SUMS` 4/2, `oracle/0005/AC-STATUS.md` 37/12, round-N `REPORT.md` 124/0 and `task.json` 77/0, `tests/goal0005/test_declared_floors.py` **53/1**. `scripts/goal0005_classify.py` is blob `bab6410a` at `88b29e23`, `092c771c^`, `092c771c` and `32efa960` — byte-identical. Only `tests/goal0005/` is a §5 source path, so this round is required and covers everything.
- **Test names.** 26 at `092c771c`, **27 at `32efa960`**; sorted-name diff: none absent, exactly `test_a_duplicated_headline_list_item_is_reported` added. The three hunks are the module docstring, the new guard inside `declared()`, and the new test; no existing test body is touched. Whole suite by AST: 38 files, 201 tests, matching the gate's `Ran 201`.
- **Gate at the pin.** `nix develop --impure --offline -c timeout 7200 make goal0005-tests` detached in `/private/tmp/goal0005-round-o/wt`: `Ran 201 tests in 458.250s`, `OK`; 0 `FAIL:`/`ERROR:`/`Traceback`/`Terminated`/`make: ***`; 0 nix `building` lines; the new control ran and passed. `make validate` exit 0 (`handoff validation passed`, 8943 files on disk). Worktree afterwards: 0 tracked, 0 untracked changes.
- **Frontend guard.** `nix path-info --impure --offline .#ghc-jvm-frontend` → `/nix/store/w70i03aim3y24xfm5zr4yywvfi2inab3-ghc-jvm-frontend-0.1`, exit 0 before and after; its `--dry-run` printed nothing; the devShell dry-run lists only `…-ghc-jvm.drv` (the `mkShell` env, one marker hit), as rounds M and N established. No derivation was built.
- **Manifest.** `file_count` 8825 = `SHA256SUMS` line count; the four changed non-manifest files hash to their `SHA256SUMS` entries. Trailer `Goal-0005-Category: none (…)` present; `test_order` green in the gate at HEAD = pin.
- **The "27,844" figure** reproduces at all four pins (`938ac3fb`, `88b29e23`, `092c771c`, `32efa960`) under whole-line removal of the docstring's lines (3–126, then 3–135); the AST literal span gives 27,845 at all four, and round M's stated components (60 + 27,783) sum to 27,843. The load-bearing claim — bytes outside the docstring identical across pins — holds under every convention. Not a finding.

## Part 1 — the N-1 repair, and whether an eighth route exists

Harness: real-file mirror (`ROOT` resolves to the mirror, 0 symlinks), **unmutated baseline seen green first** (`Ran 27 tests`, `OK`), every perturbation anchored on the instrument's own `HEADLINE_LIST.search()`, `HEADLINE_ITEM.search()` and `ROW.finditer()`, each case run through `disagreements(declared(text), measured())` directly and the load-bearing ones through the whole test file on a mutant copy. 32 cases; log at `/private/tmp/goal0005-round-o/harness.log`; harness at `scratchpad/g0005/review/round_o_harness.py`.

**The commit's measurement holds, and the earlier worthless one is reproduced as worthless.** Guard neutralised (`if False and repeated:`) → `ran=27 FAILED (failures=1)`, exactly `test_a_duplicated_headline_list_item_is_reported`, `errors=0`. Guard deleted (`repeated = []`) → the same. The mutation `repeated = [] or sorted(...)` → `ran=27 OK`: it does not mutate. Under the deleted guard, `(P04 18, P04 30, …)` and `(P04 30, P04 30, …)` are **green** and the reversed order is caught only by the dict comparison — N-1 exactly. On the unmutated instrument all three routes are refused at the guard with `names ['P04'] more than once`, and the whole suite goes red 17/27.

**The new guard.** Refused: a duplicate wrapped onto a new line, with a tab, with an NBSP, and with its count in Arabic-Indic digits. An id written in Arabic-Indic or fullwidth digits (`P٠٤ 18`, `P０４ 18`) beside or in place of the true item is not a duplicate to `Counter`, but is red twice over — the list comparison (`declared {'P٠٤': 18, 'P04': 30, …}`) and the accounting invariant. Accepted, all true: reordered items, a wrap between id and count, `P04 030`. An id that also appears in the prose is not counted (the guard reads `listed` only), so nothing legitimate is refused. An eighth item with a true zero count (`P07 0`) is refused by the comparison and the invariant, which is correct: the list is of categories with nonzero fallback counts.

**An eighth route exists, and it is O-1.** Everywhere else landed where the declarations say: the constructed column falsified (green, declared), a constructed figure added to the P10 row (green, declared), Arabic-Indic digits in the headline total and a table cell (true accepted, false refused), an Arabic-Indic table id (red three ways). The one that survived is inside the sentence class the instrument says it reads.

### O-1 — MEDIUM — AC9 (freeze §2) — the word-gap parser confirms a magnitude against the observed floor whatever floor the sentence names, so a false gap claim about the constructed or per-level floor passes inside a checked sentence, and the true one is refused

**file:line at `32efa960`** `tests/goal0005/test_declared_floors.py:196` (`GAP = (P\d\d) is ([\w-]+)(?: pair-levels)? above` — no floor referent is captured), `:391-405` (each gap compared to `real[category]["now"] - real[category]["floor"]`, the summed observed gap, and to nothing else), `:43-44` (the docstring: "every gap stated in words … must … equal `now - floor`"), `scripts/goal0005_classify.py:119-122` ("those two are read by the word-gap parser; any *other* floor sentence would go unread"). Not in the "Not covered" list: `:99-101` declares the constructed **column** "parsed and never compared"; J-5 (`:164-166`) declares only the refusal of a negating sentence; K-3 (`:103-115`) declares wordings that **evade** `GAP`. This sentence does not evade `GAP`; it is read and approved.

**Input** In the classifier docstring beside `P10 is two pair-levels above`, add `P04 is twelve pair-levels above its constructed floor.` (P04 is 30 − 10 = **20** above it). Variants: `P10 is two pair-levels above its constructed floor.` (P10 has none); `P04 is twelve pair-levels above its observed floor at each level.` (6 per level); `P10 is two pair-levels above its observed floor at -O1 alone.` (1); the same false sentence in a `# comment` outside the docstring (`GAP` reads the whole file).

**Observable** All five **green**: `disagreements()` → `[]`, and the whole file `ran=27 OK` for the constructed and P10 forms, with table, headline, verdict cells and the two existing gap sentences byte-identical. The **true** sentences are refused: `P04 is twenty pair-levels above its constructed floor.` → `P04: prose says 20 above, measured 12` (2 tests red); `P04 is six pair-levels above its observed floor at -O0.` → `prose says 6 above, measured 12`. Control: `P04 is two pair-levels above its observed floor.` → red. The route is narrow — only P04 and P10 (the `above_set`) admit any gap sentence, and only with the observed summed magnitude — but it is the signature defect: a position stated relative to a floor the instrument holds a figure for (the `constructed` column is parsed) and contradicts.

**Smallest check** Declare it in "Not covered" (`GAP` reads no floor referent: a sentence about a constructed or per-level gap is compared to the summed observed gap and approved or refused on that alone); or capture an optional `(observed|constructed)` after `above its` and compare against the matching column, refusing a referent the row lacks.

**Reproduced** Yes — harness cases P1a, P1c, P1e, P1f, P1h green; P1b, P1g red; output above. Graded MEDIUM by the chain's own rule (L-1, M-1, N-1: a false claim approved inside an item the instrument calls checked); I say plainly that a governor could place it under the K-3 bound — the false part is one word in the sentence's tail — and grade LOW, that no shipped result is touched, and that a one-bullet declaration is the proportionate close. Either edits the instrument's file, a §5 path.

## Part 2 — the rename, the bridging note, N-2's declaration

Census at the pin: `AC-STATUS.md` carries 18 `AUDIT-n` citations, each resolving to one row of the AUDIT table; 16 hyphenated `N-n`, every one either round N's own N-1..N-3 (lines 25, 91, 154, 168–170) or inside the two explicit "numbered N-1..N-6 when made" bridges (lines 25, 228). No `N-4`, `N-5`, `N-6` outside the bridges. No other tracked record cites the audit's numbers except the round M `task.json` objective (`N-1`, the governor's own brief text, in the evidence directory) and the two reports the note names. Goal 0022's `N1–N6` are its own negative-case ids, unrelated.

### O-2 — LOW — AC9 — the AUDIT rename left two unhyphenated stragglers that now resolve to nothing, or to round N's N-1

**file:line** `oracle/0005/AC-STATUS.md:208` ("is the source of findings **N1 through N6** below", the round L preamble) and `:388` (C-1 row: "a commissioned verification of this file found it (**governor finding N1**, MEDIUM)"). Both present unchanged at `092c771c` (`:185`, `:363`). The heading the governor renamed was itself unhyphenated (`(N1–N6)` → `(AUDIT-1–AUDIT-6)`, word-diff line 22), so a hyphen-anchored scan is the likely reason these two were missed. **Observable** nothing is now named `N1`; the nearest id, `N-1 MEDIUM`, is round N's headline-duplicate finding, so the C-1 row now attributes the backup-ref discovery to the wrong finding — the ambiguity the rename exists to remove. The E-1/L-4 species, inside the repair for it. **Smallest check** `grep -n -E '\bN-?[1-6]\b' oracle/0005/AC-STATUS.md`, every hit round N's own or inside a bridge; rename both to `AUDIT-1` / `AUDIT-1 through AUDIT-6`. **Reproduced** by grep at both pins, output above.

### O-3 — LOW — AC9 — the bridging note's resolution rule is true for the round M report and false for the round N report

**file:line** `AC-STATUS.md:228`: "The round M and round N reports … cite them by their original numbers … a citation of `N-3` in **either** report means `AUDIT-3` here." **Measured** round M's report: `N-1 … N-6` at `REPORT.md:114, 116, 122, 126` — all the audit's; the rule is true. Round N's report: `N-1`, `N-2`, `N-3` at `:14-15, 26, 34, 63, 65, 81, 96, 104, 124` are **round N's own findings**; only `:116` ("M's confirmation of N-1…N-6") means the audit's. Read as written, the note mis-resolves eleven of twelve citations in that report. It is also silent on the round M `task.json` (`N-1`, audit's). **Smallest check** reword: round N's report uses `N-n` for its own findings; only its "Relied on" sentence, and round M's Part 3 and task objective, use the audit's old numbers. **Found by reading**, confirmed by grep.

### O-4 — LOW — AC9 — "two earlier sweeps found ten between them" has circular provenance and no stated counting rule

**file:line** `AC-STATUS.md:25`, `:91`, `:160`, presented as round N's result. **Provenance** the governor's own brief to round N, `evidence/2026-09-17-review-round-n/task.json:46` ("two independent sweeps have now found ten record defects there"); round N echoed it (`REPORT.md:22`, `:104`); the record then cites round N. **Observable** the record's own tables give **8** findings (AUDIT-1..6, M-5, M-6) or **11** corrected places (AUDIT-3, AUDIT-4 and M-6 each "in both places"); no rule yields ten, and the two sweeps are not named. Not shown false; not reproducible — the "figure carried from memory" species the brief names. **Smallest check** name the sweeps and what is counted. **Found by reading.**

### O-5 — LOW — AC9 — N-2's declaration is accurate where it was placed, and absent where the token is written

The declaration is accurate: `forced` is compared to `values == 1` (`:356`), `values` is `len(split)` from `-O0` with J-6 asserting both levels equal; `forced ⇒ values == 1` under both readings and the converse only under the observed one; the P05 quotation ("was not reached by four attempts, not that it is unreachable") is verbatim at `goal0005_classify.py:78`; both D-3 (`AC-STATUS.md:378`) and E-3 (`:369`) carry the note. A reader of the instrument or of those rows can tell which claim is checked. A reader of `scripts/goal0005_classify.py`, where the token is written (`:55-56`) and which summarises what the instrument checks (`:110-117`), cannot: that summary predates M-2 and names neither the `forced` check nor its sense (nor M-1's items-only rule or N-1's guard). It claims less than the artifact delivers, not more. **Smallest check** one clause in the classifier's declared-bounds row of `AC-STATUS.md` — declare, do not edit the §5 file for a LOW. **Found by reading.**

## Part 3 — the AC-STATUS sweep: is the rate still falling?

Re-measured at the pin: fallback **118**, rows with `now > 0` exactly the seven of the table; census P01 9 … P12 6 = **69**, N01 4 … N11 2 = **37**, 106 programs; no named component differs between levels except `P01WordArith`'s primops (as `goal0005_classify.py:49-50` states); 38 suites / 201 tests; `file_count` 8825 = `SHA256SUMS` lines; the AC6 row's **15** over `c1092769..e8d30cc9` reproduces, with **25** at `c1092769..32efa960` and **10** since `e8d30cc9`, each of the ten touching only `tests/goal0005/` and/or the classifier docstring; MEDIUM counts 4 (L), 2 (M), 1 (N) reproduce from the tables; `Ran 200 tests in 601.311s` is a true quotation of N's report; round N's cited lines (`:177, :232-238, :268, :274, :326, :330, :355-357, :70`) all point where its text says at `092c771c`; the round N `task.json` is a validated task file (`schema_version` 1, `base_commit` `092c771c`).

**Result: three record-level defects in this commit's new content** (O-2, O-3, O-4), all LOW, none a false measured figure, against zero in the previous commit's new content. The measured figures are all true; the defects are citations and provenance. The rate is **not still falling** on this commit, and the 4-2-1 "converging" sequence is a window: over the chain it runs 4, 2, 1, 2, 2, 3, 4, 3, 4, 2, 1 (D through N). One clean sweep was a signal; this one says the new failure mode is the wholesale rename rather than the transcribed number.

## Everything else

AC6 re-derived at my pin: `git diff --stat e8d30cc9 32efa960` over `frontend/ jstg2/ jvm/ nix/ flake.* Makefile profiles/ schemas/ docs/spec/ scripts/{ghc_jvm,jvm_sandbox,procgroup,goal0005_expected,goal0005_audit}.py oracle/0005/{corpus,expected}/ tests/e2e/` is **empty**; no digest can have moved since round E measured them; **the owed rerun at the completion pin stays open.** §7.2/§7.3 minimums by counted programs alone asserted by `test_counted_corpus` in my run. Both routes the M-3/M-4 declarations name were not re-run; rounds M and N reproduced them and the instrument's text is unchanged there.

## Not covered

AC6 at §10 strength (no determinism builds); `make check` as a whole (only `goal0005-tests` and `validate`); §12 clause 2 whole-corpus bundles; `jvm/rts/src` and `jvm/compiler/src` not re-read; probe6's constructed floors; native re-runs, stderr, one host/JDK/frontend, macOS only; AC-STATUS figures resting on logs, probes or disk walks outside the repository; N-2's P06-rebalanced state (reasoned from `:356`, not rebuilt); the M and N reports' own provenance claims ("saved verbatim").

## Relied on rounds M and N for

M's 19-case cell matrix and its K-3…K-7 reproductions; N's 50-case matrix over the M repairs, its depth re-measurement behind M-6, its backup-ref and untracked-path checks, and the mkShell identity of the devShell derivation; via them, H's and I's source readings and E's AC6 and §12 clause 2. I re-derived the measurement, both censuses, the byte counts (under both conventions), the test-name sets, the §5 commit counts, every cited line I relied on, and the mutation results rather than accept either round's.

## Cleanup

Worktree removed, `remove_rc=0`; **106 worktrees left**, the baseline. Main tree at `32efa960` on `master`, 0 tracked modifications, the same 10 pre-existing untracked entries, 0 stashes, no `agent/grok/goal0005-round-o` branch, the 4 backup refs untouched. No tracked file written; every perturbation on copies under `/private/tmp/goal0005-round-o/` (mirror and mutants deleted; 248K of logs and pinned file copies remain). No `nix-store --query --roots`; `.cache/` and `.gcroots/` untouched; no derivation built; the worktree's `make frontend` will have left a dangling auto GC-root link under `/nix/var`, as every earlier round's did — not touched. Liveness predicate shown both ways on every poll (`ps -o pid= -p 94735` → exit 0 while live, exit 1 after; `ps -o pid= -p 99991` → exit 1). One process trap of my own, recorded: I armed a background waiter and ended a turn; the coordinator re-woke me, and the gate — never dependent on the waiter — had run to `OK`. Zero processes of mine remain; nothing killed.

## Verdict

**CRITICAL 0, HIGH 0**, bounded by AC1–AC9 at `32efa960` as stated. **1 MEDIUM** (O-1), **4 LOW** (O-2, O-3, O-4, O-5). O-1 is an undeclared gap in `tests/goal0005/test_declared_floors.py` — the chain's recurring defect in the gap-sentence parser, on the floor-referent route rather than the prose or list routes — and touches no shipped result: fallback 118, 69/37 programs, every minimum met, 201 tests green, `validate` green. For the governor: declaring or repairing O-1 edits the instrument's file, a §5 source path, and commissions a fifteenth round either way; O-2 through O-5 sit in `oracle/0005/AC-STATUS.md` alone and commission nothing.
