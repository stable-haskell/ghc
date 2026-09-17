<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0005 — review round N, pin `092c771c`

Freeze §5's further round, and the **thirteenth** of this chain. Round M
(`88b29e23`) returned no CRITICAL and no HIGH over every acceptance criterion, and
round L (`938ac3fb`) was clean before it, so M and L were the pair. Then `092c771c`
— recording round M and disposing of its findings — changed `tests/goal0005/`, one
§5 source path; the classifier was byte-identical to its parent. **Round N is that
round, and with round M it is now the pair.**

A fresh read-only agent (Fable) with the adversarial-reviewer role and the validated
task file beside this report (`task.json`, `base_commit: 092c771c`).

**Verdict as reported: CRITICAL 0, HIGH 0, MEDIUM 1, LOW 2.** All three findings are
the governor's own. The governor reproduced N-1 and N-3 directly. Dispositions are in
`oracle/0005/AC-STATUS.md`, which is authoritative over this file.

**Two results here matter beyond their severities.**

First, **the chain is converging**: 4 MEDIUM at round L, 2 at round M, 1 at round N.
And round N's automated sweep of `AC-STATUS.md` found **zero new false claims** — the
first clean sweep after two earlier sweeps found ten between them. Everything the
previous commit added reproduces, and the older content re-measured here reproduces
too. The file's defect rate is falling rather than merely diluted.

**Second, N-1 is this chain's signature defect on its seventh appearance**, and the
narrowest yet: the headline's per-category list admitted a *repeated* id, and the
dict built from `findall` keeps the **last**, so a false item placed **first** — where
a reader's eye lands — passed with the table byte-identical, while the reversed order
was caught. That is exactly J-3's mechanism, which the table has guarded since
`9e1f027f`, in the list round M had just closed against prose but not against
repetition. The governor reproduced all three routes before repairing.

**N-2 is a definitional split, not an error in either place.** The instrument checks
`forced` against `values == 1` — one *observed* value — while the D-3 and E-3 rows of
`AC-STATUS.md` define the word by *reachability*. One direction holds under both
readings; the other holds only under the observed one, and round N constructed the
corpus state that separates them. Both the instrument's docstring and those two rows
now say which meaning the checked token carries.

**Provenance.** The harness refused the agent's own write to its report path, so it
returned the report as text and the governor saved it verbatim on arrival. Nothing
below is altered.

---

# Goal 0005 — review round N, pin `092c771c`

**Verdict: 0 CRITICAL, 0 HIGH.** 1 MEDIUM, 2 LOW. Bounded by the coverage below: every acceptance criterion AC1–AC9 at `092c771c`, with AC1–AC5, AC7, AC8 and §12-in-suite **by execution** (`Ran 200 tests in 601.311s`, `OK`, in a detached worktree at the pin, load 2.7–7) and **AC6 inherited, not closed**. Nothing restarts freeze §5 clause 1; on this evidence round N and round M are the pair.

## The commit's own claims, verified rather than taken

- **Scope.** `092c771c` is HEAD and the only commit above M's pin. `git show --stat`: six files — `MANIFEST.json`, `SHA256SUMS`, `oracle/0005/AC-STATUS.md`, the round-M `REPORT.md`/`task.json`, and `tests/goal0005/test_declared_floors.py`. `git diff 092c771c~1 092c771c -- scripts/goal0005_classify.py` is **empty**; bytes outside the classifier docstring are 27,844 at `938ac3fb`, `88b29e23` and `092c771c` (cut out with `ast`). Only `tests/goal0005/` is a §5 source path, so this round is required and covers everything.
- **Test names.** AST over `test_declared_floors.py`: 20 at `938ac3fb`, 24 at `88b29e23`, **26 at `092c771c`**; absent `[]`; added exactly `test_prose_inside_the_headline_list_is_reported` and `test_a_forced_token_that_contradicts_the_value_count_is_reported`. The brief's "16 to 20, five absent" describes `fd892d35`, not this commit (a brief error, as round M also recorded). Whole suite: 38 files, 200 tests, matching the gate's `Ran 200`.
- **Gate at the pin.** `nix develop --impure --offline -c timeout 7200 make goal0005-tests` detached in `/private/tmp/goal0005-round-n/wt`: `Ran 200 tests in 601.311s`, `OK`; 0 `FAIL:`/`ERROR:`/`Traceback`/`Terminated`/`make: ***`; 0 tracked modifications in the worktree afterwards. `make validate` passed (8941 files on disk). `test_order` green at HEAD = pin; trailer `Goal-0005-Category: none (…)` present.
- **Frontend guard.** `nix path-info --impure --offline .#ghc-jvm-frontend` → `/nix/store/w70i03aim3y24xfm5zr4yywvfi2inab3-ghc-jvm-frontend-0.1`, exit 0 before and after; its `--dry-run` printed nothing. A dry-run of the devShell listed one derivation, `…-ghc-jvm.drv`: inspected with `nix derivation show`, it is the `mkShell` env itself (markers `mkShell`, "existence of this path is not guaranteed", 0 inputs to build), which `nix develop` never realises. No derivation was built.
- **Records claimed by the M row / M-5 / M-6.** `file_count` 8821 = `SHA256SUMS` lines at `88b29e23` (8823 = 8823 at the pin); SHA256SUMS matches all four changed non-manifest files; `refs/backup/pre-reword-{f144bb09,7d06817a,717e4402}` exist, `merge-base --is-ancestor` confirms the chain, `git diff 717e4402 b731feba` empty; `git ls-files` returns nothing for ac10-review-13/-14/-15 (tracked: 1–7, 10, 16–18). Depth re-measured with the pinned frontend (my `depth.py`, 232 documents, N11OptionsHpc refused at the frontend as designed): the five past 128 are `N08JoinOverflow`, `N08LocalOverflow`, `P04DoubleLitCase`, `P04FloatLitCase`, `P03SignedSweep` — two negative, three positive, exactly M-6. My counter reads each depth one lower than the record (212/209/163/163/136 vs 213/210/164/164/137): a counting-convention offset, not a disagreement about which programs cross 128.

## Part 1 — has the floor claim moved again?

Harness: real-file mirror (`ROOT` resolves to the mirror, no symlink), **unmutated baseline seen green first** (`ran=26 failures=0 errors=0 OK`), every perturbation anchored on the instrument's own compiled regexes (`HEADLINE_LIST.search()`, `ROW.finditer()`), each case run through the full test file and through `disagreements(declared(text), measured())` directly. 50 cases; log at `/private/tmp/goal0005-round-n/harness.log`.

Every place a `Pnn` and a number can sit was tried. The table cells (`programs`, `values`, `split`, `now`, `floor obs`, both poles of the verdict, the magnitude word, the `forced` token), the headline total, the gap sentences, a true row in another docstring (red, at the one control M-4 declares), a near-miss row (green, inside M-3/K-3's declared bound), the `constructed` column (green, declared), prose after the closing paren (green, K-3): all land where the declarations say. **One route inside the checked list is open and undeclared** — N-1.

### N-1 — MEDIUM — AC9 (freeze §2) — the headline's per-category list accepts a duplicated item, and the last one wins, so a false item placed before the true one passes with the table byte-identical

**file:line at `092c771c`** `tests/goal0005/test_declared_floors.py:177` (`HEADLINE_ITEM_LIST` admits a repeated id), `:274` (`{c: int(n) for c, n in HEADLINE_ITEM.findall(listed)}` — a later duplicate silently replaces an earlier one), `:355-357` (compared to `want` only). Claims contradicted: the refusal text at `:268-270` ("this list is checked, so a claim cannot ride inside it"), the docstring `:35-38`, `scripts/goal0005_classify.py:111-113`. Not in the "Not covered" list `:92-148`. The table has this guard (`:232-238`, J-3); the list does not.

**Input** In the classifier docstring `:33-34`, `(P04 30, P05 20, …)` → `(P04 18, P04 30, P05 20, P06 2, P09 4, P10 14, P11 18, P12 30)`. `P04 18` states P04's fallback count as 18 — its observed floor.

**Observable** 26/26 green; `disagreements()` → `[]`. Bound: the reversed order `(…, P12 30, P04 18)` is caught (`headline list: declared {'P04': 18, …}, measured {'P04': 30, …}`, 2 red), so this is J-3's species exactly — an earlier false copy, which is the one a reader sees, disarmed by a later true one. `(P04 30, P04 30, …)` is also green: there is no distinctness guard at all.

**Smallest check** `Counter` the ids from `HEADLINE_ITEM.findall(listed)` and raise on any that occurs twice, mirroring `:232-238`, with a control that doubles an item in place inside the parenthetical and calls `declared()` inside `assertRaises`.

**Reproduced** Yes — harness cases HL1 (green), HL1b (caught), HL1c (green), output above. Graded MEDIUM by the chain's own consistent rule (J-3 and M-1 were MEDIUM for the same mechanism in the table and in this list); I say plainly it is the smallest of its kind — the false item sits visibly beside the true one — and no shipped result is touched.

### Repair 1 otherwise holds

Refused, each with the M-1 message and `failures` not `errors`: a `#` comment, a leading `+`, a trailing comma, an empty parenthetical, a semicolon separator, a missing comma, a zero-width space, nested parentheses, a one-digit id, `P04 30 at floor`, and M-1's own perturbation. Accepted, all legitimate and all true values: NBSP, tab, a wrap between `Pnn` and its count, reordered items, `P04 030`, and Arabic-Indic digits (`\d` is Unicode; `int('٣٠')` is 30). **An eighth item parses** — `(…, P12 30, P07 4)` passes `fullmatch` and is caught only by the measured comparison, so a legitimate eighth category is not rejected. Prose inside the total's own sentence breaks `HEADLINE_TOTAL` and is refused as "occurs 0 times". Mutation: neutralising the `fullmatch` guard, or widening `HEADLINE_ITEM_LIST` to `.*`, turns `test_prose_inside_the_headline_list_is_reported` red with `failures=1 errors=0` — the commit's claim holds.

### N-2 — LOW — AC9 — `forced ⇔ values == 1` is sound under the instrument's own definition and true today, but not under the definition the records give the token

**file:line** `:326` (the comparison) and `:330` ("forced means the programs sit on one value"), `:39-40` — the **observed** reading. Against `oracle/0005/AC-STATUS.md:353` (D-3: "forced -- one reachable value, so every same-category pair collides however the corpus is written") and `:344` (E-3, same wording) — the **reachability** reading — and the classifier's own `:71-78`, which says P05's single value "was not reached by four attempts, not that it is unreachable".

**Which direction.** `forced ⇒ values == 1` always holds (a forced category cannot exhibit two values). `values == 1 ⇒ forced` does not: a category can sit on one of several reachable values. **Concrete state** (`forced_probe.py`): P06 re-balanced so its three programs share the value `P06Bool` already has, table and headline told truthfully (`P06 3 programs, 1 value, split [3] now 6, floor 6 obs at floor`; `P06 6`; total 122). The instrument reports `P06: verdict 'at floor' says not forced, but the category has 1 value(s)` and goes green only with `at floor, forced` — a reachability claim the pin's own corpus refutes (P06 exhibits `1` and `many`). So the rule **refuses a true table** under the records' definition, and under the instrument's definition it makes `forced` redundant with the `values` column rather than a claim. True today because P05 and P12 are the only one-value rows and both are argued forced (P12 proven, P05 measured). Mutation `values == 1` → `values <= 1` leaves the suite green (same today); `== 2` is caught; dropping the comparison turns `test_a_forced_token…` red with `failures=1`.

**Smallest check** State in the instrument's docstring and in the D-3/E-3 rows which meaning the checked token carries; or take `forced` out of the checked cell and leave reachability to the P12-proof/P05-measurement prose already declared unchecked.

**Reproduced** Yes — command and output above. LOW: clarity, no false figure at the pin, the refusal needs a corpus state that does not exist.

## Part 2 — the two refreshed declarations

- **M-4 (K-6 closed incidentally): honest and complete.** A true P03 row in a function docstring is red at exactly one test, `test_a_table_one_row_short_is_reported` (`failures=1`), and nowhere else; changing that control's `assertEqual` to `assertGreaterEqual` leaves all 26 green — so the closure is precisely the side effect of that one equality, as declared. A second headline anywhere is still caught by the exactly-once guard (verified at HT2 and by the L-2 control).
- **M-3 ("a false decoy row is still caught" holds only for lines `ROW` matches): honest, and the named forms are examples, not the whole class.** `split [6, 1]` (T9) is green as declared; so would be any byte that breaks `ROW` — two spaces before `programs`, `obs.`, `now 30 ,`. The declaration does not claim exhaustiveness, and its bound (the accounting invariant) is stated: a near-miss for a non-table category (T8, `P03 …` in the module docstring) is caught by the invariant.

### N-3 — LOW — AC9 — a cross-reference in the instrument's docstring went stale in the commit that edited the list it points at

`tests/goal0005/test_declared_floors.py:70`: "The last four are round L's findings 1, 5, 2 and 7." At `88b29e23` that sentence named the four controls that commit added. `092c771c` inserted two more bold items into the same list (`:62` M-2, `:64-65` M-1) and did not revisit the sentence: the list's literal last four are the H-2, J-1, K-1 and L-7 controls, and the last four *added* now include M-1 and M-2. Written-and-not-revisited, the E-1/L-4 species, inside the file the commit edited. **Smallest check** name the four controls. Found by reading; confirmed by parsing the paragraph at both pins (17 → 19 items, same trailing sentence).

## Part 3 — the AC-STATUS sweep: is the rate falling?

Automated at the pin (`sweep.py`): 55 cited hashes, all resolve; 29 cited `test_` names, all resolve (the "unresolved" are eight suite names present as files and the declared rename); 57 cited paths, the only untracked ones being `ac10-review-15/REPORT.md` (now cited *as* untracked) and `scripts/flake.{nix,lock}` (cited as non-existent on purpose); per-suite counts 17/7/6 match; digest 69 programs × 2 = 138, 70 distinct; `named-components.json` 69; census P01 9 … P12 6 = 69 and N01 4 … N11 2 = 37, every per-category figure as the AC1/AC2 rows state; expected outputs 138 with 69 distinct, 70 `.status` files; line cites `test_order.py:82`, `test_corpus_negative.py:67`, `test_stack.py:200`, `test_corpus_differential.py:165/:180` all point where the text says. Re-measured by hand: 26/21 (span/§5), 46 and 49 after `review-1222`, AC6 controls 12/13/14/15 and 16/17/18 at F/G/H and **24 at this pin**, suite counts F 36/167 through M 38/198, 3,793 and 1,690 lines, corpus 98/102/106, freeze pin `3e420157026b5b66`, P01CharUnsigned 3222, K's `524.020` and L's `509.276`, F-1's `8b885e05…` for both files, `Makefile` 130 by `--all` (125 first-parent, as M recorded), `c25ab89c` = "Activate Goal 0005.", `88b29e23` = 7 files (5 outside the two manifests).

**Result: zero new false claims in `AC-STATUS.md` at `092c771c`.** Everything this commit added — the M row, M-1…M-6, the B2-3 and Incidents corrections — reproduces. The two record defects this round found are in the instrument's own docstring (N-3) and in a definitional split that predates the pin (N-2's record half). After ten found by two sweeps, the rate is falling, not merely diluted: the file's new content is clean, and the older content re-measured here is clean.

## Everything else

AC6 re-derived at my pin: `git diff e8d30cc9 092c771c` over `frontend/ jstg2/ jvm/ nix/ flake.* Makefile profiles/ schemas/ docs/spec/ scripts/{ghc_jvm,jvm_sandbox,procgroup,goal0005_expected,goal0005_audit}.py oracle/0005/{corpus,expected}/ tests/e2e/` is **empty**; the nine §5 source commits since `e8d30cc9` (15 → 24) touch only records, `tests/goal0005/` and the classifier docstring. No digest can have moved since round E measured them; **the owed rerun at the completion pin stays open.** `measured()`: fallback 118, all seven rows exact, `values_per_level` equal at both levels. §7.2/§7.3 minimums by counted programs alone asserted by `test_counted_corpus` in my run (68/35). The K-3…K-7 declarations remain true at this pin (T9, T8, G4, HL13).

## Not covered

AC6 at §10 strength (no determinism builds); `make check` as a whole (only `goal0005-tests` and `validate`); §12 clause 2 whole-corpus bundles; `jvm/rts/src` and `jvm/compiler/src` not re-read; probe6's constructed floors (parsed, never compared — confirmed); native re-runs, stderr, one host/JDK/frontend, macOS only; AC-STATUS figures resting on logs, probes or disk walks outside the repository; the M report's own provenance claim ("saved verbatim").

## Relied on rounds L and M for

L's mutation matrix over the K repairs and its K-3…K-7 reproductions (not repeated beyond the spot checks above); M's confirmation of N-1…N-6 beyond the refs chain and M-5/M-6, which I re-derived; via them, J's provenance of `named-components.json`, H's and I's source readings, E's AC6 and §12 clause 2. I re-derived the measurement, both censuses, the digest, the byte counts, the test-name sets, the depth figures, and the mutation results rather than accept either round's.

## Cleanup

Worktree removed, `remove_rc=0`; **106 worktrees left**, the baseline. Main tree at `092c771c` on `master`, 0 tracked modifications, the same 10 pre-existing untracked entries, 0 stashes, no `agent/grok/goal0005-round-n` branch created, the 4 backup refs untouched. No tracked file written; every perturbation on copies under `/private/tmp/goal0005-round-n/` (mirror and mutant copies deleted; 124K of scripts and logs remain). No `nix-store --query --roots`; `.cache/` and `.gcroots/` untouched; no derivation built. One note: the worktree's `make frontend` registered an auto GC-root link under `/nix/var/nix/gcroots/auto` that now dangles, as every earlier round's did; I did not touch `/nix/var`. Liveness predicate shown both ways on every poll (`ps -o pid= -p 75909` → exit 0; an exited pid `90248` → exit 1; note `999999` is rejected as out of range, which is not a lookup). Zero processes of mine remain; nothing killed.

## Verdict

**CRITICAL 0, HIGH 0**, bounded by AC1–AC9 at `092c771c` as stated. **1 MEDIUM** (N-1), **2 LOW** (N-2, N-3). N-1 is an undeclared gap in `tests/goal0005/test_declared_floors.py` — the chain's recurring defect in the same checked list M-1 closed, on the duplicate route rather than the prose route — and touches no shipped result: `same` 0, fallback 118, 69/37 programs, every minimum met, 200 tests green. For the governor: repairing or declaring N-1 edits the instrument's file (freeze §2 puts the declaration in its own docstring), which is a §5 source path and commissions a fourteenth round either way.
