<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0005 — review round M, pin `88b29e23`

Freeze §5's further round, and the **twelfth** of this chain. Round L (`938ac3fb`)
returned no CRITICAL and no HIGH over every acceptance criterion, and round K
(`fd892d35`) was clean before it, so L and K were the pair. Then `88b29e23` —
recording round L and disposing of its findings — changed two §5 source paths,
`tests/goal0005/` and `scripts/goal0005_classify.py` (the latter inside its module
docstring only). **Round M is that round, and with round L it is now the pair.**

A fresh read-only agent with the adversarial-reviewer role and the validated task
file beside this report (`task.json`, `base_commit: 88b29e23`, key set identical to
rounds C through L).

**Verdict as reported: CRITICAL 0, HIGH 0, MEDIUM 2, LOW 4.** All six findings are
the governor's own. The governor reproduced both MEDIUMs and three of the four LOWs
before repairing them. Dispositions are in `oracle/0005/AC-STATUS.md`, which is
authoritative over this file.

**This round verified the previous commit's own claims rather than accepting them**,
and all of them held: the classifier change is docstring-only (27,844 bytes outside
the docstring at both pins, computed by cutting the docstring out with `ast`), the
test-name set went 20 → 24 with none absent, and the gate ran 198 tests green. It
also re-derived the measurement, both corpus censuses and the digest independently,
and confirmed every one of the six N-findings from the commissioned audit — including
that the three backup refs now exist and form the chain `f144bb09 → 7d06817a →
717e4402`.

**Its two MEDIUMs are the same species one layer further out, and both were already
open at the previous pin** — round L did not report them. The at-floor cell was
anchored in `88b29e23`, which closed round G's finding 1 in the verdict column; round
M found the same claim can still ride inside the **headline's parenthetical**
(`(… P12 30; P04 sits at its observed floor)` passed with the table byte-identical),
and that the `, forced` token the new anchor admits was compared to nothing, so it
could be added to a two-value row or removed from a one-value row with every test
green. The operator's disposition of 2026-09-17 was to fix both.

**One correction to this report's framing, recorded for accuracy.** Its "Part 2"
observes that the commit message's "only that control" is imprecise for the `now`
field, where two controls go red. That is right, and the AC-STATUS L-5 row states it
correctly; the commit message overstated it.

**Provenance.** The harness refused the agent's own write to its report path, so it
returned the report as text and the governor saved it verbatim on arrival. Nothing
below is altered.

---

# Goal 0005 — review round M, pin `88b29e23`

**Verdict: 0 CRITICAL, 0 HIGH.** 2 MEDIUM, 4 LOW. Bounded by the coverage below: every acceptance criterion AC1–AC9 at `88b29e23`, with AC1–AC5, AC7, AC8 and §12-in-suite **by execution** (`Ran 198 tests in 977.756s`, `OK`) and **AC6 inherited, not closed**. Nothing restarts freeze §5 clause 1; on this evidence round M and round L are the pair.

## The commit's own claims, verified rather than taken

- **Classifier change is docstring-only.** Parsed both revisions with `ast`, cut the module docstring out of each: text before it identical (60 bytes), text after it identical (27,783 bytes); bytes outside the docstring **27,844 at both pins**. Docstring lines 3–126 → 3–135.
- **Test names.** 20 at `fd892d35`, 20 at `938ac3fb`, **24 at `88b29e23`**; `diff` of the sorted name lists shows four added (`test_a_duplicated_headline_list_is_reported`, `test_a_table_one_row_short_is_reported`, `test_a_verdict_cell_with_trailing_text_is_reported`, `test_every_row_field_is_compared`) and **none absent**. The brief's "16 to 20, five absent" describes `fd892d35`, not this commit — a brief error, not an artifact one.
- **Files changed in `938ac3fb..88b29e23`:** the two §5 paths above, `oracle/0005/AC-STATUS.md`, the round-L `REPORT.md`/`task.json`, `MANIFEST.json`, `SHA256SUMS`. Trailer `Goal-0005-Category: none (…)` present; `test_order` green at HEAD = pin.
- **Gate at the pin** (`nix develop --impure --offline -c timeout 7200 make goal0005-tests`, detached, load 8–17): `Ran 198 tests in 977.756s`, `OK`; 0 `FAIL:`/`ERROR:`/`Traceback`/`Terminated`/`make: ***` lines; worktree 0 tracked modifications afterwards. 198 = my AST count over 38 `test_*.py`. `make validate`: passed, 8939 files on disk. SHA256SUMS matches all five changed files; `file_count` 8821 = SHA256SUMS lines.
- **Frontend guard:** `nix path-info --impure --offline .#ghc-jvm-frontend` → `/nix/store/w70i03aim3y24xfm5zr4yywvfi2inab3-ghc-jvm-frontend-0.1`, exit 0, before and after; `--dry-run` printed nothing but the dirty warning.

## Part 1 — the anchored cell: closed for the cell, moved to the headline and to one token inside the cell

Mirror built from real copies (`ROOT` resolves), baseline seen green first: `ran=24 OK failures=0 errors=0`.

Cell routes, all now caught (19 harness cases): `at floor, forced; P04 sits at its observed floor` → red; `at floorish nonsense` → red; `TWELVE ABOVE; P04 sits at its observed floor` → red; `at floor, forced` on the P04 ABOVE row → red; wrong magnitude word → red; false `GAP` in a `#` comment → red. Un-anchoring (`^at floor`), dropping only `$`, or deleting the neither-pole branch each turn `test_a_verdict_cell_with_trailing_text_is_reported` red with `failures=1 errors=0`.

### M-1 — MEDIUM — AC9 (freeze §2) — the headline's per-category list accepts arbitrary text inside its parentheses, so a floor claim rides inside the second thing the records call checked

**file:line at `88b29e23`** `tests/goal0005/test_declared_floors.py:157-158` (`HEADLINE_LIST = … \(([^)]*)\)`, `HEADLINE_ITEM = (P\d\d)\s+(\d+)`), `:244` (dict built from `findall`), `:314-316` (compared to `want` only). Claims contradicted: `:35-36` ("the **headline** total and per-category list, each required to occur **exactly once**"), `scripts/goal0005_classify.py:111-113`, `oracle/0005/AC-STATUS.md:19` ("it reads … the headline total and its per-category list"). Not in the "Not covered" list `:84-132`.

**Input** In the classifier docstring `:33-34`, `(P04 30, P05 20, P06 2, P09 4, P10 14, P11 18, P12 30)` → `(…, P12 30; P04 sits at its observed floor)`; also `(P04 30 at floor, P05 20, …)` and `(P04 30 which is at its floor, P05 20, …)`.

**Observable** 24/24 green each time, table byte-identical. Bound: a false item (`, P07 5`) is caught (2 red); nested parentheses stop `[^)]*` early and are caught. Same species as L-1, on the other checked item; K-3 declares "the prose", and the headline list is not prose.

**Smallest check** After `HEADLINE_ITEM.findall`, require the parenthetical to be nothing but items: `re.fullmatch(r"\s*P\d\d \d+(,\s*P\d\d \d+)*\s*", content)`; or declare it.

**Reproduced** Yes — harness cases R1, R1b, R1e (`ran=24 OK failures=0 errors=0 red=[]`). Also green with `938ac3fb`'s instrument and classifier: **inherited, not introduced** by this commit.

### M-2 — MEDIUM — AC9 (freeze §2) — `, forced` is admitted by the anchored cell and compared to nothing

**file:line** `tests/goal0005/test_declared_floors.py:165` (`AT_FLOOR_CELL = ^at floor(, forced)?$`), `:290` (only `bool(match)` is used). Claims contradicted: `:30-32` and `AC-STATUS.md:19` — "trailing text cannot carry a claim through the checked column (L-1)". `forced` is a claim: the classifier's own text (`:63-64`, `:71-78`) uses it for the one-value rows P05 and P12.

**Input** P06 (`split [2,1]`) `at floor` → `at floor, forced`; P09 (`[2,2]`) likewise; P05 `at floor, forced` → `at floor`.

**Observable** green in all three. Mechanically checkable today: forced ⟺ `values == 1` (true of exactly P05 and P12).

**Smallest check** `bool(m.group(1)) == (got["values"] == 1)` in `disagreements()`, or one sentence in "Not covered". I say plainly this is the smallest MEDIUM in the chain; §2 makes an undeclared gap in the checked column MEDIUM, and the record sentence above is false for this token.

**Reproduced** Yes — R4, R4b, R4c green; also green at `938ac3fb` (inherited).

### M-3 — LOW — AC9 — a near-miss false row is prose to `ROW`, and K-6's "a *false* decoy row … is still caught" holds only for rows `ROW` matches

**file:line** `:152-155` (`ROW`), declaration `:110-111`. **Input** a second line under the P04 row: `P04   7 programs, 2 values, split [6, 1]   now 18, floor 18 obs, 10 constructed at floor` (space after the comma), or `programs;`. **Observable** green; the exact-shape duplicate (control) gives 19 red via the J-3 guard. Substance sits inside K-3's declared bound (prose may say anything about a table category), hence LOW. **Smallest fix** reword K-6, or refuse any line matching `^\s*P\d\d\s+\d+ programs?` that `ROW` does not match. **Reproduced** R2, R2b green; R2c red.

### M-4 — LOW — AC9 — K-6's declared gap is closed at this pin, incidentally, and the declaration is stale

**file:line** declaration `:107-111` ("a true row-shaped line in another string literal is accepted as a row and silently widens the set of categories the prose may name"); `test_a_table_one_row_short_is_reported:396` asserts `len(ROW.findall(text)) == MINIMUM_ROWS` over the real file. **Reproduced** a true P03 row (`7 programs, 7 values, split [1,1,1,1,1,1,1] now 0, floor 0 obs at floor`) on its own line in a function docstring: at `938ac3fb` 20/20 green and it then licenses `P03 sits at its observed floor, forced.` (K-6 exactly as declared); at `88b29e23` red at that one test (`failures=1 errors=0`). The closure rests on an "at least" constant being equal to today's row count; a legitimate eighth row with `MINIMUM_ROWS = 8` reopens K-6 as declared (measured: 19 red only because the prose claim then trips the invariant on the unlicensed id — with the licensing row it is green again). This also answers the brief: the control pins `MINIMUM_ROWS` **and** today's row count to each other (7→6, 7→1, guard `< MINIMUM_ROWS-1`, guard deleted: each red). **Smallest check** state the incidental closure in "Not covered", or make the equality deliberate.

## Part 2 — the four new controls

Each fails for `failures`, never `errors`, and each pins its subject (mirror, baseline green):

```
T3a drop programs -> red test_every_row_field_is_compared      T3b values  -> red (same)
T3c drop split    -> red (same)                                 T3e floor   -> red (same)
T3d drop now      -> red test_a_count_one_off + every_row_field T3f only now-> red
T4  drop HEADLINE_LIST arm -> red test_a_duplicated_headline_list_is_reported
T5  guard < MINIMUM_ROWS-1 -> red one_row_short   T6 7->6 red   T6b 7->1 red   T7 guard deleted -> red (2)
T1/T1b/T2 (un-anchor, drop $, drop neither-pole) -> red trailing_text
T8-T12 older guards (polarity, magnitude, duplicate row, invariant, exactly-once) -> each red
```
No perturbation masks another in `test_every_row_field_is_compared`: each iteration re-reads `declared()` and perturbs one field of P04. The commit message's "only that control" is imprecise for `now` (two go red); the AC-STATUS L-5 row states it correctly.

## Part 3 — N-1 … N-6 and the continued sweep

All six true. N-1: `refs/backup/pre-reword-{f144bb09,7d06817a,717e4402}` exist (loose, mtime 2026-09-17 19:38:34), chain `f144bb09 → 7d06817a → 717e4402` confirmed by `merge-base --is-ancestor`, `for-each-ref --contains` names each, `git diff 717e4402 b731feba` empty. A fourth `pre-reword-b1aa5913` (2026-09-16) predates them — the pattern was in use when C-1 claimed one that did not exist. N-2: `git log --all -S mk_float_switch` hits only `7ef8218a`'s AC-STATUS line; `compareLiteral` is in `1c4a3ec0`. N-3: `jvm/compiler/src` at `e95489f4` = 7 files, **3793** lines; `jvm/rts/src` at `a8ff2f4f` = 11, 1690. N-4: AST over `tests/goal0005/test_*.py` gives F **36**/167, G 37/173, H 38/180, I 38/184, J 38/190, K 38/194, L 38/194, M 38/198. N-5: `test_corpus_differential.py:180` is `assertNotIn((level, key), vectors, …)`; `:165` is `for level in classify.LEVELS`. N-6: `ce01a5ad^..e4b3ed1d` = 26 span / **21** over §5 paths (`ce01a5ad` itself touches `Makefile` and the scripts).

Sweep (automated, at the pin): 57 cited `test_` names resolve (only the declared rename is absent); 54 hashes all resolve; 155 backticked identifiers — the only ones absent from tracked code are the five deleted parsers, `mk_float_switch`, and the rename, each cited as absent; per-suite counts stated for `test_sandbox` 17, `test_sandbox_reach` 7, `test_bundle` 6 match; AC6 controls 12/13/14/14/15 at `6cceccc9/554ce346/f0b8965d/4fa3216a/e8d30cc9`, 16 at `2cbfeedb` (F-2), 17 at `c2e983b5`, 18 at `a8ff2f4f` (H note); D-1 138 outputs/69 distinct; D-2's eight `N05{Atomic,Catch,Fork,Weak}-O{0,1}.status`; F-1 both verdict files hash `8b885e05…`; A-1 P01CharUnsigned prints 3222; the four "added in" commits; `review-1271` → `7ef8218a`; `review-1222..3217a684` = 46; header's "49 commits after review-1222" = 49; corpus 98/102/106; digest 138/70; census 69+37=106; G-2's "130" reproduces only by the `--all` method its instrument uses (first-parent 125). Two rows did not reproduce:

### M-5 — LOW — AC9 — the Incidents row cites a file that git does not track

`oracle/0005/AC-STATUS.md:376`: "listed as intermittent in `oracle/0003/evidence/2026-09-06-ac10-review-15/REPORT.md` §7". `git ls-files` returns nothing for review-13/-14/-15 (tracked: 1–7, 10, 16–18); the directory is `??` in the main tree and absent from a clean checkout. Same species as N-1 — a record resting on local state no clone carries — with no object at risk; the flake is corroborated elsewhere. **Smallest check** every path cited in AC-STATUS resolves under `git ls-files` (my sweep; the three `scripts/{Makefile,flake.nix,flake.lock}` hits are cited as non-existent on purpose). Found by reading plus `git ls-files`.

### M-6 — LOW — AC9 — B2-3's "four positive programs past 128" is three

`AC-STATUS.md:141`. Measured with the pinned frontend over the whole corpus (`depth.py`, 106 programs, 38 s): **232** documents now — **224** at the sentence's commit `6cceccc9`, before the four one-module N05 cases — deepest **213** (`N08JoinOverflow`); both figures true. Past 128: `N08JoinOverflow` 213, `N08LocalOverflow` 210, `P04DoubleLitCase` 164, `P04FloatLitCase` 164, `P03SignedSweep` 137 — **three positive**, exactly the three the row names; no positive program was removed since `22846923`. Same species as N-3/N-4, missed by the audit's "every other … number reproduces". Reproduced; substance of the row (bound above real manifests, below the smallest overflow) unaffected.

## Part 4 — K-3 … K-7 at this pin

K-3 true (`P04 sits at its observed floor, forced.` green). K-4 true (`P3 sits at its floor`, `The P07s…`, a `#`-comment claim: green). K-5 true (`12` accepted; `١٢`, `¹²`, `12th`, `-12` reported, none raising). K-7 true and still bare (neutralising the row-level branch: 24/24 green; a `P13` row is refused by it when present). K-6: **stale**, see M-4. Understated: K-3's "the prose" does not reach the headline list (M-1) or the `forced` token (M-2).

## Everything else

AC6 re-derived at my pin: `git diff e8d30cc9 88b29e23` over `frontend/ jstg2/ jvm/ nix/ flake.* Makefile profiles/ schemas/ docs/spec/ scripts/{ghc_jvm,jvm_sandbox,procgroup,goal0005_expected,goal0005_audit}.py oracle/0005/{corpus,expected}/ tests/e2e/` is **empty**; the 8 §5 source commits since `e8d30cc9` (15→23) each touch only `tests/goal0005/` and/or the classifier docstring (listed per commit). The owed rerun stays open. Census from `CATEGORY` files: 69 positive, 37 negative, every §7.2/§7.3 minimum met; counted 68/35 asserted by `test_counted_corpus` in my run. `measured()`: fallback 118, all seven rows exact, `values_per_level` equal at both levels.

## Not covered

AC6 at §10 strength (no determinism builds); `make check` as a whole; §12 clause 2 whole-corpus bundles; `jvm/rts/src` and `jvm/compiler/src` not re-read; probe6's constructed floors; native re-runs, stderr, one host/JDK/frontend, macOS only; AC-STATUS figures that rest on logs, probes or disk walks outside the repository (`check-*.log` names, `pgrep` counts, probe outputs, `make validate` counts).

## Relied on rounds K and L for

L's re-derivation of `named-components.json` provenance (via J); K's byte-claims at earlier pins; H's and I's source readings; E's AC6 and §12 clause 2. I re-derived `measured()`, 118, the seven rows, both censuses, the digest, the test-name sets, and re-ran the mutation matrix rather than accept either round's.

## Cleanup

Worktree removed, `remove_rc=0`; **106 worktrees left**, the baseline. Main tree at `88b29e23`, 0 tracked modifications, the same 10 pre-existing untracked entries, 0 stashes, no round-m branch, backup refs untouched. No tracked file written; every perturbation on copies under `/private/tmp/goal0005-round-m/` (mirror and depth work deleted; 104K of scripts and logs remain). No `nix-store --query --roots`; no derivation built. Liveness predicate shown both ways on every poll (`ps -o pid= -p 81349` → exit 0; `ps -o pid= -p 99997` → exit 1). Zero processes of mine remain; nothing killed.

## Verdict

**CRITICAL 0, HIGH 0**, bounded by AC1–AC9 at `88b29e23` as stated. **2 MEDIUM** (M-1, M-2), **4 LOW** (M-3 … M-6). Both MEDIUMs are undeclared gaps in `tests/goal0005/test_declared_floors.py`, both were already open at `938ac3fb` (round L did not report them), and neither touches a shipped result — `same` 0, fallback 118, 69/37 programs, every minimum met, 198 tests green. For the governor: repairing or declaring either MEDIUM edits the instrument's file (freeze §2 puts the declaration in its own docstring), which is a §5 source path and commissions a thirteenth round either way.
