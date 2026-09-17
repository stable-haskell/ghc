<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0005 — review round G, pin `c2e983b5`

Freeze §5's further round. Round F (`2cbfeedb`) returned no CRITICAL and no HIGH
over every acceptance criterion, and round E (`e8d30cc9`) was clean before it, so
F and E were the pair. Then `c2e983b5` — recording round F and disposing of its
three findings — changed `scripts/goal0005_classify.py` **and**
`tests/goal0005/`, two §5 source paths above F's pin, so §5's last paragraph
required one further round covering every criterion. **Round G is that round, and
with round F it is now the pair.**

A fresh read-only agent with the adversarial-reviewer role and the validated task
file beside this report (`task.json`, `base_commit: c2e983b5`, key set identical
to rounds C through F). The governor verified its cleanup independently: worktree
removed and deregistered, count back to 106, no `agent/grok/goal0005-round-g`
branch, no stash.

**Verdict as reported: CRITICAL 0, HIGH 0, MEDIUM 2, LOW 2**, bounded by the
coverage stated below. Both MEDIUMs are defects the governor introduced in
`c2e983b5` itself, and the governor reproduced both by measurement before
repairing them; their dispositions are in `oracle/0005/AC-STATUS.md`, which is
authoritative over this file.

This round answered a question no previous round faced: `c2e983b5` changed an
**existing test** under rule 2, with the operator's approval. Approval is not
verification, and round G verified it — thirteen insertions, zero deletions, and
every pre-existing assertion enumerated as still present.

**Provenance.** The harness blocked the agent's own write to its report path, so
it returned the report as text and the governor saved it verbatim on arrival.
What follows is that text unaltered.

---

# Goal 0005 — review round G, pin `c2e983b5`

Freeze §5's further round, required because `c2e983b5` changed `scripts/goal0005_classify.py` **and** `tests/goal0005/`, two §5 source paths above round F's pin `2cbfeedb`. Coverage: **every acceptance criterion, AC1–AC9**. `c2e983b5` is the only commit above F's pin.

**Verdict: 0 CRITICAL, 0 HIGH.** 2 MEDIUM, 2 LOW.

Read-only. Detached worktree at `/private/tmp/goal0005-round-g/wt`, removed. No edit, commit, branch, stash, tag, push or agent.

## The central question: was the existing test weakened?

**No. It removes nothing.** `git show --numstat c2e983b5 -- tests/goal0005/test_corpus_differential.py` gives `13  0` — thirteen insertions, **zero deletions** — and `git diff … | grep -c '^-[^-]'` gives `0`. Every assertion present at the parent is present at the pin: `unclean()`, `scan_pragmas`, build rc, run rc, byte-identical stdout, `-Xverify:all` rc, `assertIn(primary, categories_at_both_levels)`, `wellformed_errors == []`, pairwise vector distinctness, `audit(...) == []`, the `same` list, and `test_expected_outputs_distinguish_programs`'s exact-distinctness form. No bound was loosened. The change is one constant, one dict, one `assertEqual`. Rule 2 is satisfied in substance, not only by approval.

## The digest, verified against a second artifact rather than itself

`oracle/0005/verdict-digest.json`: **69 programs × 2 levels = 138 entries** holding **70 distinct values**; the only program differing across levels is `P01WordArith`. The governor's measurement is confirmed exactly.

I did not take the digest on its own word. `verdicts-after.json` carries each verdict verbatim, so I recomputed `sha256(classify.canonical(vector))` for all 138 entries from that independently committed file, using the pin's own `canonical()` → `recomputed == committed digest: True`. `verdicts-before.json` and `verdicts-after.json` are byte-identical (118,866 bytes) and both hash to `8b885e05d94ead1300ca5902610bbd80bb433a3f384fcb70ddf2f4edaa3ed63e`, as claimed. That the "before" side is the parent's classifier is a theorem, not a claim: the classifier diff is one hunk wholly inside the module docstring (lines 37–79), 0 executable lines.

**Location claim confirmed:** both runners' `unclean()` (`test_corpus_differential.py:99`, `test_corpus_negative.py:60`) scan exactly `CORPUS` and `EXPECTED`; the digest sits outside both.

## Verified by running

| Run | Criterion | Result |
|---|---|---|
| `make goal0005-tests`, 37 suites | AC1–AC5, AC7, AC8, §7.1–§7.5, §12 | **173 tests, OK, 430.3 s**, 0 FAIL/ERROR/Traceback |
| `make validate` | integrity | rc 0, 8,925 files |
| `test_order.py` at HEAD = the pin | §7.4 | 7/7 — the pin's own trailer is valid; the C-1 class does not recur |
| `test_counted_corpus.py` | AC1/AC2 | 3/3 — every minimum met by **counted** programs alone |
| `test_ac6_count.py` | AC6 | 6/6, both assertions reproduced failing under perturbation |

173 = round F's 167 plus the 6 new AC6 tests. The only "skip" string is a test *name*. Preflight per the hard rule: `nix path-info --impure --offline .#ghc-jvm-frontend` printed the store path (already built); `nix build --dry-run --impure --offline .#ghc-jvm-frontend` alone printed nothing. No GHC derivation built. One heavy job at a time.

Corpus census, counted by me: 69 positive (P01 9, P02 6, P03 7, P04 7, P05 5, P06 3, P07 5, P08 4, P09 4, P10 6, P11 7, P12 6), 37 negative (N01 4, N02 4, N03 3, N04 3, N05 7, N06 3, N07 2, N08 3, N09 2, N10 4, N11 2). `verdict-digest.json` hashes to `883950c7…f44c037`, exactly its `SHA256SUMS` entry; the five round-F evidence files appear in both `SHA256SUMS` and `MANIFEST.json`.

---

## G-1 — MEDIUM — the new floor table's prose contradicts its own measured table for P04

- **Criterion** AC1 / freeze §7.5, §2. **Location** `scripts/goal0005_classify.py:71-72`, against its own table row at `:57`.
- **State** The docstring defines an **observed** floor at `:45-46` as what "re-balancing the corpus alone could reach". Its table at `:57` reads `P04  7 programs, observed 2 alt_types sets  now 30, floor 18 obs, 10 constructed`. Three lines later `:71-72` states "**P04 and P11 are at their observed floors**: re-balancing cannot move them".
- **Observable** P04 is **12 pair-levels above** its observed floor. Measured from the commit's own `verdicts-after.json`: P04's seven programs distribute over the two observed `alt_types` sets as **[6, 1]** at each level → 15 colliding pairs per level, **now = 30**; a balanced [4, 3] split gives 9 per level, **floor = 18**. So re-balancing *can* move P04, by twelve. P11 genuinely is at its floor ([4, 3], 18 = 18). The false half is exactly the figure round F's finding 3 raised. It also contradicts the same docstring at `:69-71`, which calls P10 — a *smaller* gap by the identical method — narrowable.
- **Reproduced** by measurement: `P04: N=7 k_obs=2 now=30 observed_floor=18 ABOVE by 12` / `P11: … now=18 floor=18 AT FLOOR` / `P10: … now=14 floor=12 ABOVE by 2`.
- **Smallest check** A test asserting, per category, that the docstring's stated `now` and `floor obs` agree with the measured distribution, and that a row marked "at floor" has `now == floor`. That one predicate catches G-1, and would have caught E-3 and F-3.
- **Grading** MEDIUM per §1 — a record/declared-bound defect that makes no shipped result wrong: `same` is 0, all 138 vectors stay pairwise distinct, every minimum holds. LOW is defensible (F graded F-3 LOW); I grade MEDIUM because it is a factual claim refuted by the same document's own table, and the fourth consecutive round in which this one paragraph asserts an unreachability its numbers contradict.

## G-2 — MEDIUM — the new AC6 instrument reads three of freeze §5's eighteen paths as paths that cannot exist

- **Criterion** AC6 / freeze §5, §2. **Location** `tests/goal0005/test_ac6_count.py:68-69`.
- **State** `return [p if "/" in p or p.endswith("/") else f"scripts/{p}" for p in found]`, under the comment "The six scripts are named bare in the prose; they live under scripts/." The comment is wrong about its own input: freeze §5 names **nine** bare entries — `flake.nix`, `flake.lock`, `Makefile` and the six scripts.
- **Observable** The instrument counts commits over `scripts/flake.nix`, `scripts/flake.lock`, `scripts/Makefile` — paths that have **never existed** (`git log --all` gives 0 commits each). A commit touching only `Makefile`, `flake.nix` or `flake.lock` is a §5 source commit this instrument cannot see, so the AC6 row could go stale in exactly the way the instrument exists to prevent, with the headline assertion still green. `Makefile` is not hypothetical: **11 commits touch it since activation** (`e4b3ed1d`, `0e839015`, `93a7a75c`, `cb0e70d3`, `7f5d7b86`, `944dda03`, …).
- **Why no number is wrong today** All 11 also touch another §5 path, and none of the three is touched in the row's range. Instrument list and corrected list agree at every pin: 15/15 over the row's range, 12/12, 13/13, 14/14 at the controls, 16/16 at `2cbfeedb`, 17/17 at this pin, 38/38 over `c25ab89c..c2e983b5`. It is right by luck, not construction.
- **Why existing guards cannot catch it** The parse guard at `:66` asserts `len(found) == 18` — it counts entries, not routing. `test_dropping_a_path_changes_the_count` drops the *classifier*; dropping `scripts/Makefile` would change nothing, indistinguishable from a dead path. The "Not covered" list at `:28-31` declares the range and the determinism records, not this.
- **Smallest check** Assert every path `source_paths()` returns resolves to something `git log --all -- <path>` has ever matched. Two lines; it fails today.
- **Reproduced** by measurement (counts above; 0 commits ever for each synthesised path; 9 bare entries parsed, not 6).
- **Grading** MEDIUM per §1 — an **undeclared instrument gap**. AC6's own verdict is "pending a rerun at the completion pin", which this does not touch.

## G-3 — LOW — the digest's declared bound is not in the docstring the project says is the statement

- **Criterion** AC9 / freeze §2. **Location** `tests/goal0005/test_corpus_differential.py:1-52`.
- **State** AC-STATUS's "Declared bounds" section: "every instrument states what it does not cover, **in its own docstring** … **the docstring is the statement**."
- **Observable** The commit adds a checked property to this instrument, but the docstring never mentions the digest — not in the body list, not in "Not covered" at `:30` (confirmed by grep: no "digest" in lines 1–60). The declaration lives only in the F-1 disposition row; the Declared-bounds row for the runner was not updated either.
- **Grading** LOW — clarity, no criterion moves; the gap *is* declared, in the authoritative file, just not where convention puts it.

## G-4 — LOW — P05's new inline forcedness argument is an induction from four probes, presented as a universal

- **Criterion** AC1 / freeze §7.5, §2. **Location** `scripts/goal0005_classify.py:62-67`.
- **State** F-3 asked that P05's argument be "given inline as P12's is given". P12's is a proof (a P12 program spans ≥2 modules; `bucket(≥2) = many`). P05's new text rests on "**a probe of four shapes** failed on two independent mechanisms … One reachable value either way, so every same-category pair collides **however the corpus is written**."
- **Observable** Four observed shapes do not establish "however the corpus is written". The escape to exclude is a program whose `constructors_same_module` buckets to `1`, and the reason given ("a single-constructor type is unboxed away at -O1") is an empirical result about GHC's worker/wrapper, not a property of the predicate — the same shape E-3 corrected for P10. The `obs`/`constructed` marking makes the table honest; the prose outruns it.
- **Grading** LOW — clarity in a declared bound. P05's `now == floor == 20` is correct; only the universality is overstated.

---

## Noted, not findings

- **The AC6 row is stale again at its own commit**, for the sixth round running: it says **15** over `c1092769..e8d30cc9`; at this pin the count is **17**. Not a finding — the row is pin-qualified, so it is true as written, the new test asserts that self-consistency and passes, and currency is declared out of scope. But note what that means: the defect found in five consecutive rounds (staleness) is precisely what the new instrument declares it does not check. It closes the arithmetic, not the recurrence.
- The digest covers feature vectors only. A *secondary* category change with an unchanged vector would move a §7.5 "verdict" and be caught by neither the digest nor `assertIn(primary, …)`. Declared in F-1; recorded because §7.5's word is "verdict", broader than "vector".
- `c2e983b5` carries `Goal-0005-Category: none (…)` with a reason, which §7.4 permits, and `test_order.py` accepts it at HEAD = the pin.

## What I did not cover

- **`make check` as a whole** — I ran `make goal0005-tests` and `make validate`. Not run: `tests/e2e/`, `backend-tests`, `foundation-tests`, `adapter-tests`, `jstg2-tests`, `source-verify`, the provenance targets, `d9c-attribution-probe-check` (known 25% flake, not my finding).
- **AC6 at §10's full strength** — I ran **no** determinism builds, neither `whole` nor `subset`. The executable tree at this pin is identical to `2cbfeedb` (docstring, records and tests only), so no build digest can move, but I did not measure it. **AC6's owed rerun at the completion pin remains open.**
- **§12 clause 2**, the whole-corpus `make goal0005-bundles` (138 bundles); I ran `test_bundle`'s 6 tests inside the suite.
- **The compiler and RTS sources line by line** — I read no Java. Neither D, E, F nor I read `jvm/rts/src`.
- **The probe6 construction** behind P04's 10 and P11's 6 — the gap F declared. I measured the *observed* floors, which is what G-1 turns on.
- **Native re-runs**; stderr is not compared. One host, one JDK, one frontend build, macOS only.

## What I relied on rounds E and F for

- **Round F** (`2cbfeedb`): AC6 by execution (84-build subset), the independent 69×2 sweep, and the proof that `2cbfeedb`'s classifier edit was executable-identical. I re-ran the full suite, the integrity check and the digest derivation at my own pin rather than inherit them.
- **Round E** (`e8d30cc9`): AC6 at full strength — 3 fresh clones × 212 builds — and §12 clause 2, 138/138 bundles. Neither was re-run by F or by me.
- **Round D**: the line-by-line reading of `Admission.java`, `Codegen.java`, `Primops.java`, `LocalFunctions.java`, `Reader.java`, `Main.java`.
- The **union of F's coverage (AC1–AC9 by execution) and mine (AC1–AC9)** names every acceptance criterion, as §5's last paragraph requires of the pair.

## Verdict

**CRITICAL 0, HIGH 0**, bounded by the coverage above: every acceptance criterion, AC1 through AC9, at `c2e983b5`. 2 MEDIUM (G-1, G-2), 2 LOW (G-3, G-4). None restarts freeze §5 clause 1.

Two cautions for the governor, not verdicts. First, both MEDIUMs sit in `scripts/goal0005_classify.py` and `tests/goal0005/`, which §5 names, so **editing either restarts the further-round requirement** — G-1 and G-2 are candidates to declare rather than repair if the aim is to close the pair at this pin. Second, G-1 and G-4 are the fourth consecutive round of findings in one paragraph of one docstring, each repair seeding the next; G-1's smallest check would end that sequence by making the paragraph machine-checked rather than hand-written.
