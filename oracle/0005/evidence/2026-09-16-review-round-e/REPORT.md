<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0005 — review round E, pin `e8d30cc9`

Freeze §5's **second** round of the pair round D opened. Round D returned no
CRITICAL and no HIGH at `554ce346`, covering the corpus and the lowering path by
execution, and stated that it did not cover AC3, AC4, AC6, AC8 or §12. Round E
takes exactly that half, so the union of the two names every acceptance
criterion, which is what §5 clause 1 requires before AC9 can close.

A fresh read-only agent with the adversarial-reviewer role and the validated task
file beside this report (`task.json`, `base_commit: e8d30cc9`, key set identical
to round D's). It reported making no edit, commit, stash, push, branch or tag and
spawning no agents, and it removed and pruned its worktree: "the worktree is
removed, and the main tree is verified unchanged (HEAD `e8d30cc9`, the same 10
pre-existing untracked entries, no `agent/grok/goal0005-round-e` branch, no
stash, no worktree)."

**Verdict as reported: CRITICAL 0, HIGH 0, MEDIUM 2, LOW 2**, bounded by the
coverage stated below. With round D clean before it, freeze §5 clause 1's
consecutive pair is met by D and E — subject to the rule in the same section that
a source commit above B's pin needs one further round covering every criterion.
All four of its findings are the governor's own and lie in records, not in the
artifact; their dispositions are in `oracle/0005/AC-STATUS.md`, which is
authoritative over this file.

**Provenance.** Unlike round D's report, which survived only in the session
transcript and had to be recovered from it, this one was written to disk as soon
as the agent returned it. The round prompt made the reviewer's final message the
report, so the task file's `report_path` was not used. Everything below the next
heading is that message unaltered; no finding, severity, count or caveat was
edited or summarised.

## The reviewer's report, as returned

Freeze §5, the **second** round of the pair round D opened at `554ce346`. Read-only, run_id `goal0005-round-e`, detached worktree at `/private/tmp/goal0005-round-e/wt`, range `c25ab89c..e8d30cc9` (53 commits), covering every commit since round D's pin against the coverage below.

**Verdict: 0 CRITICAL, 0 HIGH.** 2 MEDIUM, 2 LOW.

## Coverage — AC3, AC4, AC6, AC8, §12, by execution

Preflight per the hard rule: `nix build --dry-run --impure --offline .#ghc-jvm-frontend` printed **nothing**; the dev-shell dry-run listed only its own `ghc-jvm.drv` stub. No GHC derivation was built. One heavy job at a time, each under a wall-clock timeout.

| Run | Criterion | Result |
|---|---|---|
| `test_stack.py` | AC3 §9 | 3/3 ok, 21.8 s |
| `test_local_loops.py` | AC3 §9 | 3/3 ok, 2.6 s |
| `test_static_chain.py` | AC3 (H1) | 3/3 ok, 19.3 s |
| `test_no_abi_tuple.py` | **AC4** | 2/2 ok, 7.8 s |
| `test_sandbox.py` | **AC8** §8 | 17/17 ok, 17.1 s |
| `test_sandbox_reach.py` / `_cleanup` / `test_deep_manifest` | AC8 | 7/7, 2/2, 4/4 ok |
| `test_bundle.py` | **§12** | 6/6 ok, 2.8 s |
| `test_determinism_tooling.py`, `test_build_env.py` | AC6 controls, M2 | 9/9, 3/3 ok |
| determinism `subset` at the pin | **AC6** §10 | 112 builds, all status 0, `differences: {}` |
| determinism `whole` at the pin | **AC6** §10 | 3 clones × **212** builds, 152 built each, `differences: {clone1: [], clone2: []}`, exit 0 |
| `goal0005_bundles.py` whole corpus | **§12 clause 2** | **138/138 matched**, 0 failures, 0 leftover bundles, exit 0 |
| `test_corpus_negative` / `_leftovers` / `test_counted_corpus` | AC2 supplement | 1/1, 2/2, 3/3 ok |

Zero `FAIL`, `ERROR` or `Traceback` lines anywhere. No test skipped.

**AC3 measured, not merely ticked.** `test_stack.py` returns OK in 22 s, which I did not accept at face value; I re-derived its selections and ran every program myself. Depth class is exactly the 7 programs the AC3 row claims over {P08, P10}; at both levels and in both modes (`-Xss256k`, `-Xint -Xss256k`) every run exits 0, matches its frozen output, and raises **no `StackOverflowError`**; `frames=` 1,000,001 / 2,000,001 / 1,000,001 / (excluded) / 1,000,002 / 1,000,002 / 5,000,001. `P10LocalRefLoop` is the one tail loop, `frames=4`, excluded — the declared bound reproduced exactly.

**The three corpus programs edited in range hold.** `P08SelfNonTail` stays in the depth class with output unchanged (its frozen outputs correctly not re-captured) and `frames=2,000,001` — the added non-tail `ident` call pushes its own frame per level, strengthening the property. `P09JoinWord` yields two loop bodies, `bump` and `go`, each with **0** non-tail calls at both levels, `yields=534` (≥152), `fuel1000_yields=35,000` (≥10,000), `frames=1` at N and N/10; I expected the `bump` call in argument position to become a non-tail call and break §9 — measurement shows it does not, and I retract that expectation. `P10LocalTwice`'s revert is **byte-exact** (`git diff 58c55358 e8d30cc9` over its source and both expected outputs is empty), it carries ARGS 9 with `largest_local_group == "0"`, and is correctly absent from the depth class — the defect `ff45d107` repaired.

## Findings

**E-1 — MEDIUM — the AC6 row states 14 source commits; the tree gives 15, and the reason it offers is falsified by its own commit.**
- Criterion: AC6; freeze §5. `oracle/0005/AC-STATUS.md:22`.
- State: the row says "**14** source commits post-date the records … 14 over `c1092769..f0b8965d`", then "The records commit that carries this row changes only `oracle/`, so it is not itself a source commit and does not move the count again."
- Observable: `e8d30cc9` changes `scripts/goal0005_classify.py`, which freeze §5 names in its source-commit list, so the count at the pin is **15**. The same commit's own message says so — "That file is both a §5 source path and one of the §7.4 lowering paths, so this commit does touch a lowering path and does restart §5 clause 1" — so the AC6 and AC9 rows of one commit contradict each other, and the row understates the scope of the rerun AC6 owes.
- Reproduced. `git log --oneline c1092769..<pin> -- <§5 paths>`: `6cceccc9` 12, `554ce346` 13, `f0b8965d` 14, **`e8d30cc9` 15**; `git show --stat e8d30cc9 -- <§5 paths>` → `scripts/goal0005_classify.py | 16 ++++`.
- Smallest check: a test asserting the row's number against `git log` over §5's path list at HEAD.
- Grading: the fourth consecutive round to find this count wrong (B2-5 11, C-4 12, D-5 13). The previous three were bare omissions and were graded LOW; this one states a reason its own diff falsifies, so MEDIUM.

**E-2 — LOW — the same row's corpus size is stale, so its build count is too.**
- Criterion: AC6. `oracle/0005/AC-STATUS.md:22`.
- State: "the corpus has also grown from 98 to 102 programs, so '196 builds' no longer covers it."
- Observable: **106** programs at the pin. `4fa3216a` added four N05 cases *before* `e8d30cc9`, the commit that wrote this sentence.
- Reproduced. `git ls-tree -d --name-only <c> oracle/0005/corpus/ | wc -l` → `0e839015` 98, `554ce346` 102, `4fa3216a` 106, `e8d30cc9` 106. My whole-corpus run performs **212** builds per clone (106 × 2), not 196 or 204.
- Smallest check: derive the sentence's number from `git ls-tree` rather than restating it.

**E-3 — MEDIUM — the D-3 declared bound claims unreachability its own measurement contradicts, and miscounts the categories it names.**
- Criterion: AC1/§7.5 (round D's D-3 disposition); freeze §2, §5 clause 2. `scripts/goal0005_classify.py:36-43`, repeated at `oracle/0005/AC-STATUS.md:144`.
- State: "**Four** of those categories cannot be narrowed by any corpus edit, because their predicates name 0/1/many counts whose `0` the category itself forbids and they hold more programs than the counts have values: P05 (5 programs, `{1,many}`), P10 (6), P12 (6, …), and P06 (3) is already at its floor, as is P09 (4)."
- Observable, three parts: (1) it says "Four" and names **five** — P05, P10, P12, P06, P09. (2) The stated reason proves only that the floor exceeds zero, not that the current value equals it; of the three it is offered for, it suffices for **P12 alone** (all 6 P12 programs measure `modules == "many"`, one reachable value, so all 30 pair-levels are forced). (3) **For P10 the claim is false**: measured `local_known_functions` is `{"1": 4, "many": 2}` at both levels, giving C(4,2)+C(2,2) = 7 pairs × 2 = **14**, against a balanced 3/3 split of C(3,2)+C(3,2) = 6 pairs × 2 = **12**. An edit *can* narrow P10 by two, and `ff45d107` — the commit immediately below the pin — names a route ("or be an already-deep program given a second local function without disturbing a `frames >= 1,000,000` assertion") and records the operator **declining** it ("leave P10 at 14 and declare the two"). Declined on cost is not "cannot be narrowed by any corpus edit". The parenthetical "P05 (5 programs, `{1,many}`)" is likewise inconsistent with its own conclusion: if both values were reachable P05's floor would be 8, not the 20 it sits at.
- Reproduced, independently of the governor's tooling: my sweep exported all 69 positives at both levels and ran `within_category` over every same-category pair — `same` **0**, fallback **118**, separated **240**, with per-category figures P04 30, P05 20, P06 2, P09 4, P10 14, P11 18, P12 30. **The headline 118 and every per-category number are correct**; only the unreachability reasoning is not.
- Smallest check: compute each category's floor from the measured distribution and compare it with the current count; P10 fails today at 14 against 12.
- Grading: no shipped result moves (`same` is 0, feature vectors stay pairwise distinct), so MEDIUM — as round D graded D-3 itself.

**E-4 — LOW — a classifier change without the §7.5 before/after record.**
- Criterion: §7.5. `e8d30cc9`, `scripts/goal0005_classify.py`.
- State: freeze §7.5 requires "Any other classifier change records, in its commit, the verdicts before and after on every committed program at both levels." The commit records none, substituting the argument that the change is "sixteen lines inside the module docstring — no predicate, no feature vector, no executable line at all".
- Observable: the requirement is literal and unmet. The argument is sound, and I verified it rather than accepting it: my sweep confirms all 69 primary categories at both levels and reproduces the fallback analysis unchanged.
- Found by reading; the verification is reproduced.
- Smallest check: have the classifier's own test emit the 69×2 verdict digest, so such a commit can cite it in one line.

## What I did not cover

- **AC1, AC2, AC5, AC7, §7.1–§7.5** — round D's half. I did run the negative corpus, leftovers and the §7.2/§7.3 counts as a supplement, because `4fa3216a` added `N05Atomic`, `N05Catch`, `N05Fork` and `N05Weak` after round D's pin and neither half of the pair had executed them (all 37 cases now refused as `EXPECT` states at both levels). I did **not** re-run the differential corpus, the classifier suite, the order test or the audit.
- **AC6 at the completion pin.** My `whole` run is 3 clones on **one host, one user, one Nix store, one JDK, one frontend build**, and 3 clones are a count, not a rate bound (§3). It does not replace the record AC6 owes; it does show the criterion holds at this pin with the current document format, which the 2026-09-15 records no longer do (`6509ac68` changed the format). My `subset` used **4** builds per level, not the freeze's 20 — all varied dimensions exercised, but a weaker count.
- Everything outside `tests/goal0005/`: `make check` as a whole, `tests/e2e/`, the RTS (`jvm/rts/`), the compiler proper.
- AC4 is P11 programs and generated classes only; no runtime allocation measured. AC8 is macOS only, one host and one JDK; `sandbox-exec` cannot report denied paths; `mach*` unrestricted and unexercised.
- §12: a bundle of a *build* failure (same code path, unexercised), replay on another machine, and `actual.err`, recorded but never compared.
- I did not re-derive the 240 "separated" pair-levels against §7.5's text, only the fallback set D-3 concerns.

## Process and one retraction

No edit, commit, stash, push, branch or tag; no agent spawned. Worktree removed and pruned; main tree verified at `e8d30cc9` with the same 10 pre-existing untracked entries, no branch, no stash.

Stated rather than quietly dropped: I suspected `test_sandbox_reach`'s "7 tests in 0.449 s" of being vacuous. Calibration on this host — `javac` 0.255 s, **ten** JVM launches 0.261 s (~26 ms each) — shows the timing is credible, and the suite's assertions on probe stdout cannot pass without a real launch. **That suspicion was wrong.** Separately, I hit a real environment trap worth recording: detaching jobs with `nohup` orphaned them to init, so my turn ended with no live children and a background watcher could never wake me; bounded foreground polling inside the turn is the working pattern here.

**Verdict, bounded by the coverage above: CRITICAL 0, HIGH 0** (2 MEDIUM, 2 LOW). No finding of mine restarts freeze §5 clause 1. Note for the governor: `e8d30cc9` is itself a source commit (E-1), which the AC9 row already accounts for — the pair closes at this pin only if no further source commit lands above it.
