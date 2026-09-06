<!-- SPDX-License-Identifier: Apache-2.0 -->
# Periodic in-depth review — `a47822a4..HEAD` (review-871)

- **Reviewer:** fresh session, cleared context, no stake in the work.
- **Range as given:** `a47822a4..cfa64022` (51 commits). **HEAD moved four times during the review** — `ce7775e8`, `a713adbe`, `f333eebd`, `efb2cc8f`. All four are evidence/AC-STATUS documents: `git diff --name-only cfa64022..efb2cc8f | grep -E '\.(py|hs|java)$'` is **empty**, so every code finding below holds at `efb2cc8f`.
- **Read-only.** `git status --porcelain | grep -vc '^??'` = `0` before and after. All mutation work ran in `git clone --local --no-hardlinks` and `git archive` mirrors under the scratch directory.
- **`PYTHONDONTWRITEBYTECODE=1` everywhere.** Every exit code quoted was read from `$?` on the line immediately after the command, with no pipeline and no intervening command substitution.

## Verdict

**1 HIGH, 7 MEDIUM, 9 LOW. No CRITICAL.**

No repair claimed in this range failed to land — that class, which has shipped three times in this tree, was checked mechanically and is clean here. No fail-open mutation of a reader rule survived. The HIGH is a repair applied to one instance of the class it named, which is this repository's most-repeated failure mode and is repeated here.

# HIGH

## H1 — round 10's HIGH is closed for R3.5 and open for the other eight rules; AC-STATUS records it FIXED

`AC-STATUS.md` row: *"HIGH 1 | canonicalize/hash/pretty/diff re-emitted a document `validate` refuses under R3.5, at rc 0 with zero bytes on stderr | FIXED `cfa64022`"*.

The repair's own stated principle is in `cli.py:150-153`:

> Refusing here would be a defect of its own. […] **The defect is the SILENCE, not the acceptance.**

That principle is applied to exactly one rule. `_read_bundle` filters `e.message.startswith("R3.5")` and prints nothing for any other refusal, so the sentence the HIGH was written with — *"re-emitted at rc 0 with ZERO bytes on stderr, and `hash` published a digest of it"* — is still literally true today for R1.x, R2.x, R3.1–R3.4, R5.1 and R5.2.

Measured on a document whose only defect is R3.1 (no leak involved):

    validate      rc=2   1 error, R3.1
    hash          rc=0   digest on stdout, 0 bytes on stderr
    canonicalize  rc=0   document on stdout, 0 bytes on stderr

And on the tracked artifact the repair itself cites, `bundle-run1.txt`: `validate` reports **9** errors — `7x R3.1`, `1x R3.5`, `1x R5.1` — and `canonicalize` warns about **1 of 9** and exits 0.

**Why the stated justification does not cover it.** `cli.py:154-160` argues the narrowing from `diff`'s needs: warning on every error *"drowned `diff` in R3.1-R3.3 notes about a document whose only sin was record order"*. That argument is sound **for `diff`**. It is never made for `hash` and `canonicalize`, which are the two publishing commands, and the scoping was nonetheless applied to all four because they share `_read_bundle`. The commit narrowed the fix to avoid touching `test_cli_order_only`; the cost — that the two writers stay silent about eight rule families — is not stated in the commit, in `cli.py`, or in AC-STATUS.

**Class, not instance.** Round 10 found "admission is not validation" for four commands. The repair fixed the one rule the reviewer's reproducer used.

**This is fail-open**, in the narrow, honest sense: exit 0 and an empty stderr on a document the project's own validator refuses.

**Suggested repair:** print every `result.errors` entry on stderr for `canonicalize` and `hash`, keep the R3.5-only scoping for `diff` and `pretty`, and add a control test that a conforming document still transforms with an empty stderr. If the operator prefers the current behaviour, AC-STATUS should say "FIXED for R3.5; the class is open for the other eight rule families" rather than "FIXED".

# MEDIUM

## M1 — `test_hash_and_canonicalize_do_not_leak_paths` cannot fail for the property it names

`patches/ghc/jstg/test_cli.py:481-489`. Round 10's HIGH-1 row already named it: *"fixture carries no path; cannot fail."* The repair commit `cfa64022` added two new tests and did not touch this one.

Mutating `cli.py`'s `return p.name` to `return str(p)` turns four other tests red; this one **passes** under a mutation that puts an absolute path into every diagnostic. Either delete it (the property is now carried by `test_a_transforming_command_WARNS_about_what_validate_refuses`) or re-point it at `bundle-run1.txt`, which is tracked and does carry a path.

## M2 — the live handoff-consistency walk is green over zero non-exempt observations

`tests/foundation/test_goal_status_consistency.py::test_handoff_claims_match_state_or_are_marked_stale`. Measured at `efb2cc8f`:

    handoff docs: 2   claims matched: 1   agree: 0   exempted-by-marker: 1   offending: 0

The live walk evaluates **zero** non-exempt claims and asserts `offenders == []` over an empty list. Sibling tests added in the same round do carry the control this one lacks (`MIN_TRACKED_SOURCES = 200`; `assertTrue(found, "…would pass having measured nothing")`). Add `assertGreater(claims_examined, 0)` or accept it explicitly as a class-only test.

## M3 — three numbers in `AC-STATUS.md` are not reproducible, and one contradicts another two lines above it

| AC-STATUS says | measured at HEAD | delta |
|---|---|---|
| `12 modules, 198 tests, 0 failures` | **203** | -5 |
| `adapter 62` | **63** | -1 |
| `jstg 152` | **156** | -4 |
| `identity 29`, `sentinel 18` | 29, 18 | ok |
| `four suites, 266 tests` | **266** | ok |

`62 + 29 + 18 + 152 = 261`, which contradicts the `266` printed two lines above it in the same document. The four commits that closed round 10 added five tests and the `266` line was updated while the breakdown line was not.

## M4 — "eleven distinct values" is ten

`AC-STATUS.md` and `evidence/2026-09-06-ungated-provenance-suites/FINDING.md` both state the 33 stale `LIVE_SHA` pins *"have drifted into ELEVEN distinct values."* Measured: **10**.

`checked=33 stale=33` is **confirmed**; the guard is **confirmed unwired**. The distinct-value count is the one number that is wrong.

**Secondary:** FINDING.md says `510e8193` *"updated the pin in 2 modules"*. Those two modules do not pin `nix/optp_out_stable.py` with that value at all: it is their `BASE_SHA` / `PROPOSED_SHA`, the digest of a frozen evidence copy, and it is **correct**. The "36 pins, all stale" framing counts two correct pins of a different file.

## M5 — `test_non_corpus_qualified_name_is_not_an_edge` passes over an empty edge set

`patches/ghc/adapter/test_refuse.py:580-594`. Every assertion is inside `for src, dests in edges.items():`. Mutating `module_edges` to yield nothing leaves this test **SURVIVED, rc=0, OK**. The same mutation is KILLED by three siblings, so the code is not unguarded; the test is an instance of the empty-collection class. Fix: `assertTrue(edges)` plus `assertIn("C1Prim", edges)`.

## M6 — the "46 of 118" count is not reproducible; one module is flaky and the 46-vs-47 difference was attributed to an unmeasured cause

Enumeration reproduced exactly (215 tracked / 97 named / 118 not).

| environment | nonzero |
|---|---|
| `git archive HEAD` extraction | **46** |
| `git clone --local` of HEAD | **47** |

The differing module is **not** `test_optp_stage2_base_semantic` — it is `test_optp_stage2_rts_unique_rsp_shadow_mkdir_race_070800Z`, and it is **flaky**: 3 failures in 8 runs, always `test_base_unique_rsp_path_raises_under_concurrent_cleanup`.

So 46 and 47 are the same measurement taken twice on a population containing a ~40%-flaky member. The evidence attributes the difference to working-tree-vs-archive — a root cause it did not verify. **Bound:** eight runs of one module bounds nothing about the other 117.

## M7 — `VALIDATE_HANDOFF_ROOT` redirects the `make validate` gate, and its "unset in every gate" claim has no check

`scripts/validate_handoff.py:14-15`. The parenthetical *"(unset in every gate)"* is an assertion with nothing enforcing it. Pointed at another valid copy of the repository — a `.worktrees/` checkout, a `git archive` extraction — `make validate` prints `handoff validation passed` about that copy while the real tree goes unvalidated. Cheap fix: a foundation test asserting no Makefile recipe sets it, plus a stderr banner when it is honoured.

# LOW

**L1 — `if True:` in `view.diff`** (`view.py:238`). Leftover scaffolding. A literal unfalsifiable condition in a file this project mutation-tests reads as the defect it hunts. The block itself is live: `if False:` is KILLED by 9 tests.

**L2 — `GOAL-0004-INTERFACE-MAP.md` describes a walk that no longer exists.** Line 240 says *"The walk is `ROOT.rglob` over thousands of tracked files"*; `43fd9d1f` replaced it with a pruning `os.walk`, 600s -> 6.5s. The document exists to tell the next goal where wall time goes and now tells them the opposite.

**L3 — a handoff title was reworded to satisfy a gate widened in the same commit, undisclosed.** `b685a089` widened `HANDOFF_CLAIM` to `is|remains|stays` and in the same commit retitled `PENDING-OPERATOR-DECISION.md`. The old title was *true*; the gate flagged it only because it compares an English adjective to a state enum. The commit message never mentions the edit.

**L4 — `e.message.startswith("R3.5")` where `e.rule` exists** (`cli.py:162`). The spec already includes `R5.1a`, so an `R3.5a` would silently join the leak-warning set. Use `e.rule == "R3.5"`.

**L5 — the LEAK arm count is computed by splitting the pattern on `|`.** A future arm containing `|` inside a character class miscounts in either direction.

**L6 — `test_spec_coverage` errors rather than skips outside a git checkout.** From a `git archive` extraction, 7 of its 16 tests raise `CalledProcessError`. Fail-closed, but `make adapter-tests` cannot run from a release tarball.

**L7 — 46 vs 47 stated in two tracked files, neither naming its condition.**

**L8 — `refuse.ALLOW_FORMS` is guarded only from another suite.** Adding `"(##)"` back SURVIVES the whole adapter suite and is KILLED only by `test_spec_coverage` in `patches/ghc/jstg`. `make adapter-tests` runs all four so the gate holds; anyone running the adapter suite alone gets a false green on the classifier's own allowlist.

**L9 — feature work continued during a mandated review stop.** `make review-status` reported 51 commits when this review was commissioned and reports **55** now. All four are documents, so no finding was invalidated — but a code commit in that window would have invalidated the mutation runs silently.

# Checked and found clean

### The four round-10 repairs are real, and each is killed by the test written for it

Mutations in a `git clone --local` mirror; anchor uniqueness asserted before every substitution; whole suite run per row.

| repair | mutation | result |
|---|---|---|
| HIGH 1 `cfa64022` | `cli.py`: `leaks = [...]` -> `leaks = []` | **KILLED** — `test_a_transforming_command_WARNS_about_what_validate_refuses` |
| M1 `1f8f90b8` | `features.py`: `if not named:` -> `if False:` | **KILLED** — `test_a_requires_header_naming_NO_feature_is_refused` |
| M2 `7eff9726` | `bundle.py`: `if leaks:` -> `if False:` | **KILLED** — `test_the_leak_gate_STOPS_the_build_and_writes_no_bundle` |
| M4 `58011cc7` | `cli.py`: `if verdict.unknown_optional:` -> `if False:` | **KILLED** — `test_validate_NAMES_the_optional_headers_it_carried` |

The M2 test is the one round 10 called out as never having been written; it now exists, asserts both premises, and kills the mutation.

### Every rule check added to `validate.py` in this range is live — all KILLED

    R2.1 modules empty ELEMENT      -> if False   KILLED
    R2.1 declares-no-modules        -> if False   KILLED (2 tests)
    R2.1 duplicate header key       -> if False   KILLED
    R2.3 scheme VALUE               -> if False   KILLED
    R3.3 cross-module ref           -> if False   KILLED
    R3.4 empty status record        -> drop fail  KILLED
    R5.1 DENIED_FORM                -> elif False KILLED

### Reader, emitter, identity and view guards

    cli.py   R1.1 CR check            -> if False   KILLED
    cli.py   R1.1 trailing newline    -> if False   KILLED
    cli.py   fuzz SEED admission      -> if False   KILLED
    cli.py   _read_bundle admission   -> if False   KILLED (10 subtests)
    features x- optional accept       -> if False   KILLED (7 tests)
    identity exports sorted()         -> list()     KILLED
    identity refs.sort()              -> pass       KILLED
    view     multiset sweep           -> if False   KILLED (9 tests)
    refuse   ALLOW_FORMS regains (##)               KILLED (jstg suite; see L8)
    refuse   module_edges yields none               KILLED (3 tests; see M5)
    validate_handoff  remove dirnames[:] prune      KILLED (2 tests)
    test_spdx  strip SPDX from scripts/doctor.py    KILLED (names that path)

**Bound.** 22 mutations across 8 files, every one killed. Combined with the 44 + 15 in `2026-09-06-ac10-review-10/` and the 18 in `2026-09-06-governor-mutation-rows/`, no fail-open mutation of a reader rule is known to survive — which is not the same as saying none exists, and says nothing about the rules nobody mutated.

### "A repair claimed but never applied" — the class that has shipped three times

Checked mechanically, not by reading commit prose: for **every** commit in `a47822a4..HEAD`, every added non-comment line in every `.py`/`.hs`/`.java`/`.sh`/`.nix` file was searched for in the **working tree** file. Ten commits showed dropped lines; each was opened and confirmed to be a *later commit in the same range* refining the earlier one.

**No unapplied repair found in this range.**

### Numbers spot-checked and confirmed

- `checked=33 stale=33` from `check_live_sha.py` — **confirmed**, exit 1.
- `check_live_sha.py` **is genuinely unwired**: no Makefile target, no test, no import.
- `215 tracked / 97 named in the Makefile / 118 not` — **confirmed exactly**.
- `46 of 118 fail on a clean archive` — **confirmed**, with the stability caveat in M6.
- `four suites, 266 tests` and `make adapter-tests -> EXIT 0` — **confirmed**: 63 + 29 + 18 + 156 = 266.
- `AC-EVIDENCE.md` cites **103 unique test IDs**; every one re-run individually at HEAD — **103 resolve, 0 fail**.
- Golden bundle `hash` = `9917dd52…`, and `oracle/0002/AC-STATUS.md` does cite it — the cross-goal agreement claim holds.
- M3's three claims: `bundle-run{1,2,3}.txt` are **byte-identical**; each carries `source=oracle/0002/corpus/C7Reject.hs:15`; today's emitter produces `source=C7Reject.hs:15` with `assert_no_leak(text) == []`.
- The governor's anchor audit: `        return Verdict(` occurs **3** times in `features.py` at `c4ef843c` — **confirmed at that commit**; it is 4 today because `1f8f90b8` added a branch. The audit was right.
- The delegate matrix's "24 rules" — **confirmed**; `RULE_IDS` has 24 entries including `R5.1a`.
- `MANIFEST.json` and `SHA256SUMS` consistent with the tree: 7305 entries each, identical path sets, **0 hash mismatches**.

### H8 independently reproduced

`make check` on a `git clone --local` of HEAD fails at `adapter-tests`; sentinel alone `EXIT=1`, `Ran 18 tests`, `FAILED (failures=1)`. Matches the H8 record and is properly disclosed. One consequence AC-STATUS does not spell out: `adapter-tests` is third in `check`'s prerequisite list, so on a clean clone **nothing after it runs** — `foundation-tests`, `goal-status-consistency-check`, `no-tracked-build-artifacts-check` and the rest are never reached.

### Examined and found nothing

- **`features.py`, other empty-collection-then-`continue` branches.** All three `continue` arms inspected. Only the `REQUIRE_KEYS` arm consumed a collection that could be empty, and `1f8f90b8` closed it.
- **The same shape elsewhere.** An AST sweep over every non-test `.py` under `patches/ghc/`, `scripts/` and `oracle/src/` found 110 `if …: continue` guards inside loops. Each in `validate.py` was traced; nothing becomes invisible. One genuine instance found, in a **test**, not in product code — M5.
- **Tests that grep a file whose own prose names the forbidden token.** The three known instances were already repaired in this range and carry the reasoning in-source. No new instance found.
- **Self-validating assertions.** AST scan of all 17 changed test files found two, both legitimate.
- **Trivially-true assertions.** None in the changed test files.
- **Can the R3.5 warning be bypassed?** No path found. The residual is not a bypass but the scoping itself — H1.

## Method notes

- Mirrors: `git clone --local --no-hardlinks` for all mutation rows (`git archive` extractions break `test_spec_coverage`, see L6), plus a separate `git archive` extraction for the clean-archive counts.
- The mutation harness asserts `src.count(old) == 1` and aborts otherwise.
- Every exit code was read from `$?` or `subprocess.run(...).returncode` with no command substitution between.
- **Bounds.** 22 mutations do not establish that the untouched checks are tested. 118 modules run once each do not establish which are deterministic. 103 test IDs resolving does not establish that they are adequate to their criteria.
