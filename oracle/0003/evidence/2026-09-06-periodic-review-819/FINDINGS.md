# Periodic review, `review-771..e16190ae` (47 commits)

Read-only review in a cleared context, per the ~50-commit rule. CRITICAL: none.
HIGH: 3. MEDIUM: 4. LOW: 6. Every finding below was re-reproduced by the
governor against source before being fixed.

## H2 — the gate ran none of the tests the completion records cite (FIXED)

`make check` did not mention `patches/ghc` anywhere:

    $ make -n check | grep -c "patches/ghc"   ->  0
    $ grep -rn "patches/ghc" Makefile          ->  (nothing)

So 192 tests — `adapter` 50, `identity` 22, `sentinel` 10, `jstg` 110,
essentially all the executable evidence behind Goal 0002's completion and Goal
0003's acceptance — were run by NO gate, while
`oracle/0002/.../COMPLETION-RECORD.md` cites "`make ready` green" as evidence
for 76 of them. Every other finding in this review is a defect a gate could
have caught; this is why there was no gate.

Fixed with an `adapter-tests` target, made a prerequisite of `check`. The
instance is the four suites; the CLASS is
`tests/foundation/test_gate_covers_all_suites.py`, which fails if any
`patches/ghc/*/test_*.py` directory is not in the runner — and, in the other
direction, if the runner names a directory that has no tests, so the target
cannot pass having run nothing.

## H1 — `jstg fuzz` was blind to the two crash classes most likely to occur (FIXED)

    except (ValueError, KeyError, IndexError):
        pass                       # a refusal is the correct outcome

Only the parser raises a refusal. `KeyError` and `IndexError` are exactly what
an index- and dict-driven validator raises when it has a bug. Measured:

    IndexError -> crashes reported 0
    KeyError   -> crashes reported 0
    RuntimeError -> crashes reported 50

The reviewer removed a real guard in an isolated copy so `f[1]` raised
`IndexError`: the target raised 7 times in 400 cases and the tool printed
`0 crash(es)`, exit 0. `test_fuzz_detects_a_planted_crash` plants a
`RuntimeError` — the one class OUTSIDE the blind spot, so the control fired for
a reason that did not cover the hole.

Fixed: `canonical.Refusal(ValueError)` is now the parser's refusal type and the
fuzzer catches only that. One control per previously-swallowed class, plus a
control in the other direction asserting a genuine refusal still does NOT count
as a crash.

**Consequence for recorded evidence.** AC10 round 3's "13,000 fuzz cases, 0
crashes" remains true as written but was true only for classes outside
`{ValueError, KeyError, IndexError}`. Round 2's detected crash was an
`UnboundLocalError`, outside the blind spot, so that detection stands. AC7
should be re-measured with the narrowed handler.

## H3 — protection covered Goals 0001 and 0002, not the ACTIVE goal (FIXED)

`review-696` hand-added the Goal 0002 surfaces, reasoning that a freeze "exists
precisely so implementation results cannot be tuned to satisfy them, which only
holds if the implementer cannot edit them". Goal 0003 created the identical
surfaces and nobody added them, so a leased agent on the active goal could
rewrite the freeze that sets its own bar and its own review evidence.

Fixed by DERIVING the per-goal surfaces from `state/goal-state.json` rather
than listing a third hand-written pair, adding `docs/spec/` as governor-owned,
and failing closed if the state file cannot be read. `test_leases.py` asserted
three literal Goal 0001 paths; it now asserts the rule over every goal the
state file declares, with a control that implementation sources stay writable
so protection cannot swallow the work while looking safer.

## M4 — AC9's one-model check enumerated six filenames (FIXED)

Adding `second_model.py` with its own `@dataclass` document and its own
`parse()` left the suite GREEN — the criterion that exists to forbid a second
model was satisfied by one. `MODULES` now scans the directory. Verified both
ways: with the file planted, two tests fail; removed, 110 pass.

## M2 — four documents asserted a blocker removed 20+ commits earlier (FIXED)

`identity.CORPUS_MOD` was generalised in `d17c4446` with propagation tests in
`07db1987`, but the GOAL-0003 FREEZE, the INTERFACE-MAP, Goal 0002's COMPLETION
RECORD and `corpus-shapes/FINDINGS.md` all still called it `C[1-7]`-hardcoded.
The reviewer named three; grepping the CLASS rather than the named instances
found the fourth. Evidence records are corrected by an appended note rather
than rewritten, since each was true when written.

## L3 — the latch the ordering argument rests on had its result discarded (FIXED)

`e16190ae` — the governor's own FFI-006 fix — wrote
`obsLooked.await(5, TimeUnit.SECONDS);` and dropped the boolean at BOTH sites.
On timeout the starter proceeded as though the observer had looked, so the "by
construction, not by rate" claim silently did not hold for that run. Now
recorded as `r=-5` in the artifact. ffi gate re-run: passes, artifact
unchanged.

## L5 — a value compared to itself, in the function deciding agent writes (FIXED)

`agent_leases.path_in_prefixes` had a trailing-slash branch whose arms were
identical. Deleted.

## Open, not fixed here

- **L2** the spike comparer still normalises `samples=` away and its test
  asserts that field is nondeterministic, which `e16190ae` claims it no longer
  is on the forced path. Defence-in-depth loss, not a hole: the release and
  primary observations are covered by two graded properties.
- **L4** four Haskell/`.hs` sources lack SPDX headers and no gate checks rule 11.
- **L6** `test_reserved_features_match_the_policy` is tautological while
  `SUPPORTED_FEATURES` is empty; legitimate as a future guard, worth a comment.
- **M3** the handoff-claim regex matches one phrasing, not the class.
- **M1** was already fixed in the working tree and landed in `fb8f9c2d`.

## Verdicts

No recorded verdict is falsified. One is materially qualified: AC7's fuzz
bound (H1). `rerun_criteria.py` re-run in full by the reviewer: `arms=15
failed=0`, including both overlay AC8 arms and all five negative controls.
