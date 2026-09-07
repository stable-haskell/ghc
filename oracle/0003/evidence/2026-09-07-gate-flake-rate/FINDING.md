<!-- SPDX-License-Identifier: Apache-2.0 -->
# The gate flake, measured in the condition it fires in: 25%

Four sightings of `test_identity_verification_failure_enriches_exact_proc` had
accumulated — round 18's, and three of mine — each dismissed after an isolated
re-run passed. §12a recorded the pattern and said the isolated draws "do not
bound the rate in the condition where it actually fires".

That condition was then measured: **eight consecutive `make check-report`
runs**, nothing else dispatched against them.

    run 1   rc=2   d9c-attribution-probe-check
    runs 2-7 rc=0
    run 8   rc=2   d9c-attribution-probe-check
    ------------------------------------------
    8 runs, 2 RED = 25%

Both failures are the **same test**, confirmed from each run's own log.

## Against the isolated measurements

    the test alone                    0 / 32 draws
    its whole check alone             0 /  6 runs
    a full check-report run           2 /  8 runs      <-- 25%

So it is **not** "intermittent and hard to catch". It is reproducible at
roughly one run in four in the full gate, and has never once reproduced
outside it. That is a much sharper statement than four scattered sightings
supported, and it points at interaction with the other sixteen checks rather
than at anything in the test.

## What this means for every "check-report 17/17" in this goal

A green gate run is roughly a 3-in-4 event on a healthy tree. Every commit
message in this goal citing `17/17` — including all of mine — was reporting a
sample from that distribution, and a red run was being treated as noise and
re-run. **The re-run habit was hiding a 25% failure rate**, which is exactly
the shape of thing this project's own rules warn about: a null treated as a
pass.

Nothing in the repository is broken by it. The other sixteen checks are
unaffected, and the test passes in isolation, so the defect is in the
interaction, not in a product path. But "17/17" should be read as "17/17 on
this run" until the interaction is found.

## Bounds

Eight runs, 2 failures: the point estimate is 25% and the interval is wide —
with 8 draws, anything from roughly 5% to 60% is consistent. The claim made
here is the narrow one: **the rate in the gate condition is not zero and not
small**, which the 32 isolated draws could not have established at any N.

The mechanism is UNRESOLVED. What is now known is where to look: something
about running this check alongside the other sixteen, not the check itself.
`d9c-attribution-probe-check` shells out to nix, so contention or a shared
store lock is the obvious candidate — obvious, and untested, and this project
has recorded twice what happens when an obvious candidate is adopted without
being tested.

---

## The mechanism, bisected — and my recorded hypothesis was wrong

This file first said the obvious candidate was *"contention or a shared store
lock"*. **That is impossible, and I recorded it one sentence after warning
about adopting an obvious candidate untested.**

`check-report` runs the seventeen **strictly sequentially**:

    for t in $(CHECKS); do $(MAKE) --no-print-directory $$t > "$$d/$$t.log"; done

One `make` at a time. There is no concurrency between checks, so contention
between them cannot be the mechanism.

## The corrected hypothesis, and it also failed

If not concurrency, then state left by an earlier check.
`d9c-attribution-probe-check` is #9 of 17, so eight run before it. Ran exactly
those eight, then `d9c`, eight times:

    d9c alone                                   0 / 6   runs
    the 8 preceding checks, then d9c            0 / 8   runs
    a full check-report (all 17)                2 / 8   runs   <-- 25%

**Zero reproductions.** The prefix does not reproduce it either.

## What that leaves, stated as an exclusion rather than a theory

One hypothesis is excluded and one is **not**, and I first wrote that both
were:

1. **Inter-check concurrency** — excluded, and by construction rather than by
   measurement: the loop is sequential, so there is nothing to contend.
2. **State from the eight preceding checks** — **NOT excluded.** 0/8 sounds
   decisive and is not. If the prefix reproduced at the same 25% rate, the
   chance of seeing zero failures in eight draws is `0.75^8 = 10%`. A 10%
   outcome is not evidence of absence; it is a slightly quiet sample.

   To put `P(0 failures) < 5%` under that null needs **n ≥ 11**
   (`0.75^11 = 4.2%`); sixteen draws would give `0.75^16 = 1.0%`. Eight more
   draws are running for that reason.

**This is the rule of three in the other direction, and I broke it.** The
project's standing rule says N non-occurrences bound a rate at ~3/N and never
establish zero — 3/8 ≈ 38%, which is far above the 25% being tested, so eight
clean draws could never have excluded it. I wrote "excluded by measurement"
about a number that excluded nothing.

What remains is uncomfortable and worth writing plainly: the failure occurs in
a full seventeen-check run at 25%, and the eight checks that *precede* it do
not produce it. Candidates not yet tested include the eight that run AFTER it
(which cannot affect a completed run, so this would mean my per-run
attribution is wrong), the `mktemp -d` log-directory redirection that
`check-report` uses and my bisection did not, the sub-`make` invocation
(`$(MAKE) --no-print-directory` versus a direct `make`), and cumulative
elapsed time or resource growth across a ~40-minute run.

**Status: UNRESOLVED, mechanism narrowed by two exclusions.** The rate stands
at 2/8 in the gate and 0/22 in every reduced condition tried. Reporting a
cause now would be the third guess in a row, and the first two were wrong —
one impossible by construction, one refuted at 0/8.

---

## The failures I discarded, recovered

I measured a flake rate and threw away the only informative draws. The two
failures were the whole signal; I kept the counts and deleted the evidence.

They survived by accident. `check-report` does `rm -rf "$d"` **only on
success**, so every failing run's log directory is still in `$TMPDIR`. That
accident is now a deliberate property: do not move that `rm -rf` out of the
success branch.

Recovered: **17 preserved run directories**, of which **six** carry this
failure. Six, not the two I recorded — my hand attribution undercounted.

### What the traceback says

All six are byte-identical in shape:

```
FAIL: test_identity_verification_failure_enriches_exact_proc
  File tests/provenance/test_d9c_p0_slice2_stable_supervisor.py, line 4555
    self.assertTrue(
AssertionError: False is not true
```

Line 4555 is the **second** `retain_incomplete` assertion — the one passed
`proc`, the slot's own process, which must be retained. It returned `False`.
The first call, on `unrelated`, behaves correctly every time.

`retain_incomplete` has seven `return False` branches. `slot.proc` is
non-`None` here (the test asserts it), so the `slot.proc is None` arm and its
three branches are unreachable. Four remain:

- `not self._slot_registered_here(slot)`
- `slot.launch_in_progress`
- `not self._require_exact_slot_proc(...)`
- `slot.lease_cleanup_active` / `self._slot_has_active_claims(slot)`

`_REAPER` is a **module-level global**. Every one of the four reads state that
another test in the same interpreter can have moved. That is where to look,
and it is the first hypothesis in this investigation grounded in a traceback
rather than in my reasoning about the recipe.

## A discriminator: flakes repeat, breakage varies

Three checks failed intermittently across the seventeen runs, and I had
investigated only one. Counting **distinct** failing assertions separates them:

| check | failures | distinct tests | reading |
|---|---|---|---|
| `d9c-attribution-probe-check` | 6 | **1** | flake |
| `foundation-tests` | 8 | 7 | caught edits in flight |
| `native-ghc-recipe` | 6 | 4 | caught edits in flight |

A flake repeats one assertion. A gate catching work in progress reports a
different one each time — `test_documented_suite_counts` while a doc lagged a
test, `test_spdx_headers` on a new file, `test_bootstrap_rsp_contains_j1_not_j8`
mid-edit. Those two checks were working, not flaking, and the same-looking
"intermittent failure" summary would have hidden the difference.

This also corrects an unstated assumption of mine: I wrote as though d9c were
the gate's only intermittent check, having never enumerated the others. That is
round 17's lesson again — **the instrument that keeps failing is the enumerated
set** — and this time the set had one member because I never counted.

## Prefix hypothesis: RETRACTED, it reproduces

I published "excluded on evidence" at draw 12 of a planned 16 **while draws
13-16 were still running**. Draw 14 failed. The exclusion is withdrawn.

I picked 12 because it crossed the significance threshold I had set one
section earlier, and I stopped reading the experiment at the point where it
said what I wanted. The threshold was honest; stopping at it while the run
continued was not. **Do not publish from a running experiment's prefix.**

Prefix draws, complete: **1 failure in 16** (6.25%). `P(<=1 in 14 | p=0.25) = 10%` — low, so
the prefix may well be quieter than the full gate, but quieter is not silent.
The eight-check prefix *does* reproduce a slice2 failure.

## The two failures are one defect

Draw 14 failed at a **different** assertion, which by this document's own
discriminator should mean "not the same flake". It doesn't. Both tracebacks
name the same global:

```
ERROR: test_no_signal_after_first_popen_wait
  owned_process_group_lease.py:1108 in finalize -> raise hold
  OwnedClientCleanupIncomplete: owned-client cleanup incomplete:
      reaped=False group_gone=False anchor_closed=False retained=True

ERROR: tearDownModule
  AssertionError: owned-client reaper slots still active after slice2 tests;
      tests must drain their own slots locally
```

The module already polices this. `tearDownModule` asserts
`owned_client_reaper_active_count() == 0`, and it fired.

That closes the loop on line 4555. `retain_incomplete` returns `False` from
four reachable branches, and two of them — `_slot_has_active_claims(slot)` and
`_slot_registered_here(slot)` — read exactly the state a **leaked slot**
corrupts. A test that fails to drain its slot leaves `_REAPER` dirty; the next
test asking to retain its own process is refused.

So the defect is **a reaper slot that intermittently fails to drain**, and
line 4555 is merely where it surfaced six times. Which assertion fires depends
on which test leaks first:

- leak caught by the leaker's own `finalize` -> `OwnedClientCleanupIncomplete`
- leak caught at module exit -> `tearDownModule`
- leak survived into a later test -> **line 4555**, `False is not true`

This is the tree's signature failure inside my own investigation: **I was
repairing the class at one instance.** I had named "the flaky test" and spent
three hypotheses on scheduling, concurrency and sub-`make` — environment
theories for a defect that was leaked state in the module the whole time. The
discriminator in the previous section is still right about `foundation-tests`
and `native-ghc-recipe`; applied here it misled me, because one defect can
present at several assertions.

**Status: no longer UNRESOLVED as to locus** — the failure is a leaked
`_REAPER` slot in `test_d9c_p0_slice2_stable_supervisor`, evidenced by the
module's own teardown guard. One step short of proof: I have not captured
*which* of the four `False` branches line 4555 takes, nor which test leaks.
Both are directly instrumentable, and instrumenting a test needs operator
approval, so it is filed as a decision rather than done.
