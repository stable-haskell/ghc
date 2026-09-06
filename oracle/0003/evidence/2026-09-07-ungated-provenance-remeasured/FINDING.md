<!-- SPDX-License-Identifier: Apache-2.0 -->
# The 118 ungated provenance modules, re-measured — and one is misattributed

`test_gate_covers_all_suites.py` justifies not gating 118 of 215
`tests/provenance` modules like this:

> 47 of those 118 modules FAIL when run — `OptPOutStableError not raised`,
> pinned hashes that no longer match — and they belong to Goal 0020's
> in-progress `-optP` stage-2 work, whose implementation lives on other
> branches.

Review 871 measured 46–47 failing on a clean archive and review 928 did not
re-measure. Measured here on the working tree, every module run individually
with a 60s timeout:

    provenance modules      215
      named in Makefile      97
      ungated               118
      ungated AND failing     46

The count reproduces exactly. **The attribution does not.**

    of the 46 failing:
      optP-related          45
      NOT optP               1   test_d9c_supervision_contract_characterization

## The outlier, run down

`test_run_supervised_d9c_default_no_output_is_1200` fails `180 != 1200`. The
chain, verified rather than inferred:

    GOAL_0020_NO_OUTPUT_SECONDS = 1200        a hard CAP (validate_... raises
                                              only when a value EXCEEDS it)
    d9c_caps_from_schema()      = 1200        the schema default
    v4 probe contract caps      =  180        no_output_seconds AND
                                              wall_seconds, with
                                              no_output_lte_wall: True

`run_supervised_d9c_check` reads the PROBE contract, because it runs a probe —
a short-lived attribution probe whose whole budget is 180s. 180 ≤ 1200, so the
cap is satisfied.

**The test is wrong and the code is right.** It asserts the probe's effective
no-output budget equals the SCHEMA default, conflating two different budgets
that happen to share a cap. Nothing in the product is misconfigured, and no
supervised job is being killed early.

## What this changes

Nothing in the product. Two things in the record:

* **The docstring's blanket attribution is inaccurate for 1 of 46.** It reads
  as though every ungated failure is another goal's unfinished work on another
  branch. Forty-five are. One is a test that conflates a probe budget with a
  schema default, and it would fail on any branch.
* **A caveat for whoever gates these.** Turning the 118 on would surface 46
  failures, and the fix for 45 of them is elsewhere while the fix for the
  46th is the test itself. Anyone who reads "they belong to Goal 0020's
  in-progress work" and stops there will spend time looking for that one on a
  branch where it does not exist.

## Bounds

One run per module, 60s timeout, working tree with `.cache/` present. A module
that fails intermittently could read as passing here; 46 is a lower bound on
the failing set, not a measurement of it.

**The sampling caveat is now removed.** All 46 failure modes were read, not
four:

    AssertionError        43     pinned values that no longer match
    OptPOutStableError     2
    FileNotFoundError      1     a referenced oracle/0001 evidence path is absent

This sharpens the docstring's characterisation as well as its attribution. It
says the failures are *"`OptPOutStableError not raised`, pinned hashes that no
longer match"* — and `OptPOutStableError` accounts for **2 of 46**. The 43
AssertionErrors are consistent with "pinned hashes that no longer match"; the
FileNotFoundError is a third mode neither phrase covers, and its cause is an
absent evidence path rather than an implementation living elsewhere.

The optP/non-optP split remains by module NAME. All three modules with a
distinct error class are `optp_stage2_*`, which is consistent with the
attribution, and the single non-optP module was read in full.

---

## Follow-on: a dangling-reference sweep, and it is a clean null

The one `FileNotFoundError` above referenced an absent `oracle/0001/evidence/`
path, which raised the question of whether tests generally reference repo
paths that no longer exist. Swept every tracked module under `tests/`:

    literal repo paths referenced   754
    genuinely dangling                0

Twelve modules looked dangling at first pass. Every one was the instrument:

* **`sources/*.hs`** in six provenance modules are relative to an EVIDENCE
  directory, not the repo root; resolving them from root was my error.
* **`does-not-exist.json`, `evidence/fake`, `goals/agent-should-not-write.md`**
  are deliberate negative fixtures. The name says so.
* **`test_hi_semantic_diff`** references
  `2026-08-21T084600Z-0020-ci-stage-topology` inside an
  `assertFalse(... .exists())`. **The absence IS the assertion** — a
  quarantined directory that must stay removed. My sweep reported the very
  property the test exists to enforce as a defect.
* **`test_l1_same_drv_check_residual_151800Z`** builds its path from a
  two-line string concatenation. My regex matched the first line only; the
  full path exists.

Both remaining candidates were checked by running the tests: **both pass, and
both are gated**.

So there is nothing here. It is recorded because the sweep is cheap to
re-invent and the answer is not obvious, and because two of the four
false-positive classes — an absence that is deliberate, and a string split
across lines — are the same shape as instrument failures that have produced
wrong numbers elsewhere in this goal.

---

## Follow-on 2: one more ungated test file, outside `tests/`

The ungated question was asked of `tests/provenance`. Asked of the whole tree
— every tracked `test_*.py` outside `oracle/` — one more falls through, and it
is not in `tests/` at all:

    spikes/reachability/reference/test_reference_model.py    22 tests, all pass

**Nothing runs it.** `grep -c 'test_reference_model\|unittest'
spikes/reachability/Makefile` = **0**. `run_spike_gates.py` refuses to guess a
target — it raises `NO NAMED GATE TARGET` unless the spike is in `GATE_TARGET`
— and for `reachability` it names `verify`, which is
`test negative crosscheck crosscheck-control mutants`. None of those five runs
the model's unit tests.

**Severity is low, and the reason matters.** The reference model is NOT
unverified: `crosscheck` drives it through its own CLI (`cli.py corpus`,
`cli.py corpus-decisions`) and compares its decisions against the Java tracer,
which is the artefact FREEZE-CRITERIA E1 requires and the one the crosscheck
target's own comment says "moves this joint off UNRESOLVED". So the model is
exercised end-to-end every gate run. What is not run is its 22 unit tests —
the ones `invariants.py` and `negative_controls.py` both name as the thing
that asserts their properties.

So a defect the crosscheck cannot see — an invariant the model's own tests
check but its CLI output does not expose — would not be caught.

**Not fixed here.** Adding it to the spike's `test` target is a Makefile
change to a COMPLETED goal's spike (Goal 0001), and the same standing rule
that keeps me out of test assertions makes that the operator's call rather
than a strengthening I take unilaterally. Recorded with the measurement so the
choice is cheap: the tests pass today, so gating them costs nothing now and
buys the invariant checks later.

## The corrected picture of gate coverage, whole tree

    patches/ghc/{adapter,identity,sentinel,jstg}   GATED   adapter-tests iterates
                                                          the four bare names
    tests/docs, tests/foundation                  GATED
    tests/provenance                              97 of 215 gated
    spikes/reachability/reference                 UNGATED (this finding)

My first pass called adapter, identity and sentinel ungated. That was the
instrument again: the recipe iterates `for d in adapter identity sentinel
jstg`, so the Makefile contains the bare directory names and my search for the
full paths missed them. Checked against the recipe text before reporting.
