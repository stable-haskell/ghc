<!-- SPDX-License-Identifier: Apache-2.0 -->
# STOR-001 / joint `storage` — verdict

**Verdict: `PASS-WITH-BOUND`.** BOUND: NO SEMANTIC PROPERTY OF STORAGE WAS
TESTED; this joint validates recording discipline only.

SUPERSEDED 2026-09-05 by the governor ruling in
`oracle/0001/evidence/2026-09-05T180000Z-0001-storage-verdict-ruling-and-repair-review/`.
This document previously read `UNRESOLVED` throughout. The headings and
reasoning below are retained as the ORIGINAL argument and are superseded where
they conclude UNRESOLVED; `UNRESOLVED` remains correct for one case only, which
the harness prints: a run whose measurement body was not produced grades
nothing.

## Why `UNRESOLVED` and not any other value

The frozen contract offers five values: `PASS`, `PASS-WITH-BOUND`,
`FAIL-IMPLEMENTATION`, `FAIL-ARCHITECTURE`, `UNRESOLVED`. It defines
`UNRESOLVED` as *"evidence insufficient; dependents stay blocked"*.

E8 has **no pass criterion**. There is therefore no observation this spike could
have made that would satisfy one. Every other value asserts something about
whether a requirement was met:

- `PASS` and `PASS-WITH-BOUND` assert a criterion was satisfied. The STOR-001
  falsifier is using performance as a semantic pass (waiving E1-E7 because a
  number looked good). Meeting the required observation -- raw measurements
  recorded, no waiver -- is not that falsifier.

  **SUPERSEDED 2026-09-05 by the governor ruling in
  `oracle/0001/evidence/2026-09-05T180000Z-0001-storage-verdict-ruling-and-repair-review/`.**
  This bullet previously concluded "it is not a `PASS` either, because no pass
  criterion exists", and that is not true at the PROTECTED level:

  * `docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md:80` gives STOR-001 a
    CHECKABLE required observation, and `:87` defines `PASS` as "required cases
    represented and reviewed";
  * `goals/0001-architecture-falsification-spikes.md:103` states the criterion
    directly -- measurements and host configuration recorded without turning
    speed into a semantic waiver;
  * `oracle/0001/contract.json` lists `storage` among six joints taking one of
    five verdicts, with NO exemption;
  * and decisively, `FREEZE-CRITERIA.md:259-283` -- the pre-registration itself
    -- says "The pre-existing contract WINS on every point of overlap ...
    Section 1's PASS/FAIL and section 3's 'null' are withdrawn as a
    vocabulary." It withdrew "PASS/FAIL DOES NOT APPLY" AS VOCABULARY before
    any result existed. What survives of E8 is its SUBSTANCE: no performance
    threshold, the numbers select nothing.

  The verdict is therefore `PASS-WITH-BOUND`, with the bound stated as NO
  SEMANTIC PROPERTY OF STORAGE WAS TESTED. Not bare `PASS`, which downstream
  would read as "storage validated" against this goal's own "no performance
  claim". Not `UNRESOLVED` as a final value either: "dependents stay blocked"
  is part of that verdict's frozen DEFINITION, and "terminal by design" was a
  sixth value invented after results.

  `UNRESOLVED` remains correct in one place, and the harness prints it there:
  a run whose measurement body was not produced grades nothing.
- `FAIL-IMPLEMENTATION` asserts a prototype defect. The harness built, ran
  inside the frozen wall budget, and produced checked results in every
  configuration. There is no defect to report.
- `FAIL-ARCHITECTURE` asserts the baseline cannot satisfy required semantics.
  This spike measures no semantics at all. It cannot support that finding, and
  the four frozen correctness joints, not this one, are where such a finding
  would come from.

`UNRESOLVED` is the accurate description: measurements exist, and they are
insufficient to decide anything, because deciding was never their purpose.

The verdict is not a complaint about the measurements. They are recorded, they
are reproducible from the frozen seed, and they carry their conditions. They
simply do not bear on any criterion.

## What "dependents stay blocked" means here

Nothing was blocked *by* this joint, because nothing depended on it. E8 informs
fallback tradeoffs. The continuation manifest should take its storage input from
E1–E7 and from the ADRs, and should read `results/` only as background for a
tradeoff discussion that some other artifact decides.

## Required observation, and whether it was met

The matrix requires: *"raw host-object vs handle/slab measurements recorded; no
semantic waiver from speed"*.

- Raw measurements recorded: yes. `results/storage-measurements.txt` with the
  per-rep rows behind it in `results/raw-warmed.tsv`, warmed and cold reported
  separately, distributions rather than single numbers, and the full host and
  JVM configuration in `results/host-config.txt`.
- No semantic waiver from speed: yes. No ranking, selection or recommendation
  appears in this directory, and this verdict does not derive from the numbers
  being good or bad.

Meeting the required observation is not a `PASS`, because there is no criterion
for it to pass. It is why the joint is `UNRESOLVED` rather than
`FAIL-IMPLEMENTATION`.

## Findings recorded, none of which decide anything

1. **JMH is absent and unpinned in this repository.** The harness is
   hand-rolled. Warmup, variance and dead-code elimination are handled
   explicitly and the handling is documented in `README.md`.
2. **Whether the JIT deletes an unconsumed loop is not stable across
   processes.** In the recorded control, an identical discarded-result loop was
   eliminated in some JVM invocations and survived in others, at the same flags
   on the same host. Ten draws bound that rate only loosely and establish
   neither "always" nor "never". This is why the harness asserts every rep's
   checksum against an independently computed value rather than trusting the
   compiler to have kept the loop.
3. **At the headline heap, neither representation pays for reclamation.** The
   slab performs none by construction. The host configuration performs almost
   none either, because G1 grows the young generation to hundreds of megabytes
   before pausing, so the whole measured phase fits inside one young generation.
   The allocation figures are allocation-path figures on both sides.
4. **The slab arena is a G1 humongous allocation at this size.** One flat
   `int[]` of 800016 bytes exceeds half the ergonomic 1 MiB region, so its
   retained footprint rounds up to whole regions: about 10.5 bytes per node
   measured against 8 bytes logical. The host node measured about 24 bytes.
5. **Some sub-linear scaling is not explained.** A few configurations, most
   consistently `host/alloc-chain`, get cheaper per op as the iteration count
   rises. The scaling probe detects complete elimination only (total_4x/1x
   near 1.00). No configuration sits there; `slab/access-seq` at 2.10 vs an
   expected ~4.00 leaves half the work unaccounted for, which is where partial
   elimination or vectorization would sit. The allocations are proven present
   by the untimed structural walk, and every rep's checksum is asserted against
   a value the loop never computes. Reclamation was measured during each phase
   and does not account for it. `-XX:+AlwaysPreTouch` (secondary probe 1)
   reduced the slab allocation medians (slab 1.160 → 0.950 ns/op, slab-fresh
   1.973 → 1.063) and did not reduce host allocation (10.800 → 11.107, mean
   −0.7%, i.e. noise). Page pre-touching therefore does not account for the
   host/alloc-chain sub-linear scaling. The cause was not isolated, and no
   root cause is asserted.

## Constraints observed

- Run after the four correctness joint verdicts were committed, as the frozen
  criteria require. Prohibited: *"running it before the correctness artifacts
  are frozen"*.
- Seed, iteration count and wall ceiling read from `oracle/0001/contract.json`
  and never calibrated here; the contract sha256 is recorded beside every
  result.
- The whole suite finished well inside the frozen 120 s ceiling. Exceeding that
  ceiling is now a non-zero process exit. The recorded `make run` grepped away
  the wall self-report from the dce (×10) and probes (×4) invocations; the
  harness now keeps those lines. No budget was raised.

**CORRECTED 2026-09-05.** This finding previously cited
`slab 1.160 -> 0.950`, `slab-fresh 1.973 -> 1.063` and `host 10.800 -> 11.107`,
and concluded that `-XX:+AlwaysPreTouch` measurably REDUCES the slab path.
THOSE NUMBERS EXIST NOWHERE IN THIS TREE. The results were regenerated twice
(614181b5, 61329c24) without the prose being re-checked against them.

What `results/secondary-probes.txt` actually records, medians of N=100:

    host/alloc-chain          10.036  ->  12.072   (worse with pre-touch)
    slab/alloc-chain           1.061  ->   1.179   (worse with pre-touch)
    slab-fresh/alloc-chain     2.127  ->   2.255   (worse with pre-touch)

All three move in the SAME direction and all three move WORSE, which is not a
page-touch story at all. `host/alloc-chain` has sd 4.286 against a 2.0 shift, so
the run-to-run variation exceeds the effect.

NO DIRECTION IS ESTABLISHED by this probe, and the earlier claim that the effect
lands on the slab rather than the host is withdrawn. This is a null result and
is recorded as one; it is not evidence that pre-touching does nothing, only that
this probe cannot see what it does.
