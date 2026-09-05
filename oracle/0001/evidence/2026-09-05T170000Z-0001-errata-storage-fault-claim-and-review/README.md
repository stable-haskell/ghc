# ERRATUM: 705d7a04's storage claim was false in one of its three items.
# Plus: the storage joint's first adversarial review.

## The erratum

Commit `705d7a04` states:

> spikes/storage contained no System.exit, so a harness fault, a thrown case or
> a missing measurement could not reach the exit code

The first two are fixed. THE THIRD IS NOT, and the flag is named for it.

`--fault=missing-measurement` (`Bench.java:104-108`) injects nothing. It runs
every measurement to completion, prints every result, and then returns 2 from a
flag. It proves `System.exit(2)` is reachable and establishes nothing about a
missing measurement.

Measured by the reviewer, on copies outside the repo:

  * `results/raw-warmed.tsv` truncated to zero length -> `make summary` EXIT 0,
    summary reports `# 0 JVM invocations` and empty warmed sections under a
    header still reading `RECORDED MEASUREMENTS`.
  * `cold.txt`, `scaling-probe.txt`, `footprint.txt` and `dce-control.txt`
    deleted -> `make summary` EXIT 0, four sections silently absent.

The supervisor observed `fault control fired, exit=2` and reported the item as
discharged. That observation was real; the inference from it was not. Exit 2
from a flag is not evidence that a missing measurement is detected, and the
distinction is exactly the one this project keeps paying for: a control that
fires proves only what it actually perturbs.

Repair is in flight. The claim is retracted here rather than left standing in
permanent history.

## Second erratum, same commit

`705d7a04` added `results/harness-fault.txt` to `.gitignore` on the reasoning
that a regenerated control output should not be tracked. That was wrong in this
case, for a reason the supervisor did not weigh: every other file under
`spikes/storage/results/` IS tracked, and `make check` does not run `fault`
(`Makefile:238`). So the one artifact demonstrating the new gate works exists
only in a commit message, and a regression removing `System.exit` would not be
caught by the documented command. Both are in the repair.

## The review itself

This was the FIRST adversarial review of `spikes/storage`; five of five reviews
of the other joints had found material defects, and so did this one -- nine
findings. But it is also the first joint whose VERDICT survived.

UNRESOLVED IS HONEST AND PRE-REGISTERED, not retrofitted. Established by commit
order, not by assertion:

    eac98013  frozen criteria       2026-09-04T17:22:41
    5727587c  storage verdict       2026-09-04T22:24:48

`agent-scratch/goal-0001/FREEZE-CRITERIA.md:139-147`, tracked, written five
hours and one commit before any result existed: "E8 -- Storage microbenchmark,
bounded. PASS/FAIL DOES NOT APPLY. This experiment has NO pass criterion by
construction. It informs fallback tradeoffs only. Recording a number is the
deliverable." The protected goal document agrees in substance
(`goals/0001-architecture-falsification-spikes.md:117`, `:64`).

TWO QUALIFICATIONS on that, both recorded rather than argued away:

  1. The spike cites the WRONG AUTHORITY. "Per the frozen contract, E8 informs
     fallback tradeoffs only" is in FREEZE-CRITERIA.md, which is NOT among
     `contract.json`'s protected_paths -- and `E8` appears in neither
     `oracle/0001/contract.json` nor
     `docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md`. Worse for the spike's
     framing: the protected matrix DOES give STOR-001 a required observation,
     and the protected decision rule defines PASS as "required cases represented
     and reviewed" -- so a literal reading of the PROTECTED artifacts would yield
     PASS, not UNRESOLVED. The spike is right to defer to the pre-registration
     and wrong to attribute it to the contract.
  2. `VERDICT.md:18-20` inverts the STOR-001 falsifier. A PASS there would
     assert that raw measurements were recorded and no semantic waiver was
     taken, which is the opposite of the falsifier it names. The load-bearing
     argument is pre-registration; that sentence weakens it.

## What the review established that the gate had not

`make check` returns 0 with FIVE OF SIX structural walks deleted. The selftest
exercises one clause of one walk, and the slab case fires on a null
precondition without ever reaching its walk. `README.md:136-140`'s claim that
each defence "is driven into failure and required to throw" is false for
defence 2 in five of six cases.

Four Makefile sites mask a non-zero JVM exit because the pipeline's status is
the trailing grep's; with a stub JVM that crashes, `make probes` returns 0 and
writes "(no collection recorded during the whole invocation)" -- a harness
failure recorded as a measurement.

The checksum guard is order-invariant (`sum(payload)`), so replacing the
pointer chase with a flat array scan passes every guard. That is a hole in the
guard, not an observed defect: the shipped 16.49 vs 3.78 ns/op is strong
evidence the chase is real.

The 120 s pin is computed and never checked, and 14 of 42 invocations have
their self-report stripped by a grep.

## Citation guidance for Goals 0006/0009

SAFE: `FOOTPRINT host = 24.04 B/node` (matches compressed-oops layout exactly);
the LOCALITY RATIOS rather than absolutes (host 16.49 vs 3.78, slab 8.29 vs
2.00, both ~4x, stable across five per-JVM medians and reproduced cold);
`host/write-ref 7.45` vs `slab/write-handle 1.391` (the cleanest pair -- both
sides do identical work on pre-built structures); the DCE control AS A JVM
FINDING (an unconsumed counted loop eliminated in 8 of 10 invocations at
identical flags, surviving in 2, reproduced in kind); and 0 collections in every
measured phase at -Xms1g.

NOT SAFE: `slab/alloc-chain 0.948 ns/op` as an allocation cost -- `reset()` is
`cursor = 0` and one arena is reused across all 130 reps, so after rep 1 there
is no allocation, zeroing or faulting, and the 11x host:slab ratio is mostly
arena reuse. `FOOTPRINT slab 10.49 B/node` -- that is whole-G1-region
quantization at N=100000 and a 1 MiB region (1048600 = 1048576 + 24); the
logical cost is 8 B/node. `slab/access-seq 2.000` -- bimodal, per-JVM medians
span 1.328-2.426, no point estimate is defensible. `host/alloc-chain 10.715` --
sd 2.847, and it DROPS to 5.978 at -Xms64m, so it is not monotone in heap size.
Every `total_4x/1x` from the scaling probe -- not reproducible across runs.
Probe 1 as a page-touch statement until README.md:157-159 is corrected: the
effect is on the SLAB (1.160 -> 0.950, fresh 1.973 -> 1.063), while the host got
slightly WORSE (10.800 -> 11.107). And any absolute ns/op cross-machine.

The reviewer ran everything on copies; `git status --porcelain spikes/storage`
was empty afterwards and no tracked results file was rewritten.
