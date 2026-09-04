<!-- SPDX-License-Identifier: Apache-2.0 -->
# E8 storage joint — verdict: UNRESOLVED

`ac6: false`. STOR-001. **This joint has no pass criterion by construction.**

## Verdict

**`storage` = UNRESOLVED**, argued from the frozen text rather than from the
numbers.

E8 has no pass criterion, so PASS or PASS-WITH-BOUND would assert that a
criterion was met which does not exist — and reaching either **is** STOR-001's
falsifier, "performance used as a semantic pass". Neither was available
regardless of what the measurements showed. FAIL-IMPLEMENTATION asserts a
prototype defect and there is none; FAIL-ARCHITECTURE asserts a semantic failure
and this spike measures no semantics.

"Here are the numbers, they decide nothing" is the correct outcome of this joint.

## Frozen inputs, read not calibrated

`oracle/0001/contract.json` (sha256 `9566ccf0586b577a27948600eb20f210f910142032ccb1fac57ce1a64ba5a268`):
iterations 100000, seed 20260822, wall ceiling 120 s. Every JVM invocation
self-reports against the ceiling; none exceeded it. Whole suite: 23 s.

## Conditions, without which the numbers are not measurements

Apple M5, 10 cores, 32 GB, Darwin 25.5.0 arm64 — **a shared laptop, not an
isolated bench host**. Temurin 25.0.3+9 LTS from the flake-pinned store path.
`-Xms1g -Xmx1g`, G1 ergonomic, compressed oops on, `G1HeapRegionSize=1048576`,
`AlwaysPreTouch=false`.

## Numbers (ns/op, op = one node)

Warmed: 30 warmup reps discarded, 100 measured, x 5 JVMs, N=500 pooled.

| config | median | p95 | max |
|---|---:|---:|---:|
| host/alloc-chain | 10.72 | 11.69 | 60.11 |
| slab/alloc-chain | 0.95 | 1.71 | 2.53 |
| slab-fresh/alloc-chain | 1.88 | 2.35 | 3.74 |
| host/access-seq | 3.78 | 4.06 | 5.88 |
| slab/access-seq | 2.00 | 4.00 | 4.24 |
| host/access-shuf | 16.49 | 19.87 | 33.43 |
| slab/access-shuf | 8.29 | 13.47 | 19.40 |
| host/write-ref | 7.50 | 9.84 | 12.83 |
| slab/write-handle | 1.39 | 1.71 | 2.64 |

Cold measured in separate processes and NEVER mixed with warmed. Footprint
(retained-heap delta at N and 2N): host 24.04 B/node, slab 10.49 B/node.

**These numbers select nothing.** No architecture is ranked here and no
recommendation is made, by direction of the frozen criteria.

## Three findings worth more than the timings

1. **JIT elimination of an unconsumed loop is NOT stable across processes.**
   Identical loop, identical flags, same host: eliminated in 6-8 of 10
   invocations depending on the run. This is why the harness never trusts the
   compiler to have kept a loop. Ten draws bound that rate loosely and establish
   neither "always" nor "never".
2. **At the headline heap neither side pays for reclamation.** The slab performs
   none by construction, and G1 grows the young generation past 600 MB before
   pausing, so the host's measured phase also collects nothing. **The allocation
   figures are allocation-path figures on both sides** — stated plainly, because
   reading them as full lifecycle costs would be wrong. The 64 MB probe shows
   collection appearing in the p95/max tail rather than the median.
3. **The slab arena is a G1 humongous allocation** at this size (800016 bytes
   exceeds half a 1 MiB region), so its footprint rounds to whole regions:
   10.49 B/node measured against 8 B/node logical.

## Dead-code elimination: five defences and a self-test

JMH is absent and unpinned (a recorded finding), so the harness is hand-rolled
and says so. Checksums asserted against a value the loop never computes; an
untimed structural walk that escape analysis cannot satisfy without the
allocations existing; a 1x/2x/4x scaling probe (an eliminated loop's 4x ratio
sits near 1.00, smallest observed 2.09); a 10-JVM control; and an `-Xint`
cross-check.

Then the part that matters: **the guards themselves were driven into failure and
required to throw**, with a positive control. In the writer's words, without that
"they were assumptions, not checks". That is R7 applied to the measurement
harness rather than only to the subject.

## Stated honestly as unexplained

Several configurations, most consistently `host/alloc-chain`, get CHEAPER per op
as iterations rise. Not elimination — the allocations are proven present. Both
obvious candidates were measured and neither explains it: reclamation (0
collections during the 4x phase) and first-touch page faults (`AlwaysPreTouch`
moves it by a variable, incomplete amount). **Cause not isolated; recorded as an
open observation with no root cause asserted.**

Not measured: any other collector beyond one small-heap probe; concurrent
access; a slab carrying the reference side table real closures would need;
reclamation as a first-class figure; layout by direct query. One host, one JDK,
one heap, one object shape.

## Governor decision — the `Slab` comparand is NOT a forbidden packed guest heap

The writer flagged this rather than deciding it, correctly.

`GOAL-0001-EXPERIMENT-CONTRACT.md` forbids "packed guest heap **unless** this
goal falsifies hybrid reachability **and a new ADR records measured
alternatives**". The goal's own deliverable requires "bounded host-object versus
minimal handle/slab micro-prototype".

**Decided: not a violation.** The clause bars ADOPTING a packed guest heap as the
architecture, not measuring one as a comparand. The exception's own wording
presupposes measurement — "measured alternatives" cannot be recorded without
measuring them — so this spike produces a PREREQUISITE for that exception rather
than breaching the rule. `Slab.java` implements no reachability, no reclamation
and no closure semantics, and no file outside `spikes/storage/` references it,
verified.

This decision authorises nothing beyond measurement. Adopting a packed guest heap
still requires the falsification and the ADR the contract names.
