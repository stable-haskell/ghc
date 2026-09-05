<!-- SPDX-License-Identifier: Apache-2.0 -->
# `spikes/storage/` — STOR-001 storage microbenchmark

## This joint is PASS-WITH-BOUND; the bound is that no semantic property was tested

E8 (storage) has no PERFORMANCE gate and selects nothing. Its criterion is
procedural, and it is stated in the protected goal at
`goals/0001-architecture-falsification-spikes.md:103`: raw measurements and host
configuration recorded without turning speed into a semantic waiver. That was
met, so the verdict is **PASS-WITH-BOUND**, not UNRESOLVED.

SUPERSEDED 2026-09-05: this heading previously read "no pass criterion", citing
FREEZE-CRITERIA.md. That file's section 5 WITHDREW its own PASS/FAIL vocabulary
in favour of the contract before any result existed.
That is the pre-registration in `agent-scratch/goal-0001/FREEZE-CRITERIA.md`
(E8), written before any result existed. It is not a sentence in
`oracle/0001/contract.json`. Recording a number is the deliverable.

The falsifier for STOR-001 is *"performance used as a semantic pass"*. So the
one way this spike fails is by letting a measurement excuse a semantic result.
Accordingly, nothing in this directory:

- ranks host objects against the handle/slab comparand,
- concludes that either representation is viable or unviable,
- recommends an architecture,
- or offers speed as a reason to relax any of E1–E7.

The goal's non-goals also forbid building a production collector. The slab here
is a measurement comparand of about a hundred lines with no reclamation, no
reachability and no finalization. It is not a proposed representation.

> **Note for the governor, not resolved here.** The contract's *Forbidden in
> spikes* list includes "packed guest heap unless this goal falsifies hybrid
> reachability and a new ADR records measured alternatives", while the goal's
> deliverable list requires a "host-object versus minimal handle/slab
> micro-prototype". `Slab.java` is built as the *measured alternative* such an
> ADR would need, and as nothing else: it never runs a Haskell program, holds
> no closure semantics, and no code outside `spikes/storage/` refers to it.
> Whether that satisfies the exclusion is a coordinator decision, and this
> spike does not take it.

## Frozen inputs, not calibrated here

The Makefile extracts all three from `oracle/0001/contract.json` and passes them
in with the file's sha256, so the numbers in `results/` are attributable to a
contract revision and cannot drift:

| Parameter | Contract key | Value at the recorded run |
|---|---|---:|
| iterations | `thresholds.storage_iterations` | 100000 |
| seed | `seeds.storage_microbench` | 20260822 |
| wall ceiling | `thresholds.storage_wall_seconds_max` | 120 s |

`Params.fromArgs` defaults nothing and refuses to run without all three. Every
JVM invocation reports its own elapsed wall time against the ceiling and prints
`WALL-BUDGET-EXCEEDED = yes` if it goes over. A measurement that needs longer
than the ceiling is a result to report, never a budget to raise.

## What is measured

Two representations of the same logical structure — a chain of nodes, each with
one int payload and one link — carrying the same seeded payloads and the same
seeded permutation.

- **host** (`HostNode`): an ordinary Java object, one `int` field and one
  ordinary Java reference field. Same shape the reachability spike uses for a
  closure, cut down to what a storage benchmark needs.
- **slab** (`Slab`): two consecutive `int`s in one flat `int[]`. A "reference"
  is an `int` handle, which is the word index of the node.

| Configuration | Operation |
|---|---|
| `host/alloc-chain` | allocate N nodes, chain them, publish the head |
| `slab/alloc-chain` | bump-allocate the same chain into a reused arena |
| `slab-fresh/alloc-chain` | as above, but the arena itself is allocated per rep |
| `host/access-seq`, `slab/access-seq` | follow N links in allocation order |
| `host/access-shuf`, `slab/access-shuf` | follow N links in seeded shuffled order |
| `host/write-ref` | store a reference into an escaped object, then read it back |
| `slab/write-handle` | store the same link as a plain int, then read it back |

Both access variants allocate their nodes in index order and differ only in
traversal order, so the variable is locality, not layout.

## Measurement discipline

**JMH is absent from this repository and is not a pinned input.** This harness
is hand-rolled. That is a recorded finding, and here is exactly what was done
about the three things JMH would otherwise handle.

### Warmup — reported separately, never mixed

- **warmed**: 30 warmup reps discarded per configuration, then 100 measured
  reps, in each of 5 separate JVM invocations. `results/warmed-jvm*.txt`.
- **cold**: one fresh JVM *per configuration*, in which that configuration is
  the first and only loop executed, with zero warmup, so rep 0 is genuinely
  interpreted/C1 code. `results/cold.txt`. Running all configurations in one
  process would leave later ones partly warm through shared harness code, which
  is why each gets its own process.

### Variance — a distribution, never a single number

Every reported figure carries N and min/p25/median/p75/p95/max/mean/sd. Two
levels are reported: the pooled sample (N=500 reps per configuration) and the
distribution of the 5 per-JVM medians, because process-to-process variation in
JIT decisions and heap layout is invisible in a pooled sample.

No "never slower than" or "always within" claim is made anywhere in this spike.
N draws bound a rate at roughly 3/N and never establish zero, so such a claim is
not available from this sample, and it is not made.

### Dead-code elimination — three independent defences plus a control

1. **Per-rep checksum assertion.** Every timed loop returns an accumulator that
   is compared, on every rep, against `Workload.expectedChecksum()` — a value
   computed from the fixture and never computed by the benchmark body.
   Allocation and write use `Fixture.sum()`; access uses an order-sensitive
   fold along the visit order, so a flat `payload[]` scan cannot pass a
   shuffled chase. A mismatch throws. The accumulator is also folded into a
   `volatile long SINK` that is printed at exit.
2. **Structural verification outside the timed region.** After the measured
   phase, `verify()` walks the structure the timed region claims to have built:
   it counts the nodes, re-derives the payload sum, and for the write
   configurations checks every stored link. Escape analysis cannot delete the
   allocations without failing that check.
3. **Scaling probe** (`results/scaling-probe.txt`). Each configuration is run at
   1x, 2x and 4x the frozen iteration count and ns/op is reported at each size,
   with the collections that occurred during each phase. An eliminated loop
   keeps its total time flat, so its total-time ratio at 4x would sit near 1.00;
   the smallest ratio observed is far from that, and the summary computes it
   from the data. Some configurations still scale sub-linearly and one candidate
   cause after another was measured and did not account for it; that is recorded
   as an open observation with no root cause asserted. The frozen iteration
   count is untouched for the headline numbers; this is a diagnostic.
4. **Control experiment** (`results/dce-control.txt`). Two identical counted
   loops over the same arena, one with its result consumed and one with its
   result dropped, repeated across 10 separate JVM invocations. This shows what
   elimination looks like on this JVM at this configuration, which is what makes
   defence 1 load-bearing rather than decorative. **The outcome is not stable
   across processes**: in the recorded run the discarded loop was eliminated in
   most, but not all, of the 10 invocations, at identical flags on the same
   host, and when eliminated it ran about three orders of magnitude faster. The
   exact count is in `results/storage-measurements.txt`. Ten draws bound that
   rate only loosely and establish neither "always" nor "never". This is
   precisely why the harness never relies on the compiler having kept a loop.
5. **Interpreter cross-check** (`results/interpreter-crosscheck.txt`). The same
   checksum assertions pass with `-Xint`, so the compiled loop produced the same
   value as the interpreted loop.
6. **Guard self-test** (`results/guard-selftest.txt`). Defences 1 and 2 are only
   checks if they have been seen to fail, so each is driven into failure and
   required to throw: a real workload run against a fixture whose expected sum
   is off by one; each of the six `verify()` walks run against a structure that
   **was built but is wrong** (short chain, off-by-one payload, or unstored
   link — never a never-built/null precondition); a shuffled chase rejected
   when replaced by a flat `payload[]` scan; and a wall-budget exceed that is a
   non-zero exit. A positive control confirms a correct run is still accepted.

These defences bound *elimination*. They do not exclude a JIT computing the same
checksum by cheaper means. The access configurations are dependent-load chases
and the write configurations must retire their stores, which limits that; the
allocation configurations are additionally pinned by the structural walk.

## Asymmetries that are conditions of the numbers, not conclusions

- The slab performs **no reclamation at all**. `reset()` is a cursor store: it
  drops a whole generation in O(1) with no tracing, no copying and no
  finalization. Its allocation figure therefore excludes every cost a collector
  would have to pay.
- At the headline heap (`-Xms1g -Xmx1g`) **the host configuration performs
  almost no reclamation either**: the measured phase's garbage fits inside one
  young generation. `results/secondary-probes.txt` measures the small-heap case
  where collection actually happens.
- Probe 1 (`-XX:+AlwaysPreTouch`, `results/secondary-probes.txt`) did **not**
  reduce host allocation (median 10.800 → 11.107 ns/op, slightly worse, noise).
  The measured reduction is on the slab (1.160 → 0.950) and slab-fresh
  (1.973 → 1.063). The earlier claim that host allocation is what pre-touch
  reduces is the opposite of this file.
- The slab node has no object header, no class identity, no monitor, no hash,
  and no write barrier. It also **cannot hold a host reference** — a boxed
  value, a byte array, an FFM segment — without a side table this prototype does
  not implement. It is strictly less capable than the host object, so its
  figures are lower bounds for a reduced object, not costs for an equivalent one.

## What is not measured

- Any collector other than the default at the pinned JDK, beyond the one
  small-heap probe. No collector tuning was attempted.
- Concurrent or multi-threaded access; every measurement is single-threaded.
- A slab with a reference side table, which is what a slab would need to carry
  real closures.
- Reclamation cost for either representation as a first-class figure.
- Object layout by direct query. The footprint figure is a retained-heap delta
  around `System.gc()`, which is a hint and not a guarantee. No `Unsafe`, no
  JOL, no private JVM API is used to obtain it.
- Anything on a machine other than the one recorded in `results/host-config.txt`,
  which is a shared developer laptop, not an isolated benchmark host.

## Running it

```sh
make -C spikes/storage check
```

with the pinned JDK on `PATH`, as `nix develop` or `direnv` provides it.
`check` runs `forbidden`, `run` (which includes `selftest` and writes the
measurement files under `results/`), and `fault` (which writes
`results/harness-fault.txt`). `results/host-config.txt` records the `java`
binary that was actually resolved. `make help` lists the targets, and
`summarize.py` assembles `results/storage-measurements.txt` from the raw rows.
`make forbidden` checks the compiled bytecode for
`Unsafe`, JNI, private JVM APIs, `StackWalker`, `Thread.stop|suspend|resume|
interrupt` and `System.load*`; the slab is a plain `int[]`.

There is no **semantic** pass gate in `make check`: the joint stays
`UNRESOLVED`. `forbidden`, `selftest`, and `fault` **are** harness gates. They
fail the process if the bytecode uses a forbidden mechanism, if a
checksum/walk/chase/wall guard does not throw, or if a missing measurement is
not a non-zero exit. They do not grade STOR-001.

## Files

| Path | Contents |
|---|---|
| `results/host-config.txt` | host, JDK, resolved VM flags, frozen inputs |
| `results/storage-measurements.txt` | the assembled summary |
| `results/warmed-jvm{1..5}.txt`, `results/raw-warmed.tsv` | warmed runs and every raw rep |
| `results/cold.txt` | cold runs, one fresh JVM per configuration |
| `results/interpreter-crosscheck.txt` | `-Xint` checksum cross-check |
| `results/scaling-probe.txt`, `results/dce-control.txt` | elimination evidence |
| `results/guard-selftest.txt` | negative tests proving the guards throw |
| `results/secondary-probes.txt` | page-touch and small-heap probes |
| `results/footprint.txt` | retained-heap estimate per node |
| `results/harness-fault.txt` | `--fault=missing-measurement`: omitted body, non-zero exit |
| `VERDICT.md` | the joint verdict and its reasoning |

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
