<!-- SPDX-License-Identifier: Apache-2.0 -->
# 0028-oomdiag: smallest reproducer + remaining uncertainty

## Smallest reproducer (isolable granularity)

At **doc granularity** (no new JSTG, lease-compliant):

- ENTRY-alone O0 (6 binds, 6 KB): rc 0, 0.21s, 24 MB heap. Succeeds.
- ENTRY+SLICE O0 (109 binds, 7.2 MB): rc 1, OOM at -Xmx1g in
  `codegen-compile` (Slice). Fails deterministically (3x: Run2 210s,
  Run2b 279s, Run3 346s, same stack).
- Minimal trigger: **SLICE-O0 must be present**. ENTRY-alone never OOMs.

At **bind granularity** (read-only size ranking, no bisection runs):

- Largest O0 Slice binds: `wMinInt8X64` + `wMaxInt8X64` (466288 B each),
  then `wMin/wMaxWord8X64` (259106 B). All four are 64-lane min/max.
- Oracle row mapping (from `VecFmaMinMaxSlice.hs`): wMinInt8X64 496-499,
  wMaxInt8X64 500-503, wMinWord8X64 528-531, wMaxWord8X64 532-535.
- Smallest candidate reproducer row: **496** (first row of the largest
  bind `wMinInt8X64`). If single-bind isolation is pursued, start with
  rows 496-499 (wMinInt8X64) alone, then 496-503 (+wMaxInt8X64).
- Caveat: the OOM occurs during whole-program `codegen-compile`, not
  per-row sweep (sweep never starts). Row 496 is the smallest *worker*
  whose binding is the prime suspect, not a proven single-row trigger.
  Proving it requires compiling a derived single-worker JSTG (new doc),
  which this measurement-only slice did not do (no recapture per lease).

No fix, no retry-blind, no qualification claimed. O1 status (zero
refusals after RETURN-fallback) is coordinator-provided reference, not
re-measured here except via input-shape comparison.

## Remaining uncertainty

1. **Single-bind proof**: we did not compile `wMinInt8X64` alone, so we
   cannot state whether one 466 KB bind suffices or the blowup needs
   the full 103-bind Slice (e.g. cumulative `blocks`/`joins`/`fns` maps
   across binds in one `Codegen`/`ClassFile.build`). JFR implicates
   `freeInto` set-copying per case/let, which scales with total
   expression size + nesting, suggesting cumulative, but not proven.
2. **JFR tail gaps**: JFR logged `Error in Periodic task: Java heap
   space` at 323s/327s/344s in Run3; periodic samples near OOM may be
   missing. Allocation/CPU shares (73%/48%) come from sampled events,
   not exact counters; direction is unambiguous (500K+ freeInto frames)
   but percentages are estimates.
3. **Wall variance**: O0 OOM wall varied 210s → 279s → 346s across three
   identical-input runs (same jars, flags, -Xmx1g). Cause/stack stable;
   wall depends on GC thrash + JFR overhead + host load. Do not use wall
   for regression thresholds; use phase (codegen-compile Slice) + OOM
   site + JFR shares.
4. **O1 non-OOM mechanism**: O1 Slice has a larger single bind (`entry`
   509 KB) yet does not OOM (per coordinator). We attribute this to
   smaller avg binds + splitting reducing `freeInto` bound sizes, but
   did not run O1 with JFR to confirm. An O1 JFR run would strengthen
   the shape hypothesis.
5. **Fix direction unvalidated**: `freeInto` set-copying is the
   allocator, but the cheapest fix (persistent/immutable bound sets,
   memoization, iterative vs copying, sharding `ClassFile.build`, or
   O0-specific bound capping) is integrator-owned and unmeasured. This
   slice localizes; it does not prescribe.

## What would close the gaps

- Compile each of the four 64-lane O0 binds alone (derived JSTG under
  /tmp, not retained) to find the minimal OOM trigger. Needs lease
  amendment for derived-input measurement.
- One O1 JFR run (same flags) for shape-contrast allocation shares.
- `OldObjectSample` deep-dive (29 samples in Run3, unexamined) for live-
  set composition at OOM.
