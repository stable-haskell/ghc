# NoFib slow-laggard JFR + lowering-stats autopsy (WO-NOFIB-B)

_Campaign: 2026-11-24/25 UTC. Norm-speed differential + JFR profile pass on
`aarch64-darwin-3.lan` (8 CPUs, mean 1m load 5.7 — shared host, see noise
caveat). JFR reruns use plain `-jar` launches (no Leyden AOT cache) so the
profiled code path is steady-state JIT._

Evidence labels follow INV-TEST-002: **FACT** = measured number with stated
provenance; **INFERENCE** = conclusion derived from facts; **HYPOTHESIS** =
unverified claim with a proposed discriminating check.

## 1. Provenance (INV-COMP-003)

| Property | Value (FACT) |
| --- | --- |
| Native GHC | 9.8.4 (`/nix/store/...-ghc-9.8.4/bin/ghc`) |
| nofib source | `/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src/nofib` |
| Compiler/toolchain commit | `376457441b` (`master` on darwin-3; worktree task branch `perf/nofib-b-jfr-autopsy` is a descendant) |
| Frontend opt | `-O1` for all 9 programs |
| JVM | Temurin 25.0.3 (`openjdk version "25.0.3" 2026-04-21 LTS`) |
| Machine / profile | jvm64 darwin-aarch64, native profile, `-Xmx1g`, `ActiveProcessorCount=4` |
| JFR config | `-XX:StartFlightRecording=...,settings=profile,dumponexit=true` + `-Xlog:gc*` |
| Sample basis | `jdk.ExecutionSample` (~70/s effective), `jdk.ObjectAllocationSample` (sampled bytes), `jdk.ThreadAllocationStatistics` (exact per-thread cumulative bytes), `jdk.GarbageCollection` |
| Raw evidence | `/private/tmp/jvm-ghc-wo-nofib-b/` on darwin-3 (`nofib-norm.json`, `lowering-stats.json`, `jfr/{runs,jfr-summary}.json`, kept `program.jar` + `stage/` + `jstg/`) |

Method notes (FACT): the norm-speed campaign (`--speed norm --forks 2`)
compiled all 9 targets with the warm `FullBackendDriver` pipeline and ran
native + JVM forks to byte-identical stdout (9/9 `ok`). JFR reruns reused the
kept jars with identical argv/cwd/stdin and re-verified byte-identical stdout
(11/11 runs, including 2 ZGC reruns). `[jfr,startup]` banner lines the JVM
prints to stdout were stripped before byte comparison.

Noise caveat (FACT): darwin-3 is shared (mean load 5.7 on 8 CPUs during the
campaign). All wall-clock comparisons are single- or dual-run observations,
not controlled repeats — ratios and GC/cup deltas below are ranking signals,
not release claims.

## 2. Norm-speed ratios (FACT)

| Benchmark | Native med | JVM med (G1) | JVM/Native |
| --- | --- | --- | --- |
| spectral/simple | 1365 ms | 39146 ms | 28.7x |
| spectral/exact-reals | 893 ms | 22843 ms | 25.6x |
| spectral/puzzle | 1284 ms | 26985 ms | 21.0x |
| real/fluid | 881 ms | 14434 ms | 16.4x |
| spectral/sphere | 1125 ms | 17130 ms | 15.2x |
| spectral/knights | 1708 ms | 21495 ms | 12.6x |
| real/veritas | 887 ms | 10606 ms | 12.0x |
| imaginary/bernouilli | 1074 ms | 11350 ms | 10.6x |
| spectral/boyer | 1094 ms | 10550 ms | 9.6x |

JFR-run walls (plain `-jar`, G1): simple 38 s, puzzle 42 s, knights 22 s,
exact-reals 19 s, sphere 18 s, fluid 14 s, bernouilli 11 s, veritas 10 s,
boyer 10 s — steady state dominates in every profile.

## 3. Lowering stats per program (FACT)

`closures` = JSTG binders whose rhs is `closure` (code-carrying functions;
`con` binders are static data, bare binders without rhs are variable/case
occurrences and are not functions). Fast-method counts are
`audit_jar_fastpaths.py` entries of the form
`hs/main/<Mod>.class#bN$<family>` restricted to the program's own classes.
`javap` counts are static sites in program classes (`javap -c -p`).

| Benchmark | Closures | $direct | $sdirect | $pure | $pureRec | $unboxed | $jvmDirect |
| --- | --- | --- | --- | --- | --- | --- | --- |
| bernouilli (2 classes) | 61 | 17 | 17 | 0 | 0 | 0 | 1 |
| fluid (19 classes) | 1469 | 512 | 327 | 0 | 0 | 26 | 6 |
| veritas (33 classes) | 4471 | 1288 | 1013 | 0 | 0 | 77 | 20 |
| boyer (1 class) | 61 | 24 | 21 | 0 | 0 | 3 | 0 |
| exact-reals (1 class) | 441 | 305 | 184 | 0 | 0 | 2 | 1 |
| knights (6 classes) | 344 | 128 | 127 | 0 | 2 | 1 | 6 |
| puzzle (1 class) | 165 | 44 | 44 | 0 | 0 | 0 | 1 |
| simple (1 class) | 880 | 183 | 174 | 1 | 1 | 12 | 0 |
| sphere (1 class) | 448 | 72 | 68 | 0 | 0 | 5 | 8 |

Bytecode static sites in program classes (FACT):

| Benchmark | `infos` loads | `cons` loads | `aaload` | `invokedynamic` (runUnboxed) | `new Con` | `new Thunk` | `Code.run` calls |
| --- | --- | --- | --- | --- | --- | --- | --- |
| bernouilli | 379 | 77 | 657 | 6 | 47 | 0 | 8 |
| fluid | 21187 | 2879 | 28529 | 553 | 2443 | 316 | 69 |
| veritas | 34787 | 8033 | 63495 | 1302 | 6491 | 406 | 119 |
| boyer | 544 | 40 | 874 | 10 | 34 | 0 | 5 |
| exact-reals | 7165 | 1592 | 11366 | 287 | 530 | 4 | 9 |
| knights | 3209 | 650 | 4822 | 47 | 419 | 52 | 25 |
| puzzle | 1513 | 436 | 2635 | 36 | 167 | 78 | 8 |
| simple | 9597 | 732 | 12698 | 50 | 587 | 76 | 10 |
| sphere | 4963 | 1055 | 6470 | 91 | 979 | 95 | 6 |

Cross-module linkage (FACT): `hs/main/<Mod>.link.json` bindings per program
range from 80 (bernouilli: 31 static / 9 addr / 17 function / 23 caf) to 5164
(veritas: 2077 static / 1042 addr / 1208 function / 837 caf), with 143–6857
references to foreign units. Jar-wide bootstrap coverage is ~63–90 classes with
`ApplyBootstrap`, ~63–83 with `ImportBootstrap`, ~90–126 with
`LinkerCondyBootstrap` (dominated by boot-archive classes; every program class
references at least one bootstrap). Sampled `javap` output confirms
`invokedynamic ... runUnboxed:...` apply sites and
`getfield ... Field infos:[Lghcjvm/rts/Info;` per-call info-table loads.

INFERENCE: `$pure`/`$pureRec` lowering is effectively absent from program code
(0 everywhere except 1 `$pure` + 1 `$pureRec` in simple, 2 `$pureRec` in
knights) despite hundreds to thousands of closure binders per program. The
`$direct`/`$sdirect` pair fires on the same binders (counts track each other
in every program), while `getfield infos/cons` + `aaload` static sites
outnumber in-program `invokestatic` fast calls in fluid (24k vs 17k), veritas
(43k vs 24k) and simple (10k vs 8k) — the cross-module path, not the direct
call, is the common case for these laggards.

## 4. JFR CPU: top self methods (FACT)

Self samples = top frame of each `jdk.ExecutionSample` stack; percentages are
of all samples in that run (top-25 lists cover ~40–90% depending on profile
flatness — flatter profiles have longer tails).

| Benchmark | Top self hotspots (self %) |
| --- | --- |
| bernouilli (693) | `BigNatOps.shrLimbsCopy` 17.2, `mulLimbsSchoolbook` 15.9, `subMag` 14.6, `Thunk.enterForCaseReturn` 5.2, `Main.b198` 4.9 |
| fluid (947) | `Dispatcher.runInner` 5.5, `Fiber.reserveSlow` 5.3, `Thunk.enterForCaseReturn` 4.0, `Thunk.publish` 3.9, `Fiber.noteSpecialPushSlow` 1.8 |
| veritas (690) | `Base.run` 6.8, `Dispatcher.runInner` 5.8, `ListOps.unwrapIndirection` 5.2, `Fiber.noteSpecialPushSlow` 5.1, `Base.b130$direct` 4.5 |
| boyer (693) | `Thunk.publish` 8.5, `Main.run` 8.4, `Thunk.enterForCaseReturn` 7.9, `Fiber.reserve` 6.2, `Thunk.forceDirect` 5.0 |
| exact-reals (1315) | `BigNatOps.shrLimbsCopy` 39.2, `gcdLimbsPure` 24.4, `ctzLimbs` 4.0, `Thunk.enterForCaseReturn` 3.3, `quotRemMag` 3.3 |
| knights (1630) | `Dispatcher.runInner` 13.8, `Fiber.reserve` 7.7, `Classes.b7611` 7.3, `List.runRange$1` 7.2, `Pap.enterFromStack` 7.0 |
| puzzle (2975) | `Fiber.reserve` 16.3, `Thunk.enterForCaseReturn` 8.4, `Fiber.popR` 7.9, `Main.runRange$1` 6.7, `Main.runRange$0` 5.7 |
| simple (2815) | `Thunk.enterForCaseReturn` 4.9, `Fiber.popR` 4.5, `Fiber.reserveSlow` 2.8, then a flat tail of `Main.bN` (1.7% max) |
| sphere (1304) | `Thunk.enterForCaseReturn` 4.4, `Main.b2473` 4.2, `Main.run` 4.1, then a flat tail of `Main.bN` |

Subsystem self-CPU rollup, top-25 lists (FACT, % of run samples):

| Benchmark | Dispatcher | Thunk | Fiber | Pap | BigNatOps | RTS-other | guest Main | guest lib |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| bernouilli | 2.0 | 7.5 | 0.4 | 0.0 | 58.0 | 0.7 | 15.4 | 2.5 |
| fluid | 6.0 | 10.4 | 12.0 | 0.0 | 0.0 | 2.8 | 0.5 | 2.5 |
| veritas | 9.7 | 13.6 | 8.0 | 0.0 | 0.0 | 11.2 | 1.6 | 18.4 |
| boyer | 4.9 | 30.5 | 11.5 | 0.0 | 0.0 | 1.9 | 29.3 | 4.0 |
| exact-reals | 1.2 | 3.3 | 0.4 | 0.0 | 73.7 | 1.1 | 1.8 | 2.9 |
| knights | 14.6 | 4.6 | 13.9 | 8.8 | 0.0 | 4.5 | 0.0 | 47.1 |
| puzzle | 3.8 | 8.4 | 24.1 | 0.0 | 0.0 | 0.0 | 39.5 | 0.0 |
| simple | 0.0 | 7.1 | 7.4 | 0.0 | 0.0 | 0.0 | 23.1 | 0.0 |
| sphere | 0.0 | 8.1 | 3.8 | 0.0 | 0.0 | 0.0 | 31.4 | 0.0 |

INFERENCE: two distinct bottleneck shapes. (a) Concentrated: bernouilli and
exact-reals spend 58–74% of samples inside `BigNatOps` limb loops; boyer
spends 30.5% inside `Thunk.*` (publish/enter/force) with another 11.5% in
`Fiber.reserve/trimSpecialsForPush`. (b) Diffuse: simple/sphere/puzzle/knights
show flat profiles — no method above 17%, guest `Main.bN`/`runRange` trampolines
spread across dozens of entries — i.e. time is spread through the generic
apply/enter/dispatch machinery rather than any one routine. `Dispatcher.run`
is on ~98–99% of all inclusive stacks (it is the interpreter loop), but its
*self* share (loop overhead proper: `runInner`/`run`/`unwindThunkUpdates`)
is 0–15% — the loop is cheap per visit; the cost is what it visits.

## 5. Allocation (FACT)

Totals are exact cumulative bytes from `jdk.ThreadAllocationStatistics`
(>99.9% on the `main` thread — all 9 programs are single-threaded), with
class split from sampled `jdk.ObjectAllocationSample` weights (sampled totals
agree with exact totals within ~1%, validating the split).

| Benchmark | Total alloc | Rate | Top allocated classes (sampled share) |
| --- | --- | --- | --- |
| bernouilli | 33.5 GB | 3049 MB/s | `long[]` 95.7, `ByteArray` 3.2 |
| exact-reals | 121.8 GB | 6413 MB/s | `long[]` 98.6, `long[][]` 0.7 |
| boyer | 5.2 GB | 523 MB/s | `Thunk$R2` 25.3, `Thunk$N` 18.2, `Con$R2` 17.3, `Thunk$EnvR3` 13.4, `Thunk$Selector` 12.5 |
| veritas | 4.4 GB | 438 MB/s | `Thunk$R2` 46.6, `Con$R2` 36.4 |
| sphere | 3.5 GB | 197 MB/s | `Thunk$R2` 17.9, `Con$W1` 17.5, `long[]` 13.5, `Object[]` 9.9, `Pap$N` 8.3 |
| fluid | 2.8 GB | 200 MB/s | `Thunk$R2` 19.4, `Con$R2` 13.6, `Con$R1` 8.8, `Pap$R2` 8.5, `Thunk$R1` 6.2, `Object[]` 5.9 |
| puzzle | 1.9 GB | 46 MB/s | `Object[]` 27.3, `Thunk$R2` 12.5, `Pap$N` 11.9, `long[]` 11.5, `Con$R2` 8.6 |
| simple | 1.6 GB | 43 MB/s | `Con$W1` 13.8, `Con$R2` 12.6, `Object[]` 8.8, `Thunk$N` 8.4, `Thunk$Selector` 7.2 |
| knights | 1.3 GB | 58 MB/s | `Thunk$R2` 39.3, `Con$R2` 35.3 |

INFERENCE: allocation is the dominant cross-cutting cost. Seven of nine
laggards allocate 43–523 MB/s of mostly `Thunk`/`Con`/`Pap`/`Object[]` graph
nodes; two allocate 3–6 GB/s of `long[]` limbs. Even at zero per-byte cost,
retaining and tracing gigabytes of short-lived graph nodes forces the GC
traffic of section 6 and the `Fiber` reserve/push traffic of section 4. The
`Object[]` share (puzzle 27%, sphere 10%, simple 9%, fluid 6%) is the
allocation footprint of `infos`/`cons` array traffic and `Pap` environments —
the same cross-module representation [C] targets.

## 6. GC (FACT)

| Benchmark | Collector | GC events | JFR GC time | Wall | GC % of wall | Xlog STW pauses |
| --- | --- | --- | --- | --- | --- | --- |
| bernouilli | G1 | 281 (279 new + 2 old) | 290 ms | 11 s | 2.6% | 279 / 191 ms |
| fluid | G1 | 8 (6 new + 2 old) | 584 ms | 14 s | 4.2% | 6 / 26 ms |
| veritas | G1 | 44 (34 new + 10 old) | 534 ms | 10 s | 5.3% | 34 / 98 ms |
| boyer | G1 | 46 (45 new + 1 old) | 173 ms | 10 s | 1.7% | 45 / 90 ms |
| exact-reals | G1 | 603 (601 new + 2 old) | 437 ms | 19 s | 2.3% | 601 / 526 ms |
| exact-reals | ZGC | 182 (174 minor + 8 major) | 2421 ms | 20 s | 12.1%¹ | n/a² |
| knights | G1 | 15 (13 new + 2 old) | 112 ms | 22 s | 0.5% | 13 / 46 ms |
| puzzle | G1 | 19 (18 new + 1 old) | 164 ms | 42 s | 0.4% | 18 / 87 ms |
| simple | G1 | 50 (39 new + 11 old) | 1261 ms | 38 s | 3.3% | 39 / 466 ms |
| simple | ZGC | 7 (1 minor + 6 major) | 1388 ms | 25 s | 5.5%¹ | n/a² |
| sphere | G1 | 36 (34 new + 2 old) | 209 ms | 18 s | 1.2% | 34 / 56 ms |

¹ ZGC `jdk.GarbageCollection` durations include concurrent phases — not
comparable to G1 STW sums. ² ZGC STW pauses use different log tags than the
`Pause Young/Full/Mixed` regex; not quantified here.

INFERENCE: G1 STW pause time is 0.4–5.3% of wall — GC is not the bottleneck
for any of these laggards, so the GC half of [E] (ParallelGC/ZGC swap) has at
most low-single-digit leverage here. ZGC single-run walls: simple 25 s vs G1
38 s, exact-reals 20 s vs 19 s; but the simple G1/ZGC wall delta (13 s) dwarfs
its GC-time delta (~0–1 s of STW), and ZGC-run allocation was 44% higher
(2.37 GB vs 1.64 GB, compiler/GC-thread timing dependent) on a shared host at
load ~5.7 — HYPOTHESIS: the simple delta is host noise, not collector effect.
Discriminating check: paired A/B/A reruns on a quiet host with loadavg gating
before any GC-swap claim.

## 7. Ranked general bottlenecks (INFERENCE from §§3–6)

Ordered by breadth (in how many laggards) × depth (share of CPU/alloc). All
levers are representation/RTS changes — no benchmark-specific patterns.

| # | General bottleneck | Breadth / depth (FACT refs) | Lever & expected pool |
| --- | --- | --- | --- |
| 1 | `Thunk` claim/update/enter traffic | 9/9; 3–31% self CPU (§4); 26–77% of alloc in boyer/veritas/knights/sphere/fluid (§5) | **[D]** zero-CAS single-capability claim+update; strictness/-O2 to sink thunks. Pool: up to the `Thunk` self share + downstream `Fiber` reserve traffic. |
| 2 | Cross-module `infos`/`cons` indirection + `invokedynamic` apply sites | 9/9; 0.4k–63k static `infos`/`cons`/`aaload` sites, 6–1302 `invokedynamic` sites (§3); Dispatcher+Fiber self 2–29% (§4) | **[C]** link-time resolution to `invokestatic` `$direct`/`$sdirect` + `-O2` unfoldings. Pool: the interpreter-loop self share plus per-call load+dispatch on every cross-module edge. |
| 3 | `BigNat` limb loops + `long[]` flood | 2/9 but 58–74% self CPU, 96–99% of alloc, 3–6 GB/s (§§4–5) | Small-`BigNat` unboxed/`long` fast path (general: any `Integer` workload). Pool: up to the `BigNatOps` self share where operands fit 64 bits. |
| 4 | `$pure`/`$pureRec` absence; diffuse trampoline spread | `$pureRec` 0 in 7/9 programs (§3); flat guest-`Main.bN` tails in simple/sphere/puzzle (§4) | **[E]** SCC `$pureRec`/`$jvmDirect` + wide multi-scalar workers. Pool: the diffuse guest-trampoline + `Fiber` push/pop share (simple 30%, sphere 35%, puzzle 64% guest+Fiber). |
| 5 | `Fiber` stack traffic (`reserve`, `popR`, `noteSpecialPushSlow`, `contiguousApplyFrameCount`) | 6/9 with `Fiber` self ≥7%, up to 24% (§4); top-2 hotspot in puzzle/fluid/knights | Unboxing/strictness + [E] workers (fewer live Haskell words per call). Pool: the `Fiber` self share. |
| 6 | `Pap` saturation + `Object[]` env traffic | `Pap.enterFromStack` 7.0% in knights; `Pap` 8–13% of alloc in fluid/puzzle/sphere (§§4–5); `Object[]` up to 27% (puzzle) | Arity/over-application specialization via [C] unfoldings (general). Pool: `Pap` self + `Object[]` alloc share. |
| 7 | G1 STW pauses | 0.4–5.3% of wall, all 9 (§6) | GC tuning ([E] second half): at most low-single-digit leverage; do last. |

Top-3 general levers for the `< 2.0×` campaign: **[D] single-capability
`Thunk` fast path** (broadest CPU+alloc pool), **[C] whole-program link-time
resolution** (broadest static-site pool, feeds `-O2` unfoldings), and the
**`BigNat` small-integer fast path** (deepest single pool: 58–74% CPU where it
fires). [E]'s `$pureRec`/worker half ranks fourth (large diffuse pool, harder
to quantify statically); its GC half ranks last on this evidence.

## 8. Hypotheses and next discriminating checks

- HYPOTHESIS: most `BigNatOps` time is on operands that fit in 64 bits
(`isValidIntCon` already shows 2.6% self in bernouilli). Check: limb-length
histogram via a bounded `jdk.ObjectAllocationSample` weight split or RTS
counter, then size the small-int fast path.
- HYPOTHESIS: `Thunk.publish`/`enterForCaseReturn` cost is dominated by the
CAS + fence under `SP_SINGLE_CAPABILITY`, removable by [D]. Check: JMM litmus
pair + `perf`-style CAS-failure/branch counters on boyer/veritas before/after.
- HYPOTHESIS: [C] converts the bulk of `getfield infos` + `aaload` static
sites to `invokestatic` in fluid/veritas/simple. Check: recount §3 sites on a
[C]-prototype jar; expect dynamic confirmation via `Dispatcher`+`Fiber` self
drop on the same JFR rig.
- Method note for reuse: the JFR rig (`profile_jfr.py` + `summarize.py` in
scratch, `benchmarks/harness/jfr_hotlist.py` parsers) re-verifies byte-identity
per run and ports to any new NoFib set by changing `--only`.

