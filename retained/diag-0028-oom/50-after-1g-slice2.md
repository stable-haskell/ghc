<!-- SPDX-License-Identifier: Apache-2.0 -->
# FreeExpr AFTER measurement: O0 ENTRY+SLICE at FIXED -Xmx1g (same input as BEFORE)

Role: `freeexpr-after-measurement`. Heavy lease GRANTED (FP released).
Seed: HEAD `d2363cd8` read-only + retained FreeExpr helper lineage
(`FreeExpr.java` sha `d21516ef...`, matches intake helper id).
Build: exact ADAPTED jar (HEAD Codegen with the `FreeExpr.collect`
callsite adapter + helper, no other changes), pinned javac
`--release 25 -Xlint:all -Werror`. No source changes, no oracle edits,
no heap raise, no classcap raise. No commits.

## Build identity (FACT)

- HEAD: `d2363cd8c56998cef70bd4bbda882d2eb28e6b1d` (worktree clean).
- `jvm/compiler/src/ghcjvm/compiler/FreeExpr.java` (209 lines):
  `d21516ef9cef7da6eb735b8a2e72666bc77aabf8e7b487c8af1eaf1978479acc`.
- `jvm/compiler/src/ghcjvm/compiler/Codegen.java`:
  `5bbc3409e13f883bb3f5df5be638cfcf116708954be9fe710604908465707a23`;
  callsite line 3341 `return FreeExpr.collect(e, innerJoins, m.joins, m.fns);`,
  old `freeInto` retained below it.
- Sources: 159 RTS + 79 compiler (matches HEAD commit message).
- Toolchain: `JAVA_HOME=/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3`,
  `javac 25.0.3`, flags `--release 25 -Xlint:all -Werror` (script-pinned).
- Provider: `.build/deps/bcprov-jdk18on-1.83.jar` sha
  `82cf3a2a...45d8daaafb` (pinned; copied read-only from parent bytes).
- All four trees built rc 0 (zero warnings under `-Werror`):
  `rts`, `compiler` (`FreeExpr.class` + `FreeExpr$Walker.class`
  present), `rts-test`, `compiler-test` under worktree `.build/jvm/`
  (git-ignored; no tracked file touched).
- Jar-validation smoke (adapted build, `timeout 120`, `-Xmx1g`):
  `ghcjvm.compiler.FreeExprCheck` -> `FreeExprCheck PASS 61 (trees=4500)`,
  rc 0. Matches the committed expectation (61/4500).

## Run identity (FACT)

- Pinned java: `/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java`
  (same store path as BEFORE), `openjdk 25.0.3 Temurin-25.0.3+9`.
- Inputs (read-only parent paths; SHAs re-verified, identical to BEFORE):
  - `VecFmaMinMaxEntry-O0.jstg.json` (6362 B) `3eda453b...43beea`
  - `VecFmaMinMaxSlice-O0.jstg.json` (7227125 B) `b4dd927d...9318b4`
- Command shape identical to BEFORE Run2b (same argv, same fixed heap):
  `timeout 600 /usr/bin/time -l $JAVA -Xmx1g -Xverify:all
  -Xlog:gc*:file=$SCRATCH/run-after-gc.log:time,uptime,level,tags
  -cp <AFTER .build trees> ghcjvm.compiler.Main --trace-phases
  --jar $SCRATCH/run-after-1g-slice2.jar $ENTRY $SLICE 2>&1 | tee
  $SCRATCH/run-after-combined.log`; rc from `${PIPESTATUS[0]}`.
- No `--profile`, no classcap flag, no JFR (matches Run2b, not Run3).
- Wall: `2026-10-16T00:19:01Z` to `2026-10-16T00:19:02Z`. Host load ~40
  at launch (measured as-is; BEFORE notes ~30% wall variance under load).
- Scratch (ephemeral): `/tmp/freeexpr-after-0028-scratch/`
  (`inputs.sha`, `run-after-combined.log` 21723 B,
  `run-after-gc.log` 45 lines, `run-after-1g-slice2.jar` 9002 B).

## AFTER numbers (FACT, measured this run)

- Exit code: **0**. Outcome: **COMPLETES** (jar written, no OOM).
- Wall (`/usr/bin/time -l`): **1.39s real, 2.88s user, 0.20s sys**.
- Peak RSS (`maximum resident set size`): **351059968 B**;
  peak memory footprint 329483272 B.
- `OutOfMemory` strings in combined log: **0**.
- Jar: `run-after-1g-slice2.jar`, 9002 B,
  sha `311313809cd6939970d5a4eeaac78a92cf6fe344ff8b445b6e5fd9bc1d3864f0`.
- Trace phases: `total` 1.073s; `codegen-compile main:VecFmaMinMaxSlice`
  (attempt 1) **37.673042ms**, heap at end 231997440 B of 1073741824 B.
- Exit heap (GC log): committed 524288K, used 227602K; metaspace 13 MB.
- Refusals: **84 lines, 30 distinct primops**, all of the form
  `refused ...: primop pack<Rep># is not supported`
  (packFloatX4/X8/X16, packDoubleX2/X4/X8, packInt8X16/X32/X64,
  packInt16X8/X16/X32, packInt32X4/X8/X16, packInt64X2/X4/X8,
  packWord8X16/X32/X64, packWord16X8/X16/X32, packWord32X4/X8/X16,
  packWord64X2/X4/X8). Refused bindings include the BEFORE
  prime suspects `wMin/wMaxInt8X64` (466288 B each).

## BEFORE numbers (same input, quoted from committed BEFORE record)

Source: `tests/primops/fma601/diag-0028-oom/10-phase-profile.md` (Run2b
SYNCED, main phase run) + `00-commands-and-evidence.md`. Not re-run here.

- Exit code: **1**. Outcome: **OOM** (`Arrays.copyOf` ->
  `DirectClassBuilder.withMethod` -> `Codegen.buildClass(:529)`).
- Wall: **279.12s real, 1195.88s user, 28.28s sys** (Run2b).
  Siblings same stack: Run2 210.18s, Run3 346.38s (with JFR).
- Peak RSS: **1227390976 B**; peak footprint 1210041976 B.
- Refusals: **0** (RETURN-fallback holds; zero 64-register lines).
- Jar: none (OOM before write). Stdout 0 B.
- `codegen-compile main:VecFmaMinMaxSlice`: **278.535s** (99.8% of wall),
  heap at end 1072546152/1073741824 B (99.9% of -Xmx1g).
- GC: 8522 Young + 1218 Full pauses over 279s.

## Same-input BEFORE-vs-AFTER (FACT, numbers only)

| Measure (ENTRY+SLICE O0, -Xmx1g) | BEFORE (Run2b) | AFTER (this run) |
|---|---:|---:|
| exit code | 1 | 0 |
| outcome | OOM | completes, jar 9002 B |
| real wall | 279.12s | 1.39s |
| max RSS | 1227390976 B | 351059968 B |
| codegen-compile (Slice) | 278.535s | 0.0377s |
| heap at codegen-compile end | 1072546152 B | 231997440 B |
| admission refusals | 0 | 84 (30 distinct pack primops) |

## Admission confound (labels per INV-TEST-002)

- FACT: HEAD `primops/implemented-names.txt` contains **0** pack entries;
  the AFTER jar therefore refuses all 84 vector bindings at admission,
  before `codegen-compile` (37.7ms over the admitted remainder).
- FACT: the 30 refused primop names are **byte-identical** to the 30
  `pack*` entries in the parent working tree's **uncommitted**
  `implemented-names.txt` (`diff` empty), and the parent
  `Primops.java` carries +331/-2 uncommitted lines vs HEAD. Parent HEAD
  == AFTER HEAD (`d2363cd8`); the BEFORE jars were built from the parent
  tree including that uncommitted pack support (0 refusals, full compile,
  OOM in `buildClass`).
- FACT: task scope forbade anything but the exact HEAD+FreeExpr adapter
  ("no other changes"), so the AFTER jar intentionally lacks pack
  support. No pack code was added, removed, or edited here.
- INFERENCE (not measured): the BEFORE OOM path (quadratic `freeInto`
  set-copying over the admitted 466 KB binds, per
  `30-allocators-jfr.md`) was not exercised in AFTER because admission
  refused those binds first. The completes-vs-OOM delta is therefore
  **confounded by the admission difference and is NOT attributable to
  FreeExpr on this evidence**. No speedup or efficacy claim is made.
- What would close it (out of scope here): an adapted jar that admits
  the pack primops AND uses `FreeExpr.collect`, run on this same input
  at fixed `-Xmx1g`, compared against the same jar with the old
  traversal. That needs pack support the task explicitly excluded.

## Cleanup (FACT)

Heavy run foreground under `timeout 600` with observed rc; no
background sessions, servers, or orphans started. `git status` shows no
tracked modification; only this NEW untracked file plus git-ignored
`.build/` outputs exist. Nothing committed, nothing pushed.
