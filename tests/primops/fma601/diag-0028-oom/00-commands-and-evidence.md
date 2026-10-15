<!-- SPDX-License-Identifier: Apache-2.0 -->
# 0028-oomdiag: exact commands + evidence paths (synced tree)

Lease: `state/leases/0028-oomdiag.json` (measurement only, ONE heavy
lease). Overlay: `state/leases/0028-overlay-freeze.json` clock
`2026-10-15T23:07Z`, 279 paths, list sha `71af0a5b...ca10a`
(copied 279/279, 0 missing, sha verified). All runs FIXED `-Xmx1g`
(never raised), serial, under `timeout 600`, `/usr/bin/time -l`,
pinned Temurin 25.0.3
(`/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java`),
offline, no fetch/build/network/push, no commits. Wall start
2026-10-15T23:09:36Z; all heavy runs inside 1800s total.

Base: WT synced to parent working tree (Codegen RETURN-fallback +
Loader `VecFmaOps$FmaOp`, both verified present, files identical to
parent). Jars: parent `.build/jvm/` (rts, compiler, rts-test,
compiler-test), built 2026-10-16 08:08 +0900 from same overlay. No
rebuild. Inputs read-only (SHAs verified, no recapture).

## Classpath (all runs)

```sh
PARENT=/Users/angerman/Projects/zw3rk/jvm-ghc-wt-0028-standalone-adopt
CP=$PARENT/.build/jvm/rts:$PARENT/.build/jvm/compiler:$PARENT/.build/jvm/rts-test:$PARENT/.build/jvm/compiler-test
JAVA=/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java
JFR=/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/jfr
```

## Stat analysis (read-only, pinned Python 3.12.14)

```sh
timeout 60 $PY /tmp/oomdiag-0028-scratch/stat.py \
  | tee /tmp/oomdiag-0028-scratch/stat-analysis.txt
```

3316. Inputs: parent fixtures (same SHAs as WT after sync).

## Run1: ENTRY-alone O0 baseline (parent inputs, pre-sync)

```sh
timeout 600 /usr/bin/time -l $JAVA -Xmx1g -Xverify:all \
  -Xlog:gc*:file=/tmp/oomdiag-0028-scratch/run1-entryO0-gc.log:time,uptime,level,tags \
  -cp "$CP" ghcjvm.compiler.Main --trace-phases \
  --jar /tmp/oomdiag-0028-scratch/run1-entryO0.jar \
  $PARENT/tests/primops/fixtures/vecfmaminmax/VecFmaMinMaxEntry-O0.jstg.json \
  > /tmp/oomdiag-0028-scratch/run1-entryO0.stdout.txt \
  2> /tmp/oomdiag-0028-scratch/run1-entryO0.stderr.txt
```

rc 0, 0.21s, 24 MB heap. stderr sha
`7b253850...63c6` (7.5 KB).

## Run2: O0 ENTRY+SLICE (parent inputs, pre-sync, superseded)

Same flags, ENTRY+SLICE parent paths, out `run2-O0.*`. rc 1, 210.18s,
OOM same stack. Retained for determinism note; Run2b supersedes.

## Run2b SYNCED: O0 ENTRY+SLICE phase run (WT inputs, main)

```sh
ENTRY_WT=$(pwd)/tests/primops/fixtures/vecfmaminmax/VecFmaMinMaxEntry-O0.jstg.json
SLICE_WT=$(pwd)/tests/primops/fixtures/vecfmaminmax/VecFmaMinMaxSlice-O0.jstg.json
timeout 600 /usr/bin/time -l $JAVA -Xmx1g -Xverify:all \
  -Xlog:gc*:file=/tmp/oomdiag-0028-scratch/run2b-O0sync-gc.log:time,uptime,level,tags \
  -cp "$CP" ghcjvm.compiler.Main --trace-phases \
  --jar /tmp/oomdiag-0028-scratch/run2b-O0sync.jar \
  "$ENTRY_WT" "$SLICE_WT" \
  > /tmp/oomdiag-0028-scratch/run2b-O0sync.stdout.txt \
  2> /tmp/oomdiag-0028-scratch/run2b-O0sync.stderr.txt
```

rc 1, 279.12s, OOM `buildClass:529`. stderr sha `4111e071...7f58`
(11 KB). GC log sha `6fba99fd...b177` (8.7 MB, 82901 lines).
Stdout 0 B. No jar (OOM before write).

## Run3 SYNCED: O0 ENTRY+SLICE JFR run (WT inputs, allocation)

```sh
timeout 600 /usr/bin/time -l $JAVA -Xmx1g -Xverify:all \
  -Xlog:gc*:file=/tmp/oomdiag-0028-scratch/run3-O0sync-jfr-gc.log:time,uptime,level,tags \
  -XX:StartFlightRecording=filename=/tmp/oomdiag-0028-scratch/run3-O0sync.jfr,settings=profile,maxsize=100m,dumponexit=true \
  -cp "$CP" ghcjvm.compiler.Main --trace-phases \
  --jar /tmp/oomdiag-0028-scratch/run3-O0sync.jar \
  "$ENTRY_WT" "$SLICE_WT" \
  > /tmp/oomdiag-0028-scratch/run3-O0sync.stdout.txt \
  2> /tmp/oomdiag-0028-scratch/run3-O0sync.stderr.txt
```

rc 1, 346.38s, same OOM. stderr sha `c23c552c...63d3` (11 KB).
JFR sha `d9f83544...0eea` (59 MB, 5 chunks). GC sha `3d71e08b...55e9`
(8.7 MB). Stdout 388 B (JFR startup + 3 heap warnings).

JFR analysis (all `timeout 60`, read-only):

```sh
$JFR summary /tmp/oomdiag-0028-scratch/run3-O0sync.jfr
$JFR view allocation-by-class /tmp/oomdiag-0028-scratch/run3-O0sync.jfr
$JFR view allocation-by-site /tmp/oomdiag-0028-scratch/run3-O0sync.jfr
$JFR view hot-methods /tmp/oomdiag-0028-scratch/run3-O0sync.jfr
$JFR print --events jdk.ObjectAllocationSample --stack-depth 15 ... > run3-alloc-samples.txt
$JFR print --events jdk.ExecutionSample --stack-depth 15 ... > run3-exec-samples.txt
```

## Evidence paths

Durable (this slice, NEW only):

- `tests/primops/fma601/diag-0028-oom/00-commands-and-evidence.md`
- `tests/primops/fma601/diag-0028-oom/10-phase-profile.md`
- `tests/primops/fma601/diag-0028-oom/20-input-shape.md`
- `tests/primops/fma601/diag-0028-oom/30-allocators-jfr.md`
- `tests/primops/fma601/diag-0028-oom/40-reproducer-and-uncertainty.md`

Scratch (ephemeral, /tmp/oomdiag-0028-scratch/, 200 MB total):

- `stat.py`, `stat-analysis.txt` (sha `0b910466...e438`, 5.8 KB)
- `run1-entryO0.*` (stderr/gc/jar/stdout)
- `run2-O0.*` (pre-sync, superseded but retained)
- `run2b-O0sync.*` (main phase evidence)
- `run3-O0sync.*` + `run3-O0sync.jfr` (allocation evidence)
- `run3-alloc-samples.txt` (98 MB, 71668 events), `run3-exec-samples.txt`
  (18 MB, 13119 events), `filelist.txt` (279 paths)

Inputs (read-only, never written):

- WT `tests/primops/fixtures/vecfmaminmax/VecFmaMinMaxEntry-O0.jstg.json`
  (`3eda453b...`), `VecFmaMinMaxSlice-O0.jstg.json` (`b4dd927d...`),
  `VecFmaMinMaxModelNative.oracle.out` (`4764bbf3...`), all identical to
  parent by SHA.

Proc cleanup: every heavy command foreground under `timeout` with
observed rc; `jobs` empty after each; no background sessions, servers,
or orphans. No `MANIFEST.json`/`SHA256SUMS` touch, no commits, no push.
