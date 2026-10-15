<!-- SPDX-License-Identifier: Apache-2.0 -->
# 0028-oomdiag: O0 phase profile (synced tree, FIXED -Xmx1g)

Base: overlay freeze `state/leases/0028-overlay-freeze.json` clock
`2026-10-15T23:07Z`, 279 paths, list sha
`71af0a5b99edeec911c86a76b661a10f1a99a6c38d37c17a6b154cd0c7fca10a`
(copied 279/279, 0 missing). WT `Codegen.java` identical to parent,
RETURN-fallback present (`materialize` lines 3209-3216:
`capacity(resultLanes)` + overflow to `pushReturnFrameIfNeeded` +
`return new Tail()`). WT `Loader.java` identical, contains
`ghcjvm/rts/VecFmaOps$FmaOp`. Fixture SHAs match parent exactly
(Entry-O0 `3eda453b...`, Slice-O0 `b4dd927d...`, oracle `4764bbf3...`).

Jars: parent `.build/jvm/` (rts/compiler/rts-test/compiler-test),
built 2026-10-16 08:08 +0900, 1 min after freeze, class mtimes fresher
than sources. No rebuild (lease: no fetch/build). Pinned Temurin
25.0.3, `-Xmx1g -Xverify:all` on every run, serial under `timeout 600`.

## Run2b SYNCED (main phase run, WT inputs)

Command (see `00-commands-and-evidence.md` for exact bytes):
`Main --trace-phases --jar /tmp/... ENTRY-O0 SLICE-O0` (WT paths),
`-Xlog:gc*`, `/usr/bin/time -l`, `timeout 600`.

- rc 1, wall 279.12s real, 1195.88s user, 28.28s sys.
- maxRSS 1227390976 B (1.23 GB), peak footprint 1210041976 B.
- stdout 0 B. OOM at `Arrays.copyOf` →
  `DirectClassBuilder.withMethod` → `ClassBuilder.withMethodBody` →
  `Codegen.buildClass(Codegen.java:529)` → `Codegen.compile(:488)` →
  `Main.compileModule(:279)` → `Main.compileProgram(:176)`.
  No refusals (RETURN-fallback holds; zero 64-register lines).
- Prior unsynced Run2 (parent inputs, same jars/flags): rc 1,
  210.18s real, same OOM stack modulo lambda hash. Cause deterministic;
  wall varies ~30% under GC pressure.

## Top phases by time (Run2b trace, inclusive non-additive)

| Phase | Identity | Duration | Heap used at end |
|---|---|---:|---:|
| codegen-compile | main:VecFmaMinMaxSlice attempt 1 | 278.535s | 1072546152 B |
| module | main:VecFmaMinMaxSlice | 278.798s | 609575304 B |
| compile | program | 279.026s | 609575304 B |
| total | program | 279.044s | 609575304 B |
| parse | Slice-O0 | 0.125s | 199229440 B |
| module | main:VecFmaMinMaxEntry | 0.081s | 220725248 B |
| binding-admission | main:VecFmaMinMaxEntry | 0.073s | 219676672 B |
| binding-admission | main:VecFmaMinMaxSlice | 0.056s | 143654912 B |
| parse | Entry-O0 | 0.010s | 3145728 B |
| admission | program | 0.006s | 199229440 B |
| codegen-compile | main:VecFmaMinMaxEntry | 0.004s | 220725248 B |

codegen-compile (Slice) is 99.8% of total wall. All other phases
<0.13s. Heap at codegen-compile end: 1072546152/1073741824 B
(99.9% of -Xmx1g). Post-OOM Full GC reclaims to 609 MB (live set).

## GC (Run2b, G1)

- 8522 Young + 1218 Full pauses over 279s.
- First Full at 61.9s: `1023M->642M(1024M)`. Heap then churns at cap
  for ~217s with repeated Fulls (e.g. `1022M->1022M`, `1022M->581M`
  at end). Classic allocation blowup with large live set, not a leak
  of a few objects.
- Exit heap: committed 1048576K, used 595819K; metaspace 13 MB.

## ENTRY-alone baseline (Run1, parent inputs, same jars)

- rc 0, 0.21s real, heap 24 MB, maxRSS 84 MB, jar 1.3 KB.
- Expected single refusal (`entry` calls missing Slice), still emits.
- Proves ENTRY trivial; SLICE is the blowup trigger at doc granularity.

## Localization

The O0 blowup is inside `codegen-compile` for `VecFmaMinMaxSlice`
(single attempt, no F4 retry), specifically `ClassFile.build` →
`buildClass` `withMethodBody` loop over `blocks`. No other phase
contributes measurable time or bytes. Allocation details in
`30-allocators-jfr.md` (JFR run).
