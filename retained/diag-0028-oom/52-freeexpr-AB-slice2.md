<!-- SPDX-License-Identifier: Apache-2.0 -->
# 0028 FreeExpr matched fixed-1g A/B (slice2): numbers only, no claim

Role: `freeexpr-matched-AB`. Heavy lease GRANTED. Take2 extended seed
AUTHORIZED by integration owner per operator (verified probe closure, no
new hunt). Verdict: numbers below; NO efficacy/speedup claim (coordinator
decides).

## Seed (all SHAs match authorized bytes)

Base: HEAD `d2363cd8c56998cef70bd4bbda882d2eb28e6b1d` (worktree clean;
`git status` empty except this new file).

| Seed byte | Expected prefix | Observed sha256 |
|---|---|---|
| Parent `Primops.java` | `e7490ee196dbecfb` | `e7490ee196dbecfbdb1834d83345eea110ee0758288dc9e9e680bb7a9366b60b` |
| `implemented-names.txt` (authorized) | `80e94a372cdfbb36` | `80e94a372cdfbb36598353492edbf6c03223a85809aa031679da5b67a6d316c2` |
| HEAD `FreeExpr.java` | `d21516ef` | `d21516ef9cef7da6eb735b8a2e72666bc77aabf8e7b487c8af1eaf1978479acc` |
| HEAD `FreeExprCheck.java` | — | `ef83c2b4e791ae699c85b5cb7aebec9d573a12e9b1226a23574f41c325fc10cf` |
| HEAD `Codegen.java` (adapted) | `5bbc3409` | `5bbc3409e13f883bb3f5df5be638cfcf116708954be9fe710604908465707a23` |
| `VecFmaMinMaxEntry-O0.jstg.json` | `3eda453b` | `3eda453bc6dc71a1492300d8b665e3bc120505496608be2e65ff23ded543beea` |
| `VecFmaMinMaxSlice-O0.jstg.json` | `b4dd927d` | `b4dd927daff616765efd7c338fc974b6a13ec443fb97108f7a13fdfb979318b4` |
| `bcprov-jdk18on-1.83.jar` (pinned) | `82cf3a2a` | `82cf3a2af766c3bc874f6d36b9f20a8b99a8f09762dc776e8a227a45d8daaafb` |

Authorized 8 family bytes (all match parent live files AND scratch copies):

- `AddrPointerAtomicFamily.java` `8f3c62f60384857833ed8a25b4083c99b5651127d80f9eeca9ae45c1e905e163`
- `ContinuationFamily.java` `bdb278ae6450e18fbe09d8129de76b8530d6584ed227956edf05cec43ea3398b`
- `NarrowByteArrayCasFamily.java` `1f850829b7ac0e8425845f848d9f218ffccb5ae87174b0760d959709d34168eb`
- `PromptTagFamily.java` `53674b28838fa49ac45fc768704a8b29da4f91ad71265a82a62e0b54c04efef3`
- `SubwordAddrCasFamily.java` `4a2fe9b3d631fede3ed647f2f38555a40221450c21bbb5d393b8306704b63869`
- `ThreadObserveFamily.java` `5d4ba82930d7dcf937b98327bef215b14a363ca20833a71ab26659d8fc58c3a0`
- `VecOffAddrFamily.java` `9d22205c5400c5d29f0de4dfaeae98c5cf3fa3f7cb0c1cf0f19517fc82f8a6d2`
- `VecStructFamily.java` `93da54a743ec0b8febd1b8c6751260c0ba9bd746c963dd56bf212ad3fb9c2739`

Seed-drift note (FACT): the live parent `primops/implemented-names.txt`
changed mid-session (observed `8c942569...` after session start; it matched
`80e94a37...` at session start). The scratch closure uses the AUTHORIZED
`80e94a37...` bytes (verified identical to the probe's preserved copy
`/tmp/after-take2/implemented-names.txt`). This file is a manifest, not a
build/runtime input (admission is driven by `Primops.java` registrations);
the drift affects no compiled byte. Parent `Primops.java`, all 8 families,
both corpus inputs, and the pinned jar re-verified unchanged at use time.

Closure construction (scratch-only, `/tmp/freeexpr-AB-slice2/`): HEAD
sources + frozen `Primops.java` overlay + 8 family overlays in both
compiler trees; `diff -r` of all 5 source trees against the verified probe
closure `/tmp/after-take2/` is EMPTY (byte-identical). Adapted-vs-control
trees differ ONLY in `Codegen.java` at the `freeExpr` callsite (line 3341):
control replaces `return FreeExpr.collect(...)` with the old traversal
body byte-exact from `135f1dac^` plus one `TAKE2-CONTROL` label comment.

## Preflight: PASS (all three conjuncts)

Toolchain: pinned `javac/java 25.0.3`
(`/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3`),
flags `--release 25 -Xlint:all -Werror` (same as
`scripts/jvm_module_build_fast.py`).

- 5-tree build: `rts`, `compiler-adapted`, `compiler-control`,
  `rts-test`, `compiler-test` — all rc 0, zero warnings. `BUILD-OK`.
- `FreeExprCheck`: `FreeExprCheck PASS 61 (trees=4500)`, rc 0.
- 60s admission smoke (adapted tree, ENTRY+SLICE O0, `-Xmx1g`):
  rc 124 (timeout-bound, killed during Slice `codegen-compile` begin, as
  probed); Entry module fully compiled; both modules' `binding-admission`
  begin+end complete; **0 `refused` lines**; stdout 0 B; 30 trace events.

## Heavy arms (identical shape, fixed -Xmx1g, timeout 600, /usr/bin/time -l)

Per-arm command (only `ARM` + compiler classpath differ):

```sh
timeout 600 /usr/bin/time -l $JAVA -Xmx1g -Xverify:all \
  -Xlog:gc*:file=$S/run-$ARM-gc.log:time,uptime,level,tags \
  -cp <rts:compiler-$ARM> ghcjvm.compiler.Main --trace-phases \
  --jar $S/run-$ARM-1g-slice2.jar $S/ENTRY-O0.jstg.json $S/SLICE-O0.jstg.json \
  2>&1 | tee $S/run-$ARM-combined.log   # rc from ${PIPESTATUS[0]}
```

Arm identity check (FACT): `javap -p -c` on the built classes confirms
the adapted `freeExpr` calls `FreeExpr.collect`, while the control
`freeExpr` is `new LinkedHashSet; freeInto(...); return` with zero
`FreeExpr` references. Arms are not swapped.

### Numbers (FACT, measured this run; no claim)

| Measure (ENTRY+SLICE O0, `-Xmx1g`) | CONTROL (old traversal) | ADAPTED (`FreeExpr.collect`) |
|---|---:|---:|
| exit code | 124 | 1 |
| outcome | TIMEOUT at 600s cap, Slice `codegen-compile` begin, no end; no jar | OOM `Java heap space`, `Arrays.copyOf` → `DirectClassBuilder.withMethod` → `Codegen.buildClass(:529)`; no jar |
| real wall | 600s (capped; `00:39:44Z`→`00:49:45Z`) | 257.48s (`00:50:34Z`→`00:54:52Z`; user 501.07s, sys 22.78s) |
| max RSS (`/usr/bin/time -l`) | n/a (stats absent: timeout killed `time` before print) | 1230422016 B (footprint 1221527208 B) |
| heap at end | 992666K used / 1048576K committed (VM-exit stanza, 96.9% of max); metaspace 13446K | 1068957248/1073741824 B (Slice `codegen-compile` end) |
| Slice `codegen-compile` | no end event (killed) | 255.224705375s |
| admission refusals | 0 | 0 |
| `OutOfMemory` strings | 0 | 1 |
| GC pauses (unified log) | 4628 Young, 108 Full | 1220 Young, 576 Full |
| host load (start → end) | 61.90 → 44.26 | 30.71 → 45.80 |

Notes (FACT): both arms ran the identical command shape above (only the
compiler classpath differs), same inputs, same pinned JDK, sequentially
(control first). No orphan JVM survived either arm (control VM-exit
stanza at 600.066s; GC log byte-frozen after; `jps` empty). Combined-log
sizes: control 7894 B (30 trace events, last = Slice `codegen-compile`
begin), adapted 10868 B (34 trace events + OOM stack + `time` stats).

## Evidence

- Scratch (ephemeral): `/tmp/freeexpr-AB-slice2/` — `build.sh`,
  `run-arm.sh`, `*.srcs`, `classes/`, `smoke.stderr.txt` (30 trace
  events, 0 refusals), `smoke.stdout.txt` (0 B), per-arm
  `run-<arm>-combined.log`, `run-<arm>-gc.log`, `run-<arm>-1g-slice2.jar`.
- Worktree diff: this file only (new, untracked). No tracked file
  modified; nothing committed.
