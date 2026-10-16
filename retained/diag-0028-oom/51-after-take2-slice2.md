<!-- SPDX-License-Identifier: Apache-2.0 -->
# 0028 FreeExpr AFTER-take2 slice2: PREFLIGHT FAIL (seed gap) — no heavy runs

Role: `freeexpr-after-take2`. Lease: heavy GRANTED (conditional on preflight).
Verdict: **STOP — specified seed does not build; nothing heavy run.**
No efficacy/speedup claim (coordinator decides).

## Seed verification (all SHAs match)

Base: HEAD `d2363cd8` (worktree clean, `git status` empty before and after).

| Seed byte | Expected prefix | Observed sha256 |
|---|---|---|
| Parent `Primops.java` | `e7490ee196dbecfb` | `e7490ee196dbecfbdb1834d83345eea110ee0758288dc9e9e680bb7a9366b60b` |
| Parent `implemented-names.txt` | `80e94a372cdfbb36` | `80e94a372cdfbb36598353492edbf6c03223a85809aa031679da5b67a6d316c2` |
| Retained `FreeExpr.java` (HEAD) | `d21516ef` (intake msg) | `d21516ef9cef7da6eb735b8a2e72666bc77aabf8e7b487c8af1eaf1978479acc` |
| Retained `FreeExprCheck.java` (HEAD) | — | `ef83c2b4e791ae699c85b5cb7aebec9d573a12e9b1226a23574f41c325fc10cf` |
| `VecFmaMinMaxEntry-O0.jstg.json` | `3eda453b` | `3eda453bc6dc71a1492300d8b665e3bc120505496608be2e65ff23ded543beea` |
| `VecFmaMinMaxSlice-O0.jstg.json` | `b4dd927d` | `b4dd927daff616765efd7c338fc974b6a13ec443fb97108f7a13fdfb979318b4` |
| `bcprov-jdk18on-1.83.jar` (pinned) | `82cf3a2a` | `82cf3a2af766c3bc874f6d36b9f20a8b99a8f09762dc776e8a227a45d8daaafb` |

Callsites confirmed: HEAD `Codegen.freeExpr` (3340-3342) is the adapted
`FreeExpr.collect` call; old traversal body recovered byte-exact from
`135f1dac^` for the control arm (never built for measurement — see below).

## Preflight result: FAIL at build (first conjunct)

Method: scratch-only trees under `/tmp/after-take2/` (HEAD sources +
frozen `Primops.java` overlay); pinned `javac 25.0.3`
(`--release 25 -Xlint:all -Werror`, same flags as
`scripts/jvm_module_build_fast.py`). No tracked file touched.

- `rts`: OK.
- `compiler` (adapted): **8 errors, `cannot find symbol`** — frozen
  `Primops.java` references 8 emitter families absent from HEAD:
  `AddrPointerAtomicFamily`, `ContinuationFamily`,
  `NarrowByteArrayCasFamily`, `PromptTagFamily`,
  `SubwordAddrCasFamily`, `ThreadObserveFamily`, `VecOffAddrFamily`,
  `VecStructFamily`.
- All 8 exist in the parent worktree as **untracked new files**
  (`?? jvm/compiler/src/ghcjvm/compiler/<C>.java`); none is pack-related
  (CAS/control/observe/struct families from other Goal 0024 campaign work
  bundled into the same frozen `Primops.java`).

Per the STOP clause, no heavy arm was run (no control run, no adapted run).

## Gap characterization probe (labeled PROBE, not a preflight pass)

To make the gap actionable in one round trip, the 8 parent files were copied
read-only into scratch (same bytes both arms; adapted-vs-control sources
verified to differ ONLY at the `Codegen:3341` callsite, control labeled
`TAKE2-CONTROL`). Probe file SHAs:

- `AddrPointerAtomicFamily.java` `8f3c62f60384857833ed8a25b4083c99b5651127d80f9eeca9ae45c1e905e163`
- `ContinuationFamily.java` `bdb278ae6450e18fbe09d8129de76b8530d6584ed227956edf05cec43ea3398b`
- `NarrowByteArrayCasFamily.java` `1f850829b7ac0e8425845f848d9f218ffccb5ae87174b0760d959709d34168eb`
- `PromptTagFamily.java` `53674b28838fa49ac45fc768704a8b29da4f91ad71265a82a62e0b54c04efef3`
- `SubwordAddrCasFamily.java` `4a2fe9b3d631fede3ed647f2f38555a40221450c21bbb5d393b8306704b63869`
- `ThreadObserveFamily.java` `5d4ba82930d7dcf937b98327bef215b14a363ca20833a71ab26659d8fc58c3a0`
- `VecOffAddrFamily.java` `9d22205c5400c5d29f0de4dfaeae98c5cf3fa3f7cb0c1cf0f19517fc82f8a6d2`
- `VecStructFamily.java` `93da54a743ec0b8febd1b8c6751260c0ba9bd746c963dd56bf212ad3fb9c2739`

Probe results (non-heavy only):

- Build: all 5 trees (`rts`, `compiler-adapted`, `compiler-control`,
  `rts-test`, `compiler-test`) pass pinned `javac -Werror` clean. No
  further missing deps (no RTS cascade).
- `FreeExprCheck`: `FreeExprCheck PASS 61 (trees=4500)`, rc 0.
- Admission smoke (probe): `timeout 60 java -Xmx1g -Xverify:all
  ghcjvm.compiler.Main --trace-phases --jar ... ENTRY SLICE` →
  rc 124 (timeout-bound, killed during Slice `codegen-compile`);
  Entry module fully compiled; **both modules' `binding-admission`
  complete; 0 `refused` lines total, 0 pack refusals.**
  (Trace JSON and refusals both emit on stderr; stdout 0 B.)

## Ask

Authorize one of: (a) extended seed = specified seed + the 8 listed family
bytes (SHAs above) for the take2 A/B; or (b) a rebased frozen `Primops.java`
whose registrations close over HEAD. Then re-dispatch the two heavy arms
(same ENTRY+SLICE O0, `-Xmx1g` exactly, `timeout 600`, `/usr/bin/time -l`).

## Evidence

- Scratch (ephemeral): `/tmp/after-take2/` — `build.sh`, `*.srcs`,
  `classes/`, `probe-smoke.stderr.txt` (30 trace events, 0 refusals),
  `probe-smoke.stdout.txt` (0 B).
- Worktree diff: this file only (new, untracked). No tracked file modified;
  nothing committed.
