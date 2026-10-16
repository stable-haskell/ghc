<!-- SPDX-License-Identifier: Apache-2.0 -->
# Control-port completion record (0028-controlport)

Slice: prompt-tag + prompt + control0 completion on real exports.
Base: `92367ec5` + coordinator overlay freeze `9e80a5705c7c` (210/210 paths).
Seeds reconciled: `adc626f2`, `b25b7426`, `9c799006`, `ec0d8ce4`
(carries `45982859`), `3c18657a`.

Verdict: **not complete** — all three JVM legs refuse at compile/link on
unregistered shared primop surfaces (staged below as S1–S9). Every owned
check passes; every native leg passes on real pinned-oracle captures.

## Reconciliation

- 22 owned files extracted from seed tips via `git show <sha>:<path>`.
- 6 owned files already in base, byte-identical to seeds (no-op):
  `PromptHaskellCheck.java`, `PromptHaskellBridge.java` (`44c530aa`),
  `ContinuationHaskellCheck.java` (`3c18657a`), `ContinuationEntry.hs`,
  `ContinuationNativeMain.hs`, `continuations/README.md`.
- Parent collision `ContinuationEntry.hs`: parent == seed tip (`ec0d8ce4`)
  == base (312 lines, empty diff). Kept base; no conflict.
- No owned Java/Haskell semantic change was needed: all slices pass as
  seeded. Explicit-stack/async/mask/HRP semantics preserved exactly.

## Evidence (exact commands, all in this worktree unless noted)

Builds (`javac --release 25 -Xlint:all -Werror`, host-fast path):

- `python3 scripts/jvm_module_build_fast.py rts` → ok
- `python3 scripts/jvm_module_build_fast.py compiler` → ok
- `python3 scripts/jvm_module_build_fast.py rts-test` → ok
- `python3 scripts/jvm_module_build_fast.py compiler-test` → ok

Owned RTS checks (`-Xmx1g`, wall ≤300s each):

- `java -cp .build/jvm/rts:.build/jvm/rts-test ghcjvm.rts.PromptTagCheck`
  → `PromptTagCheck PASS 128 retained distinct tags`
- `... ghcjvm.rts.PromptCheck` → `PromptCheck PASS 1122`
- `... ghcjvm.rts.ContinuationCheck` → `ContinuationCheck PASS 6426`
  (includes T23513 3-context discriminators and lifted/mixed-under-mask
  regressions; the four README-listed shared blockers resolve under
  base+overlay except latent S8 — see below)

Owned emit checks, family mode:

- `PromptTagEmitCheck family` → `PASS 20`
- `PromptEmitCheck family` → `PASS 44`
- `ContinuationEmitCheck` → `PASS 257`
- `PromptTagEmitCheck registered` → refuses:
  `IllegalArgumentException: unsupported primop newPromptTag#`
  (`Primops.java:327`); `PromptEmitCheck registered` likewise for
  `prompt#`. Correct pre-adoption behaviour; no stub.

Frontend exports (parent Oct12 `ghc-jvm-frontend`, ordinary hook route,
`--jstg-out DIR -O0|-O1 -no-link -outputdir ...`, 6/6 ok):

- `PromptTagEntry` O0 (8726B) / O1; `PromptHaskellEntry` O0 / O1;
  `ContinuationEntry` O0 (158627B) / O1 (204455B), all under
  `/tmp/controlport-exports/`. Exported shapes: `newPromptTag#`
  `result_reps ["unlifted"]`; `prompt#` `["lifted"]`; `control0#`
  `["lifted"]`, `[]`, `["int","double","lifted"]`.
- `jstg2` CLI validation skipped: `jsonschema` missing and `nix develop`
  is sandbox-blocked (daemon socket denied). `Main.compile` admission is
  the validating consumer below.

Native captures (pinned oracle
`/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc`,
plus host-link-only `-optl-Wl,-syslibroot,/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk`
to resolve `-liconv`; no semantic flag):

- prompt-tag O0+O1: `0 1 / 1 0 / 2 0 / 3 1 / -1 1`, 21B,
  `sha256 d6f76ccde8ba060e83f7a2133251bca596712e5fc332bc288c9e383b43d90267`
  — 5/5 predeclared rows at both levels (first capture).
- prompt O0+O1: `0 40 / 1 1 / 2 43 / 3 44 / 4 77 / -1 77`, 30B,
  `sha256 7eb01c68f183a9f2e9d6beabeabfc700250dc92c37d8786e7f905c75aefa9c11`
  — 6/6 predeclared rows at both levels (first capture).
- continuation O0+O1: 157B,
  `sha256 23f5d25ffde4c1ca428b8b1b41874c9a70ee0f77c146a5da309a0359c37079d0`
  — 27/27 rows, byte-identical to retained
  `state/continuation-native-O0O1.out` at both levels.

JVM consumers on the real exports above (each passed its native-oracle
pre-check, then refused at compile/link — designed fail-closed):

- `PromptTagHaskellCheck --jstg .../PromptTagEntry.jstg.json ...out` →
  `Linker$Refused: ... primop newPromptTag# is not supported`
- `PromptHaskellCheck --jstg ...` →
  `refused ... newPromptTag# ...` + `refused ... prompt# ...`
- `ContinuationHaskellCheck --haskell O0 O1 native.out` →
  `Linker$Refused: ... use of refused binding ContinuationEntry.masks#0 as a value`
  (transitive control0#/prompt# refusal)

Per-consumer compiled-Haskell verdicts:

| consumer | native (pinned O0+O1) | JVM on real export |
|---|---|---|
| prompt-tag (5-row) | PASS 5/5 both levels | BLOCKED on S1–S3,S5–S7,S9 |
| prompt (6-row) | PASS 6/6 both levels | BLOCKED on S1–S3,S5–S7,S9 |
| control0 (27-row) | PASS 27/27, matches retained | BLOCKED on S1–S9 |

## Unresolved: staged shared-surface needs (read-only; Main-owned)

S1 `jvm/compiler/src/ghcjvm/compiler/Primops.java:306-317`
(`isControlEffect` switch). Old: cases end at `"clearCCS#" -> true`.
New (staged): add `"prompt#", "control0#" -> true`
(status-returning handlers; `PromptTagFamily`/`ContinuationFamily`
already `ireturn` the helper status; precedent: `catch#`).

S2 `jvm/compiler/src/ghcjvm/compiler/Primops.java` static init after
`:982` (`registerWeakFamily();`) + new private methods beside
`registerExceptionFamily` (`:987`) / `registerCatchStmFamily` (`:1592`).
Old: no `newPromptTag#`/`prompt#`/`control0#` SPECS
(`Primops.spec` throws at `:327`). New (staged):

- `SPECS.put("newPromptTag#", new Spec(1, 2, List.of(Rep.VOID),`
  `List.of(Rep.VOID, Rep.UNLIFTED), need(e, "newPromptTag#")))`
  (precedent: `ThreadObserveFamily` listThreads# `(1,2,[VOID],[VOID,UNLIFTED])`).
- `SPECS.put("prompt#", new Spec(3, 2,`
  `List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED),`
  `need(e, "prompt#")))` (precedent: `catch#` `(3,2)` with LIFTED actions).
- `control0#`: arity-3 Spec entry required by `Codegen.primop` (`Codegen.java:2386`)
  and `Admission` lookup, but NO fixed `resultReps` honestly covers the
  observed `[]`, `[lifted]`, `[int,double,lifted]` bundles — Main must
  choose the representation together with S4 (dedicated admission path
  that ignores fixed results, or a new Spec shape). Not stubbed here.

S3 `jvm/compiler/src/ghcjvm/compiler/Codegen.java:2266-2292`
(`buildHandlers` families list). Old: list ends
`new ThreadFamily(), new WeakFamily(), new WordFamily()`. New (staged):
add `new PromptTagFamily(),` and `new ContinuationFamily(),` so
`HANDLERS` (`:2262`, dispatched at `:2390`) routes `prompt#`/`control0#`
to the owned handlers.

S4 `jvm/compiler/src/ghcjvm/compiler/Admission.java:1132-1136`
(fixed-size gate `op.resultReps().size() != spec.resultSlots()`).
Old: generic refusal for any count mismatch. New (staged): a
`control0#`-specific branch before this gate validating 3 args +
concrete normalized bundle lanes (no VOID/BOXED placeholders) + one
`Abi.REGISTER_CAPACITY` check per bank — mirroring the owned
`ContinuationFamily.emitControl` guards — then skipping the fixed-size
comparison. `resultRepPoly` cannot express variable COUNTS (only fixed
lanes), so no existing hook suffices.

S5 `jvm/rts/src/ghcjvm/rts/Loader.java:46-143` (`RTS_ALLOWLIST`). Old: ends
`"ghcjvm/rts/StrerrorOps"`. New (staged): add `"ghcjvm/rts/PromptTag"`,
`"ghcjvm/rts/PromptTagOps"`, `"ghcjvm/rts/ContinuationOps"` — exactly the
classes the owned emitters reference (`invokestatic fresh/prompt/control0`,
`checkcast PromptTag`). `PromptFrame`/`ContinuationCapture` stay
runtime-internal (no loader entry).

S6 `jvm/rts/src/ghcjvm/rts/WeakTrace.java:942-1135` (`pushEdges`). Old:
`PromptTag`/`ContinuationCapture` fall to `:1135`
`throw new UnsupportedRootException("unclassified value ...")`; both are
reachable (stack/register slots via `offer()` at `:799-817`;
continuation Pap env via the `Pap` branch at `:1045`). New (staged):
a `PromptTag` LEAF branch (return, no edges — zero-field brand) and a
`ContinuationCapture` branch walking `forEachSavedReference` with
`offer()` per edge (R4-scan discipline per surrounding branches).

S7 `scripts/spec_gen.py:405-421` (`_CARRIER_HEADS`). Old: set ends at
`"Weak#"`. New (staged): add `"PromptTag#"` (maps to `UNLIFTED` at
`:585-586`; first consumers: NewPromptTagOp/PromptOp/Control0Op rows
639–641).

S8 `jvm/compiler/src/ghcjvm/compiler/Codegen.java:2729-2734`
(`catchPopFrame`). Old: `spec.wordArgs = 0; spec.refArgs = 0;` while the
body forwards the lifted result unchanged — checking can reject a live
`r[0]` before the pop runs (compiled `catch#` with lifted results, as in
prompt selector 3 and continuation selectors 6–7/17–25). New (staged):
declare the forwarded lane (`refArgs = 1`) or an equivalent
transparent-frame rule (Main to choose; MaskFrame precedent at
`MaskFrame.java:9-14` + Fiber opaque-receiver rule). Latent: unreachable
until S1–S5 land; direct-runtime probes use their own 1REF test frame.

S9 Primop table regen (governor-owned; never hand-edit generated files):
flip `implemented` for rows 639–641 (`newPromptTag#`, `prompt#`,
`control0#`) via `primops/implemented-names.txt` /
`primops/implemented-specs.tsv` + `scripts/generate_primops.py`, with
`primops/families/prompttag.json` + `continuation.json` (owned, seeded)
as the family metadata source.

Already resolved under base+overlay (evidence: `ContinuationCheck PASS
6426`, no owned workaround): Fiber spill-pair charge
(`Fiber.java:309-312`), CatchFrame raise-context masking
(`CatchFrame.java:50-74`), MaskFrame transparent-extent rule
(`MaskFrame.java:9-14`).

## Gaps / notes

- `--haskell PROGRAM.jar` legs not run: no program JAR exists while
  compile refuses (S1–S5). JAR packaging is Main-owned.
- `jstg2` CLI validation skipped (missing `jsonschema`; nix blocked by
  sandbox). Admission inside `Main.compile` is the effective validator
  once S1–S4 land.
- No commit: worktree git-lock denies branch creation under sandbox
  (`HEAD.lock: Operation not permitted`); coordinator extracts the 22
  new + 2 edited owned paths. `MANIFEST.json`/`SHA256SUMS` untouched.
- Native link needed host-only
  `-optl-Wl,-syslibroot,/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk`
  (nix clang wrapper finds no `-liconv` otherwise); recorded, not
  committed anywhere.
- Scratch: `/tmp/controlport-exports/`, `/tmp/controlport-native/`
  (binaries + outputs, preserved for coordinator re-verification, outside
  the repo). No owned processes remain running.
