# BootJava Phase Map: timed vs untimed boundaries

Scope: everything inside the outer `BootJava` interval opened by
`gateBootJava` (`native-hs/native-driver/SourceToJar.hs:2049`), which
wraps `validateBootDocsJavaWithVerifier`. Call sites of the outer
interval: `SourceToJar.hs:656` (auto worker) and `SourceToJar.hs:2050`
(`gateBootJava` body). Baseline numbers below are caller-supplied
(U7 log was not readable from this worktree, so they are repeated as
given, not verified): outer ~152.9s vs snapshot ~27.9s, version-tool
~0.2s, validation-tool ~22.0s, pre/post digests ~2.8s/~2.6s; ~100s
unaccounted. Nested timers are NOT additive (tool intervals include
policy setup plus supervised launch; snapshot digests sit outside
tool intervals), so no causal claim is made about the gap.

Conventions: TIMED = wrapped in `withPhase` today. UNTIMED = runs
inside the outer `BootJava` interval with no phase event. Each
UNTIMED gap that needs a timer names the `BootPhaseTiming`
wrapper and the proposed `Phase` constructor from the appendix.

## 1. `validateBootDocsJavaWithVerifier` (SourceToJar.hs:2081-2138)

| Segment | Status | Function + lines |
|---|---|---|
| Pure gate over bound config | UNTIMED gap 1 | `validateBootJava` (SourceToJar.hs:1995-2000), called at SourceToJar.hs:2083-2084; use `withBootValidationGate` + proposed `BootJavaGate` |
| Digest-provider + adapter-bound checks | UNTIMED (trivial, keep) | SourceToJar.hs:2085-2090 (`jrDigestProvider`, `supervisorAdapterSecs`; pure refusal, no timer needed) |
| Pre-run tool digest snapshot | TIMED | `withPhase timing BootJavaPreDigest` (SourceToJar.hs:2091-2092) over `verifyBootResourceDigests` (SourceToJar.hs:2074-2079) |
| Snapshot + policy dir setup | TIMED | `withPhase timing BootJavaDirSetup` twice (SourceToJar.hs:2097-2098, SourceToJar.hs:2102-2103) over `makeOwnedDir` (SourceToJar.hs:2143+) |
| Supervised validation run | TIMED (inner, see section 2) | `runBootValidationTimed` (SourceToJar.hs:2107-2125; defined BootValidatorRun.hs:167-200) |
| Post-run tool digest snapshot | TIMED | `withPhase timing BootJavaPostDigest` (SourceToJar.hs:2129-2130) |
| Pre/post snapshot comparison | UNTIMED (trivial, keep) | SourceToJar.hs:2134-2137 (pure equality, no timer needed) |

## 2. `runBootValidationTimed` (BootValidatorRun.hs:167-200)

| Segment | Status | Function + lines |
|---|---|---|
| Launch-spec / deadline / docs preflight | UNTIMED (trivial, keep) | BootValidatorRun.hs:169-174 (`validateLaunchSpec`, `deadlineFits`, null-docs; pure, no timer needed) |
| Snapshot creation | TIMED | `withPhase timing BootValidatorSnapshot` (BootValidatorRun.hs:190) over `snapshotDocumentsTimed` (BootValidatorSnapshot.hs:104-126; inner phases section 3) |
| Stage lock for child | UNTIMED gap 3 | `lockStageForChild` (BootValidatorRun.hs:194; defined BootValidatorSnapshot.hs:268-272); use `withBootCleanup` + proposed `BootJavaCleanup` |
| Version pin (policy setup + supervised launch) | TIMED | `withPhase timing BootValidatorVersionTool` (BootValidatorRun.hs:223-224) over `runToolArgs` (BootValidatorRun.hs:392-408) |
| Pre/post version-pin digest checks | UNTIMED (keep, evidence) | `checkSnapDigests` (BootValidatorRun.hs:211-214 via `runSnapped`, BootValidatorRun.hs:225; defined BootValidatorRun.hs:251-261) -- deliberately OUTSIDE the tool interval; no timer proposed |
| Validation run (policy setup + supervised launch) | TIMED | `withPhase timing BootValidatorValidationTool` (BootValidatorRun.hs:277-278) over `runToolArgs` |
| Pre/post validation digest checks | UNTIMED (keep, evidence) | `checkSnapDigests` (BootValidatorRun.hs:211, BootValidatorRun.hs:279) -- deliberately OUTSIDE the tool interval; no timer proposed |
| Stage restore + snapshot cleanup | UNTIMED gap 3 | `restoreStageWritable` + `cleanupSnapshots` in `finally` (BootValidatorRun.hs:198-199; defined BootValidatorSnapshot.hs:274-280, BootValidatorSnapshot.hs:130-135); use `withBootCleanup` + proposed `BootJavaCleanup` |
| Cancel-slot release | UNTIMED (keep) | `onException releaseSlot` (BootValidatorRun.hs:200) -- runs only on async abandonment; no timer proposed |

## 3. `snapshotDocumentsTimed` (BootValidatorSnapshot.hs:104-126)

| Segment | Status | Function + lines |
|---|---|---|
| Stage verification | UNTIMED (keep) | `verifyStage` (BootValidatorSnapshot.hs:140-165), called at BootValidatorSnapshot.hs:111 -- syscall-bound but small; no timer proposed |
| Per-doc stat/name checks | UNTIMED (keep) | `stageOne` guards (BootValidatorSnapshot.hs:169-176: symlink/regular/cap/name) -- trivial; no timer proposed |
| Document read | TIMED | `withPhase timing BootSnapshotRead` (BootValidatorSnapshot.hs:179) |
| Staging write | TIMED | `withPhase timing BootSnapshotWrite` (BootValidatorSnapshot.hs:184-185) |
| Staging re-read | TIMED | `withPhase timing BootSnapshotReread` (BootValidatorSnapshot.hs:189) |
| Byte-compare | TIMED | `withPhase timing BootSnapshotCompare` (BootValidatorSnapshot.hs:192-193) |

## 4. Supervision: `runToolArgs` / `launchTool` (BootValidatorRun.hs:392-426)

| Segment | Status | Function + lines |
|---|---|---|
| Sandbox plan | UNTIMED (keep) | `sandboxPlan` (BootValidatorRun.hs:395; defined BootValidatorRun.hs:348-359) -- pure; no timer proposed |
| Policy-file staging | UNTIMED (inside tool interval, keep) | `withValidatorPolicyFile` (BootValidatorRun.hs:399) -- part of the tool interval by design, not split out |
| Supervised launch + capture | UNTIMED gap 2 (payload) | `launchTool` (BootValidatorRun.hs:410-426) over `runCaptured` (SupervisedCapture.hs:667-668 into `runCapturedWith` SupervisedCapture.hs:681-822); timer split per section 5 |

## 5. Process supervision / wait / reap / cleanup

SupervisedCapture.hs (`runCapturedWith`, lines 681-822):

| Segment | Status | Function + lines |
|---|---|---|
| Caps/argv validation | UNTIMED (keep) | `checkCaps` (SupervisedCapture.hs:262-268), `buildSupervisorArgv` (ProcAdapter.hs:228-238), called at SupervisedCapture.hs:725-730 -- pure refusals, spawn nothing |
| Pipe/fork/fd acquisition | UNTIMED gap 2 | SupervisedCapture.hs:750-776 (`createPipe`, `forkProcess`, single-shot transfers); hypothesis: fork+exec latency contributor; use `withSupervisedWait` + proposed `BootJavaSupervisorWait`, or a dedicated acquire wrap at the `runToolArgs` call site |
| Deadline wait loop | UNTIMED gap 2a | `waitForChild` (SupervisedCapture.hs:847-856), driven from `runWait` (SupervisedCapture.hs:839-843); use `withSupervisedWait` + proposed `BootJavaSupervisorWait` |
| Cancel/reap path | UNTIMED gap 2b | `cancelAndReap` (SupervisedCapture.hs:862-875), `graceLoop` (SupervisedCapture.hs:877-884), `escalate` (SupervisedCapture.hs:886-921); use `withSupervisedReap` + proposed `BootJavaSupervisorReap` (fires only on deadline expiry) |
| Drain join + box collection | UNTIMED gap 2c | `joinDrainers` (SupervisedCapture.hs:589-603), `collectBox` (SupervisedCapture.hs:610-629), called at SupervisedCapture.hs:807-808; hypothesis: a descendant holding a write end open can hold `drainJoinSecs` (5s) per tool run; use `withBootGap` + proposed `BootJavaDrainJoin` |
| Emergency unwind cleanup | UNTIMED (keep) | `emergency` (SupervisedCapture.hs:781-792) -- async-only; no timer proposed |

ProcAdapter.hs (sibling adapter, same gap family; timed only if its
path is taken):

| Segment | Status | Function + lines |
|---|---|---|
| Deadline wait loop | UNTIMED gap 2a | `waitForSupervisor` (ProcAdapter.hs:507-516) inside `runSupervisorArgv` (ProcAdapter.hs:463-505) |
| Cancel/reap path | UNTIMED gap 2b | `cancelSupervised` (ProcAdapter.hs:518-524), `graceLoop` (ProcAdapter.hs:526-533), `escalateSupervised` (ProcAdapter.hs:539-562) |
| Full-request preflight | UNTIMED (keep) | `runSupervised` (ProcAdapter.hs:575-590: `buildSupervisorArgv` + `fileAccess` preflight) -- pure/refusal; no timer proposed |

## Hypotheses (not claims)

- H1: most of the ~100s gap is supervised child lifetime
  (Java version + validation tool wall time) inside the two
  `runToolArgs` invocations, currently covered by no phase between
  `BootValidatorVersionTool`/`BootValidatorValidationTool` BEGIN/END
  except policy setup -- the tool intervals already include it, so
  per-baseline they sum to only ~22.2s; the REMAINDER of the child
  lifetime accounting is what the gap-2 timers will separate.
- H2: drain-join waits (`drainJoinSecs` = 5s bound per run) and
  pre/post snapshot digest re-reads contribute low single-digit
  seconds each.
- H3: pipe/fork/exec acquisition and stage lock/unlock are
  sub-second; proposed timers will confirm rather than assume.

## Appendix: additive `Phase` constructors for the integrator

Do NOT edit any shared file in this task. When wiring the timers,
add exactly these constructors to the `Phase` type in
`native-hs/native-pipeline/PipelineTiming.hs:24-33` and these lines
to `phaseName` in `PipelineTiming.hs:105-131`:

```haskell
-- In `data Phase` (append to the deriving list region):
  | BootJavaGate | BootJavaSupervisorWait | BootJavaSupervisorReap
  | BootJavaDrainJoin | BootJavaCleanup
```

```haskell
-- In `phaseName`:
  BootJavaGate -> "boot-java-gate"
  BootJavaSupervisorWait -> "boot-java-supervisor-wait"
  BootJavaSupervisorReap -> "boot-java-supervisor-reap"
  BootJavaDrainJoin -> "boot-java-drain-join"
  BootJavaCleanup -> "boot-java-cleanup"
```

Suggested call-site wiring (integrator-owned, not done here):

- `SourceToJar.hs:2083` (`validateBootJava`): `withBootValidationGate timing BootJavaGate`.
- `BootValidatorRun.hs:194` (`lockStageForChild`), `:198-199`
  (restore + cleanup): `withBootCleanup timing BootJavaCleanup`.
- `SupervisedCapture.hs:840` (`waitForChild` in `runWait`):
  `withSupervisedWait timing BootJavaSupervisorWait`.
- `SupervisedCapture.hs:862` (`cancelAndReap`): `withSupervisedReap
  timing BootJavaSupervisorReap`.
- `SupervisedCapture.hs:807-808` (join + collect):
  `withBootGap timing BootJavaDrainJoin`.
