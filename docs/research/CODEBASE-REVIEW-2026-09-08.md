<!-- SPDX-License-Identifier: Apache-2.0 -->
# Codebase review and state of play — 8 September 2026

Review baseline: `f053b323c55d9cc6e3a0cc50fe15b523cf2a54f1` on `master`.
At review start the checkout contained staged changes to
`backend/tests/test_sandbox.py`, `MANIFEST.json`, and `SHA256SUMS`, plus
untracked earlier review evidence. During the review another session committed
that exact staged delta as `664f2b93` and added a stopping-rule amendment as
`e000a8b72b6f64a5f48690fac3b75445a605e500`. The catalogue retains the original
baseline and reviews these two later commits in an explicit addendum (R20).
The saved initial staged patch is byte-identical to `f053b323..664f2b93`. This review does not accept Goal 0004 or authorize Goal 0005.

**Assessment.** The repository has a substantial compiler experiment and a
large evidence/qualification framework. It is not yet a general Haskell-to-JVM
compiler. The strongest implemented path is a narrow, hand-authored strict IR
lowered to JVM classfiles, with explicit admission, size checks, verification,
and value-observing tests. The largest remaining risks are the gap between that
path and actual GHC output, composition of the runtime experiments, reliability
of the supervision tools, and claims that exceed what their test instruments
observe.

**Review method.** Two isolated report authors examined compiler/backend and
runtime/spikes; a third, fresh-context read-only reviewer examined security,
supervision, provenance, and gates. All used the same committed baseline and
separate branches/worktrees. The coordinator reviewed material source locations,
examined the staged delta, ran bounded checks, and consolidated the findings.
This review changed no implementation, test expectation, accepted ADR, source
pin, or goal criterion. Concurrent changes by the other session are named above. Local task contracts and raw logs are retained under
`.agent-runs/codebase-review-2026-09-08/`. Network research and full native-GHC rebuilds
were outside scope.

**How to read the catalogue.** A verified result has a reproduction or directly
observable source behavior. An inference names its assumptions. A declared bound
is an existing limit, not a newly demonstrated regression. Severity describes
impact on the affected surface; it does not assert that an experiment has become
a production RTS. Suggested fixes and tests are follow-up work, not changes made
by this review. Goal 0004's [frozen review policy](../testing/GOAL-0004-FREEZE.md)
continues to govern formal acceptance.

## 1. What exists

| Layer | Current implementation | Limit that matters |
|---|---|---|
| Source/toolchain | Locked Nix inputs, Stable Haskell GHC revision `2c2ebfa8a18a017f023d3681efc98e6731281abd`, GHC 9.8.4 bootstrap, Temurin/JDK 25, JDK Class-File API | Initial qualification is Darwin/aarch64. Four flake systems do not establish four-platform qualification. |
| Frontend seam | In-tree GHC hook and pre/post-unarise sentinel; deterministic adapter identity/bundle tooling | Normalized dump and metadata evidence do not supply a general executable JSTG body format. |
| JSTG | Canonical textual bundle, generated schema, feature registry, semantic checks, six-command CLI | Corpus-bounded v1; all required features currently refused. Many architecture constructs are intentionally unspecified. |
| Backend admission | Parses/checks bundle; checks export membership, refusal status, and admission token | Supplied `Binding` body is not checked against the STG digest. |
| Lowering | Immutable Python IR; strict primitive/boxing/unboxing, case, tuple, local join/jump lowering | Seven applied forms; no general lazy closures, foreign calls, scheduler or cross-module executable calls. |
| Naming/linking | Deterministic profile/module/member names, escaping, manifest diagnostics | Manifest-level symbol work; not a linked multi-module executable system. |
| Emission | Java Class-File API emitter; Python protocol; size estimation and method splitting; class inspection | Several oversized forms and pool overflows refuse. Full class sharding and a stack-independent dispatcher are not present. |
| Runtime kernel | `Bank`, immutable `I`/`D` boxes, checked `Loader`, command-line `Launch` | No production fiber, semantic frame stack, info/shape registry, CAF state machine or dispatcher. |
| Architecture experiments | Six spikes: stack, reachability, deadlock, FFI, storage, classfile | Separate bounded models; their successful individual tests do not prove their composition. |
| Qualification/governance | Root Makefile, unit/mutation tests, native provenance, manifests, leases, supervisors, acceptance ledgers | Clean-checkout and historical-suite limitations persist; several supervision guarantees are incorrect (catalogue below). |

Principal source map:
[adapter](../../patches/ghc/adapter/),
[JSTG](../../patches/ghc/jstg/),
[admission](../../backend/admit/admit.py),
[IR](../../backend/lowering/ir.py),
[lowering](../../backend/lowering/lower.py),
[emitter](../../backend/emit/emit.py),
[Java emitter](../../backend/emit/Emit.java),
[planner](../../backend/split/plan.py),
[runtime](../../backend/runtime/),
[spikes](../../spikes/), and [drivers](../../Makefile).

The compatibility tuple in [initial-profile.json](../../profiles/initial-profile.json)
is `stable-ghc-9.14 / jstg-0.1-draft / ghc-jvm-rts-0.1-draft / jdk-25 /
jvm64 / pure+ffm-darwin-aarch64`, classfile major 69. The `v1` specification
name does not itself change these protected ABI identifiers.

### Repository size and effort distribution

The initial Git index names **7,541 files**; the committed tree contains about
246 MB of file content. `oracle/` contains **6,709 files / 236 MB**, roughly 96%
of that content. These are evidence and fixtures, not 236 MB of compiler code.
Source counts below include comments, blanks, and tests, and are not performance
or quality metrics.

| Tree | Source files | Lines |
|---|---:|---:|
| `backend/` | 63 | 10,887 |
| `patches/` | 51 | 12,345 |
| `spikes/` | 77 | 16,234 |
| `scripts/` | 34 | 14,895 |
| `nix/` | 13 | 8,210 |
| `tests/` | 247 | 60,574 |

Counts use the initial working files for `.py`, `.java`, `.hs`, `.c`, `.h`, and
`.nix`; the backend count therefore includes the staged sandbox changes.
Evidence copies under `oracle/` are excluded from this table. Large maintenance
surfaces include `nix/optp_out_stable.py` (5,712 lines),
`scripts/d9c_subprocess_budget.py` (3,214), and a supervisor regression module
of 5,732 lines. These warrant bounded modularization after behavior is preserved;
line count alone is not grounds for optimization or test deletion.

## 2. Goal and evidence state

[Goal state](../../state/goal-state.json) and [goal index](../../goals/INDEX.md)
record five complete goals, one active goal, and fifteen blocked goals.

| Goal | Recorded state | Interpretation for this review |
|---|---|---|
| 0000 | Complete | Foundation and pinned environment exist. Its general agent runner still has defects. |
| 0020 | Complete | Native binary/subtree repeatability demonstrated on one host; whole-output NAR reproducibility and cross-host reproducibility are not established. |
| 0001 | Complete with bounds | Six architecture experiments support continued investigation; host-GC interaction is explicitly untested/vacuous, and combined weak/wait behavior needs repair. |
| 0002 | Complete | Pinned seam/export experiment is established within its corpus. This is not end-to-end Haskell compilation. |
| 0003 | Complete after explicit revisions | AC5 remains partial (1 of 8); AC10 remains partial (23 of 24). Completion must be read with those revisions, not as universal validation coverage. |
| 0004 | Active | Backend kernel exists; goal checklist and completion record remain open. Acceptance summaries are internally stale. |
| 0005–0019 | Blocked | Strict end-to-end pipeline, lazy RTS, concurrency, memory, reachability productionization, libraries, TH/GHCi, FFI, Cabal, qualification and release remain future work. |

The [Goal 0020 completion record](../../goals/0020-native-ghc-reproducible-oracle-provenance.md)
states that `bin/`, `lib/`, and `share/` matched while build-tree metadata varied.
It also leaves the second GHC nondeterminism mechanism open and lacks peak-RSS
and process-count records for those builds. The recorded sample is three realizations and two clean pairs. This review does not repeat a multi-hour GHC rebuild.

[ADR 0009](../adr/0009-jstg-v1-scope-is-corpus-bounded.md) explicitly says that v1
cannot describe a program Goal 0005 will compile. That is a planned contract
extension, not permission for the backend to silently accept new forms.
The [Goal 0003 ledger](../../oracle/0003/AC-STATUS.md) and its completion draft
contain both historical and revised states; readers must follow the revisions.

### What the six architecture spikes actually establish

| Spike | Useful implemented evidence | Bound or unresolved obligation |
|---|---|---|
| Stack | Segmented logical stack, fuel/bounce model, explicit frame observations, local bytecode liveness analysis, finite scheduler exploration | 105 distinct traces, at most two fibers/three preemptions; fuel 64 delivers only 1/17 injection points in the frozen operating mode; exhaustive injection changes bounce frequency. Mutable state is not a production multi-capability JMM implementation. R15 weakens the verifier claim. |
| Reachability | Strong-edge tracing and key-conditioned weak fixed point; 32 pinned graph comparisons against an independently authored model | Host-GC-loss rows HRP-007/008 are vacuous; registries physically retain objects. Logical clearing/finalizer counters do not release storage or execute a production finalizer queue. |
| Deadlock | Classified administrative/semantic roots, wait-edge reachability, ThreadId-sensitive decision, atomic wake/deadlock competition | The weak and wait passes do not form the documented joint fixed point (R05). Native-root tables lack a full repeated-attach/release lifecycle. |
| FFI | Standard JDK FFM calls to a test library, arena/lifetime checks, capability/root/foreign-frame models, revocable callback tokens | Fibers are platform-thread models with a single capability token; cancellation is deferred to return. Global callback stubs and fiber registries retain experiment state. Nested attachment fails (R16); in-flight revoke/quiescence is not qualified. |
| Classfile | Seeded synthetic class shapes, splitting/sharding experiments, class inspection and JVM loading | Its IR is a shape generator, not the backend IR. Historical determinism/path and verifier-negative evidence is narrower than later backend tests. Cite each separately. |
| Storage | Timed object-versus-slab experiments with structural checks, DCE controls, recorded distributions | Slab omits reclamation, headers, reference tables and barriers. Withdrawn timing claims remain non-citable. The experiment does not authorize a packed guest heap or a performance conclusion about the production RTS. |

Sources: [Goal 0001 completion](../../oracle/0001/evidence/2026-09-05T220000Z-0001-continuation-manifest/COMPLETION-RECORD.md),
[ADR 0002](../adr/0002-explicit-semantic-stack.md),
[ADR 0003](../adr/0003-host-objects-with-semantic-reachability.md),
[ADR 0004](../adr/0004-runtime-owned-scheduler.md), and the spike sources.
A composition failure is evidence to repair and recheck these models; it does
not authorize the prohibited collector/Unsafe/JNI alternatives.

The kernel `Bank` itself contains `long[]`, `Object[]`, and copied result indices.
Doubles are transported through raw long bits. It has no runtime representation
descriptor, float/address bank, semantic stack or fiber scheduling state. The
loader checks directly supplied class bytes and `<clinit>` before definition,
but delegates dependencies to its application-loader parent. That boundary must
be closed before executable cross-module references are admitted; the current
manifest-only limitation already records this entry condition.

### Goal 0004 deliverables versus the acceptance ledger

The [goal](../../goals/0004-jvm-bytecode-backend-kernel.md) lists a dispatcher,
info/shape registration, fiber banks, class splitting/sharding, a disassembler,
and a minimized failure bundle. The [acceptance ledger](../../oracle/0004/AC-STATUS.md)
later assigns some of these to Goals 0005/0006 or defers them without a dependent
goal. The goal itself still lists them as deliverables. Recording a deferral is
useful, but does not by itself amend a normative goal requirement. A coordinator
must resolve this before signing completion.

The frozen block ABI also says the tests must lower all fifteen exports, while
the current corpus test requires three to lower and twelve to refuse. That
wording needs explicit reconciliation with ADR 0009 and the admitted alphabet;
a local surrogate test cannot settle the scope decision.

The same ledger says AC10 is `PASS-WITH-BOUND` in its table, has a section headed
“AC10 — not met at this commit”, and excludes later repairs from the cited clean
review. Its draft completion still says AC4 and AC10 are open. The reliable
conclusion is **Goal 0004 is active and not accepted**, not a synthesized green
verdict assembled from different revisions.
**STALE AS OF 2026-09-10:** Goal 0004 is now `complete` in
`state/goal-state.json` — all ten criteria settled, `make ready` rc=0, the owed
gate rerun discharged, completion record filled. The sentence above was correct
when written and is kept unedited: it records what was true at review time, and
the disagreement it names between the draft completion and the ledger was real
and has since been reconciled.

## 3. Issue catalogue

### R01 — High: general supervisor can leave an ordinary child alive

**Verified by bounded probe and source.** In
[agent_supervisor.py](../../scripts/agent_supervisor.py), lines 99–110,
`process_group_alive(pid)` checks `ps -p pid`, which tests only the group leader.
The default supervision loop exits when the leader exits (lines 208–212), and
its `finally` path kills only a still-running leader (lines 253–257).

A child that forks a same-process-group sleeper and exits zero causes the
supervisor to return `exit_code=0`, `stop_reason=None`, and report the group
absent while `ps` still shows the sleeper in that group. The review probe used
a six-second maximum child lifetime and unconditional process-group cleanup.

**Impact:** runaway children can survive successful agent completion, retain
file handles, mutate a worktree, or consume resources outside accounting.
**Follow-up:** test leader exit with a live child, ordinary completion, and a
child that ignores TERM; establish group ownership, verify all members are gone,
and fail if cleanup cannot be proved. This concerns the default `run_agent`
path, not the separate stable-owned Goal 0020 supervisor.

### R02 — High: sanitizer retains credential-bearing Nix configuration

**Verified with synthetic values only.**
[agent_env.py](../../scripts/agent_env.py), lines 10–35, 77–80 and 96–105, combines a
name denylist with unrestricted `NIX_*` and `LC_*` prefix retention. These inputs
survive `sanitize_env`:

```python
{"NIX_CONFIG": "access-tokens = example.invalid=SYNTHETIC"}
{"NIX_TOKEN": "SYNTHETIC"}
{"LC_TOKEN": "SYNTHETIC"}
```

`NIX_SECRET` is removed, so the negative path works only for recognized names.
The `NIX_CONFIG` example also survives the task’s extra token-name deny patterns.
The nearby comment promises that TOKEN names are stripped, which the default
patterns do not implement. No real credential was inspected or printed.

**Impact:** child processes can inherit credentials under retained prefixes;
a name-based filter also cannot safely retain all configuration values.
**Follow-up:** tests for these negative cases plus required compiler-wrapper
variables as positive controls; preserve only necessary Nix settings and strip
credential-bearing configuration. Do not break the documented wrapper-marker
requirements while repairing this boundary.

### R03 — High: runner overwrites a failed semantic report with success

**Verified by a no-write mocked runner probe and source.**
[run_agent.py](../../scripts/run_agent.py), lines 222–257, derives `status` from
process exit/scope, reads a child report through its validation path, then unconditionally
assigns `report["status"] = status`. A zero-exit child with a schema-permitted
`status="failed"` report is saved as `completed`; its failure summary remains. The probe exercised actual `run_once` logic;
external operations and in-run schema validation were mocked, so it is not a
complete runner integration test. The coordinator independently repeated the
probe and validated the input report against the real JSON schema first.

**Impact:** process success can erase a reported failed or blocked task, giving
coordination consumers an incorrect status. **Follow-up:** positive completed
report, failed/blocked report with zero process exit, nonzero exit, malformed
report, and mismatched task identity tests. Preserve the less-successful outcome;
validate the report's task/base identity before treating it as evidence.

### R04 — High: legacy native-build wall cap waits on output

**Verified by executing the wrapper's Python logic with a bounded substitute
child.** [build_native_ghc.sh](../../scripts/build_native_ghc.sh), lines 86–95,
blocks in `readline()` before examining time. A silent child can exceed the cap
indefinitely. If it later exits, the EOF/exit branch can break before the cap is
checked. A two-second silent child with a one-second cap returned success after
about 2.06 seconds in the review probe.

**Impact:** `make native-ghc` does not enforce its advertised hard wall cap.
The later specialized Goal 0020 capture supervisor is a different path.
**Follow-up:** silent child, partial line without newline, continuous output,
and surviving descendant tests; use deadline-based nonblocking supervision.
The direct `native-ghc-nix` Make target also needs an external supervisor when
used for a heavy build; its recipe alone is not a bounded launch.

### R05 — High: deadlock/weak composition clears a live weak too early

**Verified by compiled Java probe and adjacent controls (section 4).**
[DeadlockPass.java](../../spikes/deadlock/src/ghcjvm/deadlock/DeadlockPass.java),
lines 84–85, runs the weak pass to completion before its waiter loop discovers
additional semantic roots (lines 104–108). The weak pass clears inactive
records, and waiter discovery never reactivates them.

Minimal graph: semantic root `resource`; registered wait edge
`resource -> fiber`; strong edges `fiber -> continuation -> key`; weak record
`key => value`. The key becomes marked through the waiter, but its weak was
already cleared. The combined algorithm in
[REACHABILITY-AND-GC §5](../architecture/REACHABILITY-AND-GC.md) requires weak
activation and waiter tracing in the same fixed-point loop, with clearing only
after convergence.

**Impact:** the deadlock spike cannot justify the combined weak/wait algorithm;
a live weak value can be classified dead. This is a compositional defect in an
experiment, not proof that JVM object storage is impossible.
**Follow-up:** preserve this graph; root the key directly as a positive control;
remove the resource root as a dead-key control; add alternating weak/wait chains
and order permutations. Repair needs a fresh architecture review before a
production runtime depends on it.

### R06 — Medium: corpus `swapTup` surrogate does not swap

**Verified from source.**
[test_corpus_lower.py](../../backend/tests/test_corpus_lower.py), lines 87–94,
builds `C5Unar.swapTup` with tuple arguments `(us0, us1)`.
The protected [Haskell source](../../oracle/0002/corpus/C5Unar.hs), lines 15–18,
returns `(b, a)`. A separate execution test uses a correct reversed surrogate;
it does not test the corpus factory.

**Impact:** the claim “the corpus is the fixture” includes a wrong hand-authored
body. This is evidence drift, not a demonstrated bug in lowering a correct AST.
**Follow-up:** execute the exact corpus factory on distinct values, compare
against the frozen source/oracle, and retain equal-value and signed-value controls.
Do not change protected expected results to fit the surrogate.

### R07 — Medium: clean classloader soak does not execute generated code

**Verified from source.**
[Soak.java](../../backend/adversarial/Soak.java), lines 28–35, invokes the method
only inside `if (leak)`. The clean arm defines classes and releases them without
running a block. A leak introduced by normal execution remains unobserved.

**Impact:** AC8 evidence covers load/drop, not the full load/execute/drop lifecycle.
The leak plant and clean arm also perform different work. **Follow-up:** execute
both arms through the same lifecycle; plant retention only at a controlled
boundary; assert returned values as well as eventual unload observations. Keep
GC timing/configuration bounds explicit.

### R08 — High: network policy is declared but not enforced by the agent runner

**Verified by source inspection; no network probe was run.**
[run_agent.py](../../scripts/run_agent.py) reads the task schema but does not
consume `network_policy` when launching a child. Its default report sets
`network_compliant=True`. Environment filtering is not network isolation.

**Impact:** a task that requests disabled networking can receive a successful
compliance record without an enforced boundary. **Follow-up:** name the external
sandbox responsible for this property, verify that it is active before launch,
and add loopback/socket denial controls. If the runner cannot observe compliance,
record it as unverified rather than true.

### R09 — Declared bound: class pool planning is per binding

**Verified by bounded Python planning probe.** Two same-module bindings, each
with 17,000 distinct long literals, each receive a plan of 52 shards with a pool
estimate of 34,480. The emitter's per-identity plan checker accepts both together.
Their 34,000 distinct `CONSTANT_Long` constants alone require 68,000 pool slots,
more than the classfile limit. This is a lower-bound argument; this review did
not ask the JVM to emit the oversized class.

The estimator audit explicitly lists multi-binding pool sharing as unvaried in
[test_split.py](../../backend/tests/test_split.py), lines 925–928. Keep this as
a named bound and an AC4 completion concern rather than disguising it as a
newly undeclared instrument gap. **Follow-up:** aggregate class-level costs before
emission; test many individually small legal bindings in one module, not only
one large binding. A deterministic refusal is a narrower capability than full
class sharding.

### R10 — Medium: acceptance records give incompatible current answers

**Verified by document comparison.** Goal 0004's status table, AC10 narrative,
draft completion, deliverable dispositions, and goal checklist describe different
revisions without one current reconciled verdict. The sandbox row still mentions
unfiltered executable mapping and TMPDIR-wide writes even though the code had
already narrowed those. The staged delta narrows permissions further.

**Impact:** a reader can mistake an older clean review for acceptance of newer
repairs, or mistake a deferral for an approved goal revision. **Follow-up:** produce
one commit-bound ledger that derives each verdict from current artifacts; keep
history labeled as history. Resolve deliverable scope through the goal's explicit
revision process. Do not edit acceptance criteria merely to make the ledger green.

### R11 — Medium: statistical “3/N” claims lack a sampling model

**Verified evidence-methodology gap.** The Goal 0004 ledger quotes `~3/40` for
an enumeration of estimator forms and `~3/437` for a review sweep. The rule of
three is a binomial zero-event bound under an appropriate sampling model. Counts
of deliberately selected software cases do not by themselves estimate a
population defect rate. Twenty loaders in one JVM also share code and a GC episode;
independent-trial assumptions are not established.

**Impact:** numeric rates suggest more assurance than the observations support.
**Follow-up:** report exact N, tested inputs, environment, failures, and untested
dimensions. Claim a statistical bound only after defining the population,
sampling procedure and independence assumptions. This review does not alter the
frozen criteria; the methodology conflict needs explicit disposition.

### R12 — Medium: durable usage and clean-checkout workflows lag implementation

**Verified documentation gap; clean-checkout results below.** The root README
still starts the reader at Goal 0000 and describes the handoff scaffold. There is
no root `USAGE.md` and no backend README. Launcher flags live in Java usage text;
Python import setup and build steps are largely demonstrated by tests.

**Impact:** a new contributor must reconstruct the active workflow from historical
records and test setup. **Follow-up:** document one bounded strict-kernel example,
its exact profile and limitations, the supported clean-checkout preparation,
commands that regenerate protected outputs, and expected gate failures. A usage
guide must not advertise a general Haskell compilation command before it exists.

### R13 — Low/operational: worktree and lease inventory needs reconciliation

**Verified initial state.** Git registered 99 worktrees. The lease registry had
one entry marked active (`0002-overlay`) with expiry `2026-09-06T04:01:31+00:00`.
This is stale coordination metadata; it is not evidence that 99 agents are active.
Three isolated review worktrees were added for this task under the active cap.

**Follow-up:** reconcile ownership/activity and retain unique evidence before
removing retired trees. Measure disk use and project process attribution; do not
automatically delete other sessions' trees or evidence. `make resources` reports
filesystem totals and policy, not complete project RSS or per-worktree usage.

### R14 — Existing workspace bound: writable sandbox work directory holds trust inputs

The pre-existing staged sandbox change documents that the allowed work directory
contains both `cp/` classfiles and `.sb` profiles. A sandboxed child can therefore
alter inputs for a later launch. The comment records a two-launch demonstration;
this review did not independently replay that staged experiment.

This is a **cross-launch trust weakness**, not a demonstrated escape from the
currently installed single-launch sandbox. The proposed separation of immutable
classpath/profile inputs from writable scratch is sensible, but no test or
permission rule was changed here. The same-user externally planted hard-link
case is a separate declared limitation.

### R15 — High: stack verifier loses closure provenance through `Object`

**Verified by compiled classfile probe.**
[Verifier.java](../../spikes/stack/src/jvmghc/spike/stack/Verifier.java),
lines 85–86 and 339–344, classifies return values by declared descriptor.
An ordinary `Object identity(Object x)` helper loses the closure tag:

```java
Object hidden = identity(SafePointApi.mkClosure());
SafePointApi.bounce(frame);
SafePointApi.use((Rt.Closure) hidden);
```

The compiled probe produced **0 findings and 0 unresolved methods**. Replacing
the first line with a directly typed `Rt.Closure` local produced **1 finding**.
The erased local remains live across the bounce, but the instrument accepts it.
The source promises unmodelled cases become UNRESOLVED; this path does not.

**Impact:** STACK-004 does not justify a general fail-closed safe-point liveness
claim. This is a defect in the spike's static instrument, not evidence that a
currently emitted backend method violates Haskell liveness. **Follow-up:** retain
the helper-return probe, typed-hidden-local negative and explicit-frame positive;
track provenance through erased references or conservatively mark unsupported
flows unresolved. Review the repaired transfer rules independently.

### R16 — Medium: nested foreign attachment removes its caller's context

**Verified by Java probe without loading a native library.**
[Rt.java](../../spikes/ffi/src/jvmghc/spike/ffi/Rt.java), lines 211–225, returns
the current fiber when `attachBound()` is called twice but removes that fiber on
the first `detachBound()`. The probe printed `same=true`, then
`outer-present=false`. A single attach/detach control worked.
[Upcalls.java](../../spikes/ffi/src/jvmghc/spike/ffi/Upcalls.java), lines 103–110
and 131–137, uses unconditional detach in `finally`, so this is relevant to nested
revocable callbacks entered from a foreign thread.

**Impact:** the outer callback loses its attachment after an inner callback
returns. The existing reentry test starts with a normal fiber and does not test
this ownership combination. **Follow-up:** explicit attachment ownership or depth;
nested foreign callback, one-level attach/detach, existing normal fiber, and
exceptional unwind controls. A native nested-callback integration test remains
necessary; the direct model probe does not establish that integration result.

### R17 — Medium: malformed shard names escape typed refusal

**Verified by bounded Python probe.**
[names.py](../../backend/naming/names.py), lines 165–182, accepts Unicode
`isdigit()` spellings. Arabic-Indic zero is accepted as shard zero while the
noncanonical spelling remains in the member name. Superscript `²` and a
5,000-digit ASCII suffix instead produce bare `ValueError` on integer conversion.
[manifest.py](../../backend/naming/manifest.py), lines 184–190, uses the same
pattern.

**Impact:** malformed external names can bypass canonical spelling or fail with
an incidental exception rather than a typed diagnostic. Generated names remain
ASCII; no generated-class resolution failure is asserted. **Follow-up:** canonical
ASCII digit and length checks with normal, Unicode, overflow-length and round-trip
controls for both name and manifest parsers.

### R18 — Medium: environment census control rejects a valid sanitized run

**Verified by `make check`.**
[test_sandbox.py](../../backend/tests/test_sandbox.py), lines 498–506 in the initial
working file, first proves `aws-canary=leaked`, then requires `env-count >= 50`.
The bounded sanitized gate observed **45 names and the expected leaked canary**,
and failed solely on the count threshold. This assertion is also present in the
committed baseline; it is not introduced by the staged permission changes.

**Impact:** the required credential-stripping launch discipline can make the
gate fail even when its positive leak control works. Ambient variable count is
not evidence of credential leakage. **Follow-up:** characterize the failure with
a minimal explicitly constructed environment and a richer environment; bind the
positive control to a known planted credential and the negative control to its
absence. Changing existing assertions needs the repository's normal test-review
process; this review leaves them untouched.

### R19 — Medium: FFI replay depends on compiler-driver spelling

**Verified by `make ready` and artifact diff.** The FFI suite reported 8 PASS,
2 PASS-WITH-BOUND and 20/20 observed negative controls, but artifact comparison
failed on `ffi-cases.txt` and `toolchain.txt`. The differing fields were
`cc_resolved_path`, `compile_library`, and `compile_c_oracle`: the frozen record
uses `.../clang-wrapper-21.1.8/bin/clang`; the fresh run uses the same Nix package's
`bin/cc`. The compiler version and reported target match. No FFI semantic
assertion failed in this run.

**Impact:** a sanitized/default Make invocation cannot replay the frozen compiler
command identity. **Follow-up:** determine and document the required compiler
driver as a declared build input, then preserve the current failing replay as a
regression. Do not normalize away compiler identity or regenerate frozen evidence
merely to pass. This review has not proved the two driver paths interchangeable
for every option; it reports the actual difference and stops there.

### R20 — Decision needed: new stopping rule changes acceptance procedure

**Addendum for concurrent commit `e000a8b7`; independently read-only reviewed.**
The appended rule in [GOAL-0004-FREEZE.md](../testing/GOAL-0004-FREEZE.md),
lines 76–126, acknowledges that it is late and applies from round six onward.
It requires two consecutive rounds with no HIGH finding “in the code”, every
MEDIUM closed or declared, and review of every intervening commit. It says a
round reviewing unchanged code does not count and any later commit requires
another round.

**Consequences:** after one clean round, an independent review of the same
unchanged commit cannot supply the second counted clean round. More changes are
required to advance the stopping condition, while those changes themselves
require review. The wording also must not override the repository/goal rule
against unresolved critical/high findings or convert missing acceptance evidence
into an accepted “record defect”. Those are higher-precedence requirements.

**Follow-up:** reconcile the stopping predicate with the goal and define whether
independent repeated review of a stable artifact can count. Explicitly state how
documentation-only commits affect coverage. This catalogue is not an AC10 round
acceptance or a new periodic-review tag. The amendment's historical counts were
read as its claims, not independently recounted in this bounded addendum.

The preceding `664f2b93` contains exactly the initial staged sandbox delta already
inspected in this review; R14 remains a declared cross-launch limitation. Neither
commit changes the runtime/adapter implementation behind the reproduced findings.
The review count becomes **48 commits since `review-1030`**, leaving two commits
before the hard interval. Root gate runs are working-checkout evidence across
this concurrent change, not a detached, immutable-checkout qualification.

### Additional low-priority and forward-contract items

- **Launcher input limit:** `Launch.java:32–74` has four arrays of length 32,
  no growth/cap diagnostic, and no documented `--set-*` limit. A 33rd setting
  reaches an array bounds error. Add 32/33 and missing-value CLI tests when
  publishing the usage path. Source inspection only; no launcher probe was run.
- **Missing exported target:** replacing a bundle reference with
  `C1Prim.noSuchExport` still passes admission because R3.3 checks the module.
  This respects the narrower current rule. An executable linker must check the
  symbol when cross-module call lowering is introduced.
- **Required-feature discovery:** synthetic STG-shaped Float identity and
  three-slot argument inputs can classify ACCEPT without a `requires` header.
  These are outside the frozen corpus, not fresh GHC-produced qualification
  evidence. Representation-based feature discovery must accompany a widened
  adapter contract.
- **Patch navigation:** `patches/ghc/series` says no patch exists, while the
  built hook patch is retained under
  `oracle/0002/evidence/2026-09-06-overlay-built/`. Point the supported build
  workflow to the actual immutable patch before onboarding new contributors.

## 4. Checks, controls, and limits

The commands below ran through the local `run_bounded.py` wrapper. Its command
line is `python3 .agent-runs/codebase-review-2026-09-08/run_bounded.py LABEL COMMAND...`.
The underlying exact argv, exit code, elapsed wall time, and output bytes are
retained as `LABEL.json` and `LABEL.log` in that directory. A zero probe exit
means the reproducer ran successfully, not that the tested property held.

| Command | Result | Meaning |
|---|---|---|
| `make doctor review-status resources` | Exit 0 | Tools discovered; 46 commits since review tag; resource guidance printed. |
| `make check` | **Exit 2**, 534.76 s | Validation/source checks and 347 adapter/JSTG tests passed. Backend: 234 tests, one failure, at the environment census threshold (R18). Later prerequisites were not reached. |
| `make -C .worktrees/0004-review-security-20260908 adapter-tests` | **Exit 2**, 14.89 s | Clean baseline: adapter 76 and identity 31 passed; sentinel 18 tests had one failure, `DisabledEvidenceTests.test_real_evidence_passes`, because `Sentinel.o`/`Sentinel.hi` were absent. JSTG suite not reached. |
| `make ready` | **Exit 2**, 50.25 s | Classfile and deadlock spike gates completed; FFI cases/controls ran, then frozen artifact comparison failed (R19). Later spikes and the `check` prerequisite were not reached. |
| `python3 -B .agent-runs/codebase-review-2026-09-08/probe_compiler.py` | Exit 0, 45.41 s | Independently reproduced swap tuple order, combined-pool preflight admission, and malformed shard parsing. |
| `python3 .agent-runs/codebase-review-2026-09-08/probe_runtime.py` | Exit 0 after correcting probe source-list dependencies | Compiled repository models plus probes with JDK 25; ran probes under `sandbox-exec` and `java -Xverify:all`. No repository source was changed. |

The 14 targets skipped by the failed backend prerequisite were then run
independently, without rerunning the already completed suites:

```sh
make -k foundation-tests corpus-phase-check progress-report-check \
  supervisor-launch-check nix-realization-evaluate-check \
  d9c-attribution-probe-check phase0-ac6-check-unsoundness-check \
  host-link-serial-jobs-check no-live-authorized-check \
  goal-status-consistency-check manifest-inputs-check \
  no-tracked-build-artifacts-check supervise-realization-check native-ghc-recipe
```

This invocation **exited 0 in 321.26 seconds**. Its unittest summaries report
1,484 test executions and two declared skips: a superseded thirteenth-remediation
case and a retired immutable-evidence race reproducer with named replacement
coverage. These are executions, not a claim of 1,484 distinct semantic properties.
Across the separate working-checkout invocations, **17 of 18 `check` targets
passed**; `backend-tests` failed. This does not turn the actual `make check` or
`make ready` exits into success.

The first runtime-probe compilation omitted FFI `Defects`/`Native` dependencies
and failed compilation; including the existing FFI source set fixed the probe
harness. This was not a repair to the reviewed implementation.

Exact runtime observations:

```text
Weak/wait graph:        key=true  value=false state=CLEARED
Explicit-key control:  key=true  value=true  state=ACTIVE
Dead-key control:      key=false value=false state=CLEARED
Erased closure:        findings=0 unresolved=0
Typed hidden closure:  findings=1 unresolved=0
Nested attachment:     same=true outer-present=false
Single attachment:     single-present=true single-detached=true
```

Security-review probes additionally reproduced the orphan, semantic-status
replacement, and silent timeout behavior described in R01/R03/R04. The coordinator
independently repeated the first two in `probe_supervision.py` (exit 0, 0.68 s):
one surviving child despite reported absence; failed report saved as completed. Their exact
snippets and limitations are preserved in `security-report.json`. The coordinator
also repeated the synthetic environment retention check; no real
credential or network access was used as a test input.

The clean-checkout sentinel failure is the previously recorded H8; it is newly
reproduced here, not a newly discovered backend regression. Historical provenance
is also not exhaustively gated: `tests/foundation/UNGATED-PROVENANCE.json` records
118 intentionally ungated modules. A gate run must not count those as executed.
Full native-GHC rebuilds, cross-host replay, multi-platform qualification, package
compilation, and a long RTS/JMM stress campaign were not run: these exceed this
bounded catalogue task or require capabilities the active goal has not built.


Final report verification: `make validate review-status resources` exited **0**
in **47.03 seconds**, all report links resolved, and no review-created worktree
remained. The final observed HEAD was `e000a8b7`; 48 commits had accumulated
since `review-1030`. No implementation working diff was present.

The initial `make doctor review-status resources` invocation exited zero:
Nix-provisioned Git, GNU make, Python 3.12.14, Nix and the coordinator executable
were found; 46 commits had accumulated since `review-1030`; reported RAM was
32 GiB and filesystem free space about 828 GiB. Doctor checks command discovery,
not full version correctness. Review planning is due; no new review tag is
created by this catalogue.

The coordinator used the already active Nix-provisioned tools, sanitized child
environments, one test/build job at a time, process-group cleanup, a 1,800-second
wall cap, a 120-second output-silence cap, and a 64 MiB log cap per gate invocation.
These review caps do not modify project build defaults. Runtime or memory peaks
not measured by the review harness are not claimed. Other pre-existing host
processes were not treated as review-owned or terminated.

## 5. Recommended order of work

1. Preserve the failing supervision, weak/wait and erased-reference reproducers. Fix R01–R05, R08 and R15 in
   bounded slices with positive, negative and regression coverage and fresh
   review of the fixes. Keep specialized Goal 0020 guarantees separate from the
   older general wrappers.
2. Repair nested foreign attachment before relying on that model. Repair the
   corpus surrogate and execute the same fixture that the corpus
   coverage test claims. Close the clean-soak lifecycle gap.
3. Reconcile the Goal 0004 ledger and required deliverables. Decide explicitly
   whether class sharding, dispatcher and info/shape skeleton belong in its
   completion or require a separately committed scope revision.
4. Establish a reproducible clean-checkout gate and a short usage path. Separate
   live regression tests from historical evidence assertions without silently
   deleting failed history or weakening protected criteria.
5. Before Goal 0005, extend the JSTG contract with executable bodies and required
   features; bind actual frontend output to backend input; implement checked
   cross-module loading and the explicit dispatch/continuation boundary. Add a
   native differential test through the complete path.
6. Keep broad RTS/library/FFI/ecosystem implementation and performance work behind
   their goal prerequisites. Measure phases before any performance change.

A green local suite would be useful evidence for the tested surface. It would
not resolve the reproduced supervision defects, repair runtime-model composition,
or supply the missing end-to-end compiler path.

## 6. Retained evidence and disposition

The final deliverable is this catalogue. It records 20 numbered entries: seven
high-severity findings (R01–R05, R08, R15), nine medium findings, one low operational
item, two declared bounds, and one addendum requiring a governance decision.
Severity is the review assessment; formal goal acceptance remains with the
coordinator and the protected contracts.

The local review directory retains the initial status/patch, three validated
structured task contracts, three validated reviewer reports, the compiler/runtime
notes, exact gate logs and exit records, FFI replay artifacts, and runnable probe
sources. Both report-author worktrees and the read-only worktree are removed
after copying their notes; their baseline branches remain local. Other sessions'
worktrees, pre-existing evidence and concurrent commits are untouched.

No source fix, oracle rewrite, acceptance transition, review tag, commit or push
was performed by this review. The report is left uncommitted because the gates
are red and the shared branch changed during the audit. Review completion means
delivery of this evidence-backed catalogue; it does not mean the listed defects
or Goal 0004 are complete. The next useful checks are the failing-first follow-up
tests named beside each finding and a clean-checkout gate after its prerequisites
have an approved reproducible preparation path.
