# Goal 0004 interface, path and ownership map

Required by the goal's pre-execution reconciliation gate, step 5: *"Fill in and
commit an interface/path/ownership map for existing relevant code before broad
changes."* Written before any Goal 0004 implementation. Steps 6 (freeze) and 7
(mark `active`) remain the governor's.

Every path below was checked with `ls` against `ac5d6c73` before it was named.
A path that is not in the tree is labelled ABSENT, not invented.

Ownership words used here, matching the Goal 0003 map plus the Goal 0004
request:

| Word | Meaning |
|---|---|
| FROZEN | pin, contract, or artifact 0004 may read and must not edit |
| FIXTURE | committed input/output used as a test oracle; read-only to implementers |
| INPUT | existing code 0004 consumes; not rewritten as part of the kernel |
| PRECEDENT | spike or adapter code that demonstrates a bound; not the kernel |
| IMPLEMENTABLE | empty or placeholder surface the kernel is allowed to fill |
| PROTECTED | lease-enforced; `scripts/agent_leases.py` refuses an allow that overlaps |

`PROTECTED` is not an alternative to the others. It is a lease overlay: a
leased agent cannot write the path even if a task list names it.

## What already exists, and what Goal 0004 must not disturb

Goal 0004 is the JVM bytecode backend kernel. It consumes validated JSTG v1 and
must emit verifier-correct classfiles with a minimal runtime skeleton. The
pieces that exist today:

### JSTG v1 reader (the kernel's input)

| Path | Role today | Ownership under 0004 |
|---|---|---|
| `docs/spec/JSTG-V1.md` | normative v1 rules | **PROTECTED + FROZEN** — lease prefix `docs/spec/`; 0004 does not amend v1 |
| `patches/ghc/jstg/canonical.py` | one `Bundle` dataclass, one `parse` | INPUT — the only semantic model (R1.6 / AC9) |
| `patches/ghc/jstg/features.py` | magic, `KNOWN_HEADERS`, empty `SUPPORTED_FEATURES` | INPUT — admission before lowering |
| `patches/ghc/jstg/validate.py` | semantic checks named against the spec | INPUT — "consumes only validated JSTG" |
| `patches/ghc/jstg/cli.py` | `validate` / `pretty` / `diff` / `canonicalize` / `hash` / `feature-inventory` / `fuzz` | INPUT — tool, not the kernel |
| `patches/ghc/jstg/view.py` | pretty and semantic-diff views over `Bundle` | INPUT |
| `patches/ghc/jstg/schema.py` | generates `schemas/jstg-v1.schema.json` from `features.py` + `canonical.py` | INPUT — do not hand-write a second schema |
| `schemas/jstg-v1.schema.json` | generated JSON Schema + feature registry | INPUT — regenerate via `schema.py`, do not edit by hand |
| `docs/policy/JSTG-VERSION-POLICY.md` | version/migration policy | FROZEN |
| `patches/ghc/corpus/observed/bundle.txt` | golden v1 document | **FIXTURE, read-only** |
| `patches/ghc/corpus/observed/C1Prim-stg.txt` (and the other six `*-stg.txt`) | post-unarise dumps the bundle digests | **FIXTURE, read-only** |
| `oracle/0002/corpus/C1Prim.hs` (and the other six) | corpus sources | **FIXTURE, read-only** + **PROTECTED** (`oracle/0002/corpus/`) |

The kernel's acceptance criterion is: reject an unvalidated or
feature-mismatched bundle. That means `features.check` then `validate`, then
lower. It does not mean re-parsing STG dumps or calling `refuse.py`.

### Adapter / identity (adjacent, not the kernel)

| Path | Role today | Ownership under 0004 |
|---|---|---|
| `patches/ghc/adapter/refuse.py` | STG form classifier | INPUT — already ran; its verdicts are in the bundle `status` records |
| `patches/ghc/adapter/bundle.py` | Goal 0002 bundle writer | PRECEDENT — superseded as a writer by the v1 canonical form |
| `patches/ghc/identity/identity.py` | `module.occ` scheme, `extract` | INPUT — linking names come from `export` / `ref` records |
| `patches/ghc/identity/boundary.py` | GHC-internal import deny for `backend/` | UNCHANGED — 0004 fills `backend/` and must still fail this scan |

`boundary.py` states `backend/` is the general-backend tree (Goal 0004) and
must contain at least one scanned file. That file today is
`backend/src/Placeholder.java`.

### Bytecode emitter spike (the closest existing kernel)

`docs/architecture/SPIKE-LANGUAGE-IS-NOT-BACKEND-LANGUAGE.md`: the spikes are
written in Java for review; the backend emits bytecode. `spikes/classfile` is
already bytecode synthesis via the JDK 25 Class-File API.

| Path | Role today | Ownership under 0004 |
|---|---|---|
| `spikes/classfile/src/ghcjvm/classfile/Ir.java` | ordered IR; `ArrayList` only; no HashMap | PRECEDENT — spike IR, not the Goal 0004 JVM IR |
| `spikes/classfile/src/ghcjvm/classfile/Limits.java` | seed `20260821`, method `65535`, pool `65535`, split block `8000`, N=`30` | FROZEN pins, sourced from `oracle/0001/contract.json` |
| `spikes/classfile/src/ghcjvm/classfile/Generator.java` | `Random(20260821)` adversarial bodies | PRECEDENT |
| `spikes/classfile/src/ghcjvm/classfile/Splitter.java` | method split + pool shard, before emission | PRECEDENT for "split/shard planning before emission, not retry-after-failure" |
| `spikes/classfile/src/ghcjvm/classfile/Emitter.java` | `ClassFile.of().build(...)` | PRECEDENT for the pinned `bytecode_library` |
| `spikes/classfile/src/ghcjvm/classfile/Verifiers.java` | library `ClassFile.verify` + `java -Xverify:all` | PRECEDENT for the verification pipeline |
| `spikes/classfile/src/ghcjvm/classfile/LoadCheck.java` | load classification: missing file is not a rejection | PRECEDENT — JVM-006 used to score an unwritten class as verifier evidence |
| `spikes/classfile/src/ghcjvm/classfile/Options.java` | R7 defect switches (`noSplit`, `noShard`, `badStack`, `embedPath`, `skipReject`) | PRECEDENT |
| `spikes/classfile/src/ghcjvm/classfile/Structural.java` | source scan for determinism holes | PRECEDENT |
| `spikes/classfile/src/ghcjvm/classfile/JvmCases.java` | JVM-001..006 | FIXTURE of the spike, not 0004's corpus |
| `spikes/classfile/src/ghcjvm/classfile/JvmMain.java` | suite + `--negative` | PRECEDENT |
| `spikes/classfile/Makefile` | `check: test negative`; `--release 25`; `-Xverify:all` | INPUT to `spikes-build-check` via `scripts/run_spike_gates.py` (`GATE_TARGET["classfile"] = "check"`) |
| `spikes/classfile/README.md` | frozen pins, how to run | INPUT |
| `spikes/classfile/out/jvm-outcomes.txt` | tracked spike artifact | **FIXTURE, read-only** — `make clean` in a spike must not delete tracked results |

The profile pin that makes the Class-File API the library, not ASM:

`profiles/initial-profile.json` → `"bytecode_library": "jdk-25-classfile-api"`,
`"jdk_profile": "jdk-25"`, `"classfile_major": 69`, `"machine_model": "jvm64"`.
Schema: `schemas/profile.schema.json`. Both the instance and the schema exist.
The instance is **PROTECTED** (`profiles/initial-profile.json` is in
`PROTECTED_PREFIXES`).

### Explicit stack spike (block ABI / bounce / banks)

ADR 0002 is ACCEPTED WITH BOUNDS. INV-STACK-001..005 / I-010..014. Goal 0004
must not put unique Haskell state in Java locals at a safe point, and must not
use `StackOverflowError` as Haskell overflow.

| Path | Role today | Ownership under 0004 |
|---|---|---|
| `spikes/stack/src/jvmghc/spike/stack/Rt.java` | Fiber, Frame, Stack, Closure, banks, capability | PRECEDENT for the runtime skeleton |
| `spikes/stack/src/jvmghc/spike/stack/Machine.java` | dispatcher, bounded direct-call, bounce, thunk/BH | PRECEDENT — `accelDepth == 0` at every safe point |
| `spikes/stack/src/jvmghc/spike/stack/Thresholds.java` | fuel `64`, accel frames `256`, logical stack `10000` | FROZEN — read from `oracle/0001/contract.json` at startup |
| `spikes/stack/src/jvmghc/spike/stack/Verifier.java` | STACK-004 static verifier | PRECEDENT for "JVM IR is testable independently of bytecode-library objects" |
| `spikes/stack/src/jvmghc/spike/stack/probe/SafePointApi.java` | generated-code surface the verifier reasons about | PRECEDENT — "exactly what a code generator would emit, not a mock" |
| `spikes/stack/src/jvmghc/spike/stack/probe/GoodBlock.java` | compliant block | PRECEDENT |
| `spikes/stack/src/jvmghc/spike/stack/probe/DeadLocalBlock.java` | unique live state only in a Java local | PRECEDENT (negative) |
| `spikes/stack/src/jvmghc/spike/stack/probe/HiddenLocalBlock.java` | hidden local | PRECEDENT (negative) |
| `spikes/stack/src/jvmghc/spike/stack/probe/HiddenStackBlock.java` | hidden Java stack | PRECEDENT (negative) |
| `spikes/stack/src/jvmghc/spike/stack/probe/HandlerBlock.java` | handler | PRECEDENT |
| `spikes/stack/src/jvmghc/spike/stack/probe/MergeBlock.java` | merge | PRECEDENT |
| `spikes/stack/src/jvmghc/spike/stack/HostEnv.java` | invocation measurement (`-Xss`, JIT) | INPUT — STACK joint is conditioned on host invocation |
| `spikes/stack/src/jvmghc/spike/stack/Cases.java` | STACK-001.. | FIXTURE of the spike |
| `spikes/stack/src/jvmghc/spike/stack/Cases2.java` | remaining cases | FIXTURE of the spike |
| `spikes/stack/Makefile` | `check: build forbidden run negative` | INPUT to `spikes-build-check` |
| `spikes/stack/results/stack-cases.txt` | tracked artifact | **FIXTURE, read-only** |

Goal 0004 non-goals forbid general thunk/PAP/exception/scheduler semantics.
The kernel still needs the *skeleton*: fiber, explicit stack, argument/result
banks, bounce, dispatcher statuses. Those names already live in `Rt.java` and
in `docs/architecture/RTS-SEMANTICS.md` §1.

### Storage spike (host objects; no packed guest heap)

ADR 0003 CONFIRMED WITH BOUNDS. Packed guest heap remains prohibited
(INV-HEAP-004 / I-044) unless a new ADR says otherwise. Goal 0004 must emit
ordinary JVM objects.

| Path | Role today | Ownership under 0004 |
|---|---|---|
| `spikes/storage/src/ghcjvm/storage/HostNode.java` | host-object comparand | PRECEDENT |
| `spikes/storage/src/ghcjvm/storage/Slab.java` | handle/slab measurement comparand, no reclamation | PRECEDENT — not a proposed representation |
| `spikes/storage/src/ghcjvm/storage/Fixture.java` | workload fixture | PRECEDENT |
| `spikes/storage/src/ghcjvm/storage/Bench.java` | microbench driver | PRECEDENT |
| `spikes/storage/README.md` | "no semantic property was tested" | INPUT — STOR-001 is PASS-WITH-BOUND |
| `spikes/storage/VERDICT.md` | joint verdict | INPUT |
| `spikes/storage/results/storage-measurements.txt` | tracked timings | **FIXTURE, read-only** (values are variable; keys are not) |
| `spikes/storage/results/host-config.txt` | host configuration | **FIXTURE, read-only** |
| `spikes/storage/Makefile` | `check: build forbidden run fault` | INPUT to `spikes-build-check` |

### Other runtime-shape spikes (depended on, not implemented here)

Goal 0004 non-goals: no scheduler, no FFI, no reachability pass. These spikes
still constrain the kernel's *shape*.

| Path | Role today | Ownership under 0004 |
|---|---|---|
| `spikes/reachability/src/ghcjvm/reachability/Heap.java` | semantic vs administrative roots | PRECEDENT — I-040 |
| `spikes/reachability/src/ghcjvm/reachability/HeapObject.java` | classified object | PRECEDENT |
| `spikes/reachability/src/ghcjvm/reachability/SemanticPass.java` | HRP | PRECEDENT — not a 0004 deliverable |
| `spikes/deadlock/src/ghcjvm/deadlock/World.java` | heap + wait + native-frame tables | PRECEDENT |
| `spikes/deadlock/src/ghcjvm/deadlock/WaitRecord.java` | wait resource | PRECEDENT |
| `spikes/deadlock/src/ghcjvm/deadlock/NativeFrame.java` | native frame | PRECEDENT |
| `spikes/ffi/src/jvmghc/spike/ffi/Rt.java` | capability / fiber / foreign frame (spike-local) | PRECEDENT — 0004 does not implement FFI |
| `spikes/ffi/src/jvmghc/spike/ffi/Cases2.java` | FFI-006..010; 1-in-18 start-order race lives here | PRECEDENT / hazard source |
| `spikes/ffi/Makefile` | `check`; comment on the 1-in-18 race | INPUT to `spikes-build-check` |
| `spikes/ffi/results/ffi-cases.txt` | tracked artifact; `samples=` is now graded | **FIXTURE, read-only** |

### Profile, contracts, invariants

| Path | Role today | Ownership under 0004 |
|---|---|---|
| `profiles/initial-profile.json` | named compatibility profile | **PROTECTED + FROZEN** |
| `schemas/profile.schema.json` | profile schema | FROZEN (governor-owned schema tree; not in `PROTECTED_PREFIXES` as a prefix, but 0004 must not silently retarget the library or JDK) |
| `oracle/0001/contract.json` | Goal 0001 frozen experiment contract, including classfile pins | **PROTECTED** (`oracle/0001/contract.json`) |
| `docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md` | same pins in prose | **PROTECTED** |
| `docs/adr/0002-explicit-semantic-stack.md` | explicit stack | FROZEN decision |
| `docs/adr/0003-host-objects-with-semantic-reachability.md` | host objects | FROZEN decision |
| `docs/adr/0006-versioned-compatibility-profiles.md` | every build names the profile | FROZEN decision |
| `docs/architecture/INVARIANTS.md` | I-001..I-063 | FROZEN |
| `docs/architecture/COMPATIBILITY-CONTRACT.md` | claim format | FROZEN |
| `docs/architecture/SELECTED-SEMANTICS.md` | S-1.. platform selections | FROZEN |
| `docs/architecture/RTS-SEMANTICS.md` | capability, fiber, banks, `<clinit>` | FROZEN — I-023 / INV-RTS-003: no Haskell CAF in `<clinit>` |
| `docs/architecture/SPIKE-LANGUAGE-IS-NOT-BACKEND-LANGUAGE.md` | spikes are models | FROZEN modelling note |
| `docs/testing/GOAL-0002-FREEZE.md` | Goal 0002 freeze | **PROTECTED** (exact file + `_per_goal_protected`) |
| `docs/testing/GOAL-0003-FREEZE.md` | Goal 0003 freeze | **PROTECTED** |
| `docs/testing/GOAL-0001-FREEZE.md` | — | **ABSENT** as a file. The lease still protects the *path* because `_per_goal_protected()` derives `docs/testing/GOAL-{id}-FREEZE.md` for every id in `state/goal-state.json`. Do not create it here (step 6 is the governor's). |
| `state/goal-state.json` | 0004 is `ready`; 0003 is `complete` (2026-09-07) | **PROTECTED** — this map does not change it |

### Where the kernel will be written

| Path | Role today | Ownership under 0004 |
|---|---|---|
| `backend/src/Placeholder.java` | Goal 0002 AC2 placeholder so `boundary.py` cannot pass an empty scan | IMPLEMENTABLE — this is the general-backend tree `boundary.py` already names |
| `runtime/` | — | **ABSENT**. `boundary.py` treats it as optional, Goal 0005+. See unclassified below. |

## Lease protection a Goal 0004 delegate cannot override

From `scripts/agent_leases.py` `PROTECTED_PREFIXES` plus `_per_goal_protected()`
(one evidence prefix and one freeze-file path per declared goal id):

- `goals/`, `docs/adr/`, `docs/spec/`
- `oracle/expected/` (directory exists)
- `oracle/protected/` (ABSENT as a directory; still a lease prefix)
- `oracle/0001/contract.json`, `oracle/0001/src/`, `oracle/0001/evidence/`
- `oracle/0002/corpus/`
- per-goal evidence prefixes, including `oracle/0004/evidence/` even though
  `oracle/0004/` is ABSENT today
- `docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md`
- `docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md`
- per-goal freeze paths (the file need not exist; the path is denied)
- `state/goal-state.json`, `sources/manifest.json`, `profiles/initial-profile.json`
- `artifacts/native-ghc/`, `AGENTS.md`

A lease `allow` that overlaps any of these raises `LeaseError`. That is why
`oracle/*/evidence`, `docs/testing/GOAL-*-FREEZE.md` and `docs/spec/` cannot be
written by a leased agent.

Default extra deny, carried from the Goal 0003 map and still right:

- `nix/` — Goal 0020 oracle harness
- `patches/ghc/corpus/observed/` — pinned dumps and `bundle.txt`
- `spikes/*/results/` and `spikes/classfile/out/` — tracked spike artifacts

## Operational hazards carried forward (measured, not invented)

1. **`.cache/` is absent in worktrees, and tests skip silently.** Isolated
   worktrees do not carry the parent tree's `.cache/`.
   `oracle/0003/evidence/2026-09-06-view-diff-integration/REVIEW.md` records
   the rule: re-run in the main checkout, "not the worktree, where `.cache/`
   is absent and tests can skip silently." A 0004 green in a worktree is not
   a green. Re-run the gate in the main checkout.

2. **FFI 1-in-18 start-order race.** `Makefile` `spikes-build-check` says
   "FFI-005 1-in-18 start-order flake is NOT hidden: if it fires, ready is
   red." The mechanism is in `spikes/ffi/src/jvmghc/spike/ffi/Cases2.java`
   (B completing before A enters). `e16190ae` ordered the observer; samples=
   is now graded (`scripts/compare_spike_artifacts.py`). Goal 0004 does not
   implement FFI, but `make ready` still runs this spike. A red `ready` during
   0004 work may be this race, not the kernel. Do not "fix" it by weakening
   the comparer.

3. **`validate_handoff` NO LONGER dominates `make check`.**
   *Corrected 2026-09-06 (periodic review 871, L2). This paragraph said the
   walk is `ROOT.rglob` over thousands of tracked files and told you to budget
   `make check` as "validate first, then the rest". That was true when the map
   landed at `b99e5a17` and false four commits later.*

   `43fd9d1f` replaced the `rglob` with an `os.walk` that deletes skip
   directories from `dirnames` BEFORE descending, so the tree is pruned rather
   than stat-ed and post-filtered. Measured after: **6.5 s**, against roughly
   600 s before. Timing is still off unless `VALIDATE_HANDOFF_TIMING=1`.

   So do NOT budget validate as the long pole. This document exists to tell the
   next goal's agents where wall time goes, and for four commits it told them
   the opposite of the truth -- which is the cost of writing a performance note
   about code that is still moving.

4. **`patches/ghc` suites were outside the gate until `b685a089`.** Periodic
   review H2, recorded in
   `oracle/0003/evidence/2026-09-06-periodic-review-819/FINDINGS.md`:
   `make check` mentioned `patches/ghc` nowhere, so 192 tests (adapter /
   identity / sentinel / jstg) ran in no gate while completion records cited
   "`make ready` green". Fixed by `adapter-tests` in the root `Makefile` and
   by `tests/foundation/test_gate_covers_all_suites.py`. A 0004 suite added
   under `patches/ghc/` or `backend/` is invisible to `make check` until a
   target names it. Add the target in the same commit as the first test, or
   the class H2 named repeats.

Also still true from the Goal 0003 map, and still load-bearing:

- Corpus Make targets rewrite committed files unless `OUT`, `BUILD` and `EMIT`
  are all redirected.
- `make hashes` then `make ready`; do not touch the tree during the run.
- A task notification's exit code is not the gate's.
- Grep the CLASS, not the instance.

## Open inputs Goal 0004 inherits (not this map's to close)

- Goal 0003 is `complete` in `state/goal-state.json` as of 2026-09-07, and 0004 is `ready`
  until 0003 completes. This map does not change that.
- `int2Addr#` / `addr2Int#` remain UNRESOLVED. If lowering needs them, that is
  the goal's own stop condition: "JSTG lacks necessary lowering metadata;
  return to Goal 0003 through explicit revision."
- Direct-call fuel is frozen at 64 (`Thresholds.DIRECT_CALL_FUEL` /
  contract). Goal 0004 non-goals: "No direct-call optimization beyond a
  trivial proven leaf case."
- `SUPPORTED_FEATURES` is empty. A bundle with `requires=` anything is
  refused. The kernel must not start implementing reserved features from
  spec §6 (`safepoints`, `casts`, `ffi`, `concurrency`, `unboxed-shapes`,
  `sized-numerics`, `hierarchical-modules`) under a 0004 flag.

## Surfaces this map could not classify

1. **Where the minimal runtime classes live.** The goal lists "Minimal runtime
   classes: profile manifest, info/shape table, fiber result banks,
   dispatcher, strict closure/value forms, launcher." `backend/` exists and
   is the deny-root `boundary.py` already calls "the general-backend tree
   (Goal 0004)". `runtime/` is ABSENT and documented as Goal 0005+. Putting
   the skeleton in `backend/` vs creating `runtime/` now is a governor
   layout decision, not something this map can invent.

2. **Whether `spikes/classfile` `Ir` is reused.** The spike IR is a test
   generator's shape enum (`STRAIGHT` / `SWITCH` / `POOL` / `NEST` /
   `MALFORMED`), not a JSTG lowering. Goal 0004 requires "JVM IR separate
   from JSTG and bytecode-library APIs." Reuse vs replace is a step-6 freeze,
   not a step-5 ownership call. Until that freeze, treat `Ir.java` as
   PRECEDENT only.

3. **`schemas/profile.schema.json` vs lease protection.** The *instance*
   `profiles/initial-profile.json` is in `PROTECTED_PREFIXES`. The *schema*
   is not. A 0004 change to classfile major, bytecode library, or machine
   model would be a compatibility-contract change and needs an ADR, whether
   or not the lease would catch a schema edit.
