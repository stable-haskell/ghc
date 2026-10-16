# M1 hook outcome (`0028-m1hook`): production pass-service caller + 4-probe consumer

Base: `92367ec5c9728b9c74e62ab3318b6a3a507539f5` + intaken M1 fileset
(Scheduler/WeakTrace hunks applied with zero conflicts; seed files
byte-identical between the retained M1 worktree and the coordinator parent).
Built against base (pre-r5corr) Fiber signatures; checking-mode legs use
`checking=false` only. No branch (worktree git metadata is read-only in this
sandbox); changes are uncommitted for coordinator integration. No push.

## 1. Production caller wired

* `Weak.servicePassIfOwed(sched, parked)` (`jvm/rts/src/ghcjvm/rts/Weak.java`):
  owed (trigger or explicit request) runs the real
  `ThreadCensus.collect(sched, parked)` over `WeakSnapshotTaker.take` /
  `WeakTrace.runPass`; nothing owed returns `null`. Mutator-context calls
  stay forbidden (loud pass gate); `mk`/`mkNoFinalizer`/`addC` unchanged.
* `Weak.requestPass()`: the `performGC`-route half. Sets the same owed flag
  so the next BLOCK boundary collects even with an empty registry. The
  requesting primop (Spec/Primops/admission/dispatch) stays coordinator-owned.
* `Scheduler.serviceBlockBoundaryPass(blocked)` + call in `runOne`'s `BLOCK`
  arm (`jvm/rts/src/ghcjvm/rts/Scheduler.java`): services only single-cap
  schedulers at well-formed boundaries (BLOCKED + resume descriptor);
  multi-cap, malformed, or un-owed cases skip with the owed pass preserved
  (never throws out of the loop). Claimed deaths are retained in
  `pendingWeakDeaths` for the owed coordinator-owned Haskell-finalizer
  scheduling follow-up (`drainWeakDeaths()`); C finalizers already ran in
  the pass. `WeakResume.java` evaluated, unchanged (bounce contract intact).
* `jvm/rts/test/ghcjvm/rts/WeakPassServiceCheck.java` (new, 38 legs):
  trigger-crossing proves no mutator-context collect; real `stepCapability`
  dispatch into the BLOCK arm proves pending-clear, registry sweep (257),
  census publish (DONE id excluded), and death retention (257); plus
  explicit-request service with zero deaths, multi-cap skip, malformed
  skip, idle no-op, and null/gate refusals.

## 2. Compiled-Haskell consumer verdicts (4 M1 probes)

Toolchain: frontend compiled from tree sources with the pinned oracle GHC
9.14 (`4239868a…`, manifest match; staged sources byte-identical to the
reference build tree); `javac --release 25 -Xlint:all -Werror` jars include
the hook; `jstg2` + recorded `jsonschema` closure; OUTROOT-contained,
`timeout`-bounded, `-Xmx1g`.

| Probe | Export | Validate | Compile | Link | JVM run |
|---|---|---|---|---|---|
| ListThreadsMvarGated | PASS (38,462 B) | PASS | entries refused: base externals not in program | REFUSED exit 3 (`$fMonadIO … not in the program`) | STAGED |
| ListThreadsDoneKept | PASS (28,038 B) | PASS | same shape | REFUSED exit 3 (same) | STAGED |
| ListThreadsArrayKeeps | PASS (34,070 B) | PASS | same shape | REFUSED exit 3 (same) | STAGED |
| ListThreadsDropped | PASS (32,600 B) | PASS | same shape | REFUSED exit 3 (same) | STAGED |

Admission micro-probe (primop-direct `listThreads#` entry, no base
imports): `refused ListThreadsEntry.entry: primop listThreads# is not
supported` — isolates the registration gap from the base-bundle gap.

Owed (both coordinator-owned, both outside this lease): (a) a base /
ghc-internal JSTG bundle — no base documents exist anywhere, so NO
base-importing `Main.main` can link yet, not just these four; (b)
`listThreads#` Spec/Primops/admission registration (Primops remains the
refusing table). When both land, the entry point is
`java -Xmx1g -cp ghc-jvm-rts.jar ghcjvm.rts.Main --io PROGRAM.jar Main.main`.
Native O0/O1 captures for the 4 probes stay coordinator-owned (heavy lease).

## 3. Evidence (exact commands, all `timeout`-bounded, `-Xmx1g`)

* `javac --release 25 -Xlint:all -Werror -sourcepath jvm/rts/src …`
  ThreadCensus/ThreadObserveOps/ThreadObserveCheck/WeakPassServiceCheck:
  rc=0. `WeakPassServiceCheck`: `weak-pass-service-checks 38`, rc=0.
* `ThreadObserveCheck`: `threadobserve-checks 72`, rc=0 (M1 retained).
* Compiler narrow build rc=0; `ThreadObserveEmitCheck family`: 
  `threadobserve-emit-checks 30`, rc=0 (M1 retained).
* `ThreadIdSeamCheck`: `threadid-seam-cases PASS`, rc=0.
  `OwnershipCheck` rc=0. `DelayCheck`: `138 passed, 0 failed`.
* `WeakCheck`: `failed: [r1.claim-aborts, r4.two-control]`, rc=1 —
  PRE-EXISTING (identical on M1-only without the hook; M1 census staging
  burns the legs' tiny edge budgets: `scan edge budget 1 exceeded` vs
  expected `claim`). M1/coordinator triage; not weakened, not touched.
* Export: `ghc-jvm-frontend --jstg-out … -O0 -no-link -outputdir …` × 4:
  rc=0. Validate: `python3 -m jstg2` × 4: rc=0. Compile: `ghcjvm.compiler.Main
  --jar …`: rc=0 with entry refusals. Link: `ghcjvm.rts.Main --link-only --io
  … Main.main` × 4: rc=3 (quoted above). Nix builds unavailable in-sandbox
  (no daemon socket); frontend built by replaying `nix/ghc-jvm-frontend.nix`
  with the pinned oracle.

## 4. Unresolved / owed

* Death-action scheduling follow-up: retained, never dropped
  (`drainWeakDeaths`); scheduling fibers is coordinator-owned.
* Multi-cap pass service: skipped by contract until the multi-cap
  handshake; owed passes survive for a later single-cap boundary.
* Full-program JVM verdicts: staged on (a) base JSTG bundle, (b)
  `listThreads#` registration, (c) native oracle captures (heavy lease).
* `WeakCheck` r1/r4 pair: pre-existing M1 budget interaction, staged for
  M1/coordinator triage.
