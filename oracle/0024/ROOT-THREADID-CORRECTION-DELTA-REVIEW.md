# ThreadId correction delta: WIP, three consequential HIGH findings

Bounded read-only changed-delta review against `6b1834e2` and the carried report
`/tmp/ROOT-THREADID-CONTRACT-REVIEW.md` (SHA256 `229ec7e4…0348e3c7`).
No source changes, builds, Java/GHC/native execution, network or delegation.
This is a WIP source verdict, not final integration approval or qualification.

## Byte binding and scope

W = `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-0028-standalone-adopt`.
HEAD/base inspected: `6b1834e237fd01b7460fbf20ace9e2ddd5ef2d0c` plus working
changes. Snapshots: `/tmp/root-threadid-correction-inputs/`; complete SHA256
index there. Drift check after review found no changes to the saved files;
Main was still preparing the delta, so later bytes need a delta check.
Read the complete changed portions of Scheduler/Fiber/RootSnapshot/
WeakSnapshotTaker/WeakTrace/ADR0023, complete new ThreadId and 474-line
ThreadIdSeamCheck, and directly affected Main/newRoot test call sites plus
new Make leaf. Unrelated Admission/frontend/trace work was excluded.

R = `jvm/rts/src/ghcjvm/rts`; T = `jvm/rts/test/ghcjvm/rts`.
Exact inspected hashes, relative to W:

```
fed008b6250aae930397969f9bdf82a26a949f3a53624ec5208db1d6491da541 docs/adr/0023-threadid-representation.md
aa7db5b9ed34988c27a588222d87ae1c56e878e75ee94c28bf264590f22d1c81 R/Fiber.java
5694323ad4bf5ca842aa79525805e7c20f83ffe517d362fed1945cd1a4860330 R/Scheduler.java
e0c9bef5afd48c237954c773e89c5ad71bf0dbc9c113a62b055bb19a2ccb4fb8 R/ThreadId.java
7e57a5ab17ac5ce74e1d05bc70978e4660a2a77058b1ea3cf17e8a056b6e61f1 R/RootSnapshot.java
c64c9de6d8705497a7ba489ddaba7ddf70c00347c4e5bda3d95eb3228ba7a804 R/WeakSnapshotTaker.java
087aeae50c299ca9b5b3709882d9d67bbba5d73d9f0f630ad6c0129117fcf9b6 R/WeakTrace.java
f58706d9904d27ec6b76026591d53b758961a52611cc908f83331a405b01d39f R/Main.java
35d9aabbb55fec0f083f8f8d36601b0b6e2b4584686c4f4b7d8b9fbe49f7528f T/ThreadIdSeamCheck.java
04d088b944e0514d0005479ddfdb88a869834bb4a791640fcb0c4ede33d48176 T/StartupCheck.java
faf8033ce9c164611004d720a06149fa1a7bfdc7de5c36c5119ed2e9c0f22cc4 T/StartupEventsCheck.java
12e1738f87c8e6941bdf0b6af348d53d9d8a7982131221114aea155d03d47ee0 T/WeakSnapshotTakerCheck.java
9872b992550d3aa20be68eb194f2a6aadba88f528f3e0f6c9685c68610e8f51c Makefile
```

## Corrections supported by the changed source

- H1 affinity/OS split remains correct. Main:266-270 now explicitly passes
  false for startup and names D-STARTUP-BIND; Fiber documents the native-main
  difference. This resolves false qualification language, not native startup
  compatibility or real bound-task support. `newRoot(...,true)` is a testable
  metadata choice, not proof that a dedicated bound task exists.
- H2 publication defect is repaired structurally: Scheduler:259-270 fills
  next, rooted action r[0], local inherited mask, owner/harness, stack and
  affinity before :271-277 assigns the guarded ID/canonical holder and
  publishes registry/runq. The queue's acquire sees all initial writes. All
  three allocation paths use allocIdLocked, which refuses at MAX instead of
  wrapping. Validation precedes allocation/mutation. The entry adapter still
  must perform real explicit void application when the fork family integrates.
- H4 memo creation is canonical within an unchanged Fiber identity: private
  constructor plus volatile fast path and monitor double-check (:65-94).
  Final holder fields and volatile label establish concrete publication modes.
  Status, MVar-read=14 signal and M1 enumeration are still integration work;
  the documentation explicitly records them rather than silently claiming them.
- H3 now captures label by reference and never captures memo. Reached-holder
  dispatch is conditional; DONE contributes label only, not fiberLive or old
  stack/raised state. However the new resolution/key/visit machinery below
  prevents calling H3 fully closed.

## Consequential changed-delta findings

**D1 HIGH — numeric lookup can retain the wrong captured fiber.**
WeakTrace:417-419 indexes by scheduler-local int ID with `putIfAbsent`;
traceHolderEdge:749-755 resolves only `t.id`. It never validates `t.fiber`,
its scheduler, or identity against the captured fiber. ThreadId factory permits
valid handles from any scheduler, each of which starts at ID 1. Consequently a
valid foreign scheduler's id-1 holder resolves another captured id-1 fiber
instead of the documented uncaptured/fail-closed result. Duplicate IDs in
mixed hand-built snapshots silently choose the first fiber. This is not an Ord
policy issue: semantic retention targets the wrong Fiber, including its label,
weak keys and conditional execution state.
Minimal correction: freeze an administrative exact-Fiber/owner-to-index map
in RootSnapshot; resolve `t.fiber` by identity and validate the handle's frozen
ID/owner, rejecting uncaptured/mismatched identity. Keeping an identity map in
the frozen bundle does not make it a semantic root. Alternatively use a
non-forgeable unique token with equivalent exact identity checks. Do not repair
this by rooting memos or by merely rejecting duplicate integers: a foreign
holder can collide even in an otherwise unique single-owner snapshot.
Targeted durable regression (UNRUN): capture conditional fiber A from scheduler
A; root a canonical holder for distinct fiber B from scheduler B with the same
ID. Require abort with zero claims, never A-label retention. Add duplicate-ID
mixed-snapshot rejection/exact resolution, plus same-owner valid control. E6
currently tests only an absent numeric ID and cannot catch this collision.

**D2 HIGH — new holder traversal makes Java stack depth load-bearing.**
WeakTrace:695-712 is described as iterative, but the new path is
`traceStrong -> pushEdges(ThreadId) -> traceHolderEdge -> markFiber ->
traceStrong`. See :796-801, :760 and :641-657. A rooted holder for F1 whose
live register contains F2's holder, then F2 -> F3, etc., recursively creates a
new Java call/work deque for every fiber. These are legal Haskell reference
graphs; depth is not bounded by the semantic stack, edge budget or queue budget.
A long chain can raise host StackOverflowError before the HRP budget finishes;
drive catches UnsupportedRootException only (:497-499). Cycles are marked and
terminate, but that does not bound a long acyclic chain. The prior iterative
object tracer did not have this new holder-to-fiber recursive expansion.
Minimal correction: enqueue fiber-content/label work onto the same explicit
per-pass worklist. Mark each fiber once and process its frozen references
iteratively with the existing ledger guards. Do not catch StackOverflowError
and call that Haskell stack behavior; do not bound valid graph depth by host
stack capacity.
Targeted durable regression (UNRUN): 4,096+ conditional fibers holding the next
holder in a live lane, only the first holder rooted, last label used as weak
key. Under a small Java -Xss and adequate existing pass budget, require bounded
success and retained last key. Include a cycle and an unrooted-chain control.
Current E1/E2/E7 chains are only one or two hops, so they miss this path.

**D3 HIGH — weak ThreadId key can die while its TSO is semantically live.**
WeakTrace.isKeyLive:517-526 only tests marked object identity (plus thunk
indirections). markFiber:640-660 marks fiberLive and traces contents/label,
but deliberately does not mark the memo holder. Thus a RUNNING/READY or
external-waker fiber whose ThreadId exists only as a weak key/value has no
marked holder: that weak is selected for death although the native ThreadId#
key is the same live TSO pointer. Carried pinned fact: Conc/Sync.hs:662-665
implements mkWeakThreadId with key t# (TSO), not the lifted ThreadId wrapper.
A live native run-queue/external-root TSO therefore keeps that key alive.
This is directly introduced by representing ThreadId# with a separate carrier;
registry/memo non-root classification alone cannot supply key equivalence.
Minimal correction: ThreadId-key liveness resolves exact captured-fiber identity
and includes independently established semantic fiber retention. Preserve that
registry membership/memo presence never establishes fiber liveness. For DONE,
track semantic TSO retention separately from execution-live fiberLive, so a
reached DONE holder can keep another weak key to the same TSO without reviving
execution. Integrate any liveness delta into the conditional fixed point.
Targeted durable regression (UNRUN): weak key = canonical holder for a STRONG
captured fiber; do not place holder in any strong lane/root. Require weak alive.
Then switch fiber to private-MVar CONDITIONAL with no reachable resource/holder:
require death. Add external-waker control and an independently retained DONE
holder case. Current E1-E7 use ByteArray label keys, never ThreadId weak keys.

## Durable regression and evidence assessment

ThreadIdSeamCheck is durable and contains useful validation/no-mutation,
exhaustion, concurrent ID/factory, conditional-holder, DONE-label and weak-value
fixed-point cases. E1-control/E3/E5 correctly park children so registry/memo
retention cannot pass trivially. Existing startup tests changed only newRoot's
explicit false argument; their assertions were retained.

The test does not exercise a concurrent consumer observing the child at the
first dequeue. allocValidation:118-139 checks post-return fields; allocConcurrency
:235-275 checks IDs, not dequeuing visibility. A small consumer/dequeue probe
that asserts entry/action/mask/handle on its first observation would discriminate
H2's original causal failure. The raw newFiber race branch :259-274 checks only
uniqueness, not expected count, worker exceptions or successful joins, so it can
pass after partial/empty worker completion. Add expected cardinality and record
worker failures. This is test repair; no protected expectation needs weakening.
Factory race is eight first-reader calls once; no label publication litmus is
present. Missing API compilation is a negative API check, not behavioral proof
that the prior post-publication defect was reproduced.

Observed evidence: the goal's new evidence section :3037-3078 reports 98/98 seam
PASS with `timeout 120`, `-Xmx1g`, `-Xverify:all`; prior ID hammer 16000/15995
(5 duplicates); 38 missing-API compilation errors; neighbor checks green;
H1 e2e skipped for jsonschema/Nix environment. These are COORDINATOR-REPORTED,
not independently artifact-bound in this review. `/tmp/tidprobe/fail/` was
reported empty. Available `/tmp/tidprobe/iface.log` is 22,298 bytes, SHA256
`dbb6dbf3420a7a3c256e6ab2be69850e88bbfe34b8b82a9c7b728d7e4e37e0c4`;
it contains four offline-Nix STOPGAP FAILED messages and no ThreadId/seam PASS
or exit-status marker. It does not verify the new seam's claimed run or bind
it to these snapshot hashes. No check was rerun by this reviewer.

Carried limits remain: M1 DONE list enumeration is undecided; MVar read signal
is pending; negative-CPU forkOn native differential is pending; all six compiled
Haskell discriminators from the original report are UNRUN. No reopening of
unchanged native facts, whole-RTS audit or future architecture is implied.

Main owns corrections/integration. Re-review only D1-D3's repaired delta and
new discriminating evidence; keep the structurally corrected H1/H2/memo/label
source conclusions while their bytes and dependencies remain unchanged.
