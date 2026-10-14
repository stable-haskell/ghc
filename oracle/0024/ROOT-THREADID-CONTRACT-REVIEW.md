# ThreadId/fork contract: correction required

Source-only scoped HARDEN within persistent BUILD. No source edits, builds,
GHC/native execution, internet, recursive delegation or push. No qualification.

## Bytes and delta reviewed

W = `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-0028-standalone-adopt`.
Original reviewed commit `51b515e757e36613db1f4194458282907062d649`, requested
base `7f0f692a`. The draft committed during review.
Full `git diff 7f0f692a 51b515e7 -- docs/adr/0023-threadid-representation.md
jvm/rts/src/ghcjvm/rts/Fiber.java` read: new 78-line ADR + 19 Fiber lines,
three inert fields. Findings bind these bytes. Read applicable instructions, Goal 0024, relevant ADRs/RTS/JMM contracts;
no nearer AGENTS/CONTEXT found.

G = `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source`, pinned GHC
`2c2ebfa8a18a017f023d3681efc98e6731281abd`.
Snapshots and complete supporting hashes:
`/tmp/root-threadid-contract-inputs/` (including `SHA256SUMS.txt`).
Primary SHA-256 hashes (R = W/jvm/rts/src/ghcjvm/rts):

```
3a82cc8610a0074276f59d31acd667aeedd7a9cd53b30e3479a15a85fb021c99 W/docs/adr/0023-threadid-representation.md
4b9e980cf092f7ffb0772e0e0a424a7b238821ae8745c24e1fc245041b6eecf3 R/Fiber.java
0059ccbd5fd70a96b6855a92d782cf5f7495c66060267f6cd8d07d915dae8eb8 R/Scheduler.java
79eede637912d2233659f61f46a85d3adf963d6d7e8e7959de41131e21d5362a R/WeakTrace.java
59f7505890bf89fe0a9facd3a5846718112952a9dcbff0463e49fc9dd0a77607 G/rts/Threads.c
90fff3d3b4707a5e853f3416ed6e5bf8369e664f08e2d020b4fa2c68e0f95659 G/rts/PrimOps.cmm
2945baf75f4d5c562147ffcb2c3bcab5d690ead0bc81a2190d64bf96af1c171b G/rts/Schedule.c
3ff949c567eaf772b3c3a3e5dce35b8b76d2313893cdf449945fefcb1aae2875 G/rts/ThreadLabels.c
b52a268567002fba850f5f6dd9b678f473cac66b557cdd5b7fbca6f090be90ed G/rts/Exception.cmm
```

## Corrected delta inspected

Also read full `git diff 51b515e7 6b1834e2 --` the same two paths.
Corrected tip `6b1834e237fd01b7460fbf20ace9e2ddd5ef2d0c` hashes:
```
69eec6f040ce39e56b3f00bcb8951d1111f2eff99186b2e408c8ff1346cd31f5 ADR0023
216d3a754a7b15c99c02e2f0eb19c85edb2992b17df48827fb6fabbc2403295b Fiber.java
```
H1's forkOn/affinity conflation is corrected. Startup remains open: new Fiber
comment claims isCurrentThreadBound is "correctly false everywhere"; pinned
threaded main is bound. H2-H4/M1 are unchanged. Original finding lines follow.

## Findings

**H1 HIGH — capability affinity is not OS-thread binding.**
ADR:37-41,53,57; Fiber:120-124. G/Threads.c:109 initializes bound=NULL;
G/PrimOps.cmm:1045-1062 only calls scheduleThreadOn; G/Schedule.c:2663-2681
sets TSO_LOCKED for explicit capability affinity. G/Threads.c:527-533 tests
`tso->bound != NULL` for isThreadBound. G/PrimOps.cmm:1143-1150 separately
reports TSO_LOCKED. G/Conc/Sync.hs:622-631 explicitly describes the latter as
forkOn capability locking. The draft returns true from isCurrentThreadBound#
for an unbound forkOn child. It also skips runInBoundThread's transition (G/Conc/Bound.hs:179-189).
Minimal correction: separate `capabilityLocked` and actual bound association;
forkOn sets only capabilityLocked. Both plain/forkOn children are unbound.
Do not make isCurrentThreadBound universally false: threaded native main is
bound through RtsMain.c:74-77 -> RtsAPI.c:563-564 -> Schedule.c:2696-2705.
Define startup-root binding, or explicitly refuse/limit that observation.

**H2 HIGH — post-publication child setup can lose the child body/mask.**
ADR:50-58,64-67. W/Scheduler.newFiber:160-174 enqueues and publishes registry
before returning; it has neither entry nor inherited mask. Another capability
owner can takeNext:654-657, runOne:684-685 sees null next, substitutes Stop, and
ends the child before the proposed post-return field sets. The publication unlock cannot publish subsequent writes. ID increment :162
(and newRoot:199) is outside RtsLock, contrary to ADR:54-55; concurrent creators
can duplicate IDs. Plain int ++ also wraps without a checked exhaustion path.
Minimal correction: a configured fork creation seam validates/configures entry,
explicit apply state, inherited mask, affinity, owner and canonical handle;
assigns ID under the shared allocation guard; then publishes registry/runq in
one final lock release. An enforced sole-carrier/single-cap refusal can bound the first slice;
Main's Scheduler(1) alone does not constrain public helpers. Widened int IDs
are a bounded target choice only with a real exhaustion guard.

**H3 HIGH — holder host retention does not implement ThreadId HRP liveness.**
ADR:19-24,64-69. W/RootSnapshot:75-77,394-404 explicitly leaves S-6 handle
tracing unwired; WeakSnapshotTaker:66 supplies an empty keep list. WeakTrace:
712-760 has no ThreadId typed rule and refuses administrative Fiber captures.
A reachable new holder aborts the pass as an unknown kind; Java strong
retention does not confer HRP liveness. Rooting registry/memo holders instead
suppresses BlockedIndefinitely and weak death (ADRs 0003/0004/0019).
Minimal correction: coordinator-owned typed holder -> captured-fiber semantic
edge, activated only when the holder is reached from semantic roots; no root
from registry or the fiber's memo. Trace the label ByteArray from a semantically
live/retained TSO (G/Scav.c:137-138), including a retained DONE TSO's label;
DONE must not revive execution or retain obsolete stack state. Preserve S-6's conditional-fiber fixed point. This carrier needs
integration, not a broad HRP audit.

**H4 HIGH — canonical identity, ownership and JMM rules remain open.**
ADR:19-36,45-46; Fiber:107-118. Holder vs fiber equality is ambiguous. Memo
creation by fork/myThreadId/listThreads has no shared publication rule; concurrent
first readers can allocate distinct holders, breaking holder/weak-key identity.
Schedulers each start at ID 1; numeric Ord can return EQ for unequal fibers.
Cross-owner validation is unspecified.
Nonvolatile label storage can support VarHandle modes. But setRelease alone
supplies no reader HB; no getter mode, access guard, cross-fiber ownership row
or HRP capture rule is named. Relaxed status permits an inconsistent snapshot,
not violation of owner-only reads or an invented composite wait kind.
Minimal correction: one canonical factory for all producers; Fiber identity,
no forged second holder; same-runtime/scheduler validation and scoped Ord.
Specify memo lock/CAS-acquire or enforced confinement; label release/acquire
or named monitor/HB; stopped-world capture and new field/edge ownership rows.
Name status-field read modes; include MVar put as pinned status 1.
No new stronger global ordering is required.

**M1 MEDIUM — excluding every DONE fiber is a target divergence.**
ADR:47-49,76-78. G/Threads.c:884-915 enumerates generation lists without a DONE
filter. G/MarkWeak.c:260-263 says completed/killed threads stay on the list until
garbage; :404-436 retains heap-reachable TSOs. Holding a strong ThreadId keeps a
completed TSO reachable, so it can remain enumerated across GC. The GC-dependent omission note (primops:3370-3372) does not establish
unconditional omission of strongly retained finished TSOs.
Minimal correction: enumerate at least semantically retained completed TSOs,
or record this as an explicit target-defined deviation before implementation
and keep native observations distinct. Native enumeration is testable; the
"nondeterministic, untestable" dismissal is incorrect.

## Confirmed choices and limits

Direct holder is viable after H3/H4. ThreadLabels.c:24-61 and PrimOps:1077-1081
prove caller ByteArray reference/length storage with no required NUL; separate
setThreadLabel(char*) copies. Do not snapshot via local ByteArray.payload().
Unsafe-alias mutation is representation evidence, not a blanket Haskell promise.
Status 16/17 and mask inheritance are correct (copy local 0/1/2, not native bits).
Use explicit child apply/return state and rooted closure before suspension.
killThread exclusion is correct: Exception.cmm:313-380 requires self-raise vs
acknowledged cross-thread throwTo, mask/interruptibility/sender blocking and
explicit unwind. No killThread behavior is qualified.

## Compiled-Haskell discriminators — proposals, all UNRUN

Later retain source, flags (-O0/-O1; native -threaded/-N1, -N2 only if admitted),
outputs and config. Predictions are source-derived, not captured oracle results.

1. Main/forkIO/forkOn 0 send bound status and threadCapability via MVar.
   Native -N1 prediction: main bound=True; forkIO (False,(0,False)); forkOn
   (False,(0,True)). forkOn bound=True directly kills H1.
2. Child myThreadId, parent fork return and parked child's listThreads entry:
   Eq/Ord equal; different children unequal. Race memo/list only if multi-cap
   admitted.
3. Fork under Unmasked/mask_/uninterruptibleMask_, return child's mask and
   exactly-once body counter. Admit another capability before stressing cross-cap
   publication; bounded timeout catches premature Stop. Thunk/PAP IO action
   across yield discriminates explicit void application.
4. Label immutable UTF-8 with interior NUL/non-ASCII; assert exact returned
   bytes/length, relabel and unset/set tags. Java probe checks carrier identity;
   cross-carrier label probe uses the specified ordering row.
5. keepAlive# completed raw-fork ID through GC/listThreads: retained native entry
   appears, status/label retained; Finished=16, uncaught raw-fork exception=17.
   forkIO's exception-catching wrapper is not a died-status oracle.
6. Reuse S-6 strong vs dropped/weak handle through compiled ThreadId production:
   reachable holder prevents false BlockedIndefinitely; registry/memo alone do not.
   Include label weak-key retention via live/DONE holder. Preserve protected oracles.

Main owns shared decision/wiring. Future architecture and whole-tree qualification
were outside scope. No edits applied.
