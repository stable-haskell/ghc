# 0028-boundfix2 completion record (BoundTask completion writer)

Slice: `0028-boundfix2` (same lineage as `0028-boundtask` / `0028-boundfix`).
Base: `92367ec5` + overlay freeze `state/leases/0028-overlay-freeze.json`
(218 paths, list sha `3d35ebcdeae8`, clock 21:40Z) — copied 218/218, 0 missing.
Seeds: BoundTask files from retained boundfix WT `01a141aa-…-37a4adc11a8b`;
span factory `NativeOpLease.java` from boundspan WT, SHA
`54a0fdd0782bae27ef238bfd5ae2f22460124c29907c4fc50646b9e0739bd150`
(verified before and after; file is a read-only reference, not an owned change).
Seam: BOUND REQUEST SEAM ADOPTED note in
`goals/0024-primop-abi-block-resume-and-families.md` (frozen contract).

## Owned changes (only)

- `jvm/rts/src/ghcjvm/rts/BoundTask.java` — adopted seam:
  `NativeRequest { owner, fiber, token, lease, settled, trySettle }`
  interface; `Slot(NativeRequest)` stores ONLY the request (separate
  owner/token/lease/settled fields deleted; accessors delegate); view
  implemented directly on concrete requests (no per-slot wrappers);
  identity validated pre-publication (owner/fiber/token fixed, token
  waiter == fiber); settlement/validation under RtsLock, arbitration
  RtsLock -> task monitor; `trySettle` is only the persistent
  false->true winner decision; lease liveness never consulted at
  install or arbitration; lane `link` verifies request/fiber/token and
  never settles.
- `jvm/rts/src/ghcjvm/rts/BoundTaskPark.java` — adopted factory:
  private `SpanLease`/`PINNED`/close-consult REMOVED; slot leases are
  `NativeOpLease` (`acquireSpan` for span-only pins); close consult is
  `NativeOpLease.leasedCount`. Classifier unchanged.
- `jvm/rts/src/ghcjvm/rts/BoundTaskHelper.java` — unchanged (errno iff
  `-1` kept).
- `jvm/rts/src/ghcjvm/rts/BoundTaskEligibility.java` — unchanged.
- `jvm/rts/test/ghcjvm/rts/BoundTaskCheck.java` — migrated to the seam
  (`TestRequest` implements `NativeRequest` directly) + full regression
  bar groups (seam/mismatch/order/reuse/twoslot/released/spanadopt/
  nebrace).
- `jvm/rts/test/ghcjvm/rts/BoundTaskParkCheck.java` — span groups
  migrated to `acquireSpan`/`leasedCount` + span-lane (`hasFd`/`fd()`
  refusal) + close-hook groups. Classifier groups unchanged.

## Evidence (exact commands, /tmp scratch classes, wall 300s, -Xmx1g)

- `javac --release 25 -Xlint:all -Werror -cp <pinned bcprov jar>
  -d /tmp/bt-classes @/tmp/bt-srcs.txt` (164 RTS sources incl. owned
  files) — exit 0, no warnings. Provider jar sha256 verified
  `82cf3a2a…8daaafb` (matches `scripts/jvm_module_build_fast.py` pin).
- `javac --release 25 -Xlint:all -Werror -cp /tmp/bt-classes:<jar>
  -d /tmp/bt-test-classes BoundTaskCheck.java BoundTaskParkCheck.java`
  — exit 0.
- `java -Xmx1g -cp … ghcjvm.rts.BoundTaskCheck` — `total=325 failed=0`
  (4 consecutive runs, race-stable). Per-item: seam 13, mismatch 9,
  order 10, reuse 8, twoslot 7, released 7, spanadopt 9, nebrace 5,
  race 9, stale 17, postack 9, postrevoke 6, slot 24, arbitrate 12,
  clear 12, lane 19, outcome 12 (errno iff -1), budget 11, eligibility
  33, session/handback 29, transfer/revoke/carrier/bind/ack/offer 64,
  pooldeath 3.
- `java -Xmx1g -cp … ghcjvm.rts.BoundTaskParkCheck` — `total=49
  failed=0` (classifier 33 incl. no-shortcut/flag-blind, span adoption
  16 incl. close-blocked/after-release + 2-thread storm drain).

## Regression-bar mapping (all required items)

- Mismatched payload/token/lease refused: `mismatch.*` (9),
  `stale.req-*`/`stale.lease-*`, `lane.link-*-mismatch`, `nebrace.*`
  under contention. Foreign-Slot-only coverage NOT relied on: every
  item also runs against the SAME request object.
- Lane-then-Slot + reverse one winner: `order.*` (10).
- NEW Slot on settled SAME request loses: `reuse.*` (8; install
  allowed, arbitration false, owner clear still releases).
- Two-slot race one winner: `twoslot.*` (7; shared latch, per-task
  owner clear on both).
- Post-ACK/revocation allows unsettled: `postack.*`/`postrevoke.*`
  (15) + `released.*` (7, post-release wins).
- Arbitration/race negatives under contention: `race.*` (9),
  `nebrace.*` (5, exact loss counts), `twoslot.*`.
- Prior fixes green: slot lifecycle (`slot.*`, `postack`,
  `postrevoke`, `stale`), TOCTOU ordering (`race.churn-*`), errno iff
  `-1` (`outcome.*` incl. -2/-100 negatives).

## Staged for integrator (not owned, not touched)

- `SafeIoOps.Request` + strerror task `NativeRequest` adapters (final
  OwnerKind/edge/SAME lease, authoritative settled moved onto the
  task); `Main`/`Scheduler`/`SafeIo`/`RootSnapshot`/`Codegen`/carrier
  wiring; pthread/TLS proof matrix (queued).
- `NativeOpLease.java` is the delivered factory copy (SHA above);
  `NativeOpLeaseSpanCheck.java` (boundspan-owned) was not copied here.

## Unresolved

- None in owned scope. Branch/commit could not be created: git storage
  writes are sandbox-denied in this WT (`HEAD.lock: Operation not
  permitted`); changes are present uncommitted in this worktree for
  coordinator pickup (6 owned files + this record; no MANIFEST/SHA
  files touched).
