# stdin-wakeup fixture (Goal 0028)

`Main.hs` (module Main) is the packaged stdin-wakeup proof: the stderr
`RDY` marker is gated on an OBSERVED fd-0 park via the FROZEN
`threadStatus#` channel -- no new RTS interface, no sleep, no timeout,
no iteration cap in the guest.

## Proof shape

1. Main forks a reader child whose SOLE blocking operation is
   `waitRead# 0#` (live-empty stdin parks; EOF stdin would observe
   CONTINUE and never park).
2. Main polls `threadStatus#` on the child's `ThreadId#` until the
   status column reads exactly `3#` (`BlockedOnRead`; running / ready /
   detached-without-resource reads `0#`, never `3#`), yielding between
   polls for scheduler cooperation only.
3. ONLY then main emits RDY on stderr (the pinned `errorBelch2` belch
   row; wire bytes `<prog>: RDY\n`) and blocks in `takeMVar#`.
4. The host feeds ONE stdin byte only after RDY. The child wakes,
   emits `wakeup:ok\n` (10B) on stdout (the H1 capi-write row), and puts
   the MVar handoff; main's rendezvous completes and the program exits 0.

## Honest scope

* Status 3 means "blocked on a read wait", not "blocked on fd 0". The
  fd-0 attribution is closed-world: this child performs no other wait
  (no NIO/`fdReady`/MVar/delay path is reachable from it), so `3#` on
  its tid implies the fd-0 park. See `ThreadOps` (`FD_READ` -> 3).
* The host MUST hold a live pipe open (no EOF before the marker); the
  host-side marker wait is bounded and fails loudly, never passes
  vacuously. No stdout byte may precede the feed (tripwire: bytes
  before the feed mean ready-without-park).
* Emission precedents: `tests/primops/fixtures/scheduling-accept/`
  (H1 stdout + belch stderr + `wakeup:ok`), `tests/primops/fixtures/
  mythreadid/` (`threadStatus#` from Haskell), `tests/primops/fixtures/
  fdwait/` (fork/`waitRead#`/MVar handoff).

## Status

PREP ONLY (2026-10-16): source-complete, capture-owed. FE/JSTG capture,
the program-jar build, and the live-pipe run are integrator-owned
(leased heavy window). Never compiled or run from this worktree.
