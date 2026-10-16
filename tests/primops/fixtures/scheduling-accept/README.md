# scheduling-accept fixtures (Goal 0028)

`Main.hs` (module Main) is the scheduling-accept --io corpus: six
explicitly exported NOINLINE raw `State#` probes. Each probe is its own
JVM `--io` leg (`Main.probeSched` etc. through the real production
launcher); native runs `Main.main`, which sequences all six in oracle
order with stdin at EOF.

## Probes and oracles

| # | Entry | Stdout oracle | Behavior |
|---|-------|---------------|----------|
| 1 | `probeSched` | `sched:ok\n` (9B) | fork/MVar handoff of 6 |
| 2 | `probeTimer` | `timer:ok\n` (9B) | lone 20 ms idle timer |
| 3 | `probeTimerHandoff` | `handoff:ok\n` (11B) | 20 ms timer-gated put of 7 |
| 4 | `probeTimerLeftover` | `leftover:ok\n` (12B) | DONE with a 60 s timer pending |
| 5 | `probeStdin` | `stdin:ok\n` (9B) | `waitRead#` fd 0 at EOF |
| 6 | `probeStdinWakeup` | `wakeup:ok\n` (10B) | RDY marker, then parked wait |

Native-all bytes: `sched:ok\ntimer:ok\nstdin:ok\nwakeup:ok\nhandoff:ok\nleftover:ok\n`
(60B, `W1SchedAcceptCheck.WANT_NATIVE_ALL`). A wrong handoff value writes
`FAIL\n`; assertion is by control flow (the H1 shim takes STATIC literals
only). Delays mirror the deterministic pump MATRIX legs (20 ms / 60 s).

## Emission paths (both blockers resolved in-corpus)

* Stdout oracles go through the single H1 capi-write import (fd 1).
  The import is first in the file and the only `capi` import, so the
  emitted label stays `ghczuwrapperZC0ZCmainZCMainZCwrite`,
  byte-identical to H1/mythreadid. Proven from pinned GHC 9.14 source
  (`GHC/HsToCore/Foreign/C.hs`): the `ghc_wrapper:N` counter advances
  only on the `CApiConv` branch, per module from 0; `ccall` imports
  never consume a number.
* The wakeup leg's stderr `RDY\n` marker goes through the pinned
  `errorBelch2` belch row (`foreign import ccall unsafe
  "HsBase.h errorBelch2"`, spelled exactly as the `TopHandler`/`Conc`
  library call sites): the existing ordinary pure-profile stderr path
  (Admission `ERROR_BELCH_LABEL`, `ErrorBelchOps`/`DeviceWrite`
  emission, no FFM grant, no native profile). The H1 row stays
  stdout-only; no `c_write` fd-2 call exists anywhere in this corpus.
  Wire bytes are the standard belch line `<prog>: RDY\n` (program
  prefix plus the unconditional LF); the bridge scans stderr for the
  pinned `RDY\n` marker bytes, which the line contains exactly. Both
  belch literals carry explicit NULs, as the leg requires an observed
  terminator within the carrier span.

Child argv is the H1/mythreadid shape plus
`--enable-native-access=ALL-UNNAMED`, which the fd-wait legs require
(`FdWaitOps` binds `poll(2)`/`select(2)` through FFM) and the other
legs ignore. Pure profile throughout; no `--profile native` leg.

## Status and limits

Source-complete, capture-owed: FE/JSTG capture, program-jar builds,
native oracle capture, and the JVM differential are integrator-owned
(leased window). The wakeup parked/unparked distinction is a JVM-leg
property (live pipe plus feed vs EOF stdin); natively both stdin legs
observe EOF-ready with the same bytes. No old-binary claims: retained
program JARs are RTS ABI 0.3 and prove nothing here.
