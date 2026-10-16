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
| 6 | `probeStdinWakeup` | `wakeup:ok\n` (10B) | RDY marker, then wait (feed-after-marker) |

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

Assembly done, load BLOCKED on product, legs not run (2026-10-16 lane
W1SchedAccept): the maintained installed command built this corpus
fresh — receipt FRESH (207 docs, validator[receipt] 0.6 s), user Main
exported in 2.0 s, compiler 36.2 s over 208 docs, assembly 7.0 s, RC 0
(jar sha256 `824ae0c8…`, 13950136 bytes; full receipt in the lane
report). Zero compiler refusals in module Main; all six probes
exported. First hard blocker: the production loader refuses the
compiler's own `delay#` lowering (`ghcjvm/rts/Delay.delayUs`,
`DelayFamily.java`) because `ghcjvm/rts/Delay` is absent from the
Loader RTS allowlist (RTS ABI `ghc-jvm-rts-0.4-draft`). Observed
identically on `java -jar` and `Main --link-only --io` (RC 5,
`hs/main/Main: references ghcjvm/rts/Delay, outside its module, the
runtime allowlist and the java.lang allowlist`). Assembly copies
program classes verbatim (`AssembleExecutable.extractProgram`), so the
verdict is layout-independent: a raw program jar would refuse
identically. The fix (allowlisting Delay, plus any profile/test
lockstep) is product-owned and out of lane scope.

Wakeup-leg scope (honest): the bridge feeder proves feed-after-marker
only, NOT park-before-readiness — a feed byte that lands before
`waitRead#` executes observes ready without parking, with identical
bytes, and no RTS-emitted park event exists to observe (FdWaitOps
emits nothing on the park path; `waitRead` BLOCK-vs-CONTINUE is
consumed inside the RTS). A parked-state handshake needs a
product-owned park-registration signal and stays an open gap; no
parked-wakeup qualification is claimed from the feeder alone.
Natively both stdin legs observe EOF-ready with the same bytes. No
old-binary claims: retained program JARs are RTS ABI 0.3 and prove
nothing here.
