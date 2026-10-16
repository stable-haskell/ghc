<!-- SPDX-License-Identifier: Apache-2.0 -->
# TimerManager/threadDelay transitive refusal census

- HEAD observed: `23656f37332af142ff5b65d6bc70d78b9b1bb791` (detached, no commits by this agent)
- Date: 2026-10-16. Mode: read-only inspection + this file only. No builds, no JVM/GHC/test execution.
- Lineage: packaged-scheduling follow-up sizer. The scheduling-fixture author
  (`/tmp/sched-pin.txt`, `/tmp/SCHED-REPAIR-REPORT.md`) proved high-level
  `threadDelay` unlinkable ("TimerManager needs the refused foreign op
  getMonotonicNSec, a recorded genuine gap") and shipped MVar-gated ordering instead.
- Pinned source: `GHC_PINNED_SRC=/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source`
  (`Makefile:352`). All `libraries/...` paths below are under that store path.
- Snapshot docs: `/tmp/hello-closure-fd2/out` (204 docs) + seed list
  `/tmp/hello-keepalive1-docs.txt` (205 lines). Task said 207 (204 base + 3 O1
  extras); the O1 extras were not present in this lane, so presence claims cover
  the 204/205 observed. All chain modules below were found there.

## 1. Call-chain trace (pinned source only, exact hops)

Non-Windows, non-JS, non-WASM legs (the backend's profile; darwin: `HAVE_POLL`,
no `HAVE_EVENTFD`, `HAVE_SIGNAL_H`).

| # | Hop | Exact location |
|---|---|---|
| 0 | `Control.Concurrent` re-exports `threadDelay` via `GHC.Conc` | `libraries/base/src/Control/Concurrent.hs:60` (export), `:112-113` (`import GHC.Conc hiding (threadWaitRead, ...)`, `threadDelay` not hidden) |
| 1 | `GHC.Conc` re-exports from `GHC.Internal.Conc.IO` | `libraries/base/src/GHC/Conc.hs:62` (export), `:120` (`import GHC.Internal.Conc.IO`) |
| 2 | `GHC.Internal.Conc.IO.threadDelay`: `threaded` guard selects `Event.threadDelay` else `delay#` | `libraries/ghc-internal/src/GHC/Internal/Conc/IO.hs:214-226`; `threaded` is `foreign import ccall unsafe "rtsSupportsBoundThreads"` at `:245` |
| 3 | `GHC.Internal.Event.Thread.threadDelay = mask_ $ getSystemTimerManager >>= register/takeMVar` | `libraries/ghc-internal/src/GHC/Internal/Event/Thread.hs:74-79`; `TM.registerTimeout` + `TM.unregisterTimeout` |
| 4 | `getSystemTimerManager` reads the `timerManager` CAF (`sharedCAF` + `getOrSetSystemTimerThreadEventManagerStore`) | `Thread.hs:300-311`; store import `:307-308` |
| 5 | `TM.registerTimeout` → `expirationTime` → `getMonotonicTimeNSec`; `editTimeouts` → `wakeManager` → `sendWakeup` | `libraries/ghc-internal/src/GHC/Internal/Event/TimerManager.hs:205-217` (expirationTime), `:228-241` (registerTimeout), `:258-274` (editTimeouts), `:207` (wakeManager) |
| 6 | `getMonotonicTimeNSec` is `foreign import ccall unsafe "getMonotonicNSec" :: IO Word64` | `libraries/ghc-internal/src/GHC/Internal/Clock.hsc:35-45` |
| 7 | Timer-thread startup (RUN-only, see verdict): `ensureIOManagerIsRunning` → `startTimerManagerThread` → `TM.new` + `c_setTimerManagerControlFd` + `forkIO (TM.loop)` | `Thread.hs:322-330`, `:379-404`; `threaded` re-import `:411`; `setTimerManagerControlFd` import `:447-448` |
| 8 | `TM.new` → `Poll.new` + `Control.newControl True` (pipe pair, `setNonBlockingFD`, `setCloseOnExec`, `c_setIOManagerWakeupFd`); `TM.loop/step` → `I.poll` → `Poll.poll` → safe+unsafe `poll`, `A.snoc/removeAt` → `memcpy/memmove` | `TimerManager.hs:118-138` (newWith), `:160-205` (loop/step); `Control.hs:87-115` (newControl), `:129-144` (closeControl); `Poll.hsc:53-55` (new), `:83-101` (poll), `:66-77` (reworkFd); `Array.hs:74-85` (reallocArray/memcpy), `:182-187` (snoc), `:281-292` (removeAt/memmove); `Control.hs:249-250` (wakeupFd import), `:153-154` (sizeof_siginfo_t) |

Natively the RTS starts this stack (`ioManagerStart` runs
`ensureIOManagerIsRunning_closure`, `rts/posix/Signals.c:223-233`). No equivalent
startup hook exists in this backend (see verdict).

## 2. Snapshot-doc presence (all PRESENT in `/tmp/hello-closure-fd2/out`)

`GHC.Internal.Conc.IO`: `threadDelay`, `registerDelay`, `threadWaitRead/Write(+STM)`,
`closeFdWith`, `ensureIOManagerIsRunning`. `Event.Thread`: `threadDelay`,
`registerDelay`, `getSystemTimerManager`, `getSystemEventManager`,
`ensureIOManagerIsRunning`. `Event.TimerManager`: `registerTimeout`,
`unregisterTimeout`, `updateTimeout`, `newDefaultBackend`, `wakeManager`, `new`,
`loop`, `step`, `shutdown`, `cleanup`. `Clock`: `getMonotonicTimeNSec`,
`getMonotonicTime`. `Event.Control`: `newControl`, `sendWakeup`, `sendDie`,
`readControlMessage`, `closeControl`, fd selectors. `Event.PSQ`: `empty`,
`atMost`, `minView`, `unsafeInsertNew`, `delete`, `adjust`. `Event.Unique`:
`newSource`, `newUnique`. `Event.Internal`: `poll`, `modifyFd`, `delete`.
`Event.Manager`: `new`, `loop`. `Conc.Signal`: `runHandlers`. `Posix.Internals`:
82 foreign labels incl. `pipe`, fcntl wrappers ZC15/16/17. No chain binding is
missing from JSTG: every refusal below is Admission/linker-level, not absence.

## 3. Refusal mechanism (read-only, current tree)

- Admission is per-binding: `ghcjvm.compiler.Main` admits every binding; a refused
  binding emits no code and is recorded in the module `.link.json` manifest
  (`jvm/compiler/src/ghcjvm/compiler/Main.java:36-39,335-393`).
- Primops admit iff `Primops.supported(name)` (Spec registry,
  `Primops.java:330-339`); anything else refuses (`Admission.java:1252-1254`).
- Foreign ops admit iff one exact
  (conv, safety, target, label, arity, rep) row predicate matches; `ffi` stays out
  of `Features.SUPPORTED` so every other foreign op dies in `needFeature` (ADR 0015;
  gate disjunction `Admission.java:1227-1231`).
- The linker computes reachability from the entry over manifests and throws
  `Refused` on a reachable refused binding (`jvm/rts/src/ghcjvm/rts/Linker.java:19-21,594-602`).
  Consequence: a binding links iff its whole *static* transitive closure admits;
  dead-at-runtime branches still count, unreachable modules do not.

## 4. Census table — items REFUSED today (verified against current Admission/Primops)

Set column: LINK = in `threadDelay`'s static closure (blocks linking);
LOOP = needed only if the pinned Haskell timer loop must RUN (future
`threaded=True`; dead while `rtsSupportsBoundThreads` lowers to 0).

| # | Refused item (exact JSTG shape) | Needing binding(s) + chain position | Classification | Exact evidence |
|---|---|---|---|---|
| L1 | foreign `getMonotonicNSec`: ccall unsafe static `(void#)->[word64]` | `Clock.getMonotonicTimeNSec` ← `TimerManager.expirationTime` (#5) ← `registerTimeout` ← `Event.Thread.threadDelay` (#3) ← `Conc.IO.threadDelay` (#2). Single LINK blocker | FFI-new-surface needs RTS handler (monotonic-ns clock leg; `TimerService` REAL mode already wraps `System.nanoTime()`, `jvm/rts/src/ghcjvm/rts/TimerService.java:9-17`) | census `oracle/0000/evidence/2026-09-28-hello-compile-census/ranked-genuine.md:840-843` (2 docs) + `compile-per-doc.log` (`Clock.getMonotonicTimeNSec`, `TimerManager.$wstep`, `TimerManager.updateTimeout1`); current: zero matches in `jvm/compiler/src`; shape from `/tmp/hello-closure-fd2/out/GHC.Internal.Clock.jstg.json` |
| R1 | foreign `poll` SAFE row: ccall safe static `(addr,nfds,int32,void#)->[int32]` (2 use sites) | `Poll.c_pollLoop` ← `Poll.poll` ← `I.poll` ← `TimerManager.step` (#8) ← `loop` ← `startTimerManagerThread` (#7). LOOP only | deeper semantic work (suspending park-with-timeout leg; nearest precedent `SafeIoOps.readSafe` in `Admission.java:210-223`; scheduler/wakeup-fd interplay) | census `ranked-genuine.md` (`poll`, 1 doc `Event.Poll`) + `compile-per-doc.log` (`Poll.$wc_pollLoop#0`); current: no `poll` row in `Admission.java:1227-1231`; shapes from `.../GHC.Internal.Event.Poll.jstg.json` (safe×2, unsafe×1); decls `Poll.hsc:202-205` |
| R2 | foreign `poll` UNSAFE row: same label/shape, unsafe (1 use site, zero-timeout branch) | same chain as R1 (zero-timeout `c_poll_unsafe` alternative). LOOP only | admission-allowlist entry + sync lowering (`PosixFdOps` precedent, `Admission.java:236-264`) | same evidence as R1 |
| R3 | foreign `memcpy`: ccall unsafe static `(addr,addr,word64,void#)->[addr]` | `Array.reallocArray` (`Array.hs:74-85`) ← `ensureCapacity'` ← `snoc` ← `Poll.modifyFd`/`reworkFd` ← `TM.newWith`/`step` (#8). LOOP only | admission-allowlist entry + small lowering (RTS `AddrCopyOps`/`ByteArrayAddrCopyOps` precedent exists) | `Array.hs:324-325` decl; 4 use sites in `.../GHC.Internal.Event.Array.jstg.json`; no `memcpy` in `jvm/compiler/src`; census masked (Array doc refused first on now-admitted `atomicModifyMutVar2#`/`touch#`/`keepAlive#`) |
| R4 | foreign `memmove`: same shape family (1 use site) | `Array.removeAt` (`Array.hs:281-292`) ← `Poll.reworkFd` (`Poll.hsc:66-77`) ← `poll`. LOOP only | admission-allowlist entry + small lowering (same as R3) | `Array.hs:327-328` decl; 1 use site in Array JSTG doc; no compiler row |
| R5 | foreign `pipe`: ccall unsafe static `(addr,void#)->[int32]` (defined in `Posix.Internals`, called cross-module from `Control.newControl`) | `newControl` (`Control.hs:87-115`) ← `TM.newWith` ← `TM.new` (#8). LOOP only | FFI-new-surface needs RTS handler (fd-table pipe pair; `PosixFdTable` precedent exists) | census `ranked-genuine.md` (`pipe`, 1 doc); no `pipe` row in `Admission.java`; decl `Internals.hs:774-776`; shape from `.../GHC.Internal.System.Posix.Internals.jstg.json` |
| R6 | foreign fcntl wrappers `...ZC15/ZC16/ZC17...fcntl`: capi unsafe static `-> [int32]` (c_fcntl_read + c_fcntl_write on path; c_fcntl_lock variant stays out) | `setNonBlockingFD`/`setCloseOnExec` (`Internals.hs:409-437`) ← `newControl`. LOOP only | admission-allowlist entries + sync lowerings | census: all three refused (1 doc `Posix.Internals`); ZC16 use site also in `.../GHC.Internal.Event.Control.jstg.json`; no fcntl in `jvm/compiler/src`; decls `Internals.hs:839-843` |
| R7 | foreign fcntl consts `__hscore_f_getfl/f_setfl/f_setfd/fd_cloexec/o_nonblock`: ccall unsafe static `(void#)->[int32]` (`fd_cloexec` is `[int64]`/CLong) | same chain as R6 (const args). LOOP only | admission-allowlist entries (nullary const rows; twin precedent `termiosConst`/`termiosSize`, `Admission.java:1898-1952`, which do NOT cover these labels; pinned constant VALUES owed from HsBase) | use sites in Control + Posix.Internals JSTG docs (shapes captured); decls `Internals.hs:921,960-963`; census 1-3 docs each |
| R8 | foreign `setIOManagerWakeupFd`: ccall unsafe static `(int32,void#)->[]` | `newControl` (`shouldRegister=True`) + `closeControl` (`Control.hs:87-144`) ← `TM.newWith`. LOOP only | FFI-new-surface needs RTS handler (record/no-op + ADR note; native writes an RTS global) | 2 use sites in Control JSTG doc (+ inlined copies in TimerManager/Thread docs); zero compiler mentions; decl `Control.hs:249-250` |
| R9 | foreign `setTimerManagerControlFd`: ccall unsafe static `(int32,void#)->[]` | `startTimerManagerThread` (`Thread.hs:379-404`). LOOP only | FFI-new-surface needs RTS handler (same family as R8) | 2 use sites in `.../GHC.Internal.Event.Thread.jstg.json`; zero compiler mentions; decl `Thread.hs:447-448`; census-masked (binding refused first on now-admitted `threadStatus#`) |
| R10 | foreign `getOrSetSystemTimerThreadIOManagerThreadStore`: ccall unsafe static `(addr,void#)->[addr]` | `timerManagerThreadVar` CAF (`Thread.hs:311-315`) ← `startTimerManagerThread`. LOOP only (the `...EventThread...` twin stays out: IO-manager path) | admission-allowlist entry (4th store row; `EventManagerStore` leg twin of the two admitted rows, `Admission.java:447-457`) | 2 use sites in Thread JSTG doc; census-masked (`timerManagerThreadVar` refused first on now-admitted `noDuplicate#`); shape twins the admitted `TIMER_MANAGER_STORE_LABEL` row |
| R11 | foreign `__hscore_sizeof_siginfo_t`: SAFE ccall static `(void#)->[word64]` | `readControlMessage` signal-branch workers ← `handleControlEvent` ← `step`. LOOP only | admission-allowlist entry (safe-nullary-const row; Admission source says "safe-call lowering decision owed", `Admission.java:1928-1932`; slice must argue sync lowering for a pure const or add a park leg) | census `ranked-genuine.md:939-940` + `compile-per-doc.log` (`Control.readControlMessage5/6`); decl `Control.hs:153-154` |
| R12 | timer-thread STARTUP vehicle (no code item: a design gap) | `ensureIOManagerIsRunning` cannot link: its `startIOManagerThreads` leg pulls `Event.Manager.new` → darwin `KQueue.new` → refused `kqueue/kevent` (census 1 doc each; no compiler rows). LOOP only | deeper semantic work, governor-owned (RTS-native startup evaluating exported `TM.new`/`TM.loop`, native-`ioManagerStart` precedent `rts/posix/Signals.c:223-233`; or a KQueue slice — out of scope) | `Thread.hs:322-330`; census `kqueue` 1 doc (`Event.KQueue`); KQueue/backend labels absent from Admission gate |

## 5. Verdict

- MINIMAL set unlocking linkable `threadDelay`: **L1 alone — one FFI row,
  `getMonotonicNSec` ccall-unsafe-static `(void#)->[word64]` lowering to an RTS
  monotonic-ns clock.** Reason: (a) the census-time blockers in the LINK closure
  are all admitted today — `rtsSupportsBoundThreads` lowers to constant 0
  (`Admission.java:176-183`), `noDuplicate#`, `fetchAddIntArray#`, `clz#`,
  `atomicModifyMutVar2#`, `dataToTagSmall#`/`tagToEnum#`, all MVar/STM/masking
  primops have Specs (`Primops.java`), both event/timer stores and the
  read/write/close/errno/free-stable-ptr rows are admitted; (b) the Linker is
  reachability-based, and `threadDelay`'s static closure
  (`Thread.hs:74-79` + `TimerManager.hs:205-241,258-274` + `getSystemTimerManager`
  + `timerManager` CAF + `sharedCAF`) contains no other unadmitted op; the loop
  stack (`TM.new/loop/step`, `Poll`, `Control.newControl`, `startTimerManagerThread`)
  is statically unreferenced by it. At runtime `threaded=False`, so linked
  `threadDelay` executes the already-admitted `delay#` leg (`DelayFamily`,
  Goal 0024 D1; `Conc/IO.hs:222-226`).
- Free rider: `registerDelay` links with the same single row (same closure +
  STM, whose Specs are registered, `Primops.java:1620-1652`); verify by recompile.
- What stays out: R1–R12 (whole pinned-loop RUN stack + startup vehicle);
  `Event.Manager`, KQueue backend, `threadWait*`, `setIOManagerControlFd`, the
  Event `IOManagerThreadStore`, capability ops (`getNumberOfProcessors`,
  `setNumCapabilities`, `cmp/eq_thread`, `rts_getThreadId`), `getpid`, `eventfd`
  (linux-only, absent from darwin JSTG), fcntl-lock wrapper, `runHandlersPtr` +
  the `free` label literal (RTS-called only: callers are `rts/posix/Signals.c` +
  `RtsStartup.c`, not Haskell), Wasm/Windows legs.
- Runtime caveat (not link): `delay#` lone-fiber resume needs the `Main.runIo`
  idle pump, recorded OUT of slice in `jvm/rts/src/ghcjvm/rts/Delay.java:30-33`
  (faults `root idle nonterminal` until it lands); multi-fiber programs resume via
  scheduler-ingress `TimerService.fireDue()`. So L1 yields working `threadDelay`
  in live programs, with lone-delay robustness owned by the governor pump slice.

Product-slice sketch (5 lines):

1. Admission row + Codegen lowering: `getMonotonicNSec` ccall-unsafe-static
   `(void#)->[word64]` → RTS monotonic-ns clock (REAL `TimerService`/nanoTime source).
2. Recompile the 204-doc snapshot + a `threadDelay`/`registerDelay` fixture: LINK
   proof is zero reachable refusals from `Main.main` (Linker `Refused` absent).
3. Differential: native-vs-JVM delay bounds (never-early) + MVar-wakeup ordering.
4. Document the lone-delay idle-pump caveat and hand the pump to its owning slice.
5. Explicit non-goals: R1–R12 loop stack, KQueue/IO-manager backend, `threaded=True`.

## 6. Stale-census items (DO NOT re-implement; admitted since 2026-09-28)

`rtsSupportsBoundThreads`→0, both timer/event `...EventManagerStore`s, signal store,
`delay#`, `waitRead#`/`waitWrite#`, `noDuplicate#`, `fork#`/`forkOn#`,
`myThreadId#`/`threadStatus#`/`labelThread#`/`killThread#`, `dataToTagSmall#`,
`tagToEnum#`, `plusAddr#`, `atomicModifyMutVar2#`/`atomicSwapMutVar#`/`atomicModifyMutVar_#`,
`fetchAddIntArray#`, `clz#`, `mkWeak#`/`mkWeakNoFinalizer#`/`addCFinalizerToWeak#`,
`makeStablePtr#`/`deRefStablePtr#`, `touch#`/`keepAlive#`, `atomicExchangeAddrAddr#`,
all OffAddr read/write families, `readWord32OffAddr#`, `writeWord8OffAddr#`,
`mutableByteArrayContents#`, expression-position `null-addr` (HELLO-NULLADDR;
zero static-position uses on the timer path, scanned 14 docs), read/write
safe+unsafe wrappers, `close`, `dup`, `get_errno`, `strerror`, `malloc`/`free`,
`hs_free_stable_ptr`, full STM + MVar + exception families. `forkIO`/`takeMVar`/
`putMVar` additionally proven by the linked+run sched fixture (`/tmp/sched-pin.txt`).

## 7. Unknowns / verify-by-recompile (no execution was permitted)

- Shape-match on multi-op admitted bindings (`sharedCAF` closure, `sendWakeup`
  errno arms, `$wunsafeInsertNew`, `newUnique`, `labelThreadByteArray#` UTF8 arm):
  admitted ops, pinned shapes look compatible, but only a recompile proves it.
- Exact numeric VALUES for the R7 fcntl consts (owed from pinned HsBase/hsc output).
- Wrapper-number → variant map for fcntl ZC15/16/17 (read/write/lock); ZC16 observed
  at the Control use-site.
- The 3 O1 extra docs were absent from this lane; presence claims cover 204/205.
- Census is 2026-09-28 (tree `534dc34a`); current-tree status above comes from
  source reads at this HEAD, not from re-running the census.
