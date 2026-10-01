<!-- SPDX-License-Identifier: Apache-2.0 -->
# H3 plan draft — Hello exit path: runMainIO + hPutStrLn + flushStdHandles

Scope: how `main = putStrLn "Hello JVM!"` reaches `runMainIO`, writes via
`hPutStrLn`, and exits through the `flushStdHandles` path — end to end, with
every cited census row, symbol, and wrapper label verified present in the
cited census output. No implementation. Goal 0025 (Hello STRICT-linking
path) is the milestone framing; the X-roots slice (RTS root set, CP-2
retirement, piped-Hello output) is Goal 0026 scope, not this note's.

[FOLD 2026-10-01: base draft `de13563b` folded with the FD write-path note
`44aec5ac`, review `coord/reviews/FD-WRITEPATH-NOTE-44aec5ac-REVIEW.md`, and
verdict `coord/verdicts/HELLO-FD-WRITEPATH-NOTE-44aec5ac.md` (OF-1..OF-4).
Fold touch-points are marked [FOLD]; §6/§11 slice statuses reflect the draft
base unless marked.]

## 0. Census inputs (file + revision for every row used)

| Tag | File | Revision |
|---|---|---|
| CC-RANK | `oracle/0000/evidence/2026-09-28-hello-compile-census/ranked-genuine.md` | `bfe28723` |
| CC-PERDOC | `oracle/0000/evidence/2026-09-28-hello-compile-census/compile-per-doc.log` | `bfe28723` |
| CC-README | `oracle/0000/evidence/2026-09-28-hello-compile-census/README.md` | `bfe28723` |
| C1 | `oracle/0000/evidence/2026-09-27-hello-refusal-census/CENSUS.md` | `6340178f` (module list only) |

(H3-8: an earlier draft cited a C2 census row here as "uncommitted,
worktree `jvm-ghc-wt-hello-census-2`". Dropped — every label, row, and
count in this note now resolves to a committed revision above.)

CC is the latest available census: 208 per-doc JVM compiles (207 XB-4
closure docs + Hello Main), 449 genuine reasons, xmod artifact excluded.
The `--link-only` census itself is BLOCKED (CC-README §Link census):
multi-doc combined compiles crash in codegen (missing unboxed-constructor
descriptors, `Codegen.functionVal:1166` NPE). All rows below are therefore
per-doc first-refusal lower bounds; cross-unit masking hides deeper reasons.
GHC sources cited are the pinned tree
`/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source`
(`ghc-src` rev `2c2ebfa8a18a017f023d3681efc98e6731281abd`),
`libraries/ghc-internal/src/GHC/Internal/…`.

## 1. Entry: Main.main → runMainIO

`Main` doc is `rc=0` with exactly 3 xmod refusals (CC-PERDOC `### DOC Main`):

- `Main.main4: call of GHC.Internal.TopHandler.runMainIO1 … not in the program`
- `Main.main1: value GHC.Internal.IO.Handle.FD.stdout … not in the program`
- `Main.main2: call of GHC.Internal.CString.unpackCString# … not in the program`

So the entry spine is `runMainIO`, the `stdout` handle, and the literal
bytes via `unpackCString#`. (Unit-mismatch lesson, CC-README §Link census:
Main is unit `main`, the closure is unit `ghc-internal` — separate jars.)

`runMainIO` (`TopHandler.hs:89-105`) does: `myThreadId` → `mkWeakThreadId`
→ `setMainThread` (`rts_setMainThread`) → `install_interrupt_handler` →
`main` (`-- hs_exit() will flush`) under `` `catch` topHandler ``.
`topHandler` → `real_handler` (`TopHandler.hs:187-210`) runs
`flushStdHandles` before any error output, then dispatches StackOverflow /
UserInterrupt / HeapOverflow / ExitCode / EPIPE-on-stdout (exit 0) /
`reportError`, exiting via `exitHelper` → `shutdownHaskellAndExit`
(`TopHandler.hs:253-272, 320-322`).

Per-symbol census evidence for `runMainIO` (CC-PERDOC `### DOC
GHC.Internal.TopHandler rc=1`, NPE abort after verdicts — verdicts complete):

| Binding | Verdict | Ranked row |
|---|---|---|
| `runMainIO1` | primop `myThreadId#` refused | CC-RANK `### 4 `myThreadId#``: Conc.Signal, Conc.Sync, Event.Thread, TopHandler |
| `runMainIO2/3/4/6` | xmod (`mkTrAppChecked`, `$tcIO`, `$tcUnit`, Exception ctors) | — (artifact) |
| `$wexitHelper#0` | foreign `shutdownHaskellAndExit` refused | CC-RANK `### 1 `shutdownHaskellAndExit``: TopHandler |
| `$wlvl#0` | primop `writeInt8OffAddr#` refused | CC-RANK `### 3 `writeInt8OffAddr#``: Foreign.Storable, Storable, TopHandler |
| `flushStdHandles2/7` | xmod (`Handle.FD.stderr`, `Handle.FD.stdout`) | — (artifact) |
| `flushStdHandles3/5` | xmod (`IO.catch2`) | — (artifact) |
| `flushStdHandles4` | xmod (`Weak.Finalize.finalizerExceptionHandler`) | — (artifact) |

Absent from CC (0 hits in CC-PERDOC and CC-RANK, verified by grep):
`rts_setMainThread`, `stg_sig_install`, `shutdownHaskellAndSignal`,
`c_errorBelch`. INFERENCE: all four sit in bindings whose first refusal is
the xmod lines above, so first-refusal masking hides them; they re-appear
at coherent link. FACT: no census row confirms or denies them today.

## 2. hPutStrLn: System.IO → Handle.Text → encoder → FD → write

Source chain (all FACT, pinned tree):

1. `System/IO.hs:303-304`: `putStrLn s = hPutStrLn stdout s`.
2. `IO/Handle/Text.hs:650-656`: `hPutStrLn handle str = hPutStr' handle str True`;
   `hPutStr'` dispatches on buffer mode; `LineBuffering`/`BlockBuffering`
   go to `writeBlocks`.
3. `writeBlocks` (`Text.hs:697-735`): encodes chars with `writeCharBuf`;
   on newline under `LineBuffering`, `commitBuffer … True{-flush-} False`.
4. `commitBuffer` (`Text.hs:748-767`) → `writeCharBuffer`
   (`IO/Handle/Internals.hs:566-601`): encode (`latin1_encode` /
   `streamEncode`), then `Buffered.flushWriteBuffer haDevice` when full.
5. `BufferedIO.writeBuf` (`IO/BufferedIO.hs`) → FD instance
   `flushWriteBuffer0` → `fdWrite` (`IO/FD.hs:540-548`) →
   `writeRawBufferPtr` (`IO/FD.hs:641-660`): `unsafe_write` via `c_write`
   when non-blocking, else `fdReady` + `threadWaitWrite` + `threaded ?
   safe_write : unsafe_write`.
6. `c_write` / `c_safe_write` are `foreign import capi "HsBase.h write"`
   (`System/Posix/Internals.hs:763-768`).
   `threaded` is `foreign import ccall unsafe "rtsSupportsBoundThreads"`
   (`IO/FD.hs:782`).

Per-symbol census evidence (genuine rows unless marked xmod):

| Step | Binding (CC-PERDOC) | Verdict | Ranked row (CC-RANK) |
|---|---|---|---|
| `writeBlocks` worker | `Handle.Text.$wwriteBlocks#0` | `writeWideCharOffAddr#` | `### 5`: C.String.Encoding, Foreign.Storable, IO.Buffer, **Handle.Text**, Storable |
| `hPutChar` worker | `Handle.Text.$whPutChar` | `writeWideCharOffAddr#` | same row |
| commit | `Handle.Text.$wcommitBuffer#0`, `$wcommitBuffer'` | xmod (`Internals.$wwriteCharBuffer`) | — |
| entry | `Handle.Text.hPutStr2` | xmod (`Internals.$wwantWritableHandle'`) | — |
| buffer write | `BufferedIO.writeBuf1`, `writeBufNonBlocking1` | `plusAddr#` | `### 25`: incl IO.Buffer, IO.BufferedIO, IO.Encoding×6, **IO.FD**, **Handle.Internals**, **Handle.Text** |
| fd write | `IO.FD.$wfdWrite` | `plusAddr#` | same row |
| threaded select | `IO.FD.$wwriteRawBufferPtr`, `$wreadRawBufferPtr` | `rtsSupportsBoundThreads` | `### 3`: Conc.IO, Event.Thread, **IO.FD** |
| nonblocking write | `IO.FD.$w$cwriteNonBlocking` | wrapper `…ZC21…ZCwrite` | `### 3`: **IO.FD**, Handle.Internals, Posix.Internals |
| unsafe import | `Posix.Internals.c_write` | wrapper `…ZC21…ZCwrite` | same row |
| safe import | `Posix.Internals.c_safe_write` | wrapper `…ZC20…ZCwrite` | `### 1`: Posix.Internals |
| readiness probe | `IO.FD.$w$cready` | `fdReady` | `### 1`: IO.FD |
| errno read | `IO.FD.$fBufferedIOFD4` | `__hscore_get_errno` | `### 2`: Foreign.C.Error, **IO.FD** |
| buffer moves | `Handle.Text.memcpy` | `memcpy` | `### 1`: Handle.Text |
| scratch buffer | `Handle.Text.$wact#0` | `mutableByteArrayContents#` | `### 6`: incl **IO.FD**, **Handle.Text** |
| newline scan | `Handle.Text.$wunpack_nl#0`, `$wlvl` | `readWideCharOffAddr#` | `### 11`: incl Handle.Internals, **Handle.Text** |
| mode dispatch | `Handle.hSetBuffering1` | `dataToTagSmall#` | `### 30`: incl IO.Buffer, IO.FD, IO.Handle, IO.Handle.Types, IO.IOMode |
| open flags | `IO.FD.openFile4` | `dataToTagSmall#` | same row |
| alloc buffer | `Handle.Internals.mkHandle1`, `addHandleFinalizer1` | `mkWeak#` | `### 4`: C.Concurrent.MVar, Data.IORef, **Handle.Internals**, MVar |
| static buffers | `Handle.Internals.noCharBuffer`, `noByteBuffer` | `noDuplicate#` | `### 19`: incl **System.IO**, **Handle.Text**, **Handle.Internals** |
| stdio flags | `System.IO.rw_flags#0`, `IO.FD.$j#0`, `Posix.Internals.o_NONBLOCK` | `__hscore_o_nonblock` | `### 3`: **IO.FD**, **System.IO**, Posix.Internals |
| close path | `IO.FD.$fIODeviceFD30`, `$wclose`, `release1` | `close` / `unlockFile` | `### 2 `close``: IO.FD, Posix.Internals; `### 1 `unlockFile``: IO.FD |
| dup path | `IO.FD.$fIODeviceFD1/5` | `dup2` / `dup` | `### 2` each: IO.FD, Posix.Internals |
| tty probe | `IO.FD.$fIODeviceFD25`, `Posix.Internals.c_isatty` | `isatty` | `### 2`: IO.FD, Posix.Internals |
| seek/tell | `IO.FD.$w$ctell` | wrapper `…ZCSEEKzuCUR` (ZC2) | `### 2`: IO.FD, Posix.Internals |
| open size | `Posix.Internals.dEFAULT_BUFFER_SIZE` | `__hscore_bufsiz` | `### 1`: Posix.Internals |

Locale: `System.IO.localeEncoding` is xmod-masked
(`…initLocaleEncoding … not in the program`); `foreign operation
localeEncoding` has 0 hits in CC-PERDOC — the C symbol has no genuine row.
`hs_iconv_close` is `### 1` (Iconv) but is the close path, not startup.

[FOLD FDN-3: the FD note's §2 inventory missed `isatty`; it runs on the Hello
path (`stdout` → `mkHandle` → `getCharBuffer` → `IODevice.isTerminal` →
`c_isatty`, `Handle/Internals.hs:494-503`, `FD.hs:504-510`; the note's own
log shows `$fIODeviceFD25: foreign operation isatty`). The tty-probe row
above stands; on a pipe it gives BlockBuffering, which is why the §3 exit
flush is mandatory.]

## 3. flushStdHandles exit path

`flushStdHandles` (`TopHandler.hs:253-272`) = `hFlush stdout` + `hFlush
stderr`, each under `` `catchException` handleExc `` where `handleExc`
dispatches to `getFinalizerExceptionHandler`.
`hFlush` (`IO/Handle.hs:295-296`) = `wantWritableHandle … flushWriteBuffer`;
`flushWriteBuffer` (`Internals.hs:549-552`) → `flushByteWriteBuffer`
(`Internals.hs:554-560`) → `Buffered.flushWriteBuffer haDevice` — rejoining
the §2 chain at step 5. Census: `Handle.hFlush1` is xmod
(`…Internals.flushWriteBuffer1 …`); `Internals.$wflushWriteBuffer`,
`flushByteWriteBuffer1`, `$wwriteCharBuffer` are xmod
(`…BufferedIO.flushWriteBuffer …`); `$wwantWritableHandle'` refuses on `call of thunk
…ioe_closedHandle` (CC-PERDOC, 2 hits with the full string; the CC-RANK
`other` rows truncate the reason at `…ioe_cl`, lines 1497/1500).
Normal (exception-free) exit DOES run `flushStdHandles`, via the RTS
(H3-1 correction; FACT, pinned tree `rts/RtsStartup.c`): `hs_exit_` calls
`flushStdHandles()` at :650; that C function runs
`rts_evalIO(&cap, flushStdHandles_closure, NULL)` at :813-819. The closure
is `GHC.Internal.TopHandler.flushStdHandles_closure`
(`rts/include/rts/RtsToHsIface.h:37`), pinned as a stable-pointer root at
`RtsStartup.c:345`. `shutdownHaskellAndExit(n, fastExit)` calls
`hs_exit_(false)` when `!fastExit` (:845-853). So normal exit runs the same
Haskell `flushStdHandles`; only the caller differs: the RTS calls it through
a root, and `real_handler` calls it directly. `runMainIO` runs `main` bare
with the comment `hs_exit() will flush` (`TopHandler.hs:89-105`) because the
RTS-owned call above is the normal flush — not because no flush runs.
Why it matters (FACT): `stdout` gets `BlockBuffering Nothing` when
`isTerminal` is false (`IO/Handle/Internals.hs:494-503`), so on a pipe
"Hello JVM!\n" stays in the Handle buffer until the exit flush.
`jvm/rts/src/ghcjvm/rts/Main.java:45-49` at base already says flushing the
Haskell Handles is H3's job and until then a block-buffered putStr to a pipe
is still lost at exit. Pipe-Hello prints nothing without this root; it is
the H3 critical path (`shutdownHaskellAndExit` → `hs_exit_` → flush root on
a fresh fiber → exit 0). The EPIPE-on-stdout arm (`real_handler`,
`TopHandler.hs:187-210`) exits 0 silently, which is why the device layer must
never default an unrecognized failure to EPIPE (allowlist-v3 write rows).

[FOLD FDN-4: the FD note §1c and F-FLUSH repeated the H3-1 error ("no
`hs_exit` on the JVM, exit-flush ownership is a fork"). Native `hs_exit_`
DOES flush std handles (`RtsStartup.c:650, 813-819`); XU-D5 and H3V OD-1
already assign it. The §3 account above is the corrected one; the note's
"finalizers flush" and "explicit `hFlush` required" options are not native
and are dropped.]

## 4. Wrapper labels (exact strings, verified present)

| Label | Import | Conv/safety | Docs (CC-RANK) |
|---|---|---|---|
| `ghczuwrapperZC21ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCwrite` | `c_write` (unsafe) | capi/unsafe | `### 3` (CC-RANK:794): IO.FD, Handle.Internals, Posix.Internals |
| `ghczuwrapperZC20ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCwrite` | `c_safe_write` (safe) | capi/safe | `### 1` (CC-RANK:1065): Posix.Internals |
| `ghczuwrapperZC2ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSEEKzuCUR` | tell/seek | capi/unsafe | `### 2`: IO.FD, Posix.Internals |
| `ghczuwrapperZC22/23ZCghczminternalZC…ZCread` | `c_safe_read` / `c_read` | capi | `### 1` / `### 2` (Event.Control + Posix.Internals) |
| `ghczuwrapperZC0ZCmainZCMainZCwrite` | H1 probe only | capi/unsafe | **0 hits** in CC-RANK and CC-PERDOC — the v2 device row is not the real path |

[FOLD FDN-9: the FD note's D-census independently pins the same two write
labels (MEASURED, verbatim in the note's §3 log): `…ZC21…write` = `c_write`,
`…ZC20…write` = `c_safe_write`. These are exactly what the v3 rows'
`pending-D-census` status needs. Per OF-3 the pins land as a governor re-pin
within v3 (labels are not behaviour), with the hash freeze — no v4 event.]

CC consistently uses `…ZCghczminternalZC…` (coherent unit
`ghc-internal`; 35 hits in CC-PERDOC, 0 `…ZCmainZC…` rows in either CC
file — H3-8 committed-evidence check). The CC infix is the one a
device-row pin must use. Plain `ccall` labels
(`isatty`, `fdReady`, `close`, `memcpy`, `rtsSupportsBoundThreads`,
`__hscore_*`) carry no wrapper prefix.

## 5. Device-layer rows consumed

Reader state at base `d6fd69db` (FACT): `Admission.java` admits exactly one
foreign op — ADR 0015 allowlist v2 row `capi unsafe
ghczuwrapperZC0ZCmainZCMainZCwrite` (`H1_WRITE_LABEL`); every other foreign
op refuses via `needFeature("ffi", …)`. `docs/adr/0015-allowlist-v3.json`
(pinned by Batch-2 hunks `17a12d60`, `9e459eca`) stages 9 rows — the v2 row
carried plus 8 new rows, all `jstg_label: null`, `pending-D-census` — and
"No row here is admitted by any reader until that amendment lands."

Rows the §1–§3 path consumes, with census-measured labels (FACT: label
exists in CC; INFERENCE: label ↔ row mapping by binding name in CC-PERDOC):

| v3 row (symbol/conv/safety) | Census label now measured | Status |
|---|---|---|
| `write` capi/unsafe (`c_write`) | `…ZC21…ZCwrite`, `### 3` | pin ready; needs ADR 0015 amendment to admit |
| `write` capi/safe (`c_safe_write`) | `…ZC20…ZCwrite`, `### 1` | pin ready; confirms DV-10 (threaded path joins the closure) |
| `isatty` ccall/unsafe | `isatty`, `### 2` | pin ready (plain label) |
| `fdReady` ccall/safe+unsafe | `fdReady`, `### 1` (IO.FD) | pin ready (one label, two rows share it) |
| `rtsSupportsBoundThreads` ccall/unsafe | `rtsSupportsBoundThreads`, `### 3` | pin ready (pure import, one label per importing module still to pin per row note) |
| `__hscore_get_errno` ccall/unsafe | `__hscore_get_errno`, `### 2` | pin ready |
| `localeEncoding` ccall/unsafe | NO genuine row (0 `foreign operation localeEncoding` hits) | label still unmeasured; row not consumable yet |
| H1 `write` v2 row (carried) | 0 hits (demo label) | not consumed by the real path; keep for the H1 probe |

Consumed-but-missing (genuine CC rows with no v3 row): `memcpy` (`### 1`,
Handle.Text — buffer moves on the write path); `__hscore_set_errno`
(`### 1`, Foreign.C.Error — v3 explicitly excludes it, governor follow-up
if Hello needs `resetErrno`); `close`/`dup`/`dup2`/`unlockFile`,
`__hscore_o_*` flags (handle lifecycle, not the Hello write itself).

Open v3 dependency restated: DV-6 third address class (real writes come
from `mallocForeignPtrBytes`/`newPinnedByteArray#` buffers, neither STATIC
nor NATIVE) and the full-blocking-pipe boundary stay open; the census does
not close them.

[FOLD OF-1: DV-6 is DECIDED — `mutableByteArrayContents#` on a pinned array
returns a NATIVE Addr aliasing the pinned direct view (one shared copy);
existing OffAddr emitters and DeviceWrite unchanged; no allowlist bump. The
v3 rows' "third address class … version bump" note is moot. Owed: the
adversarial INV-HEAP-005 check that keepAlive#/touch# liveness keeps the pin
(FD-2 in-slice analysis + litmus, then a rule-7 review).]

[FOLD FDN-2: the FD note's S3 ("admit exactly one W1-shaped call … allowlist
+1") is wrong — the v3 rows already exist (`DeviceWrite`, `DevicePoll`,
`DeviceLocale`, `DeviceThreads`, `DeviceErrno`, `DeviceTty`). What is
missing: (a) pinned labels (ADR 0020 §2.1, OF-3); (b) a reader
(`Admission.java:74` hard-codes the H1 label; ADR 0020 §2.4 rules; FD-3);
(c) DV6R-1/2/4 (FD-1); (d) DV-6 (OF-1, FD-2).]

## 6. Open gaps with owning slices

1. **Link census blocked (toolchain).** CC-README §Link census: 20 NPE
   (`functionVal:1166`), 23 rc=3 (`void#`/`realWorld#` descriptor, 2 `Code
   length`, 1 repr mismatch). Owner: CODEGEN-FAILCLOSED slice (refuse,
   don't fatal). Blocks every multi-module program, not just Hello.
2. **`dataToTagSmall#` (30 docs).** On path: `hSetBuffering1`,
   `openFile4`, IO.Buffer/FD/Handle/Handle.Types/IOMode. Owner: DATATAG
   (in flight: fix tip + DT-4).
3. **`plusAddr#` (25 docs).** On path: `$wfdWrite`, `writeBuf1`,
   `writeBufNonBlocking1`, `decodeByteBuf1`. Owner: PLUSADDR slices.
4. **`noDuplicate#` (19 docs).** On path: `noCharBuffer`, `noByteBuffer`
   (Handle.Internals), `tempCounter#0` (System.IO), `hGetContents*`
   (Handle.Text). Owner: NODUPLICATE (landed `hello-noduplicate`
   integrate `2026-09-29-hello-noduplicate-integrate`; confirm coverage of
   these bindings on re-measure).
5. **`writeWideCharOffAddr#` (5) / `readWideCharOffAddr#` (11).** On path:
   `$wwriteBlocks#0` and `$whPutChar` are THE `hPutStrLn` workers.
   Owner: WIDECHAR (+ recut/fix slices). [FOLD FDN-7: measured state — only
   `readWideCharOffAddr#` has landed (`WideCharFamily.java`;
   `primops/families/widechar.json` claims only `ReadOffAddrOp_WideChar`).
   `writeWideCharOffAddr#` + `mutableByteArrayContents#` are FD-2 scope with
   DV-6 (OF-1); `mutableByteArrayContents#` is not a standalone primop task.]
6. **`tagToEnum#` (24).** Adjacent: `hWaitForInput1` (Handle.Text),
   IO.Buffer/IOMode. Owner: TAGTOENUM (+ ADR 0017 draft area — stay clear
   per Goal 0025).
7. **Device v3 amendment.** Pin `…ZC20…`/`…ZC21…` (+ plain `isatty`,
   `fdReady`, `rtsSupportsBoundThreads`, `__hscore_get_errno`) into ADR
   0015, move the freeze pin, admit in the reader. Owner: DV follow-up /
   governor. `localeEncoding` label needs a targeted census probe first.
8. **`memcpy` row.** Genuine in Handle.Text, no v3 row. Owner: device
   slice (row or reachability analysis showing it unreachable from `main`).
9. **`__hscore_set_errno`.** Genuine in Foreign.C.Error, v3 excludes it.
   Owner: governor follow-up if the link closure needs `resetErrno`.
10. **TopHandler primops.** `myThreadId#` (`runMainIO1`) and
    `writeInt8OffAddr#` (`$wlvl#0`) are genuine in TopHandler. Owner:
    RTS thread-identity slice (unowned?) and the addr-ops family (H2?).
    [FOLD: `myThreadId#` slice cut 2026-10-01
    (`coord/tasks/HELLO-MYTHREADID.md`); READY posted, awaiting verdict.]
11. **Masked spine.** `rts_setMainThread`, `stg_sig_install`,
    `shutdownHaskellAndSignal`, `c_errorBelch`: 0 census hits, hidden
    behind xmod first-refusals. Owner: Goal 0025 census re-measure after
    X0 (SCC-D3), then a device-row decision per symbol.
12. **Literal bytes.** Main spine needs `unpackCString#`
    (`indexCharOffAddr#` `### 2`: CString, Text.Read.Lex) over H0/H1
    STATIC bytes with no NUL. Owner: H2 (+ H2A landed for CString).
13. **STRICT link closure pulls the event manager (FDN-5, OF-2).**
    `writeRawBufferPtr` references `threadWaitWrite` (`FD.hs:652, 656`) →
    `Event.threadWaitWrite` when `threaded` (`Conc/IO.hs:131-139`) →
    `getSystemEventManager_` + kqueue backend (`Event/Thread.hs:172-180`);
    the `otherwise` arm adds `waitWrite#`. The note's log has 153 refusals
    in `GHC.Internal.Event.*`; the iconv fallback (`IO/Encoding.hs:330-334`)
    and the `RawIO`/`IODevice FD` dictionary methods are reachable-but-dead
    the same way. "Always ready" removes nothing from the link. Owner: FD-0
    census sizes it; OF-2 builds the REAL NIO event manager first (Goal 0010
    work, Darwin kqueue first per OF-4) — no XU-D3 rows and no RTS intrinsic
    for it. Design note: `docs/notes/HELLO-NIO-EVENTMANAGER-DESIGN.md`.
14. **Hello-rooted census replaces the S1 freeze (FDN-8).** The FD note's S1
    gate ("2015 / RC 3 exactly" over a 203-doc whole-closure compile) is
    brittle: every unrelated primop slice moves the count, and the linker
    reports only the first refused reachable binding. Owner: FD-0 — a
    Hello-rooted reachable-set census (C symbols, labels, primops) from
    `:Main.main` as a Makefile target with committed output.

## 7. Dependency order — two gates (H3-3)

FACT (verdict `coord/verdicts/HELLO-H3-PLAN-292cb937.md` H3-3, review
`coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` §H3-3): the H3
dependency order is two gates. Gate 1 ends when `Main` (unit `main`)
`--link-only`s against `ghc-internal`; gate 2 is byte-identical runs.
The §6 per-doc primop/FFI refusals are necessary but not sufficient —
the linker prerequisites below come first.

Gate 1 (`--link-only` succeeds), in order:

1. **X-statics** — XS-OD-1 one fill rule
   (`coord/tasks/X-STATICS-DESIGN.md:193`), CAF carve-out
   (`coord/tasks/CAF-XMOD.md`), XS-OD-2 intra-module cycles
   (`coord/tasks/X-STATICS-CODE.md:26`, `coord/tasks/X-STATICS-DESIGN.md:206`).
2. **X-cycle** — `fillCafs` extended for cycle participants;
   `Err↔Exception` is on the Hello path (`coord/tasks/X-CYCLE-CODE.md:6`).
3. **Void-arity S1/S2** — the positive STRICT fix for the
   `void#`/`realWorld#` descriptor crashes (§6 item 1);
   CODEGEN-FAILCLOSED only turns them into refusals, which still block
   the link: `docs/adr/0018-void-arity-counting.md`,
   `coord/tasks/VOID-ARG-S1.md`, `coord/tasks/VOID-ARG-S2-PREP.md`.
4. **Goal 0026 artefact + ABI-hash check** — prebuilt Nix artefact per
   (GHC pin × platform) (XU decision 3) and M4 hash equality (XU
   decision 2, XU-D6 `jstg_abi` bump):
   `goals/0026-xunit-build-abi-roots-prim-routing.md`,
   `coord/verdicts/OPERATOR-DECISION-XUNIT-2026-09-28.md:10-13,47`.
5. **Exception roots / CP-2 retirement** — the versioned RTS root file
   (XU-D4) that the H3-2 flush root extends; `flushStdHandles` itself
   is H3 scope (`coord/tasks/EXCEPTION-ROOTS-XUD5.md:8`), XU-D5
   (`coord/verdicts/OPERATOR-DECISION-XUNIT-2026-09-28.md:45`).
6. **Census primops** — §6 items 2–5, 10: DATATAG
   (`coord/tasks/HELLO-DATATAG.md`), PLUSADDR
   (`coord/tasks/HELLO-PLUSADDR.md`), NODUPLICATE
   (`coord/tasks/HELLO-noDuplicate.md`), WIDECHAR
   (`coord/tasks/HELLO-WIDECHAR.md`), TAGTOENUM
   (`coord/tasks/HELLO-TAGTOENUM.md`), Addr family
   (`coord/tasks/H2-addr-ops.md`), `mkWeakNoFinalizer#`
   (`coord/tasks/HELLO-mkWeak.md`), `myThreadId#` /
   `writeInt8OffAddr#` (§6 item 10).

Gate 2 (byte-identical runs) starts only after gate 1. Its acceptance
set is H3-5 scope, not this section.

[FOLD: FD slice order within the two gates (verdict
`HELLO-FD-WRITEPATH-NOTE`, review §3 adjusted for OF-2): FD-0 census
(measure first, sizes OF-2) → FD-1 DV6R-1/2/4 → FD-2 handle-buffer Addr +
`writeWideCharOffAddr#` → FD-3 label pins (OF-3) + ADR 0020 §2.4 reader →
FD-EM NIO event manager (Goal 0010, OF-2) → FD-4 XU-D3 rows only for
reachable-but-never-run symbols OUTSIDE the event manager → FD-5 H3-FLUSH +
launcher exit → FD-6 native differentials, byte-identical "Hello JVM!"
(OF-4: Darwin-only first claim).]

## 8. Verification appendix (commands + hit counts)

Run at base `d6fd69db`, offline, worktree root. `RANK=`
`oracle/0000/evidence/2026-09-28-hello-compile-census/ranked-genuine.md`,
`PERDOC=`…`/compile-per-doc.log`.
Each command below re-greps one cited row; expected count follows `→`.

- `grep -c 'Main.main4: call of GHC.Internal.TopHandler.runMainIO1' $PERDOC` → 1
- `grep -c 'TopHandler.runMainIO1: primop myThreadId# is not supported' $PERDOC` → 1
- `grep -c 'TopHandler.\$wexitHelper#0: foreign operation shutdownHaskellAndExit' $PERDOC` → 1
- `grep -c 'TopHandler.\$wlvl#0: primop writeInt8OffAddr# is not supported' $PERDOC` → 1
- `grep -c 'Handle.Text.\$wwriteBlocks#0: primop writeWideCharOffAddr# is not supported' $PERDOC` → 1
- `grep -c 'IO.FD.\$wfdWrite: primop plusAddr# is not supported' $PERDOC` → 1
- `grep -c 'wwriteRawBufferPtr: foreign operation rtsSupportsBoundThreads' $PERDOC` → 1
- `grep -c 'c_write: foreign operation ghczuwrapperZC21ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCwrite' $PERDOC` → 1
- `grep -c 'c_safe_write: foreign operation ghczuwrapperZC20ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCwrite' $PERDOC` → 1
- `grep -c 'ghczuwrapperZC0ZCmainZCMainZCwrite' $PERDOC $RANK` → 0 (both files)
- `grep -c 'foreign operation localeEncoding' $PERDOC` → 0
- `grep -c 'rts_setMainThread\|stg_sig_install\|shutdownHaskellAndSignal\|c_errorBelch' $PERDOC $RANK` → 0 (both files)
- `grep -c 'Handle.Text.memcpy: foreign operation memcpy' $PERDOC` → 1
- `grep -c 'call of thunk GHC.Internal.IO.Handle.Internals.ioe_closedHandle' $PERDOC` → 2
  (CC-RANK truncates this reason at `…ioe_cl`, lines 1497/1500 — cite CC-PERDOC)
- `git diff --check` → clean; `git status --short` → only `docs/notes/H3-PLAN-DRAFT.md`

H3-3 citation checks (`G=` the gates checkout; `coord/…` paths resolve
there; `docs/…`/`goals/…` in this worktree):

- `test -f` over the 2 in-repo refs → 2 present, 0 missing
- `test -f` over the 17 `coord/…` refs (15 tasks/verdicts + H3-3
  verdict + H3-3 review) → present=17 missing=0
- `grep -c 'XS-OD-1' $G/coord/tasks/X-STATICS-DESIGN.md` → 5 (`:193` is the rule)
- `grep -c 'XS-OD-2' $G/coord/tasks/X-STATICS-DESIGN.md` → 9 (`:206` is the rule)
- `grep -c 'XS-C3' $G/coord/tasks/X-STATICS-CODE.md` → 1 (`:26`)
- `grep -c 'Err↔Exception is on the Hello path' $G/coord/tasks/X-CYCLE-CODE.md` → 1 (`:6`)
- `grep -c 'XU-D5' $G/coord/verdicts/OPERATOR-DECISION-XUNIT-2026-09-28.md` → 1 (`:45`)
- `grep -c 'XU-D6' $G/coord/verdicts/OPERATOR-DECISION-XUNIT-2026-09-28.md` → 1 (`:47`)
- `grep -c 'flushStdHandles.*H3 scope' $G/coord/tasks/EXCEPTION-ROOTS-XUD5.md` → 1 (`:8`)
- `grep -c 'mkWeakNoFinalizer' $G/coord/tasks/HELLO-mkWeak.md` → 2

## 9. JVM-side blockers (H3-4)

FACT (verdict `coord/verdicts/HELLO-H3-PLAN-292cb937.md:17-19`, review
`coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md:112-148`): the H3 plan
must name the JVM-side pieces. Blockers, each with its owning reference:

1. **DV6R-1/2/4 before `DeviceWrite` admission.** FACT
   (`coord/verdicts/DEVICE-V3-DV6-c14d8477.md:12-15`): the follow-up
   before `DeviceWrite` is admitted to compiled code is DV6R-1 (re-check
   `death` after `queue.add`, `DeviceWorker.java:135-152`), DV6R-2 (a test
   killing the real worker through the real death handler), DV6R-4 (a
   Linux JVM atomicity run). Review §H3-4
   (`coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md:116-119`) records §6
   item 7 as omitting these prerequisites.
2. **DV-6 third address class (critical path).** FACT
   (`docs/adr/0015-allowlist-v3.json:55`): every Handle byte buffer comes
   from `newBuffer` → `mallocForeignPtrBytes`; the v3 write rows fault on
   non-STATIC/non-NATIVE Addr, so every Hello write faults until a third
   address class lands — and landing it is a Java-behaviour change, which
   requires an allowlist version bump
   (`docs/adr/0015-hello-device-layer.md:34-35`). Review §H3-4
   (`coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md:120-125`) records §5
   as mentioning it with no §6 item or owner.
   [FOLD OF-1: DECIDED — NATIVE Addr over the pinned direct view (one shared
   copy). No new address class, no v4 bump; the `:55` bump note is moot.
   Owner: FD-2 (`coord/tasks/HELLO-FD2-HANDLEBUFFER.md`); the INV-HEAP-005
   adversarial check rides with it.]
3. **Launcher mode entering `:Main.main`.** FACT
   (`jvm/rts/src/ghcjvm/rts/Main.java:30-34`): `--io` "is not `runMainIO`".
   H3 needs a mode entering `:Main.main` (the GHC-generated `runMainIO
   main`) and then running the exit sequence: evaluate the flush root on a
   fresh fiber, then `System.exit` with the Haskell exit code.
   `Main.hsExit` today flushes only Java streams
   (`coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md:126-131`).
4. **`shutdownHaskellAndExit` row.** Genuine census row (`### 1`,
   TopHandler; §1 `$wexitHelper#0`); it must become an rts-intrinsic row
   (XU-D1 label kind,
   `coord/verdicts/OPERATOR-DECISION-XUNIT-2026-09-28.md:35-37`). It is
   `safe`: it re-enters Haskell (`hs_exit` runs the flush and finalizers).
   Exit-code encoding per `exitHelper` (`TopHandler.hs:289-296`): 0–255
   as-is, −127..−1 by signal, otherwise 0xff
   (`coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md:132-138`). §6 has no
   owner for it.
5. **`errorBelch2` row.** The C label is `errorBelch2`
   (`TopHandler.hs:218`, `Conc/Sync.hs:963`), not the Haskell name
   `c_errorBelch` used in §1/§8; it has 0 CC-PERDOC hits either way. It
   needs a v3/v4 row: stderr, `prog: ` prefix from the program name.
   Stderr differentials depend on it
   (`coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md:143-148`).

H3-4 citation checks (`G=` the gates checkout; `coord/…` paths resolve
there; `docs/…`/`jvm/…` in this worktree):

- `test -f` over the 3 in-repo refs → 3 present, 0 missing
- `test -f` over the 4 `coord/…` refs (H3-4 verdict + H3-4 review + DV6
  verdict + XU-D1 verdict) → present=4 missing=0
- `grep -c 'H3-4: add the JVM-side blockers' $G/coord/verdicts/HELLO-H3-PLAN-292cb937.md` → 1 (`:17`)
- `grep -c 'H3-4 HIGH' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 1 (`:112`)
- `grep -c 'DV6R-4 a Linux JVM atomicity run' $G/coord/verdicts/DEVICE-V3-DV6-c14d8477.md` → 1 (`:15`)
- `grep -c 'DV6R-1/2/4' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 3
- `grep -c 'third address class' docs/adr/0015-allowlist-v3.json` → 2 (`:55` unsafe row, `:74` safe row)
- `grep -c 'mallocForeignPtrBytes' docs/adr/0015-allowlist-v3.json` → 1 (`:55`)
- `grep -c 'bumps the allowlist version' docs/adr/0015-hello-device-layer.md` → 1 (`:35`)
- `grep -c 'not {@code runMainIO}' jvm/rts/src/ghcjvm/rts/Main.java` → 1 (`:33`)
- `grep -c 'XU-D1' $G/coord/verdicts/OPERATOR-DECISION-XUNIT-2026-09-28.md` → 1 (`:35`)
- `grep -c 'errorBelch2' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 5
- `grep -c 'shutdownHaskellAndExit' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 6

## 10. Native differentials — acceptance set (H3-5)

FACT (verdict `coord/verdicts/HELLO-H3-PLAN-292cb937.md:20-21`, review
`coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md:150-179`): operator
decision 2 requires a native differential per step
(`coord/verdicts/OPERATOR-DECISION-HELLO-PATH-2026-09-27.md:6`). Minimum
H3 set is against the pinned `-threaded` oracle, comparing stdout
bytes, stderr bytes, and exit status (review `:156-157`):

1. **(a) pipe.** `putStrLn "Hello JVM!"` to a pipe → exercises the §3
   exit-flush path (H3-1): block-buffered bytes leave only via the
   `hs_exit_` root (review `:158`).
2. **(b) file.** The same program to a file → seekable,
   `BlockBuffering` (review `:159`; buffering per §3,
   `IO/Handle/Internals.hs:494-503`).
3. **(c) no-newline.** `putStr` with no newline to a pipe → proves the
   exit flush, not a newline commit (review `:160-161`; newline commit
   is `writeBlocks`, §2 step 3).
4. **(d) `exitWith`.** `exitWith (ExitFailure 3)` after a `putStr` →
   exit code 3 plus the `real_handler` flush (review `:162-163`;
   `TopHandler.hs:187-210` flush-then-dispatch, `:289-296` encoding).
5. **(e) `error` on stderr.** `error "boom"` → stderr bytes `prog:
   Uncaught exception …` and exit 1, with a program-name normalisation
   record (review `:164-165`; `Conc/Sync.hs:951-959` default handler
   via `errorBelch2`, §9 item 5).
6. **(f) EPIPE.** stdout closed or `| head -c0` → EPIPE-on-stdout arm,
   exit 0 silent (review `:166-167`; `TopHandler.hs:206-210`).
7. **(g) non-EPIPE negative.** A failing flush must not report EPIPE
   (review `:168-169`; §3 allowlist-v3 rule, §5 write rows).

H3a tty: via a pty harness. On macOS the pty case is target-defined
per the v3 `isatty` row console-bit heuristic, so it must be classified
before it is run (review `:171-173`;
`docs/adr/0015-allowlist-v3.json:82` `isatty` row). H3a locale: C versus
UTF-8; the v3 `localeEncoding` row answers UTF-8 always as measured on
Darwin (review `:173-176`; `docs/adr/0015-allowlist-v3.json:139`); on a
Linux profile C locale gives `ANSI_X3.4-1968` → `mkAscii`
(`IO/Encoding.hs:316, 335`), so the row must grow a decision procedure
there.

[FOLD FDN-6: the FD note's S6 locale matrix contradicts measured v3 data —
on this profile a "Latin-1" differential expects UTF-8 bytes (the v3
`localeEncoding` row records the pinned Darwin oracle answering UTF-8 under
C, POSIX, en_SG.ISO8859-1, en_US.US-ASCII and others). And "UTF-8" routes to
the Haskell encoder (`mkTextEncoding'` maps "UTF8" to `UTF8.mkUTF8`,
`IO/Encoding.hs:297-300`), so iconv never runs; iconv symbols that are
reachable but dead get XU-D3 rows outside the event manager (FD-4).]

Each divergence keeps source, flags, both outputs, and a normalisation
record (review `:178-179`; `AGENTS.md:156`).

H3-5 citation checks (`G=` the gates checkout; `coord/…` paths resolve
there; `docs/…`/`AGENTS.md` in this worktree):

- `test -f` over the 2 in-repo refs → 2 present, 0 missing
- `test -f` over the 3 `coord/…` refs (H3-5 verdict + H3-5 review +
  HELLO-PATH operator decision) → present=3 missing=0
- `grep -c 'H3-5: the seven native differentials' $G/coord/verdicts/HELLO-H3-PLAN-292cb937.md` → 1 (`:20`)
- `grep -c 'H3-5 HIGH' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 1 (`:150`)
- `grep -c 'Minimum H3 differential set' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 1 (`:156`)
- `grep -c 'Each step has a native differential test' $G/coord/verdicts/OPERATOR-DECISION-HELLO-PATH-2026-09-27.md` → 1 (`:6`)
- `grep -c 'to a pipe . exit-flush path' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 1 (`:158`)
- `grep -c 'the same program to a file' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 1 (`:159`)
- `grep -c 'with no newline to a pipe' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 1 (`:160`)
- `grep -c 'after a .putStr' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 1 (`:162`)
- `grep -c 'error "boom"' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 1 (`:164`)
- `grep -c 'head -c0' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 1 (`:166`)
- `grep -c 'must not report EPIPE' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 1 (`:168`)
- `grep -c 'H3a: tty via a pty harness' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 1 (`:171`)
- `grep -c 'localeEncoding. row answers UTF-8' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 1 (`:173`)
- `grep -c 'Each divergence keeps' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 1 (`:178`)
- `grep -c '"symbol": "isatty"' docs/adr/0015-allowlist-v3.json` → 1 (`:82`)
- `grep -c '"symbol": "localeEncoding"' docs/adr/0015-allowlist-v3.json` → 1 (`:139`)
- `grep -c 'Every semantic divergence retains' AGENTS.md` → 1 (`:156`)

## 11. Spine primops — owners (H3-7)

FACT (verdict `coord/verdicts/HELLO-H3-PLAN-292cb937.md:25-26`, review
`coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md:206-215`): the two
spine primops get owners; `stg_sig_install` gets a defined behaviour.

1. **`mkWeakNoFinalizer#` — owner `HELLO-mkWeak`.** FACT:
   `Conc.Sync.mkWeakThreadId1` is refused on it (CC-PERDOC, 1 hit;
   CC-RANK `### 3`: Conc.Sync, ForeignPtr, Weak), and `runMainIO`
   calls `mkWeakThreadId` (`TopHandler.hs:93`), which is exactly
   `mkWeakNoFinalizer# t# t` (`Conc/Sync.hs:663-664`). Owner: the
   queued `coord/tasks/HELLO-mkWeak.md:2` package (W2.3 core,
   `mkWeak#` / `mkWeakNoFinalizer#`). This names the owner for the
   §1-table and §6 gap (review `:207-209`); binding-level evidence
   stays in §8. [FOLD: in flight 2026-10-01 — compiler verdict
   FIX-THEN-INTEGRATE
   (`coord/verdicts/HELLO-MKWEAK-COMPILER-f7d0145e.md`); slice-1a fix +
   MK1A-1 READY; compiler-fix writer out; 5c assembles MKWEAK RTS + fixed
   compiler.]
2. **`myThreadId#` — no live owner; decision raised.** FACT:
   genuine in 4 docs (CC-RANK `### 4`: Conc.Signal, Conc.Sync,
   Event.Thread, TopHandler); on the Hello spine as `runMainIO1`
   (`TopHandler.hs:92` via `Conc/Sync.hs:487-488`, `case
   (myThreadId# s)`). The only task naming it is the dormant
   `coord/tasks/W1.6-lowering.md:27` row (DO-NOT-INTEGRATE, `:4`,
   "do not resume"). Decision for the governor: cut an
   RTS-THREADID slice owning `myThreadId#` (current-fiber
   `ThreadId#`) as a gate-1 census primop (§7 step 6); until cut,
   §6 item 10 stays the tracker. [FOLD: cut 2026-10-01
   (`coord/tasks/HELLO-MYTHREADID.md`); READY posted, awaiting verdict. §6
   item 10 marked.]
3. **`stg_sig_install` — XU-D3 target-defined row.** FACT: the POSIX
   `install_interrupt_handler` (`TopHandler.hs:128-136`) discards
   both results (`_ <- setHandler …`, `_ <- stg_sig_install sig
   STG_SIG_RST nullPtr`); the C symbol has 0 CC hits (masked
   behind xmod first-refusals, §1). Defined behaviour, per XU-D3
   (`coord/verdicts/OPERATOR-DECISION-XUNIT-2026-09-28.md:39-42`):
   return `STG_SIG_DFL` (-1, `rts/include/rts/Signals.h:20`) —
   "previously default" — deterministic, matching a platform
   without signal delivery; unobservable on the Hello path
   (discarded, `TopHandler.hs:133-134`). Consequence: a JVM
   SIGINT ends the process natively (review `:213-215`); real
   delivery (`sun.misc.Signal` or FFM handlers) needs an ADR
   under INV-FFI-001. Row owner: the H3-6/OD-2 XU-D3-row slice
   (review OD-2 names `stg_sig_install` a candidate, `:250-251`);
   one test per row per XU-D3.

H3-7 citation checks (`G=` the gates checkout; `coord/…` paths resolve
there; `$PERDOC` is CC-PERDOC in this worktree):

- `test -f` over the 5 `coord/…` refs (H3-7 verdict + H3-7 review +
  HELLO-mkWeak + W1.6-lowering + XU verdict) → present=5 missing=0
- `grep -c 'H3-7: own' $G/coord/verdicts/HELLO-H3-PLAN-292cb937.md` → 1 (`:25`)
- `grep -c 'H3-7 MEDIUM' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 1 (`:206`)
- `grep -c 'mkWeakThreadId1' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 2 (`:207`, `:306`)
- `grep -c 'unowned?' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 1 (`:211`)
- `grep -c 'STG_SIG_DFL' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 1 (`:213`)
- `grep -c 'stg_sig_install' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 3 (`:212`, `:251`, `:277`)
- `grep -c 'TASK — mkWeak' $G/coord/tasks/HELLO-mkWeak.md` → 1 (`:2`)
- `grep -c 'DO-NOT-INTEGRATE' $G/coord/tasks/W1.6-lowering.md` → 1 (`:4`)
- `grep -c 'myThreadId#' $G/coord/tasks/W1.6-lowering.md` → 2 (`:2` title, `:27` row)
- `grep -c 'XU-D3' $G/coord/verdicts/OPERATOR-DECISION-XUNIT-2026-09-28.md` → 1 (`:39`)
- `grep -c 'mkWeakThreadId1: primop mkWeakNoFinalizer#' $PERDOC` → 1 (`:702`)

## 12. Exit-code collisions — target-defined (H3-9)

FACT (verdict `coord/verdicts/HELLO-H3-PLAN-292cb937.md:29`, review
`coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md:223-228`): two
collisions need a target-defined record before Haskell exit codes pass
through the launcher:

1. **2 = stack overflow = usage.** Native `real_handler` runs
   `reportStackOverflow` then `exit 2` (`TopHandler.hs:191-193`),
   while the launcher uses 2 for usage errors
   (`jvm/rts/src/ghcjvm/rts/Main.java:36-40`: 0 success, 1 uncaught
   Haskell exception, 2 usage, 3 link refused, 4 runtime fault, 5
   manifest/class checks). Once the `:Main.main` mode runs the
   Haskell `topHandler` (OD-3, §9 item 3), a bare status 2 is
   ambiguous between a Haskell stack overflow and a launcher usage
   failure.
2. **3/4/5 = launcher failures = user exits.** Launcher 3 (link
   refused), 4 (runtime fault, incl. stack-limit overflow), and 5
   (manifest/class checks) collide with user `exitWith (ExitFailure
   3/4/5)` (`TopHandler.hs:289-296` encoding, §9 item 4).

TARGET-DEFINED (record in `profiles/initial-profile.json`
`target_defined` when the H3-FLUSH slice lands the `:Main.main`
mode; `profiles/` is out of this note's scope, so this section is
the staging record):

- Differentials compare (stdout bytes, stderr bytes, exit status)
  only on programs that link: a status 3/5 never reaches a
  differential comparison as a Haskell result (review `:227-228`).
- Status 2/4 disambiguation is by stderr bytes, not the code: the
  launcher prints usage/fault diagnostics, while a Haskell stack
  overflow prints the native `Stack space overflow` report
  (`reportStackOverflow`, `TopHandler.hs:191-193`) — the kept
  stderr bytes in each differential's normalisation record (§10)
  are authoritative.
- The status code alone is therefore never asserted equal on the
  colliding values (2, 4) without the accompanying stderr bytes.

H3-8/H3-9 citation checks (`G=` the gates checkout; `coord/…` paths
resolve there; the rest in this worktree):

- `test -f` over the 3 in-worktree refs (`Main.java`,
  `profiles/initial-profile.json`, pinned `TopHandler.hs`) →
  3 present, 0 missing
- `test -f` over the 2 `coord/…` refs (H3-8/H3-9 verdict line +
  H3-8/H3-9 review) → present=2 missing=0
- `grep -c 'H3-8 cite committed evidence only' $G/coord/verdicts/HELLO-H3-PLAN-292cb937.md` → 1 (`:29`)
- `grep -c 'H3-8 LOW' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 1 (`:217`)
- `grep -c 'H3-9 LOW' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 1 (`:223`)
- `grep -c 'differentials only on programs that link' $G/coord/reviews/HELLO-H3-PLAN-292cb937-REVIEW.md` → 1 (`:228`)
- `grep -c 'hello-census-2[/]' docs/notes/H3-PLAN-DRAFT.md` → 0; `grep -c '[S]HARD-[12].md' docs/notes/H3-PLAN-DRAFT.md` → 0 (no C2 file citations remain; only the §0 H3-8 drop-note names the worktree)
- `grep -c 'ZCghczminternalZC' $PERDOC` → 35; `grep -c 'ZCmainZC' $PERDOC $RANK` → 0 (both files)
- `grep -n 'exit 2$' $PinnedTopHandler` → `:193` (stack-overflow arm `:191-193`)
- `grep -c '2 usage; 3 link refused; 4' jvm/rts/src/ghcjvm/rts/Main.java` → 1 (`:38-39`)
- `grep -c '"target_defined"' profiles/initial-profile.json` → 1 (landing place for the record)

## 13. FD fork disposition — 13/15 already decided (FDN-1)

FACT (review `coord/reviews/FD-WRITEPATH-NOTE-44aec5ac-REVIEW.md` §1, verdict
`coord/verdicts/HELLO-FD-WRITEPATH-NOTE-44aec5ac.md`): the FD note listed 15
forks and 7 questions as open with zero recommendations and no citations.
13 forks and 6 questions were already decided. Do not re-decide them; do not
cut code slices from the note's §5. Disposition (review §1 table; `v3` =
`docs/adr/0015-allowlist-v3.json` rows, `H3V` = the H3 plan verdict):

| Fork | Disposition | Decided by |
|---|---|---|
| F-SAFE | decided (Hello) | v3 write + `fdReady` rows (shared impl, no suspension); full scheduling Goal 0015 |
| F-INTERRUPTIBLE | decided | none native; pinned base unpatched (ADR 0015 D1); Goal 0015 |
| F-BOUND / Q3 | decided | v3 `rtsSupportsBoundThreads` = `true` pure constant (DV-10, one label/module) |
| F-MASK | decided | base unpatched; shims never suspend; INV-RTS-002 differentials Goal 0008/0009 |
| F-BUF | decided | native `getCharBuffer` + 8192 (`FD.hs:145-146`); v3 `isatty` bit; ISATTY verdict |
| F-FLUSH / Q5 | decided | XU-D5 + H3V H3-1/OD-1; native `hs_exit_` flush (§3 [FOLD FDN-4]) |
| F-ENC / Q4 | decided | ADR 0015 D3; v3 `localeEncoding` = UTF-8; Haskell encoder (§10 [FOLD FDN-6]) |
| F-ERR | decided | v3 `errno_mapping` (never default EPIPE); per-fiber `DeviceErrno` |
| F-EVENT / Q2 | runtime decided, link open | v3 `fdReady` = 1 at once; STRICT closure → OF-2 (§6 item 13) |
| F-FD / Q1 | decided | ADR 0015 D2: fd 1 = `FileDescriptor.out`, fd 2 = `FileDescriptor.err` |
| F-NATIVE | decided | ADR 0015 D4 + v3 pure profile; FFM later (INV-FFI-001, Goal 0015) |
| F-SCOPE / Q7 | non-question | CPP resolved by host GHC before STG (INV-COMP-001); XU decision 4 |
| F-PARTIAL | decided | v3: one `FileChannel.write` per call, short count like C; keep the `fdWrite` loop |
| F-DEBUG | non-fork | `c_DEBUG_DUMP = False` literal; `puts`/`traceIO` share the ZC21 row |
| F-ORDER | decided | H3V H3-3 two gates; MKWEAK forks verdict; ADR 0018 + VOID-ARITY verdict |
| Q6 (capability release) | decided (Hello) + governor item | v3 lane-permit wait; add to profile `target_defined` at the next allowlist event |
| DV6R-1/2/4 | decided prerequisite | `DEVICE-V3-DV6` verdict; FD-1; DV6R-1 still open on master at review time |
| DV-6 handle-buffer Addr | decided by OF-1 | NATIVE Addr over pinned direct view (§5/§9 [FOLD OF-1]); FD-2 |

Genuinely open and now decided by the operator (verdict OF-1..OF-4): OF-1
(DV-6, option a), OF-2 (real NIO event manager first, Goal 0010; no refusal
rows/intrinsic), OF-3 (label pins = governor re-pin within v3), OF-4 (first
byte-identical Hello claim is Darwin-only, named in the INV-COMP-003 tuple).

## 14. Fold record — micro-fixes and follow-ups

- [FOLD FDN-10]: safe `fdReady` (`FD.hs:498-499`) is NOT on the write path —
  it is `ready`'s call, reached at link time only through the `IODevice FD`
  dictionary. The path uses W4 (unsafe poll) only.
- [FOLD FDN-11]: the FD note's evidence cites uncommitted `/tmp` artefacts
  (H3-8 precedent — not citable; this plan cites committed revisions only).
  Its `TopHandler.hs:104` cite is off by one; the `-- hs_exit() will flush`
  comment is at `:105`.
- [FOLD FDN-12]: the first "byte-identical to native" gate names the full
  INV-COMP-003 tuple (v3 profile block, `docs/adr/0015-allowlist-v3.json:5-13`):
  GHC source `stable-ghc-9.14` rev `2c2ebfa8a18a017f023d3681efc98e6731281abd`,
  JSTG ABI `jstg-2.1-draft`, RTS ABI `ghc-jvm-rts-0.3-draft`, JVM Temurin
  25.0.3 (JDK 25, `--release 25`), 64-bit machine model, pure profile (no
  FFM/JNI, Device* shims), Darwin-only per OF-4 (Linux follows with H3a).
- [FOLD FDN-13]: debug writes are not `puts` only — `traceIO`
  (`Internals.hs:978-982`) and `debugIO` (`:968-974`) also call `c_write 1`
  via `withCStringLen`. Dead at -O1 on the `False` literal; same v3 row,
  no fork.
- Governor follow-ups (not this fold): Q6 `target_defined` profile entry at
  the next allowlist event; FD-3 reader per ADR 0020 §2.4 after OF-3 pins;
  review observation — the compiler message "void arity, ADR 0018 pending"
  is stale now that ADR 0018 is accepted (text fix queued).

[FOLD] citation checks (`G=` the gates checkout; the rest in this worktree):

- `test -f` over the 2 `coord/…` fold refs (FD verdict + FD review) → 2
  present, 0 missing
- `git cat-file -t 44aec5ac` → commit; `git show 44aec5ac --stat` → 1 file,
  `docs/notes/HELLO-FD-WRITEPATH-DESIGN.md`
- `grep -c 'OF-1' $G/coord/verdicts/HELLO-FD-WRITEPATH-NOTE-44aec5ac.md` → 2
- `grep -c 'FDN-5' $G/coord/reviews/FD-WRITEPATH-NOTE-44aec5ac-REVIEW.md` → 1 (defect-table row)
- `grep -c '153.*GHC.Internal.Event' $G/coord/reviews/FD-WRITEPATH-NOTE-44aec5ac-REVIEW.md` → 2 (FDN-5 row + checks-run line)
- `grep -c 'jstg-2.1-draft' docs/adr/0015-allowlist-v3.json` → 2 (profile `:7` + row cite)
- `grep -c 'Darwin-only' docs/notes/H3-PLAN-DRAFT.md` → ≥2 (§7 fold order, §14 tuple)
- `git diff --check` → clean; `git status --short -- docs/notes/` → only the new file
