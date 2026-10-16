<!--- SPDX-License-Identifier: Apache-2.0 -->
# Heap-overflow report fixtures (Goal 0028, heap-report leg)

`HeapReportMain.hs` is the real acceptance program: module `Main`, one
`foreign import ccall unsafe "reportHeapOverflow" :: IO ()` (the
`GHC.Internal.Conc.Sync`, Sync.hs:941-942 shape), then the continuation
marker `heapreport-continued` on stdout. The marker proves the report leg
returns without exit, throw, or flush. The program returns normally after
the marker; the 251 exit belongs to the integrator's Haskell-caller slice.

`STAGED-COMMANDS.sh` holds the exact queued native-capture and JVM-execution
commands (plusaddr-exec shape: oracle `--make -threaded` build, then
frontend `--jstg-out`, compiler `--jar`, launcher `--io Main.main`). It
refuses to run unless `HEAVY_WINDOW=1`: native capture and JVM execution
run behind the integrator's heavy window, not in-slice.

## Predicted outcomes (PREDICTED, unverified — the queued runs record truth)

Native (oracle `ghc --make -threaded`): the native report text on stderr;
the marker is expected absent and the exit nonzero if native
`reportHeapOverflow` exits inside the call. The capture records the ground
truth either way.

JVM (`Main.main` under `ghcjvm.rts.Main --io`): stdout is exactly
`heapreport-continued\n`; stderr is `program: Out of memory\n\n` (the
`Main.jarBase(program.jar)` prefix prediction — confirm against the
integrator's `Main` slice; the report leg only renders the configured
`programName`); the body ends in the native double LF. Exit status is
recorded, not asserted (251 arrives with the integrator's caller slice).

## Verified in-slice (light only)

* `HeapReportMain.hs` typechecks under the pinned oracle GHC with
  `-fno-code` (no codegen, no link).
* `STAGED-COMMANDS.sh` passes `bash -n` and its fail-closed guard trips
  without `HEAVY_WINDOW=1`.
* The report leg itself is accepted by `HeapOverflowReportCheck`
  (byte-exact units, owned-child stderr captures, two-`-Xmx` probe).
