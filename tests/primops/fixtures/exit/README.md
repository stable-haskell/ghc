# Exit/shutdown ccall fixtures (Goal 0028 Hello production path)

Acceptance-program prep for `shutdownHaskellAndExit` /
`shutdownHaskellAndSignal` (safe ccall). Pinned C shape from the
pinned-GHC `RtsAPI.h` (both `STG_NORETURN`):

- `void shutdownHaskellAndExit(int exitCode, int fastExit);`
- `void shutdownHaskellAndSignal(int sig, int fastExit);`

## Files

- `ExitSlice.hs`: safe-ccall foreign imports plus the case drivers.
- `ExitNativeMain.hs`: argv-selected native driver, one case per process.

## Cases (one process invocation each; every case terminates the process)

| argv | Driver | Observable |
|---|---|---|
| `exit <code> <fast>` | `exitCode` | uncaught status: process exits with exactly `<code>` (seed `<code>` with 0/7/255) |
| `signal <sig> <fast>` | `signalSelf` | process dies by exactly `<sig>` (real signal terminal, never a synthesized 128+sig status) |
| `caught <code> <fast>` | `caughtExit` | caught-continuation: neither the handler nor the continuation runs; outcome identical to `exit` |
| `caught-signal <sig> <fast>` | `caughtSignal` | signal variant of the caught-continuation case |
| `buffered <fast>` | `bufferedExit` | buffered-output distinguisher: safe flushes `exit-buffered-marker`, fast drops it |
| `child <code> <fast>` | `childExit` | child-request: a forked thread's request exits the process with the child's code |

No expectation above is pinned until the queued native run records it;
the JVM leg must then agree byte for byte (stdout/stderr) and status
for status (exit code or death-by-signal). No oracle weakening, no
invented root causes.

## Typecheck (this task; pinned GHC, no build, no execution)

From the repository root, with the Nix-provisioned environment on `PATH`:

```
ghc --numeric-version  # must print 9.8.4
ghc -fno-code -itests/primops/fixtures/exit tests/primops/fixtures/exit/ExitNativeMain.hs
```

Both commands are network-disabled and write no artifacts (`-fno-code`
typechecks only; the foreign imports need no linkable RTS symbols).

## Queued behind the single heavy lease (not run here)

- Native build: `ghc -itests/primops/fixtures/exit
  tests/primops/fixtures/exit/ExitNativeMain.hs -o /tmp/exit-native`
  (links the pinned GHC RTS for the shutdown symbols), then one
  invocation per case row above, recording stdout/stderr/exit-status
  (waitpid status for the signal rows: `WIFSIGNALED` + exact signal).
- JVM leg after integrator wiring (ccall codegen + Loader/Admission +
  `Main` shutdown phases): same argv matrix, byte-for-byte and
  status-for-status comparison against the recorded native outcomes.
- In-tree `javac` of `RuntimeExitOps.java` / `RuntimeExitOpsCheck.java`:
  queues behind the integrator landing the frozen seam
  (`RuntimeExitControl`, `Scheduler.exitRequest`, `Abi.EXIT_REQUEST`).
  Both files are verified in this task against a spec-exact seam
  overlay in `/tmp` (see the slice report), never against edited
  shared files.
