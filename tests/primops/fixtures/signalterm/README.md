<!-- SPDX-License-Identifier: Apache-2.0 -->
# signalterm fixtures (Goal 0028 exit path)

Direct safe-FFI `shutdownHaskellAndSignal` acceptance program for the
native side of the signal-terminal differential. The JVM half
(`ghcjvm.rts.SignalTerminal`, package-private, Loader-UNLISTED,
`Main`-boundary only) implements the same pinned
`RtsStartup.c:879-903` order: reset to default, unblock, stop/continue
exclusions fall to 255, else kill our own pid and return 255 iff
still alive.

## Layout

- `SignalTermExec.hs`: standalone `module Main`, `base` only. Prints a
  flushed `RAISING <sig>` marker, calls
  `shutdownHaskellAndSignal sig 0` via `foreign import ccall safe`.
  The native call NEVER returns to the Haskell continuation: if it
  ever does, the program prints `SLIPPED-ALIVE <sig>` and exits 42
  (UNREACHABLE negative assertion — reaching it fails the queued
  acceptance loudly). The FFI type is `CInt -> CInt -> IO ()`
  because `HsBool` is C `int` (Haskell `CBool` would marshal as C
  `_Bool` and misread the flag).

## Typecheck (this slice; exact pinned-GHC command)

```sh
cd tests/primops/fixtures/signalterm && timeout 120 \
  /nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc \
  -fno-code SignalTermExec.hs
```

Expected: exit 0, `[1 of 1] Compiling Main ( SignalTermExec.hs,
nothing )`, zero warnings. Proves: the safe-FFI import shape and all
`base` imports typecheck under the pinned GHC 9.14. Proves NOTHING
about outputs, linkability, or runtime behavior.

Evidence (recorded at authoring; rerun verbatim to confirm):

```text
$ cd tests/primops/fixtures/signalterm && timeout 120 \
  /nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc \
  -fno-code SignalTermExec.hs
[1 of 1] Compiling Main             ( SignalTermExec.hs, nothing )
EXIT=0
```

Zero warnings; no `.hi`/`.o` artifacts written (`-fno-code`).

## Queued execution (behind the single heavy lease)

Compiling, linking, and running this program needs the pinned GHC
build closure and runs only under the single heavy lease; it is NOT
part of this slice. Queued recipe (governor-owned):

```sh
/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc \
  -o /tmp/signalterm/SignalTermExec SignalTermExec.hs
# Darwin (exclusions 17/18/21/22/19):
for sig in 15 9 17 18 21 22 19 28; do
  timeout 60 /tmp/signalterm/SignalTermExec "$sig"
done
# Linux (exclusions 19/20/21/22/18):
for sig in 15 9 19 20 21 22 18 28; do
  timeout 60 /tmp/signalterm/SignalTermExec "$sig"
done
```

Queued expectations (native oracle reference for the JVM
differential; each run in an OWNED child process, never the driver):

- `15` (SIGTERM): dies by SIGTERM (`WIFSIGNALED`, 15).
- `9` (SIGKILL): dies by SIGKILL (`WIFSIGNALED`, 9).
- Exclusions — Darwin `17`/`18`/`21`/`22`/`19`
  (`SIGSTOP`/`SIGTSTP`/`SIGTTIN`/`SIGTTOU`/`SIGCONT`), Linux
  `19`/`20`/`21`/`22`/`18`: prints `RAISING`, then the process ends
  255 from inside the RTS WITHOUT stopping and WITHOUT reaching the
  Haskell continuation (never `ALIVE`, never `SLIPPED-ALIVE`).
- `28` (SIGWINCH, default-ignored both platforms): prints `RAISING`,
  then ends 255 the same way (never `ALIVE`).
- Any run printing `SLIPPED-ALIVE` or exiting 42 is a native-contract
  SLIP and fails the differential loudly.

No oracle weakening: this directory adds no expected-output file,
touches no oracle under `oracle/` or `conformance/`, and asserts no
threshold. The typecheck above is provenance only.
