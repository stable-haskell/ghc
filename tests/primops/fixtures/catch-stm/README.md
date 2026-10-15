<!-- SPDX-License-Identifier: Apache-2.0 -->
# catchSTM# acceptance inputs (Goal 0028 R5)

Compiled-Haskell inputs for the `catchSTM#` acceptance run (the run itself
is the integrator's). Deterministic, single-threaded, no timing dependence.

## Files

| File | Role |
|---|---|
| `CatchStmEntry.hs` | Entries: saturated primop applications, explicit state, dummy `Int#` |
| `CatchStmNativeMain.hs` | Native `Main` printing one row per entry |
| `expected.txt` | Exact expected stdout bytes (blessed from native GHC below) |

## Entries

| Entry | Exercises | Row |
|---|---|---|
| `entrySuccess` | nested commit merges; handler never runs | `success 707` |
| `entryHandlerDiscards` | sync raise aborts child (99 dropped), handler echoes 42 | `handler-discards 4200` |
| `entryHandlerWrites` | handler writes 7 in the parent txn, committed | `handler-writes 4207` |
| `entryRetryBypass` | `retry#` bypasses the handler into `orElse` right | `retry-bypass 11` |

Rows combine observables arithmetically (`result * 100 + tvarContents`) so a
wrong merge/discard changes the row (e.g. a merged child write would print
`4299`, not `4200`).

## Native qualification

```sh
cp CatchStmEntry.hs CatchStmNativeMain.hs <scratch>/
cd <scratch>
ghc --make -O0 -outputdir out0 -o prog0 CatchStmNativeMain.hs && ./prog0
ghc --make -O1 -outputdir out1 -o prog1 CatchStmNativeMain.hs && ./prog1
```

Observed with GHC 9.8.4 (`/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/bin/ghc`,
diagnostic only): O0 and O1 print byte-identical output equal to `expected.txt`.

Recaptured with the pinned oracle GHC 9.14
(`/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc`,
R5FIX): O0 and O1 are byte-identical to each other and to the 9.8.4 rows
(`sha256 49e48bd98257bb0404dc6fb0d1dd0b6901a943c8a8ff033a59829046665d887c`
over `expected.txt`); no oracle change, no weakening. macOS link note: the
pinned GHC's `clang` phase needs the platform libiconv search path,
`-optl-L/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk/usr/lib`.

## Out of scope here (covered by the RTS check)

Concurrent validation races, async bypass, read-retention internals, and the
no-mask-transition property are pinned by `CatchStmCheck`, not by entries:
at Haskell level the CATCH_STM frame's own non-restore of the mask is
unobservable (mask frames balance on every unwind path; GHC Note [Update
async masking state on unwind]), and mask-code encodings differ across
runtimes. Emitted-code shape (push call, enter order, no mask access) is
pinned by `CatchStmEmitCheck`.
