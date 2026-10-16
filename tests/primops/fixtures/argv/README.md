<!-- SPDX-License-Identifier: Apache-2.0 -->
# Program-argv acceptance fixtures (Goal 0028 packaging argv seam)

Status: PREPARED. The program typechecks with the pinned oracle (see
below). Native capture and JVM execution are QUEUED behind the
integrator's heavy window: exact commands are staged here, nothing
below the typecheck has been run. No expected-output file is
committed; the capture record is produced by the queued commands. No
oracle is touched.

## Pinned ground truth

GHC 9.14 revision `2c2ebfa8a18a017f023d3681efc98e6731281abd`, store
`/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source` (fact: verified
by direct read of the pinned source in this task):

| Source | Fact |
|---|---|
| `rts/RtsFlags.c:47,49` | `prog_argc` / `full_prog_argc` are C `int` globals |
| `rts/RtsFlags.c:2643-2647` | `void getProgArgv(int *argc, char **argv[])`: `if (argc) { *argc = prog_argc; } if (argv) { *argv = prog_argv; }` |
| `rts/RtsFlags.c:2681-2685` | `void getFullProgArgv(int *argc, char **argv[])`: the same two guarded stores from `full_prog_argc` / `full_prog_argv` |

Goal 0028 frozen contract (delegated-task pin, not an observed GHC
artifact): both labels lower to JSTG `[addr,addr,VOID]->[]` as `ccall
UNSAFE void(int*,char***)`; in the first ordinary-args-only slice both
serve the identical captured argv. No GHC RTS-option parsing is
claimed. Whether GHC emits exactly that JSTG shape for the import in
`ArgvSlice.hs` is verified when the queued JVM leg runs, not here.

Oracle toolchain:
`/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc`
(version 9.14). Plain `ccall` (not `capi`) means the native code
generator emits a direct symbol reference; `getFullProgArgv` is
defined by the pinned RTS, so the queued native build links with no
extra flags or C shims.

## Files

- `ArgvSlice.hs`: `ordinaryArgs` (via `getArgs`: program args without
  argv0) and `fullArgs` (via the raw `getFullProgArgv` FFI import under
  test, INCLUDING argv0 at index 0).
- `ArgvNativeMain.hs`: `Main` printing both sections back to back and
  exiting 0.

## Output shape

Each section is a count line followed by one line per arg:

```
<ordinary count>
<ordinary arg 1>
...
<full count>
<full argv[0]>
...
```

The ordinary section excludes argv0; the full section includes it, so
the two sections differ by exactly the argv0 element on every leg.
The differential compares each section native-vs-JVM separately,
never the two sections against each other.

## Typecheck (this task; pinned GHC, no build, no execution)

From the repository root:

```
/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc --numeric-version  # must print 9.14
/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc -fno-code -itests/primops/fixtures/argv tests/primops/fixtures/argv/ArgvNativeMain.hs
```

Both commands are network-disabled and write no artifacts (`-fno-code`
typechecks only; the foreign import needs no linkable RTS symbol).

## Queued behind the single heavy lease (not run here)

- Native build: `ghc -itests/primops/fixtures/argv
  tests/primops/fixtures/argv/ArgvNativeMain.hs -o /tmp/argv-native`
  (links the pinned GHC RTS for `getFullProgArgv`), then one
  invocation per matrix row below, recording stdout/exit-status.
- JVM leg after integrator wiring (argv FFI admission/codegen rows,
  launcher capture, scheduler holder field): same matrix, section for
  section byte-exact against the recorded native outcomes.
- Matrix rows (ordinary args only): no args; one arg; several args;
  an arg with spaces; an empty-string arg; a UTF-8 arg under a pinned
  UTF-8 locale (both legs decode per their documented profile: the
  native leg per locale, the JVM leg as Java strings bridged UTF-8).
- Explicitly out of the queued matrix: `+RTS ... -RTS` rows (no RTS
  parsing claim in this slice), non-decodable byte argv, and
  `setProgArgv` / `withArgs` / `withProgName` behavior (refused
  scope, no entry point).
