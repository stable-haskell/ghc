<!-- SPDX-License-Identifier: Apache-2.0 -->
# Compiled Haskell unpackClosure# acceptance

`Main.hs` drives the `unpackclosure` family surface through an ordinary
`main :: IO ()`: `unpackClosure# :: a -> (# Addr#, ByteArray#,
Array# b #)`, imported from `GHC.Exts` (which re-exports `GHC.Prim`
wholesale in the pinned base; only `whereFrom#` is hidden). Pinned
provenance: ghc-src rev `2c2ebfa8`, `compiler/GHC/Builtin/primops.txt.pp`
`UnpackClosureOp` (`GenPrimOp`, `NoEffect`, out-of-line), GHC 9.14
native oracle. At HEAD the compiler `Spec` row is registered
(`Primops.registerUnpackClosureFamily`: 1 lifted arg, 3 reference
results); admission covers the primops in `Primops`.

The fixture builds three admitted carriers at runtime through `NOINLINE`
producers -- `P Int# Word# Double#` (`-1234567890123456789`, `maxBound`,
`1.5`), `S1 Int#` (`42`), `S2 Word# Double#` (`7`, `-2.5`) -- seqs each
to WHNF, then unpacks with strict `case` (never `let`: the `Array# b`
element is polymorphic). The `seq` forcing is load-bearing, not
defensive: `unpackClosure#` carries default `topDmd` strictness (no
`evalDmd`), so it never evaluates its argument -- without the `seq` it
would observe the thunk closure natively and fault on the JVM slice.

Each unpack asserts stable fields only: `sizeofByteArray#` (32/16/24),
`sizeofArray#` (0/0/0), and the payload words as unsigned decimals
(`P`: `17212176183586094827`/`18446744073709551615`/`4609434218613702656`;
`S1`: `42`; `S2`: `7`/`13836183955189006336`), read with
`indexWord64Array#` plus an explicit `word64ToWord#` conversion. The
closure header word and the info `Addr#` are run-varying native
pointers and are never compared: on the JVM the header slot is a stable
per-image ordinal instead (explicit target-defined behavior, pinned by
`UnpackClosureCheck`, never byte-compared). Success prints exactly
`unpack:ok\n` (10 bytes). Each failed predicate has a distinct
`unpack:*` error label and must fail the run.

Scope is the positive admitted surface only: pointer-free nonempty
full-word constructors. The refusal battery (pointer/`Addr#`/narrow/
nullary shapes, thunks, legacy descriptors, shape mismatches) stays
JVM-side in `UnpackClosureCheck` and `UnpackClosureEmitCheck`: native
succeeds where the first slice loudly refuses, so refusals cannot
appear in a differential. `dataToTag#` is not used (outside the family;
tags are pinned JVM-side through the struct bytes), nor is `whereFrom#`
(a separate family, hidden from `GHC.Exts`).

`tests/e2e/test_packaged_haskell_unpack.py` copies this exact source
into fresh directories outside the checkout. Native GHC compiles it
separately at `-O0` and `-O1`. The installed CLI compiles fresh source
at `-O1`; a separate explicit opt-in covers `-O0` after `-O1`
qualification. Only the resulting jar is copied into the JVM run
directory. Both backends require exit 0, exactly 10 stdout bytes, and
empty stderr. The existing demo and sandbox helpers provide sanitized
environments, restricted filesystem access, no network, owned process
cleanup, and separate stdout/stderr logs. Compile wall limits are 1,800
seconds; runtime wall limits are 120 seconds; native runtime CPU is
limited to 60 seconds. Sources and artifacts are retained before
execution.

The prepared install must be refreshed with the current unpackClosure
RTS and compiler before JVM qualification, using the accepted boot
snapshot and frontend producer. The test checks the installed driver
against this tree, reads the install's recorded JDK, and never
installs, rebuilds the frontend, or falls back to a cached Main
program. The existing `UnpackClosureCheck`, `UnpackClosureFamilyCheck`,
and `UnpackClosureEmitCheck` pins remain unchanged.

Focused commands for a leased window, using Nix-provided pinned tools:

```sh
GHC_JVM_UNPACK_NATIVE_GHC=/absolute/path/to/pinned/ghc \
  python3 -m unittest tests.e2e.test_packaged_haskell_unpack.PackagedHaskellUnpackClosure.test_native_O0 \
    tests.e2e.test_packaged_haskell_unpack.PackagedHaskellUnpackClosure.test_native_O1 -v
GHC_JVM_UNPACK_INSTALL_HOME=/absolute/path/to/refreshed/install \
  python3 -m unittest tests.e2e.test_packaged_haskell_unpack.PackagedHaskellUnpackClosure.test_01_installed_O1 -v
GHC_JVM_UNPACK_INSTALL_HOME=/absolute/path/to/refreshed/install GHC_JVM_UNPACK_O0=1 \
  python3 -m unittest tests.e2e.test_packaged_haskell_unpack.PackagedHaskellUnpackClosure.test_02_installed_O0 -v
```

Status: PREP-ONLY (OWED). Authored source-only at HEAD `d67e8374`
without any build or test run. No qualification claim: native `-O0`/
`-O1` and installed JVM `-O1`/`-O0` legs all await the integrator's
leased window. Missing selectors produce explicit `SKIP (NOT
ACCEPTANCE)` results; a skip is never a passed acceptance case.
