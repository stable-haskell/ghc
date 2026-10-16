<!-- SPDX-License-Identifier: Apache-2.0 -->
# whereFrom constructor fixture (0028-wherefrom)

Status: `partial`. Source shapes for the constructor-domain `whereFrom#`
slice: a single-word `Probe` (`Int#`), `NOINLINE` runtime builders, a
scrutinising value projection, a raw `whereFrom#` hit-flag observer, and a
`GHC.InfoProv.whereFrom` provenance observer. JVM behavior pins live in
`WhereFromCheck` (RTS legs) and `WhereFromEmitCheck` (handler legs); this
fixture pins the Haskell constructors and the per-runtime observations.

## Files

| File | Role |
|---|---|
| `WhereFromEntry.hs` | `Probe` (`Int#`): strict field, `NOINLINE` builder, scrutinising `NOINLINE` projection `entry`, raw-flag observer `flagEntry` (72-byte `InfoProvEnt` buffer), provenance observer `infoEntry` (`GHC.InfoProv.whereFrom`); runtime-derived inputs |
| `WhereFromNativeMain.hs` | Native/JVM driver printing two `proj` rows, two `flag` rows, then two `info` rows |
| `README.md` | This record: row shapes, pending capture procedure, field inventory, difference limits |

## Row shapes

The driver prints exactly six lines: `proj` (value projection), `flag`
(raw `whereFrom#` flag), `info` (full `InfoProv` observation), each for
selectors `0` and `41`:

```text
<proj-0>
<proj-41>
<flag-0>
<flag-41>
<info-0>
<info-41>
```

An `info` row is `miss`, or `hit name=<..> desc=<u32> ty=<..> label=<..>
unit=<..> module=<..> file=<..> span=<..>` (no addresses: the `InfoProv`
record carries none). By-construction predictions (`proj` is the identity:
`0`, `41`) are UNVERIFIED until oracle capture; `flag`/`info` rows are
pending oracle observations. No expected row is recorded here and no
native-vs-JVM row equality is claimed until real runs exist on each
runtime.

## Pending native capture (integrator-owned)

GHC compile and native execution are queued behind the heavy lease
(coordinator release); the slice performs no GHC capture beyond the
`-fno-code` typecheck below. The integrator records the capture as
`WhereFromEntry-O0.native.out` / `WhereFromEntry-O1.native.out` beside
this README, using the pinned oracle exactly:

```sh
ORACLE=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14
$ORACLE/bin/ghc -O0 -finfo-table-map -Wall \
  WhereFromNativeMain.hs WhereFromEntry.hs -o wherefrom-O0
./wherefrom-O0 > WhereFromEntry-O0.native.out
$ORACLE/bin/ghc -O1 -finfo-table-map -Wall \
  WhereFromNativeMain.hs WhereFromEntry.hs -o wherefrom-O1
./wherefrom-O1 > WhereFromEntry-O1.native.out
```

Oracle identity: `The Glorious Glasgow Haskell Compilation System,
version 9.14 (Stable Haskell Edition)`, source profile `stable-ghc-9.14`
rev `2c2ebfa8a18a017f023d3681efc98e6731281abd`
(`artifacts/native-ghc/manifest.json`). Without `-finfo-table-map` the
flag/info rows collapse to `0`/`miss` on every runtime; only the
`-finfo-table-map` captures are differential evidence.

Slice typecheck evidence (no code generation, no execution):

```sh
$ORACLE/bin/ghc -fno-code -finfo-table-map -Wall \
  WhereFromEntry.hs WhereFromNativeMain.hs
# [1 of 2] Compiling WhereFromEntry / [2 of 2] Compiling Main, no warnings
```

The `InfoProv` field vocabulary (`ipName`, `ipDesc`, `ipTyDesc`,
`ipLabel`, `ipUnitId`, `ipMod`, `ipSrcFile`, `ipSrcSpan`; `whereFrom :: a
-> IO (Maybe InfoProv)`) was read from the pinned oracle's own
`ghc-internal-9.1400.0` interface (`--show-iface`), not assumed.

## Field inventory (native vs JVM)

Full `InfoProvEnt` field set, retained on both runtimes; the JVM column is
what the registry materializes, the native column is what the info-table
map carries:

| # | Prov offset | Native (`InfoProv`) | JVM (`IpeRegistry` entry) |
|---|---|---|---|
| 0 | `info@0` | info-table address (echo) | key-address echo (never a registered cell) |
| 1 | `table_name@8` | `ipName` (binder table name) | TARGET-DEFINED (empty type/source metadata) |
| 2 | `closure_desc@16` (u32) | `ipDesc` (closure descriptor) | TARGET-DEFINED (registry binder field) |
| 3 | `ty_desc@24` | `ipTyDesc` (type description) | TARGET-DEFINED (empty type/source metadata) |
| 4 | `label@32` | `ipLabel` (occurrence label) | TARGET-DEFINED (registry binder field) |
| 5 | `unit_id@40` | `ipUnitId` (unit identity) | TARGET-DEFINED (registry binder field) |
| 6 | `module@48` | `ipMod` (module name) | TARGET-DEFINED (registry binder field) |
| 7 | `src_file@56` | `ipSrcFile` (source file) | TARGET-DEFINED (empty type/source metadata) |
| 8 | `src_span@64` | `ipSrcSpan` (source span) | TARGET-DEFINED (empty type/source metadata) |

## Difference limits (explicit)

1. Provenance strings and the descriptor u32 are TARGET-DEFINED on the
   JVM: the registry binder fields carry empty type/source metadata.
   Native carries real binder/module/source provenance. No
   source-provenance equivalence is claimed, now or as a future default;
   a later goal must explicitly adopt provenance parity with its own
   differential evidence. Never treat equal JVM/native field bytes as
   proven, and never weaken a provenance comparison to make a gate pass.
2. The hit flag is link-defined on both runtimes (native: info-table map
   presence; JVM: `IpeRegistry` publication for the heap-info key). No
   cross-runtime flag equality is claimed until real runs exist on each
   runtime.
3. Shared obligations (pinned by `WhereFromCheck` on synthetic entries):
   the exact 72-byte layout (offsets, u32 LE, NUL termination, info
   echo), miss-leaves-buffer-untouched, and miss-before-output-validation
   order.
4. Domain restriction (deliberate, loud): native inspects the CURRENT
   info pointer of any object; this JVM slice accepts constructor
   carriers with Linker-attached heap info and REFUSES every other
   carrier (thunks, PAPs, cells, null) with a named fault — never a
   faked miss. Widening the carrier domain is integrator-owned.
