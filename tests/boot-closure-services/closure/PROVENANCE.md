<!-- SPDX-License-Identifier: Apache-2.0 -->
# Boot-closure refresh: `GHC.Internal.Prim.Panic` JSTG document

## Why this file exists

`BootClosureServicesCheck` compiles the two `tests/boot-closure-services/*.hs`
qualification programs at `-O0` and `-O1` together with the full install
`docs/` closure. The `Main` units (transitively through `GHC.Fingerprint`,
`Data.Typeable`, `Numeric.Natural`, and `Prelude.round`) reference
`GHC.Internal.Prim.Panic.panicError` (and its `stg_paniczh` /
`stg_absentErrorzh` primcall sites), whose document is absent from the
install `docs/` closure (none of the 207 install documents is
`GHC.Internal.Prim.Panic`). Admission keys callees by `(unit, module)`,
so only a genuine unit-`ghc-internal` document closes the gap. This
directory holds exactly that document, copied from the pinned
`x0b-export` JSTG tree minted by the pinned frontend from pinned upstream
sources — it completes the check's *input*, exactly like the
`tests/weak-qual-src/closure` and `s0-prep/managed-span/closure`
refreshes. No Admission, Codegen, or Loader rule was changed to
accommodate it.

The check additionally loads `tests/weak-qual-src/closure` (for
`GHC.Internal.System.Mem`) and `s0-prep/managed-span/closure` (for
`GHC.Internal.Control.Monad`) from their existing locations; those
documents are not duplicated here.

## Origin (reproducible)

- Source: `/Users/angerman/Projects/zw3rk/jvm-ghc/.build/x0b-export/jstg/GHC.Internal.Prim.Panic.jstg.json`.
- Producer: `ghc-jvm-frontend 0.1`, GHC 9.14 inside; profile
  `stable-ghc-9.14`, JSTG `2.0-draft`, `jvm64` machine model, `-O1`.
- Content: 11 bindings, unit `ghc-internal`, module
  `GHC.Internal.Prim.Panic`, carrying the three pinned primcall sites
  (`stg_paniczh` x2, `stg_absentErrorzh` x1).

## Verification performed at copy time

- The copied document parses as JSON and carries module
  `{'name': 'GHC.Internal.Prim.Panic', 'unit': 'ghc-internal'}`.
- `BootClosureServicesCheck` part 2 compiles the full base-docs closure
  plus this refresh and requires ZERO refused bindings in
  `GHC.Internal.Prim.Panic` (and the six listed sibling modules).

## Maintenance

If the install `docs/` closure is ever refreshed upstream to include this
module, delete this directory and the check wiring that reads it; the
check will keep passing against the refreshed closure.
