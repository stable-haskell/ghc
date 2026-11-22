<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0031 — CAS `CONDYNAMIC` hidden-class linking via `CasLinkBootstrap`

- **Status:** Accepted
- **Date:** 2026-11-18
- **Goal:** 0005 (Content-Addressed `Core`/`MSTG` Pipeline, Slice 2)
- **Amends:** ADR 0012 §1a (`BootstrapMethods` sandboxing and `invokedynamic` `Apply` PIC)
- **Refs:** [`CONTENT-ADDRESSED-MSTG-AND-HOT-DAEMON-PLAN.md`](../architecture/CONTENT-ADDRESSED-MSTG-AND-HOT-DAEMON-PLAN.md) (§2, §3.3, §5 Slice 2); `MstgSccHasher.java`; `CasStore.java`

## Context

Slice 1 (`TODO.md:396`) partitions `Jstg.Doc` into minimal Tarjan SCCs keyed by
`H_mstg` and stores verified canonical bytes in `CasStore`. Slice 2 must link
those SCCs inside one warm JVM at C2 JIT speed and unload discarded candidates
under GC without Metaspace growth, while `Loader.check` keeps every guest byte
sandboxed (`INV-COMP-005`, `INV-HEAP-002`, `INV-HEAP-005`, `INV-RTS-003`).

## Decision

1. **Authorize `ghcjvm.rts.CasLinkBootstrap` in `Loader.RTS_ALLOWLIST`** with
   three bootstrap methods only (`ALLOWED_BOOTSTRAPS =
   {"condyInfo", "condyClosure", "indyDirect"}`):
   - `condyInfo(Lookup, String, Class, int depSlot): Object` — resolves one
     cross-SCC `Info` descriptor from hidden-class `classData`.
   - `condyClosure(Lookup, String, Class, int depSlot): Object` — resolves one
     cross-SCC settled value (`Con` singleton / manifest static) from
     hidden-class `classData`.
   - `indyDirect(Lookup, String, MethodType, int depSlot): CallSite` — links one
     cross-SCC `$direct` lane call as a `ConstantCallSite` when the resolved
     handle's type equals the call-site type exactly, else refuses fail-closed.
2. **`Loader` verifier extension** (strict on every profile):
   - `checkBootstrapHandle` additionally accepts `REF_invokeStatic` (kind 6) on
     owner `ghcjvm/rts/CasLinkBootstrap` with an allowlisted name and one of
     the two exact descriptors (`(Lookup, String, Class, int) Object`,
     `(Lookup, String, MethodType, int) CallSite`).
   - `check` additionally accepts `CONSTANT_Dynamic` / `BootstrapMethods`
     entries targeting `CasLinkBootstrap`, whose static arguments are exactly
     one `CONSTANT_Integer` (`depSlot`) — primitive slot only. `MethodHandle`,
     `MethodType`, `Class`, `String`, and nested `Dynamic` bootstrap arguments
     on this owner are refused, so guest bytecode can never smuggle an
     arbitrary handle constant into a bootstrap.
   - `CasLinkBootstrap` `condy` entries resolve to `Object`/`Con`/`Info`
     (mirroring the `LinkerCondyBootstrap` value-type gate); `indyDirect`
     entries carry a `Fiber`-led lane descriptor checked by `descriptor()`.
     `CasLinkBootstrap` is `condy`-or-`indyDirect`-typed per entry: a
     `LinkerCondyBootstrap`-style cross-use rule refuses a `condy*` bootstrap
     behind `invokedynamic` and `indyDirect` behind `CONSTANT_Dynamic`.
   - Any `CONSTANT_Dynamic` or `BootstrapMethods` entry naming a non-allowlisted
     owner (for example `java/lang/invoke/ConstantBootstraps` or
     `java/lang/Runtime`), or passing a forged guest `MethodHandle` bootstrap
     argument, is deterministically rejected.
3. **Resolution exclusively from RTS-verified hidden-class `classData`.**
   `CasLinkBootstrap` resolves through `MethodHandles.classData(lookup, "_",
   CasClassData.class)` — the `CasClassData` instance `CasHiddenLoader`
   supplied to `defineHiddenClassWithClassData` **after** `Loader.check`
   verified the bytes. No guest-supplied `MethodHandle` constant ever reaches a
   bootstrap; targets come from the loader's verified dependency table, never
   from arbitrary Java code. `C2` treats the resulting `CONSTANT_Dynamic` +
   `ConstantCallSite` constants as compile-time constants and inlines across
   SCC boundaries.
4. **Weak hidden classes, zero static roots.** Candidate SCC classes are defined
   with `lookup.defineHiddenClassWithClassData(bytes, casClassData, false)` —
   `ClassOption.STRONG` is omitted — so once an evaluation episode drops its
   candidate `Class`/`Info`/`Closure` references, HotSpot / Graal GC unloads
   the hidden class and reclaims Metaspace automatically. The RTS keeps no
   strong static table of candidate classes, infos, or closures; warm base
   (`boot`) SCCs stay reachable only through their own live session layer.
5. **Sandboxing invariants** (preserved from ADR 0012 §1a / §8):
   - Every candidate SCC `.class` blob passes `Loader.check` **before** the
     hidden-class definition call.
   - Guest classes still carry no `<clinit>`; mutable/evaluated CAF state
     (`INV-RTS-003`) remains RTS-owned per evaluation episode, never static
     `<clinit>` mutable state.
   - Guest references stay confined to the module namespace, `RTS_ALLOWLIST`,
     and the `java.lang` allowlist (`INV-COMP-005`, `INV-HEAP-002`,
     `INV-HEAP-005`); raw Haskell `Closure` objects never escape into arbitrary
     Java code.
   - Every hot evaluation runs bounded: `fuel` cap, `AllocationCounterOps`
     allocation limit, wall-time timeout, and restricted filesystem access with
     no network (`INV-FFI-001..002` profiles unchanged).

## Consequences

- `--link-mode=cas-condy` emits per-SCC hidden classes wired through
  `CasLinkBootstrap`; `--link-mode=aot` (the default) emits byte-for-byte
  identical JARs to before this ADR.
- The Slice 2 oracle (`WaveCasSlice2CondyHotEvalCheck`) proves: negative
  `Loader.check` cases reject, cross-SCC parity holds with single-SCC
  recompilation on downstream mutation, 5,000 transient candidates unload with
  bounded Metaspace drift, and hot condy calls fold at C2 speed.

## Rejected alternatives

- **Strong hidden classes + explicit classloader teardown:** retains Metaspace
  across mutations and needs a fresh loader per candidate; weak hidden classes
  give per-SCC unloading with no loader bookkeeping.
- **Guest-supplied `MethodHandle` bootstrap arguments:** grants guest bytecode
  arbitrary linkage capability; refused in favor of integer-slot indirection
  into RTS-verified `classData`.
