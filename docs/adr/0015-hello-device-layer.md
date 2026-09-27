<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0015 — Hello device layer (link-time Java bindings)

- **Status:** DRAFT — awaiting operator acceptance. Not an accepted ADR.
- **Date:** 2026-09-27
- **Deciders:** Moritz Angermann
- **Input:** `coord/verdicts/OPERATOR-DECISION-HELLO-PATH-2026-09-27.md`

## Context

`main = putStrLn "Hello JVM!"` writes through `capi` `write` (and calls
`isatty`, `fdReady`, `localeEncoding`, `rtsSupportsBoundThreads`,
`__hscore_get_errno`). INV-FFI-001 keeps the native profile on the JDK
Foreign Function & Memory API for real C libraries later. Hello does not
need that yet: the bytes are produced by `ghc-internal`'s own encoder.

## Decision (proposed)

1. **Do not patch `ghc-internal`.** Foreign symbols Hello needs are bound
   at link time to Java implementations. The library `.hi` stays the
   pinned build.
2. **`write` goes to fd 1** (`FileDescriptor.out`), never `System.out`.
   The launcher must not print on `System.out` on the IO path.
3. **Bytes come from base's encoder**, not from `java.nio.charset`.
4. **FFM is the later native profile** for real C libraries (iconv, and
   anything that is not a Hello shim). It is not the Hello device layer.
5. **STRICT linking** (same operator decision): every binding reachable
   from `main` must compile. No fault-on-entry stubs.

## Consequences

- A symbol table of Java shims is the Hello device layer (H1+).
- `capi` and `ccall` both need a lowering. `write` is `capi`.
- Locales and tty-vs-pipe buffering stay Haskell's (`H3` / `H3a`).

## Not decided here

Validator V3.2, Addr# string literals, and the cross-unit linker are H0
and later stages. This draft does not authorise those changes.
