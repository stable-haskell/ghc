<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0015 — Hello device layer (link-time Java bindings)

- **Status:** accepted (operator 2026-09-27, `coord/verdicts/OPERATOR-DECISION-ADR0015-2026-09-27.md`)
- **Date:** 2026-09-27
- **Deciders:** Moritz Angermann
- **Input:** `coord/verdicts/OPERATOR-DECISION-HELLO-PATH-2026-09-27.md`

## Context

`main = putStrLn "Hello JVM!"` writes through `capi` `write` (and calls
`isatty`, `fdReady`, `localeEncoding`, `rtsSupportsBoundThreads`,
`__hscore_get_errno`). INV-FFI-001 keeps the native profile on the JDK
Foreign Function & Memory API for real C libraries later. Hello does not
need that yet: the bytes are produced by `ghc-internal`'s own encoder.

## Decision

1. **Do not patch `ghc-internal`.** Foreign symbols Hello needs are bound
   at link time to Java implementations. The library `.hi` stays the
   pinned build.
2. **`write` goes to fd 1** (`FileDescriptor.out`), never `System.out`.
   The launcher must not print on `System.out` on the IO path.
3. **Bytes come from base's encoder**, not from `java.nio.charset`.
4. **FFM is the later native profile** for real C libraries (iconv, and
   anything that is not a Hello shim). It is not the Hello device layer.
5. **STRICT linking.** Every binding reachable from `main` must compile.
   No fault-on-entry stubs.
6. **Versioned symbol allowlist.** The Java shim table is an explicit
   allowlist, versioned with the compatibility profile (INV-COMP-003).
   Each row names the C symbol, the calling convention (`capi` or
   `ccall`), the C signature, the Java behaviour, the errno mapping, and
   the test that exercises that row. A foreign symbol that is not on the
   allowlist is a link-time refusal. Adding, removing, or changing a
   row's Java behaviour or errno mapping bumps the allowlist version.

Allowlist version **1** has no rows. Naming a symbol in Context does not
admit it. H1 and later stages add rows by amending this ADR.

**Allowlist version 2** (H1, 2026-09-27). One row. Version 1's empty
table is retired. The pinned frontend rejects an unboxed
`(# State# RealWorld, Int# #)` result, and a bare `"write"` import dies
in clang because the generated wrapper calls undeclared `write`. The
import that reaches JSTG, at `-O0` and `-O1`, is
`foreign import capi unsafe "unistd.h write" :: Int# -> Addr# -> Word# -> IO Int`.

| C symbol | Convention | JSTG label | Signature | Java behaviour | errno | Test |
|---|---|---|---|---|---|---|
| `write` | `capi` unsafe | `ghczuwrapperZC0ZCmainZCMainZCwrite` | args `int`, `addr`, `word`, `void#`; `result_reps` `[int]`; binder `type_reps` `[lifted]` | Copy `count` bytes from a STATIC `Addr` payload to `FileDescriptor.out` (fd 1). Never `System.out`. Never `java.nio.charset`. Return the count as `Int#`. | 0 on success. A non-static `Addr`, or a count past the payload, is a loud fault. | H1 `Main.main` writes `Hello JVM!\n` |

A different label, `ccall`, or `capi` `safe` stays a link refusal.
Another module's CApi wrapper for `write` is a different label and is
not this row. A reader must admit this one foreign op and refuse every
other.

## Consequences

- The Hello device layer (H1+) is that allowlist, not an open shim table.
- `capi` and `ccall` both need a lowering. `write` is `capi`, and it is
  refused at link time until a versioned row exists.
- Locales and tty-vs-pipe buffering stay Haskell's (`H3` / `H3a`).

## Not decided here

Validator V3.2, Addr# string literals, and the cross-unit linker are H0
and later stages. This ADR does not authorise those changes.
