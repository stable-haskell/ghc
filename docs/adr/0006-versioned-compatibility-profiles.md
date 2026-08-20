# ADR 0006 — Version every compatibility surface

- **Status:** accepted
- **Date:** 2026-08-20

## Decision

Every build names and validates source GHC profile, JSTG ABI, RTS ABI, JDK/JVM profile, fixed 64-bit machine model, OS/architecture/native ABI profile, package overlay, source pins, and feature manifest.

There is no unversioned “modern Haskell” mode. Unknown required features fail closed.
