# ADR 0003 — Start with JVM object storage plus semantic reachability tracing

- **Status:** provisional; Goal 0001 must confirm or supersede
- **Date:** 2026-08-20

## Context

Plain JVM weak references cannot directly express every Haskell conditional reachability relation. A complete packed guest heap would regain control but discard mature JVM allocation/GC/JIT object-field advantages and require a custom collector.

## Decision

Use ordinary JVM closure objects and host physical GC. Prototype an RTS Haskell Reachability Pass at semantic safepoints, with controlled roots and generated edge classifications. Administrative Java strong references do not automatically count as semantic Haskell roots.

A packed guest heap/custom collector is prohibited unless Goal 0001 falsifies this architecture and a new ADR compares measured alternatives.

## Consequences

- We retain TLAB allocation, direct fields, final-field publication, and host collectors.
- The runtime must control closure escape and enumerate semantic roots.
- The HRP may add pauses and retention; these are measured separately.
- Goal 0001 is a hard continuation gate.
