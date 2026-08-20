# ADR 0001 — Normalize post-unarise STG into versioned JSTG

- **Status:** accepted as baseline; exact hook verified by Goal 0002
- **Date:** 2026-08-20

## Context

The source goal includes contemporary GHC language features. Reimplementing the full frontend is not the initial project. Cmm carries native RTS/stack/register/pointer assumptions that should not define the JVM runtime.

## Decision

Use a matching GHC frontend through STG transformations and unarisation. A version-specific adapter emits a normalized, deterministic, versioned JSTG representation. The general JVM backend and RTS consume JSTG and may not import GHC internal modules.

## Consequences

- GHC-specific drift is concentrated in adapters.
- Plugins before the seam continue to run in GHC.
- An independent frontend can target JSTG later.
- The adapter remains maintenance work per GHC release.
- Goal 0002 must verify the exact stable-enough hook for the selected source revision.

## Rejected alternatives

- Core as final seam: leaves more closure/calling/runtime lowering duplicated.
- Cmm as seam: imports native assumptions.
- Serialized GHC datatype dumps: unstable and not an ABI.
- Immediate independent frontend: disproportionate scope before backend evidence.
