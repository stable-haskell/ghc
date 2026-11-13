# ADR 0001 — Normalize post-unarise STG into versioned JSTG

- **Status:** accepted as baseline; exact hook verified by Goal 0002
- **Date:** 2026-08-20

## Context

The source goal includes contemporary GHC language features. Reimplementing the full frontend is not the initial project. Cmm carries native RTS/stack/register/pointer assumptions that should not define the JVM runtime.

## Decision

Use a matching GHC frontend through STG transformations and unarisation. A version-specific adapter emits a normalized, deterministic, versioned JSTG representation. The general JVM backend and RTS consume JSTG and may not import GHC internal modules.

## Amendment (2026-11-13): `jstg-2.3-draft` normalized optimization facts

- The seam stays normalized and GHC-independent (INV-COMP-001/002): the
  adapter may additionally serialize GHC's post-unarise `TagSig`
  (already-evaluated WHNF guarantee), one-shot lambda cardinality, and
  strictness/CPR summaries as normalized, scalar JSTG attributes —
  `tag_sig` (`unknown` / `whnf` / `con_tag_1`..`con_tag_8`), `one_shot`
  (boolean array over closure arguments), `strictness` (`S` / `L` / `A`
  array over closure arguments), `cpr` (`none` / `flat_con`) — carried on
  `2.3-draft` binding entries alongside `version: "2.3-draft"` and
  `profile.jstg_abi: "jstg-2.3-draft"`.
- No GHC datatype crosses the seam: every attribute is a scalar enum,
  boolean, or token array in canonical JSON with strict verifier checks
  at module boundaries, and omission falls back soundly (no elision, no
  direct-link change), exactly like omitted `dead_end` on older drafts.
- Reader and admission refuse `2.3-draft`-only keys on older documents
  and validate every present value fail-closed (wrong `strictness`
  arity, unknown tokens, non-closure placement).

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
