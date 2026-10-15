<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0024: Scoped route exception to ADR 0010 — conservative --jstg-only capture for isolated INTDIV O1 modules

- **Status:** Accepted (2026-10-15, by the integrator on completed
  read-only adversarial review; the operator may revise or retract)
- **Date:** 2026-10-15
- **Goal:** 0024 (primop ABI/families; INTDIV vector transport)
- **Exception to:** ADR 0010 (normal codegen-hook export route) for the
  stated scope only; amends nothing in place
- **Does not cover:** any other corpus (FMA needs its own scope note),
  general overlay qualification, JVM/native transparency claims

**Labels.** FACT = read from pinned sources, exact receipts, or the
cited review evidence. DECISION = this record. INFERENCE is marked.

## Context

FACT (pinned GHC source, `StgToCmm/Prim.hs`
`checkVecCompatibility:2598-2634`, SHA `a7b483ea...`): ArchAArch64
accepts W128 and unconditionally rejects W256/W512 vector codegen,
even under `-fllvm`; AVX flags cannot fix the architecture. The
24-kind INTDIV edge module necessarily trips the wide guard.

FACT (two failed route attempts, receipts retained): attempt 1
failed on missing pinned-oracle LLVM data (`llvm-targets` absent;
cleared read-only via a libdir overlay of 2 byte-identical pinned
data files, no rebuild); attempt 2 (ONE O1 normal-FE `-fllvm`
capture, 0.78s) failed inside pinned GHC 9.14 with `sorry!
256-bit wide SIMD vector instructions are not supported`. No
native vector execution exists. No flag retry or blind tool
rebuild is sanctioned.

FACT (reviewed `--jstg-only` candidate, frozen FE `ebd31c5c`):
actual post-unarised STG plus the unchanged exporter (`2801`);
genuine per-binding LFInfo via pinned `mkLFThunk` /
`mkLFReEntrant` + `mkArgDescr` / `mkConLFInfo` / `mkLFStringLit`
with mirrored omit-pragmas; successful `G.load` still supplies
route-specific `mi_mod_hash` and same-run import hashes. The
mode rejects effective linking, home TH/QQ, cmm-lint, and
incompatible modes. Native CAF/non-CAF/SRT/IPE information
differs, so native artifacts from this mode are NOT
executable/qualification evidence. Producer label:
`conservative-jstg-only`.

FACT (carried controls at exact bindings, no JVM/native
transparency claim): wide multi-module O0/O1 LF controls,
imported-bottom/empty-case controls, and corrected-LF-shape
controls; receipts `1668e3f2` / `cce26647` / `3ff4b924`.

FACT (INV-COMP-001): the normative handoff is normalized JSTG
after STG transformations/unarisation and before Cmm. The
native codegen that `--jstg-only` skips is incidental to our
handoff; our compiler never consumes the skipped artifacts.

## Decision

DECISION: the exact frozen candidate (`ebd31c5c`,
`conservative-jstg-only`) is permitted for ONE isolated O1
capture of the INTDIV 2-module set (SELECT + EdgeVector),
no-link, no home TH, bounded supervised window, owned
outputs, stop-on-failure: validate 2 docs, 48 quot/rem
names/shapes, import LF + hashes, and the `selectedEntry`
ABI. The full-48 objective stands; no 128-only
width-partitioned source modules are required.

DECISION: the normal ADR 0010 route and all
route/transparency tests stay unchanged; this exception
weakens no gate. Per-lane JVM-vs-scalar-GHC-edge-corpus
differential is still required before any transport claim
(Main `VecIntegral48` helper/emitter/spec registration plus
the `VecIntDivSelectCheck` sweep vs the unchanged TSV;
signed MIN/-1 target-defined policy preserved; zero-divisor
refusal stays a separate INTDIV-EDGE-001 concern).

DECISION: LLVM is unnecessary for this capture. The
`llvmPackages_21.llvm` devShell line stays as available
tooling (no lock change); the permanent `native-ghc`
packaging fix (install the 2 source data files;
`nix/native-ghc.nix:165-184` currently copies only
`_build/dist/lib`) is follow-up work off the Hello critical
path.

CORRECTION (2026-10-15, same-day erratum, decision
unchanged): the LLVM21 output (`0jqhv6...`, `llvm-21.1.8`)
IS realized — Root verified it by exact-lock eval plus
`llc`/`opt`/`llvm-as` binary hashes. An earlier draft of
this record called it "unrealized tooling"; that clause is
superseded by this paragraph. The `native-ghc` packaging
missing-data issue itself remains unqualified.

## Rejected alternative

INFERENCE: normal-route-128 now (width-partitioned sources)
was rejected: it churns frozen sources and merely defers the
identical decision, because W256/W512 kinds can NEVER
traverse the normal route on AArch64 (architectural guard,
not a flag gap). Partitioning buys nothing once this
exception exists.

## Consequences

- INTDIV vector capture is unblocked on the only route the
  architecture permits here; Goal 0024 carries a matching
  scope note.
- A later corpus (e.g. vector FMA edge) needs its own
  explicitly adopted scope note citing this ADR; this
  exception does not generalize silently.
- If the operator revises this decision, the capture and any
  dependent qualification are void until re-authorized.
