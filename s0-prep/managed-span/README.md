<!-- SPDX-License-Identifier: Apache-2.0 -->
# S0 preparation — queue C: ManagedSpan probe fixture (SOURCE ONLY, UNRUN)

Goal 0031 S0 preparation scope. New files only under `s0-prep/managed-span/`.
No compilation, no GHC/JVM/python execution, no service/runtime
implementation, no qualification claim, no S0 completion. The ADR 0015
scoped decision stays a prerequisite of any overlay application.

Basis: Goal 0031 S0 candidate section (2026-10-20 concrete revision,
PROPOSAL ONLY) with the exact four candidate `ccall unsafe` STATIC
labels, word domains, failure codes and bounded lease protocol; C
written after reading `~/.config/ai/C_GUIDELINES.md` (portable C11,
SPDX headers, Apache-2.0, no hand crypto, no out-of-bounds calls,
no fake Hello).

## Files (6, small)

- `ManagedSpan.hs` — target-only unit draft: exact four candidate FFI
  declarations plus the total Haskell status decoder (`decodeWriteback`
  / `decodeRelease` into `Either S0Failure ()`, unknown codes fail closed).
- `Fixture_O0.hs` — Haskell fixture source for `-O0` (UNRUN).
- `Fixture_O1_O2.hs` — Haskell fixture sources for `-O1`/`-O2` (UNRUN),
  including the refusal-code matrix.
- `s0_oracle.h` / `s0_oracle.c` — bounded native payload-oracle C prep:
  exact scalar ABI mirror with ordinary payload pointers copied INSIDE
  the unsafe call and never retained; one outstanding 4096-byte snapshot;
  defensive negative/bounds refusal.
- `README.md` — this note.

## Coverage-honesty note (helper vs compiled)

- **Helper-level only:** cross-realm mismatch paths (`-6`/`-2`),
  stale/repeated release (`-1`), BUSY modeling, and the C oracle's
  `-1`/`-2`/`-5`/`-6` paths are established by these source drafts
  alone — NOT by execution. The oracle's `-7` return is modeled via
  the `activeOps` counter but unreachable single-threaded.
- **Managed-runtime-only (no native meaning):** writeback `-3`
  (frozen/mutability) and `-4` (destination lifted-cell scan) are
  documented in the header and decoder but not modeled in C.
- **Compiled claims owed:** actual O0/O1/O2 export lanes, nonzero-offset
  round trip with unchanged outside sentinels, native-oracle agreement,
  and the JVM object path (the native oracle cannot establish it) all
  await the first milestone's compiled proof. A compiled-Haskell
  wrong-kind PASS is not claimed (one admitted kind).
- No generated numbered entry selection was used; no shared paths were
  edited.
