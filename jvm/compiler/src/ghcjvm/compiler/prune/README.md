# jvm/compiler/src/ghcjvm/compiler/prune — executable metadata pruner (Java port)

<!-- SPDX-License-Identifier: Apache-2.0 -->

New top-level lane: Java port of `scripts/prune_executable_metadata.py`.
Pruner author owns this directory; nothing else.

## Frozen interface (DRIVER-SCOPE-ADOPTED 2026-10-17)

- The Pruner consumes an attested immutable original snapshot plus its SHA-256
  and returns a **staged artifact only**; atomic publish stays Driver-owned.
- Order is load-bearing and unchanged: (1) `ghcjvm.rts.PrePruneValidate` runs
  the full production validation (entry record, Linker, linkRoot) on the
  ORIGINAL bytes and attests their SHA; (2) this transform filters to a staged
  file bound to that exact SHA (it refuses any post-validation change itself);
  (3) the Driver publishes atomically. Default builds keep full exports.
- `--out` must point at a Driver-owned staged path, never at the final artifact.

## Preserved from the oracle

- Fixed roots: recorded unnumbered `:Main.main` entry plus the optional
  unnumbered `GHC.Internal.TopHandler.flushStdHandles` root (ambiguous → refuse).
- Reference-plus-static closure: binding/constructor refs, defining-module
  last-match static definitions (Linker.firstVisit), addr-kind bindings with or
  without refs, constructor tables retained in full.
- Refusals: SHA mismatch, duplicate/unsafe ZIP names, corrupt payloads,
  non-canonical JSON, duplicate JSON keys, duplicate binding identities,
  duplicate manifests, missing roots/definitions/constructors, library archives
  without the fixed entry (full-export libraries stay unchanged).
- Opaque unreachable static records: non-list `static_defs` untouched,
  unkeyable unreachable rows preserved; the production Linker owns validation.
- Filter scope: ONLY `bindings`/`static_defs` payloads change. Class bytes,
  labels, imports, static slots, constructor tables, entry metadata, native
  data, licenses, entry order, methods, times, comments, and the archive
  comment are preserved.

## Parity oracle

`scripts/prune_executable_metadata.py` plus
`tests/e2e/test_executable_metadata_pruning.py` and
`tests/e2e/test_prune_attestation.py` are the independent parity oracle and are
not edited by this lane. Known, pinned `java.util.zip` deltas versus a
bit-for-bit repack (see `Pruner.writeJar`): `extra` fields reset (the oracle
also writes empty extras); Unix permission/ownership bits and
create-system/internal-attribute flags come out zeroed because `java.util.zip`
does not surface them. Neither affects the RTS Loader. CLI, exit codes,
refusal vocabulary, and stats keys mirror the oracle for drop-in comparison.

## Scope

Size/startup measurement only (metadata-only repack precedent: 9.27% on
Hello, `docs/demo-source-to-jar.md`). No startup-speedup claim, no blind
dependency removal.

## Build (integrator-owned hook-up)

Pure JDK (no dependencies). Standalone compile reference:

```sh
javac -d /tmp/gh-prune-classes $(find jvm/compiler/src/ghcjvm/compiler/prune -name '*.java')
```

Driver hook-up, `Makefile` wiring, Java parity checks, and any qualification
runs are integrator-owned follow-ups; this delivery is source-only and was not
compiled or executed here.
