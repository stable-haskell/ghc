<!-- SPDX-License-Identifier: Apache-2.0 -->
# X0b integrate record (export measurement XB-4)

Merge: `8f076749` (X0B-OPAPP-REPS `d046a42a` tip-exact: per-lane
StgOpApp `result_reps` + X0-1 unboxed-sum `failWith` + closure
`type_reps` omit). Verdict:
`coord/verdicts/X0B-OPAPP-REPS-d046a42a.md` (INTEGRATE-WITH-FOLLOW-UPS).
Merge-tree was clean (single tree, no conflicts).

## Integration condition: full ghc-internal -O1 closure export

One bounded run on the merged tree (`export-closure-O1.log`):

- Frontend: `/nix/store/kwrak2hq…-ghc-jvm-frontend-0.1` built from the
  merged tree via `make frontend` (same store path the X0b slice
  built: merged-tree `Export.hs` is source-identical to the tip).
- Targets: all 143 `ghc-internal` modules (`modules.txt`, byte order),
  home unit `ghc-internal`, `-O1 -no-rts -DBIGNUM_NATIVE` with the
  installed-build flags/includes (closure-runner shape:
  `-this-unit-id`, ghcversion file, `cabal_macros.h`, installed
  include dirs, `-i gen+src`).
- Result: **rc=0, 207 documents written** (`jstg/` holds 207 files),
  681 s wall (cap 1800 s), host load 50.9 → 50.9. Zero occurrences of
  `representation not known`, `panic!`, `FAILED`, `Error:`.
- **Next failing module: NONE.** The full closure exports; the HELLO
  progress measure (XB-4) is green. (The census coherent attempts hit
  the EnforceEpt GHC panic on large graphs; this run did not — the
  panic is session-dependent per SHARD-1 §F1.)

## Follow-ups (dispatched)

XB-1 (fail-closed op-result fallback: `"lifted"` only for the five
never-returning raise primops; JSTG spec placeholder; negative test)
dispatched on the post-X0b master; required before any new primop
family. XB-2 (newtype-over-tuple / unboxed-sum frontend crashes →
clean refusals) and XB-3 (raising-path fixture with a real exception)
queued as small follow-ups.
