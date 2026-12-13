<!-- SPDX-License-Identifier: Apache-2.0 -->
# Empty-alts (SHOW-A1 F3) mutants

Replayable wrong-code mutants for the empty-alts tail lowering in
`jvm/compiler/src/ghcjvm/compiler/Codegen.java`, pinned by the
`emptyAltsTailLowering` lanes in
`jvm/compiler/test/ghcjvm/compiler/CompilerAbiCheck.java`.
Patch-per-mutant, same layout as `tests/primops/fixtures/mutants/`
(`patch -p1` against a tree whose root contains `jvm/`; only
`jvm/compiler/src/**` paths).

## Mutants

- `empty-alts-push-frame.patch` (MA, SHOW-A1-SAC1-FIX): the F3 arm
  evaluates the scrutinee under `new Scrut(c, k)` instead of `k`, so a
  return frame is pushed for empty alts. Killed (exit 1, 3 FAIL):
  `FAIL EA prim: case class bytes equal the bare-call twin`,
  `FAIL EA poly compiles: ... Failure: polymorphic case without a
  default`, `FAIL EA multi compiles: ... Failure: empty case
  alternatives lower as the scrutinee, never dispatch`.
- `empty-alts-never-enter-scrutinee.patch` (MB, SHOW-A1-SAC1-FIX,
  removed-call kind): the F3 arm never enters the scrutinee and emits
  the `otherwise` fault instead. Still compiles, verifies and links,
  but every lane's bytes differ from its bare-call twin. Killed
  (exit 1, 3 FAIL): `FAIL EA prim: case class bytes equal the
  bare-call twin`, `FAIL EA poly: case class bytes equal the
  bare-call twin`, `FAIL EA multi: case class bytes equal the
  bare-call twin`.

## Replay (offline, timeout-wrapped; production tree untouched)

A detached worktree (not a bare export: the fast-build guard needs git
metadata). Remove it afterwards.

```sh
git worktree add --detach /tmp/a1mut HEAD
patch -p1 -d /tmp/a1mut < jvm/compiler/test/ghcjvm/compiler/fixtures/empty-alts/mutants/<name>.patch
cd /tmp/a1mut
timeout 280 nix develop --offline --command bash -c \
  'timeout 260 bash -c "make rts-build-fast compiler-build-fast compiler-test-build-fast >/dev/null 2>&1 && java -cp .build/jvm/rts:.build/jvm/compiler:.build/jvm/compiler-test ghcjvm.compiler.CompilerAbiCheck"'
# expect rc=1 with the FAIL lines above (MA) / the three byte-identity FAILs (MB)
git worktree remove --force /tmp/a1mut
```

A kill requires process `rc=1` plus the named `FAIL` rows. Never apply these
patches to the working tree and never run gates on a mutated tree.
