<!-- SPDX-License-Identifier: Apache-2.0 -->
# Class-size (S1-FIX) mutants

Replayable wrong-code mutants for the sharded-emission tests in
`jvm/compiler/test/ghcjvm/compiler/CompilerAbiCheck.java`. Patch-per-mutant,
same layout as `conformance/mutants/` (`patch -p1` against a scratch export
whose root contains `jvm/`; only `jvm/compiler/src/**` paths).

## Mutants

- `drop-fillcafs-calls.patch` (M1, CS1-3): in `constructorSharded`, the
  `invokevirtual fillCafs$k` becomes two `pop`s, so no CAF is registered in
  any sharded module. Killed by `shard: fill-cafs` (statics slots stay
  null): `FAIL shard: fill-cafs: every statics slot holds a distinct
  Thunk: slot 0 is null`.
- `swap-infos-slots.patch` (M2, CS1-4): in the shared `emitBlockInfo`, the
  `wordSlots`/`refSlots` loads are swapped for both `Info` overloads.
  Killed by `shard: infos-equality` (emitter value probe).
- `shard-helper-info-block.patch` (A, CS1-1): in `initInfosShard`, the
  shared `emitBlockInfo` call becomes the old inline `Info.block` fill,
  so sharded FUNCTION infos carry the lanes-sum default instead of the
  explicit formal arity. Killed by `shard: formal-arity` and `shard:
  infos-equality` (including the CSF-4 prefix and shard-1 checks):
  `FAIL shard: formal-arity: sharded formal arity == unsharded: label
  1: unsharded formal=2 sharded formal=1` (+ 4 more FAIL rows), rc=1.
- `function-branch-nop.patch` (B2, CS1-2): one `nop` in the FUNCTION
  branch of the shared `emitBlockInfo` only, so the FUNCTION fill
  measures 34 B while THUNK stays 30 B. Killed ONLY by the derived
  checks: `FAIL shard: derived-bound: FUNCTION fill measures 33 B:
  delta=34` (+ bound-equality and backstop FAILs), rc=1.
- `shared-emitter-info-block.patch` (CS1-10 RED): the shared
  `emitBlockInfo` routes FUNCTION blocks through `Info.block` (the
  /tmp-only RED proof shape, now committed), so every FUNCTION info
  carries the lanes-sum default. Killed broadly, including the gate:
  `FAIL CS1-10: FCallee.f2 formal arity is explicit: formal=1
  expected=2` (+ `FVoidKeep.k` and 9 more FAIL rows), rc=1.
- `formal-arity-lanes-sum.patch` (CS1-10 wrong-value): the shared
  `emitBlockInfo` loads `wordArgs + refArgs` in place of the explicit
  `formalArity` (same size, wrong value). Killed broadly, including
  the gate: `FAIL CS1-10: FCallee.f2 formal arity is explicit:
  formal=1 expected=2` (+ `FVoidKeep.k` and 7 more FAIL rows), rc=1.

## Replay (offline, timeout-wrapped; production tree untouched)

A detached worktree (not a bare export: the fast-build guard needs git
metadata). Remove it afterwards.

```sh
git worktree add --detach /tmp/cs1-mutant HEAD
patch -p1 -d /tmp/cs1-mutant < tests/class-size/mutants/<name>.patch
cd /tmp/cs1-mutant
timeout 280 nix develop --offline --command bash -c \
  'timeout 260 bash -c "make rts-build-fast compiler-build-fast compiler-test-build-fast >/dev/null 2>&1 && java -cp .build/jvm/rts:.build/jvm/compiler:.build/jvm/compiler-test ghcjvm.compiler.CompilerAbiCheck"'
# expect rc=1 with the FAIL line above (M1) / the value-probe FAIL (M2)
git worktree remove --force /tmp/cs1-mutant
```

A kill requires process `rc=1` plus the named `FAIL` row. Never apply these
patches to the working tree and never run gates on a mutated tree.
