<!-- SPDX-License-Identifier: Apache-2.0 -->
# SDR (SHOW-A1) mutants

Replayable wrong-code mutants for the SDR 2.2 intake in
`jvm/compiler/src/ghcjvm/compiler/Reader.java` (V6.4'c version gate)
and `jvm/compiler/src/ghcjvm/compiler/Admission.java` (V6.4'b
per-binding re-check), pinned by `sdrReaderIntake` /
`sdrAdmissionGate` in
`jvm/compiler/test/ghcjvm/compiler/CompilerAbiCheck.java`.
Patch-per-mutant, same layout as
`jvm/compiler/test/ghcjvm/compiler/fixtures/empty-alts/mutants/`
(`patch -p1` against a tree whose root contains `jvm/`; only
`jvm/compiler/src/**` paths).

## Mutants

- `sdr-reader-accepts-old-empty-alts.patch` (SDRA-5 rebased): the
  V6.4'c gate is gone, so 2.0/2.1 `alts: []` parses at Reader intake.
  Killed (exit 1, 9 FAIL): `FAIL EA refuse: ...` ×7
  (`EARefusePrim21`, `EARefusePoly21`, `EARefuseMulti21`,
  `EARefusePap21`, `EARefuseArity21`, `EARefusePrim20`,
  `Main.compile refuses the empty-alts file`) plus
  `FAIL SDR reader: 2.1 empty-alts refused` and
  `FAIL SDR reader: 2.0 empty-alts refused`.
- `sdr-admission-drops-dead-end-check.patch`: the V6.4'b arm no
  longer refuses a callee without a `dead_end` claim. Killed
  (exit 1, 1 FAIL): `FAIL SDR admit: missing dead_end refused`.

Both kills observed 2026-10-01 from the committed patches via the
replay below (control: unmutated `make compiler-test` exit 0).

## Replay (offline, timeout-wrapped; production tree untouched)

A detached worktree per mutant (not a bare export: the fast-build
guard needs git metadata). Remove it afterwards.

```sh
git worktree add --detach /tmp/sdrmut HEAD
patch -p1 -d /tmp/sdrmut < jvm/compiler/test/ghcjvm/compiler/fixtures/mutants/<name>.patch
cd /tmp/sdrmut
timeout 280 bash -c 'make rts-build-fast compiler-build-fast compiler-test-build-fast >/dev/null 2>&1 && java -cp .build/jvm/rts:.build/jvm/compiler:.build/jvm/compiler-test ghcjvm.compiler.CompilerAbiCheck'
# expect rc=1 with the FAIL lines above
git worktree remove --force /tmp/sdrmut
```

A kill requires process `rc=1` plus at least one named `FAIL` row.
Never apply these patches to the working tree and never run gates on
a mutated tree.

## Make replay target (RECIPE for the governor; NOT wired)

Do not edit the Makefile in this slice: the governor wires the
target at the 5b close. Proven by executing this loop verbatim from
a clean tree on 2026-10-01 (both mutants killed, worktrees removed).

```make
sdr-mutation-check: ## Scratch-worktree SDR mutants; each must kill (exit 1 + FAIL rows)
	@set -e; \
	for m in sdr-reader-accepts-old-empty-alts sdr-admission-drops-dead-end-check; do \
	  d=$$(mktemp -d /tmp/sdrmut.XXXXXX); rmdir "$$d"; \
	  git worktree add --detach "$$d" HEAD >/dev/null 2>&1; \
	  patch -p1 -d "$$d" < jvm/compiler/test/ghcjvm/compiler/fixtures/mutants/$$m.patch; \
	  if (cd "$$d" && timeout 280 bash -c 'make rts-build-fast compiler-build-fast compiler-test-build-fast >/dev/null 2>&1 && java -cp .build/jvm/rts:.build/jvm/compiler:.build/jvm/compiler-test ghcjvm.compiler.CompilerAbiCheck' >run.log 2>&1); then rc=0; else rc=$$?; fi; \
	  fails=$$(grep -c '^FAIL' "$$d/run.log" || true); \
	  git worktree remove --force "$$d"; \
	  if [ "$$rc" -ne 1 ] || [ "$$fails" -eq 0 ]; then echo "SURVIVED: $$m (rc=$$rc fails=$$fails)"; exit 1; fi; \
	  echo "killed: $$m ($$fails FAIL)"; \
	done
```
