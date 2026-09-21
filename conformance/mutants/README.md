<!-- SPDX-License-Identifier: Apache-2.0 -->
# Conformance mutants

Replayable wrong-answer mutants for family conformance features.

## Layout

```
conformance/mutants/<feature>/<name>.patch
```

`<feature>` must match a `run_conformance.py --features` name (`array`,
`bytearray`, `addr`, `numeric`, …). Patches are `patch -p1` against a scratch
export whose root contains `jvm/` (same shape as `scripts/rts_mutations/*.patch`):

```
--- a/jvm/rts/src/ghcjvm/rts/HsArray.java
+++ b/jvm/rts/src/ghcjvm/rts/HsArray.java
@@ ...
```

## Runner

```
make conformance-mutation-check
# or:
python3 scripts/conformance_mutation_check.py [--feature F] [--only NAME] [--evidence DIR]
```

For each patch the runner:

1. copies `jvm/` into `BUILD_ROOT/conformance-mutants/<feature>/<name>/export/`
2. applies the patch there (production tree untouched)
3. rebuilds mutant `ghc-jvm-rts.jar` / `ghc-jvm-compiler.jar` under the scratch build root
4. runs `--check-jvm --features <feature> --no-adapters`
5. **fails** unless the log contains at least one `DIFFERENT` (all-`same` is not RED)
6. records `exit=<rc>` on the evidence log and deletes the scratch export

Pattern twin: `scripts/rts_mutations/` + `make rts-mutation-check`.

## Family WP rule

Commit mutants here instead of hand-written `MUTANTS.log` / empty `exit=` lines.
Hand logs alone are not integrate evidence.
