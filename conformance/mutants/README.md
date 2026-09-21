<!-- SPDX-License-Identifier: Apache-2.0 -->
# Conformance mutants

Replayable wrong-answer mutants for family conformance features.

## Layout

```
conformance/mutants/<feature>/<name>.patch
conformance/mutants/<feature>/MIN          # optional integer minimum (default 1)
```

`<feature>` must match a `run_conformance.py --features` name (`array`,
`bytearray`, `addr`, `numeric`, …). Patches are `patch -p1` against a scratch
export whose root contains `jvm/`. **Only** paths under
`jvm/(rts|compiler)/src/**` are allowed; empty patches are refused.

## Runner

```
make conformance-mutation-check
# or:
python3 scripts/conformance_mutation_check.py [--feature F] [--only NAME] [--evidence DIR]
```

Vacuous passes are refused:

- zero mutants → fail (use `--allow-empty` only for governor dry-run)
- `--feature` / `--only` typo with no match → fail
- per-feature count &lt; `MIN` → fail

A kill requires **both** ≥1 stdout result row
`&lt;case&gt; &lt;level&gt;: DIFFERENT (` **and** process `exit=1`.
Preview/stderr free-text `DIFFERENT` does not count.

For each patch the runner:

1. copies `jvm/` into `BUILD_ROOT/conformance-mutants/<feature>/<name>/export/`
2. applies the patch there (production tree untouched)
3. rebuilds mutant jars under the scratch build root
4. runs `--check-jvm --features <feature> --no-adapters`
5. records `same=` / `DIFFERENT=` / `exit=` and deletes the scratch export

Exemplar: `numeric/quotrem-swap-results.patch` (W1.16 result-lane swap).

Pattern twin: `scripts/rts_mutations/` + `make rts-mutation-check`.
