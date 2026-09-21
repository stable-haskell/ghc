<!-- SPDX-License-Identifier: Apache-2.0 -->
# Primop table (W0.5)

Single source of truth for the GHC 9.14 primop surface on GHC-JVM. Generated
from the pinned `primops.txt.pp` (see `PIN.json`).

## Layout

| path | role |
|---|---|
| `PIN.json` | Flake/manifest pin, sha256, how to obtain the source |
| `vendor/primops.txt.pp` | Checked-in copy of the pinned file (offline regen) |
| `target_defined.json` | D5 target-defined marker names and 11 edge rows |
| `implemented-names.txt` | The 240 names currently in `Primops.java` |
| `implemented-specs.tsv` | `name arity results` dumped from `Primops.Spec` |
| `generated/` | Table, stubs, skeletons, doc rows (checked in) |

## Row fields

Each of the 585 rows carries: `name`, `operand_reps`, `result_reps`,
`can_fail`, `effect_class`, `target_defined`, plus `internal_name`,
`category`, `section`, `implemented`, `vector`, and `type_sig`.

## Module gate

```bash
export TMPDIR=/tmp/jvm-ghc-primops   # must be outside the worktree
python3 scripts/check_primops.py
```

Fails closed if no `primops.txt.pp` matching `PIN.json` sha256 is found among:

1. `$PRIMOPS_TXT`
2. `.cache/ghc-native/src/compiler/GHC/Builtin/primops.txt.pp`
3. sibling `../jvm-ghc/.cache/...` (optional convenience)
4. `primops/vendor/primops.txt.pp`

## Regenerate

```bash
export TMPDIR=/tmp/jvm-ghc-primops
python3 scripts/generate_primops.py
python3 scripts/check_primops.py
```

## Production wiring

`Admission` / `Primops.java` are **not** rewritten in this work package.
`generated/compiler-stubs/` and `generated/rts-stubs/` are refusing skeletons
for a future dual-read. The 240 implemented names are gated to match
`Primops.java` exactly.
