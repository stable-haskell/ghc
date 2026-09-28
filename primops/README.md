<!-- SPDX-License-Identifier: Apache-2.0 -->
# Primop table (W0.5)

Checked-in declaration surface for GHC 9.14 primops on GHC-JVM, generated from
the pinned `primops.txt.pp` (see `PIN.json`). This is the table family work
packages consume; it is **not** yet a complete expansion of every
`genprimopcode` construct.

## What is / is not expanded

| Construct | Status |
|---|---|
| `primop` entries | Parsed into table rows |
| `bytearray_access_ops` / `addr_access_ops` | Expanded via the pinned `AccessOps.hs` algorithm (90 + 90 = 180 rows) |
| `thats_all_folks` | Recognised end marker |
| `primtype` | Recognised and skipped (types are not rows) |
| `defaults` / `section` | Tracked for effect defaults and section labels |
| `pseudoop` | Recognised and skipped (not table rows; six in this pin) |
| Section/primtype `{...}` haddock | Recognised and skipped |
| `#define` (backslash-continued) | Recognised and skipped (vector macros left unexpanded) |
| Vector/`VECTOR` tokens inside `primop` bodies | Left as written in the source type (no SIMD expansion) |
| Unknown top-level tokens | **Fail closed** (including future bare directives) |

Expected rows: **765** = 585 explicit `primop` lines + 180 AccessOps expansions.
Distinct external names: **762**.

## Layout

| path | role |
|---|---|
| `PIN.json` | Flake/manifest pin, sha256, expected row counts, how to obtain the source |
| `vendor/primops.txt.pp` | Checked-in copy of the pinned file (offline regen) |
| `target_defined.json` | D5 target-defined marker names (D5-01..D5-11) plus R-8 array/sized edges |
| `implemented-names.txt` | The 382 names currently in `Primops.java` |
| `implemented-specs.tsv` | `name arity results` dumped from `Primops.Spec` |
| `generated/` | Table, stubs, skeletons, doc rows (checked in) |

## Row fields

Each row carries: `name`, `operand_reps`, `result_reps`, `can_fail`,
`can_fail_warning`, `effect_class`, `target_defined`, plus `internal_name`,
`category`, `section`, `implemented`, `vector`, and `type_sig`.

`can_fail` is true only when `effect = CanFail`. Ops with
`can_fail_warning = YesWarnCanFail` (e.g. `readArray#`) keep
`effect_class = ReadWriteEffect` and `can_fail = false`, matching GHC’s
separation of effect vs warning flag.

## Module gate

```bash
export TMPDIR=/tmp/jvm-ghc-primops   # must be outside the worktree
python3 scripts/check_primops.py
python3 -m unittest discover -s tests/primops -v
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
for a future dual-read. The 382 implemented names are gated to match
`Primops.java` exactly (CompilerAbiCheck AR-6 names gate). Vector ByteArray
rows that share external names with Array# (`indexArray#` / `readArray#` /
`writeArray#`) stay unimplemented **and** not `target_defined` in the table
(AR-6 / TA-4: match by row/`vector` attribute, not by name alone).
