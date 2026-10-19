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

Generation recipe unchanged (explicit `primop` lines + 180 AccessOps
expansions, SIMD templates left unexpanded per the table above).
Checked-in table (`generated/table.jsonl`, `table.meta.json` schema 1):
**1521** declaration rows, **1518** distinct external names,
**1491** marked implemented = 735 scalar + 756 `SIMD Vectors`
section rows (SIMD: 180 ByteArray + 48 INTDIV + 114 ARITH +
84 FMAMINMAX + 150 STRUCT + 180 OFFADDR per `families/`;
30 unmarked rows are generic SIMD templates / already-scalar
aliases, not missing families). `implemented-names.txt`
(1491 lines, SHA `1567f0ef…`) and `implemented-specs.tsv`
(SHA `6dcb7073…`) match the table marks. Counts are registry
inventory only: no per-name qualification receipts, no 1491
compatibility claim. Pin 2c2ebfa8 / primops `8ef00edb…`
unchanged; source table hash `f7a583e9…`.

## Layout

| path | role |
|---|---|
| `PIN.json` | Flake/manifest pin, sha256, expected row counts, how to obtain the source |
| `vendor/primops.txt.pp` | Checked-in copy of the pinned file (offline regen) |
| `target_defined.json` | D5 target-defined marker names (D5-01..D5-11) plus R-8 array/sized edges |
| `implemented-names.txt` | The 1491 marked names (registry marks, not Java/production parity) |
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
for a future dual-read. The table's 1491 marks are registry inventory
(the old 382-`Primops.java` gate text is superseded; AR-6 matching by
row/`vector` attribute still applies as below). Vector ByteArray
rows that share external names with Array# (`indexArray#` / `readArray#` /
`writeArray#`) stay unimplemented **and** not `target_defined` in the table
(AR-6 / TA-4: match by row/`vector` attribute, not by name alone).
