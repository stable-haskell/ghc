<!-- SPDX-License-Identifier: Apache-2.0 -->
# Unboxed tuple/sum constructor scan

Worktree reset to master `77b51d0c7c2528ff31bec7db9b362125645341c9`.
Overlay compiler not rebuilt
`sha256=3587d340aaf2989c196a5ab3ff140c8e3dc697b90128fd4be8b38e68a6087acc`.
Lease `patches/ghc/`. No commit, no push, no `make ready`. Corpus Make
was not run.

## Discriminator (real dumps, not a snippet)

GHC prints an unboxed **constructor application** as a DataCon *name*
followed by an STG argument list. It prints an unboxed **type** with
the field types *inside* `(# … #)`.

From overlay `-O0 -c -ddump-adapter-stg` / `-ddump-stg-from-core`:

| position | dump:line | printer text |
|---|---|---|
| apply 2-tuple | `dump-UbxApply-adapter.log:15` | `(#,#) [us us]` |
| apply 3-tuple | same:23 | `(#,,#) [us us us]` |
| apply 0-tuple | same:27 | `(##) []` |
| apply 4-tuple | `dump-UbxMore-adapter.log:17` | `(#,,,#) [us us us us]` |
| apply sum L | `dump-UbxApply-initial.log:29` | `(# _| #) [i]` |
| apply sum R | same:35 | `(# |_ #) [c]` |
| type 2-tuple | `dump-UbxApply-adapter.log:12` | `(# GHC.Internal.Prim.Int#, GHC.Internal.Prim.Int# #)` |
| type unit | same:25 | `() -> (# #)` |
| type C7 return | `dump-C7Reject-adapter.log:14-15` | `(# GHC.Internal.Prim.Addr#, ByteArray#, Array# b #)` |

Unit **type** is `(# #)` (spaces). Unit **application** is `(##)`
(no spaces). A token `\(\#,*#\)` matches the DataCon name and not
C7Reject's return type. `UNBOXED_CON.finditer` on
`dump-C7Reject-adapter.log` and `dump-UbxTypeOnly-adapter.log` is
empty. `{SCRATCH}/discriminator.txt`.

## What became visible

`forms_in_dump` also walks `UNBOXED_CON`, same `APPLY_AFTER` /
`BINDER_META` / `_in_type_position` gates.

| form | where | verdict |
|---|---|---|
| `(#,#)` | C5Unar adapter, UbxApply | **ALLOW** |
| `(#,,#)` | UbxApply adapter | **ALLOW** |
| `(#,,,#)` | UbxMore adapter | **ALLOW** |
| `(##)` | UbxApply `unitU` | **ALLOW** |
| `(# _| #)` `(# |_ #)` | UbxApply Initial STG | **ALLOW** |
| `(# _| \| #)` `(# \|_\| #)` `(# \| \|_ #)` | UbxMore Initial STG | **ALLOW** |

**Reachability:** these DataCons are unboxed products/sums. After
unarise, tuples exist only in return position (`Unarise.hs` Note
[Post-unarisation invariants] items 1–2). They do not allocate a
heap closure, do not carry an info table, and do not expose raw
closure payload. That is not `unpackClosure#`.

## Tests

RED (`{SCRATCH}/test-red.log`): three new tests failed because
`(#,#)` / `(# _| #)` were not in `forms_in_dump`. C7 and type-only
already passed (types were never applications).

GREEN (`{SCRATCH}/test-green.log`): `python3 -m unittest
patches.ghc.adapter.test_refuse` — 34 tests, OK.

## Regression

Corpus classify: C1–C6 **ACCEPT**, C7Reject **REFUSE**
`form=unpackClosure#`.

`forms_in_dump` unchanged on C1–C4, C6, C7 both phases. Intended
additions: C5Unar-stg.txt `['(#,#)', 'word2Int#']`;
C5Unar-stg-initial.txt `['(#,#)']`.

Fixtures containing unpackClosure# / `stg_unpackClosurezh` still
REFUSE. C7 type is not an application.

## Not UNRESOLVED

A sound discriminator exists and was measured. The scan is not a
wider `\(#..#\)` blob.
