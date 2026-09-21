<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.14 Addr# / Stable* — gate evidence

**Branch:** `agent/grok/w1.14-addr`  
**Base:** `6e0b771c`  
**Tip:** frozen at READY (see REVIEW-QUEUE).

## Corpus (one commit)

| Case | Shape | Expected O0/O1 | observes |
|---|---|---|---|
| StableNameEq | identity StableName (equal distinct lists) | `(True,False)` | value |
| StablePtrRoundTrip | StablePtr new/deref/free | `99` | value |
| AddrPlusEq | plusAddr#/eqAddr#/minusAddr# | `18` | value |

- Tool capture: `run_conformance.py --capture --features addr` with **`-O0` and `-O1`**, **`-threaded`** (transcripts record `rts: threaded`).
- Census: 3 cases / 3 shapes.
- No `jvm_entry` on this tip (no Spec / no `primops/**` / no `generate_primops.py`).

## RTS (narrowly related)

- `Addr.java`: plus/minus/rem/eq/ord, native read/write off, loud `REFUSED:` cross-profile / closed-owner; `int2Addr#`/`addr2Int#` refuse (target-defined / UNRESOLVED).
- `StableTable.java`: StableName map keyed by identity (`IdKey`), not `Object.equals` (MM-3).
- `NativeSegment.java`: `Arena.ofShared()` + volatile `closed` (MM-6 / W1.14 shared arena).
- `MemCheck`: Addr arith + cross-profile refuse + int2Addr/addr2Int refuse + `sname-eq-payload-diff-id`; **174** cases.

## Mutants (RED recorded)

| Mutant | Script | Needle |
|---|---|---|
| `stable-name-equals-key` | `scripts/w114_stable_name_equals_mutant.py` | `FAIL sname-eq-payload-diff-id` |
| `addr-plus-ignored` | `scripts/w114_addr_plus_ignored_mutant.py` | `FAIL native-plus` |

Both exit non-zero on scratch builds only (production tree untouched). Logs: `MUTANTS.log`.

## Conformance-check wire

`Makefile` `conformance-check` runs validate/census/check-native for `exception,addr`; `--check-jvm` remains `exception` only until Spec/`jvm_entry` land (loud refuse if addr is added without entries).

## Target-defined rows

See `TARGET-DEFINED.md` (int2Addr#/addr2Int#; pure-profile numeric conversion). No `profiles/` edit on this tip.

## Gates (this worktree)

- MemCheck: `mem-cases 174`
- Mutants: both RED
- `run_conformance.py --validate/--census/--check-native --features addr`: 3/3

## Uncertainty

- Compiler Spec / lowering / `jvm_entry` deferred (no primops inventory on tip).
- StablePtr root registration (MM-9) deferred toward Goal 0012.
- ByteArray↔Addr pin migration owned by W1.13 / later; not touched.
