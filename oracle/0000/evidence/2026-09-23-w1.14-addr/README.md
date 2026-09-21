<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.14 Addr# / Stable* — gate evidence

**Branch:** `agent/grok/w1.14-addr-r2`  
**Base tip (DNI, not amended):** `99357fb8`  
**Repair:** AD-1..AD-5 (unsigned Addr, rem absolute, eq cross-segment GHC, Goal-0005-Category recreate, MM-6 tests).

## Corpus

| Case | Shape | Expected O0/O1 | observes |
|---|---|---|---|
| StableNameEq | identity StableName (equal distinct lists) | `(True,False)` | value |
| StablePtrRoundTrip | StablePtr new/deref/free | `99` | value |
| AddrPlusEq | plusAddr#/eqAddr#/minusAddr# | `18` | value |
| AddrUnsignedOrdRem | unsigned gtAddr#/remAddr# on null± | `13` | value |

- Tool capture: `run_conformance.py --capture --features addr` with **`-O0` and `-O1`**, **`-threaded`**.
- Census: 4 cases / 4 shapes.
- No `jvm_entry` on this tip (no Spec / no `primops/**` / no `generate_primops.py`).
- Signed-compare/rem mutant goes **RED in MemCheck** (unsigned Q probes; expected corpus fingerprint `13` vs signed `0`/`-3`). **Not** a corpus `--check-jvm` RED: addr cases have no `jvm_entry`, so check-jvm refuses the feature; the corpus kill waits until addr gains a `jvm_entry`.

## RTS (narrowly related)

- `Addr.java`: unsigned ord/rem (`Long.compareUnsigned` / `remainderUnsigned`); native rem uses `baseAddress()+offset`; `eqAddr#` across segments compares absolute addresses (GHC → usually false); loud `REFUSED:` cross-profile / cross-segment minus/ord; `int2Addr#`/`addr2Int#` refuse.
- `StableTable.java`: StableName map keyed by identity (`IdKey`), not `Object.equals` (MM-3).
- `NativeSegment.java`: `Arena.ofShared()` + `AtomicBoolean` close (MM-6).
- `MemCheck`: unsigned Q1–Q4, native rem 4096, eq cross-segment, null/native refuse, MM-6 cross-thread; **189** cases.

## Mutants (RED recorded)

| Mutant | Script | Needle |
|---|---|---|
| `stable-name-equals-key` | `scripts/w114_stable_name_equals_mutant.py` | `FAIL sname-eq-payload-diff-id` |
| `addr-plus-ignored` | `scripts/w114_addr_plus_ignored_mutant.py` | `FAIL native-plus` |
| `addr-signed-compare-rem` | `scripts/w114_addr_signed_compare_rem_mutant.py` | `FAIL unsigned-gt-neg1-null` |
| `native-segment-confined-arena` | `scripts/w114_native_segment_confined_mutant.py` | `FAIL mm6-cross-thread-read` |

Both exit non-zero on scratch builds only (production tree untouched). Logs: `MUTANTS.log`.

## Conformance-check wire

`Makefile` `conformance-check` runs validate/census/check-native for `exception,addr`; `--check-jvm` remains `exception` only until Spec/`jvm_entry` land.

## Target-defined rows

See `TARGET-DEFINED.md` (AD-3 null/cross-profile and cross-segment minus/ord REFUSED; cross-segment eq = GHC false).

## Residuals (AD-6..AD-13, non-blocking)

AD-6 StableName positive corpus; AD-7 RTS-slice / `target_defined.json` via governor; AD-8 equals-key caught by MemCheck only; AD-9 `neAddr#` / non-Int8 access; AD-10 Integer-cache MM-3; AD-11 mutant make target; AD-12 recipe echo / commit split; AD-13 W1.RO path collision.

## Gates (this worktree)

- MemCheck: `mem-cases 189`
- Mutants: all four RED
- `run_conformance.py --validate/--census/--check-native --features addr`: 4/4

## Uncertainty

- Compiler Spec / lowering / `jvm_entry` deferred.
- Master `6e0b771c` / `4a86bde5` Goal-0005-Category: governor-owned (not this tip).
