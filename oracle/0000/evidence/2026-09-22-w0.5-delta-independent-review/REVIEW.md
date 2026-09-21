# W0.5 delta review — `1f223213..bb08f9a5` (P5D)

- **Branch:** `agent/grok/w0.5-primop-table`
- **Delta:** `1f223213608aa1f2483659e721455afdb00684f0` → `bb08f9a5900a1897ea78dc91252d8affa87d4426`
- **Base of branch:** `5e73923e61de0ec219576479d883d4231214818e` (still an ancestor; no merge, no rebase)
- **Worktree:** `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.5-primop-table`
- **Prior review of the base tip:** `scratchpad/wave0-reviews/W0.5-REVIEW.md` (prefix P5, INTEGRATE-WITH-FOLLOW-UPS)
- **Reviewer prefix:** P5D. Read-only; `git status --porcelain` empty in both trees after every step.
- **Shape:** one commit, 13 files, 7168 insertions, 1894 deletions.

---

## Verdict

**INTEGRATE — with W0.3 gate wiring as co-requisite.**

The one must-precede defect of the prior review, **P5-1, is closed in full**, not
in its minimal form: the two `genprimopcode` directives are now expanded from the
pinned `AccessOps.hs` algorithm (not hand-typed), the parser fails closed on
unknown top-level tokens, both corrupt rows are repaired, and a row-count test
pins the result against an independently computed figure. I reproduced the
expansion from `AccessOps.hs` alone and got **180 entries with zero field
disagreements** against the committed table.

Co-requisites at integration (both carried over from the prior review, neither a
defect of this delta):

1. **P5-2 (HIGH, unchanged)** — the module gate is still reachable from no
   Makefile target, therefore not from `check`. W0.3 must add `check-primops` in
   the same integration wave. *Partial retraction of the prior review:* the owed
   target **is** recorded in a tracked file —
   `docs/research/review-2026-09-21/09-roadmap-parallelism.md:397` names
   `make check-primops` as F1's isolating gate. That predates the branch, so the
   "nothing in the tracked tree records it" half of P5-2 is refuted; the
   "nothing runs it" half stands.
2. **P5-9 (mechanics, unchanged)** — `scripts/validate_handoff.py` is still red
   (18 `manifest missing file` + `manifest file_count mismatch`, now 19 tracked
   additions). Correct under ADR 0014 rule 6; the governor refreshes hashes in
   the integration commit and re-runs `validate` and `foundation-tests`.

New follow-ups, all may follow integration: **P5D-1** (MEDIUM, unreachable on
this pin), **P5D-2..P5D-8** (LOW).

### Answer to the coordinator's "765/762, fail-closed"

FACT, VERIFIED-BY-EXECUTION. **Nothing is missing and nothing is excluded.** The
two numbers count different things, and both are in `primops/PIN.json:12-13`:

- **765** = `expected_primop_rows` = table rows =
  585 explicit `^primop` declarations + 180 AccessOps rows.
- **762** = `expected_distinct_names` = distinct **external** primop names.

The gap of three is *pre-existing* and has nothing to do with AccessOps: the
pinned source declares `indexArray#`, `readArray#` and `writeArray#` **twice
each** — once for `Array#`/`MutableArray#` and once as a vector template — so
585 declarations carry 582 distinct names, and 582 + 180 = 762. Measured:

```
table rows= 765
distinct names= 762
duplicate names= ['indexArray#', 'readArray#', 'writeArray#']
^primop lines= 585
explicit declared names= 585 distinct= 582
indep names distinct= 180
collision with explicit names: []
```

No AccessOps name collides with an explicit declaration (empty collision set), so
all 180 are genuinely new names. The base tip's own figures were 585/582, the
same three duplicates — consistent.

---

## CHECK 1 — is the expansion from the pinned source, and does it match?

### The real file, and the citations

**FACT.** The algorithm lives at
`.cache/ghc-native/src/utils/genprimopcode/AccessOps.hs` (244 lines) in the
pinned GHC tree — not under `compiler/GHC/Builtin/PrimOps/`. The generator cites
it by name, revision and line range:

`scripts/generate_primops.py:97-112` (tip):

```python
# Algorithm copied from GHC ``utils/genprimopcode/AccessOps.hs`` at the same
# pin as ``primops/PIN.json`` / ``sources/manifest.json`` ghc-src
# (rev 2c2ebfa8a18a017f023d3681efc98e6731281abd). Do not hand-write the 180
# rows — regenerate from these constructors when the pin moves.
#
# Citations (AccessOps.hs):
#   elementTypes           lines 18–44
#   unalignedElementTypes  lines 46–48
#   mkIndexByteArrayOp …   lines 77–147
#   byteArrayAccessOps     lines 150–157
#   mkIndexOffAddrOp …     lines 161–234
#   addrAccessOps          lines 237–244
```

I checked every one of those six ranges against `AccessOps.hs`: all six are
exact. It is **not hand-typed** — the 180 rows are built by twelve constructor
functions over two element-type lists, structurally mirroring the Haskell
(`_access_element_types`, `_access_unaligned_element_types`,
`_mk_index_bytearray` … `_mk_unaligned_write_off_addr`,
`bytearray_access_ops`, `addr_access_ops`). CONFIRMED-BY-READING.

### Independent count

**FACT, VERIFIED-BY-EXECUTION.** I transcribed `AccessOps.hs` lines 18-48 and
77-244 into my own script (`scratchpad/p5d_indep.py`), touching none of the
branch's code, and got:

| quantity | from `AccessOps.hs` | arithmetic |
|---|---|---|
| `elementTypes` (lines 18-44) | 16 | 8 named + 4 widths × {Int,Word} |
| `unalignedElementTypes` (46-48) | 14 | 16 less `Int8`, `Word8` |
| per directive | 90 | index 16 + unaligned-index 14 + read 16 + unaligned-read 14 + write 16 + unaligned-write 14 |
| `byteArrayAccessOps` (150-157) | 90 | |
| `addrAccessOps` (237-244) | 90 | |
| both directives | 180 | 90 + 90 = 180 |

```
len(elementTypes)= 16 len(unaligned)= 14
byteArrayAccessOps= 90 addrAccessOps= 90 total= 180
indep entries missing from table: 0 []
field mismatches: 0
```

The comparison covered, per entry, `internal_name`, `name`, `type_sig`,
`effect_class`, `can_fail_warning`, `can_fail`, `category` and `vector`.
**Zero mismatches over all 180.** The generator also self-guards
(`access_ops_expansion_count`, `generate_primops.py:316-324`) and dies if either
expansion is not 90.

Complementary check: the table's non-AccessOps rows are an **exact multiset
match** to the source's `^primop` internal names (`multiset equal: True`,
585 rows), so the expansion added rows without perturbing or dropping any
explicit declaration.

### 12 spot-checked generated rows

VERIFIED-BY-EXECUTION, each read back from `primops/generated/table.jsonl` and
compared against the named `AccessOps.hs` constructor.

| # | row (`index`) | name | operand_reps | result_reps | eff / can_fail / warn | AccessOps.hs |
|---|---|---|---|---|---|---|
| 1 | 391 | `indexCharArray#` | `ByteArray#`, `Int#` | `Char#` | CanFail / true / — | 77-87, elt `Char`→`Char#` |
| 2 | 392 | `indexWideCharArray#` | `ByteArray#`, `Int#` | `Char#` | CanFail / true / — | 77-87, `WideChar`→`Char#` (correct: rep is `Char#`, not `WideChar#`) |
| 3 | 398 | `indexStablePtrArray#` | `ByteArray#`, `Int#` | `StablePtr# a` | CanFail / true / — | 27-28 `TyApp (TyCon "StablePtr#") [TyVar "a"]` |
| 4 | 417 | `indexWord8ArrayAsInt32#` | `ByteArray#`, `Int#` | `Int32#` | CanFail / true / — | 89-99 unaligned index |
| 5 | 429 | `readInt8Array#` | `MutableByteArray# s`, `Int#`, `State# s` | `State# s`, `Int8#` | ReadWriteEffect / false / YesWarnCanFail | 101-111 + `readResTy` 69-70 |
| 6 | 443 | `readWord8ArrayAsDouble#` | `MutableByteArray# s`, `Int#`, `State# s` | `State# s`, `Double#` | ReadWriteEffect / false / YesWarnCanFail | 113-123 |
| 7 | 455 | `writeAddrArray#` | `MutableByteArray# s`, `Int#`, `Addr#`, `State# s` | `State# s` | ReadWriteEffect / false / YesWarnCanFail | 125-135 + `writeResTy` 72-73 |
| 8 | 480 | `writeWord8ArrayAsWord64#` | `MutableByteArray# s`, `Int#`, `Word64#`, `State# s` | `State# s` | ReadWriteEffect / false / YesWarnCanFail | 137-147 |
| 9 | 521 | `indexFloatOffAddr#` | `Addr#`, `Int#` | `Float#` | CanFail / true / — | 161-172 |
| 10 | 553 | `readStablePtrOffAddr#` | `Addr#`, `Int#`, `State# s` | `State# s`, `StablePtr# a` | ReadWriteEffect / false / YesWarnCanFail | 186-197 |
| 11 | 591 | `writeWord64OffAddr#` | `Addr#`, `Int#`, `Word64#`, `State# s` | `State# s` | ReadWriteEffect / false / YesWarnCanFail | 211-222 |
| 12 | 537 | `indexWord8OffAddrAsFloat#` | `Addr#`, `Int#` | `Float#` | CanFail / true / — | 174-184 |

All twelve carry `category = GenPrimOp` (AccessOps sets `cat = GenPrimOp`
everywhere), `vector = "[]"`, `implemented = false`, and the right section
(`Byte Arrays` ×90, `Addr#` ×90 — measured; the directives sit inside those
sections at `primops.txt.pp:2097` and `:2417`).

Two shape details worth naming, both correct:

- **The `MutableByteArray# s` / `Addr#` + offset `Int#` + trailing `State# s`
  shape.** `read*` ops get three operands and two results; `write*` ops get four
  operands and one result; `index*` ops get two operands and one result and no
  state threading at all. That is exactly `readResTy`/`writeResTy`
  (`AccessOps.hs:69-73`) vs the bare `elt_rep_ty` of the index constructors.
- **`WideChar` → `Char#`.** A hand-typed table would very likely have written
  `WideChar#`. `AccessOps.hs:21` gives `strToTy "Char#"`. The generator gets it
  right, which is direct evidence the table came from the source.

### Aggregate reconciliation against the base tip (all sums verified)

| counter | base (585 rows) | tip (765 rows) | accounted for by |
|---|---|---|---|
| `can_fail` | 52 | 112 | 52 + 60 = 112 (60 index ops: (16+14) × 2 directives) |
| `ReadWriteEffect` | 165 | 285 | 165 + 120 = 285 (60 read + 60 write) |
| `NoEffect` | 361 | 361 | unchanged |
| `ThrowsException` | 7 | 7 | unchanged |
| `YesWarnCanFail` | — | 189 | 69 explicit in source + 120 AccessOps = 189 |
| `Compare` category | 84 | 84 | unchanged (AccessOps emits only `GenPrimOp`) |
| `GenPrimOp` category | 501 | 681 | 501 + 180 = 681 |
| distinct `internal_name` | unique | unique | 0 duplicates → `BY_INTERNAL` loses nothing |

Source-side cross-check: `grep -o 'can_fail_warning *= *[A-Za-z]*'` on the pin
gives 69 `YesWarnCanFail`, 1 `DoNotWarnCanFail`, 1 `WarnIfEffectIsCanFail` (the
last is the `defaults` block, `primops.txt.pp:140`) — 71 occurrences total, the
figure the prior review measured.

---

## CHECK 2 — fail-closed on unknown top-level tokens

**FACT, VERIFIED-BY-EXECUTION.** `generate_primops.py:365-388` classifies every
non-blank, non-comment line into a token; `:485-492` aborts when the token is not
in `KNOWN_TOP_LEVEL` (`generate_primops.py:41-53`):

```python
        tok = top_level_token(stripped)
        if tok is None:
            die(f"unrecognised top-level line {i + 1}: {raw!r}")
        if tok not in KNOWN_TOP_LEVEL:
            die(
                f"unknown top-level token {tok!r} at line {i + 1} "
                f"(fail closed; known={sorted(KNOWN_TOP_LEVEL)})"
            )
```

The fall-through `i += 1` that caused P5-1 is gone; the function now ends in
`die(f"internal error: unhandled token {tok!r} …")`. I ran eight malformed inputs
through `parse_primops` from the scratch dir (`scratchpad/p5d_negative.py`):

| input | result |
|---|---|
| bare `future_directive` | **ABORT rc=1**, names the token and the known set |
| `foo = bar` at top level | **ABORT rc=1** |
| misspelled `primtyp Foo` | **ABORT rc=1** |
| misspelled `bytearray_access_op` | **ABORT rc=1** |
| unterminated `{` haddock | **ABORT rc=1**, "unterminated haddock block" |
| `effect = Bogus` | **ABORT rc=1** |
| `THATS_ALL_FOLKS` (wrong case) | **ABORT rc=1** |
| `#if … #else … #endif` | **NO ABORT** — see P5D-1 |

**Fail-first proof.** Run against the *parent's* generator, recovered read-only
via `git show 1f223213:scripts/generate_primops.py`, the first case gives
`parent: NO ABORT, parsed 1 rows -> ['fake#']`. The new negative test therefore
genuinely discriminates the fix from the defect.

---

## CHECK 3 — determinism, repaired rows, 240-row mapping

**All FACT, VERIFIED-BY-EXECUTION.** `TMPDIR` outside both trees. No Nix build,
no GHC build, no `make check`/`ready`/`clean`.

**Regeneration byte-identical, twice.**

```
generate_primops: wrote 765 rows to …/scratchpad/g1     (rc 0)
generate_primops: wrote 765 rows to …/scratchpad/g2     (rc 0)
diff -r g1 g2            → IDENTICAL
diff -r g1 primops/generated → IDENTICAL
git status --porcelain   → empty
```

`python3 scripts/check_primops.py` → rc 0:

```
check_primops: 240 implemented names map exactly (arity/results match Primops.java)
check_primops: byte-identical regeneration OK (8 artefacts)
check_primops: PASS
```

**Both corrupt rows repaired**, and the parent state confirmed for the record
(`git show 1f223213:primops/generated/table.jsonl`):

| row | at `1f223213` (corrupt) | at `bb08f9a5` (repaired) |
|---|---|---|
| `getSizeofMutableByteArray#` | `result_reps = ["(# State# s, Int# #) bytearray_access_ops"]` (1 result) | `["State# s", "Int#"]` (2 results) |
| `leAddr#` | `["Int# addr_access_ops"]` | `["Int#"]` |

Tree-wide scan for residual leakage across all 765 rows: `rows containing
'access_ops' text: []`; `reps with attr/directive leakage: 0`; `type_sig with
braces: 0`; no empty `type_sig`, no zero-operand row, no zero-result row.

**The 240 mapping still holds 1:1.** `implemented-names.txt` has 240 entries;
the table marks exactly 240 rows `implemented`, 240 distinct; set difference in
both directions is empty; `implemented-specs.tsv` has 240 rows.
`scripts/check_primops.py` re-verifies name, arity and result count against
`Primops.Spec` — PASS. (`tests.primops` and `check_primops.py` are the branch's
own hermetic units; I did **not** run foundation tests beyond the five cheap
gates below, and I ran **no** `make` target, per the read-only mandate — the
prior review already exercised the full `tests/foundation` suite at the base.)

**`tests/primops` grew from 5 to 9 tests, all OK** (0.98 s):

```
test_can_fail_warning_column_retained ... ok
test_checked_in_table_exists ... ok
test_fail_closed_without_pin ... ok
test_module_gate ... ok
test_pin_matches_manifest_ghc_src ... ok
test_pin_present ... ok
test_row_count_matches_independent_count ... ok
test_unknown_toplevel_token_fails_closed ... ok
test_wrong_hash_rejected_when_only_source ... ok
Ran 9 tests — OK
```

**Generated Java still compiles clean** under the project's flags
(`javac --release 25 -Xlint:all -Werror`, javac 25.0.3 on PATH): rc 0, no
warnings. `RefusingPrimopTable.class` 59541 bytes, `RefusingPrimopRts.class`
19790 bytes. `<clinit>` bytecode, measured with `javap -c`: **30301 bytes** for
the 765-entry map against the 65535 limit (see P5D-4). My earlier-review
`<clinit>`-overflow worry stays **retracted**.

---

## CHECK 4 — status of P5-3 … P5-9

| id | prior finding | status in the delta |
|---|---|---|
| **P5-1** | 180 primops absent, 2 rows corrupt, parser falls through | **CLOSED, in full form** — expansion implemented from the pinned `AccessOps.hs` with line citations, rows repaired, fail-closed parser, row-count test. Not deferred to W1.13/W1.14. |
| **P5-2** | gate reachable from no Makefile target | **OPEN** — `grep 'check_primops\|check-primops\|tests/primops\|generate_primops' Makefile nix/ flake.nix` → no reference, on branch and on `master`. Co-requisite W0.3. Prior claim that no tracked file records the owed target is **retracted**: `docs/research/review-2026-09-21/09-roadmap-parallelism.md:397` names `make check-primops`. |
| **P5-3** | `test_fail_closed_without_pin` asserted rc 0 | **CLOSED** — rewritten (`tests/primops/test_primop_table.py:114-130`) to monkeypatch `gen.candidate_sources` to a non-matching file and assert `SystemExit` with a non-zero code; the abandoned comment block is gone. I watched it fire the real diagnostic `pinned primops.txt.pp not found or hash mismatch (fail closed)`. |
| **P5-4** | `PIN.json` an ungated second pin registry | **CLOSED in the unit, not in the script** — new `test_pin_matches_manifest_ghc_src` ties `rev`, `origin`, `ref` and `ghc_source_id` to `sources/manifest.json`'s `ghc-src`, and passes. `grep manifest scripts/check_primops.py` → nothing, so the standalone `check_primops.py` invocation still does not check it; the README now documents the gate as *both* commands, so the module gate as documented does cover it. Acceptable; no separate finding. |
| **P5-5** | `can_fail_warning` parsed then discarded | **CLOSED** — new `PrimopRow.can_fail_warning` field, emitted to `table.jsonl`, `table.tsv`, `doc-rows.md` and `table.meta.json`; 189 rows carry `YesWarnCanFail`, 1 `DoNotWarnCanFail`; `readArray#` is `can_fail_warning=YesWarnCanFail`, `effect_class=ReadWriteEffect`, `can_fail=false`, as GHC has it. See P5D-2 for the residual. |
| **P5-6** | 342 names collapsed to one blanket `self.fail()` | **CLOSED** — the skeleton now emits **one `def test_unimplemented_<name>` per primop**: 522 distinct methods with per-name failure text, plus `test_count`. 762 − 240 = 522 ✓. It also now has a green terminal state: when every primop is implemented the list regenerates empty, `test_count` asserts 0, and no failing method is emitted. Still in no gate (header says so). |
| **P5-7** | README scope claims overstated | **CLOSED for scope** — `primops/README.md:9-25` now carries an explicit "What is / is not expanded" table naming `primtype` (36, skipped), `pseudoop` (6, skipped), vector tokens (unexpanded), `#define` (skipped), and states `765 = 585 + 180` and 762 distinct names. Verified against the pin: 36 `primtype`, 6 `pseudoop` (`nullAddr#`, `realWorld#`, `void#`, `proxy#`, `seq`, `coerce` — none present as rows), 30 rows with a non-empty `vector` attribute. Residuals: `#if` is not mentioned (P5D-1) and the `target_defined` 11-vs-12 labelling is unchanged (P5D-2). |
| **P5-8** | WP widened its own file allowlist | **OPEN, widened further** — see P5D-7. |
| **P5-9** | `validate`/`foundation-tests` red for stale hashes | **OPEN by design** — `scripts/validate_handoff.py` still reports 18 `manifest missing file` + `manifest file_count mismatch`. ADR 0014 rule 6; governor refreshes in the integration commit. |

---

## New findings

### P5D-1 — CPP CONDITIONALS ARE STILL SKIPPED SILENTLY, AND THE "INDEPENDENT" COUNT SHARES THE BLINDNESS

- **Severity:** MEDIUM (unreachable on the current pin; reachable on the next pin bump)
- **Confidence:** VERIFIED-BY-EXECUTION
- **Files:** `scripts/generate_primops.py:470-479`, `:327-339`; `primops/README.md:20-22`

P5-1's suggested fix had two structural halves. The bare-token half is closed
(CHECK 2). The cpp half is not: a line starting with `#` is consumed
unconditionally, with no distinction between `#define` and a conditional.

`scripts/generate_primops.py:470-479` (tip):

```python
        if stripped.startswith("#"):
            # Consume cpp directives, including backslash-continued #define bodies.
            # Continuation lines do not start with '#'; leave them inside this skip.
            # Bare unknown genprimopcode tokens outside cpp still fail closed below.
            while i < len(lines):
                cur = lines[i].rstrip()
                i += 1
                if not cur.endswith("\\"):
                    break
            continue
```

Executed on a synthetic `#if … #else … #endif` source, the parser emits rows for
**both** arms:

```
[NO-ABORT] #if conditional block: parsed 2 rows -> ['a#', 'b#']
```

The drift guard cannot see this, because `independent_expected_row_count`
(`:327-339`) counts `^primop` lines with the same regex and would count both arms
too — so it agrees with the parser by construction on this axis. It is genuinely
independent of the AccessOps expansion and of the block-terminator logic (which is
what it was written for), but not of cpp conditionals. The README row
`"#define (backslash-continued) | Recognised and skipped"` does not mention `#if`
at all.

**Not reachable today.** I re-measured the pin: `grep -n '^#'` returns exactly
four lines, 4099/4110/4118/4123, all `#define` vector macros; zero
`#if`/`#ifdef`/`#ifndef`/`#else`/`#elif`/`#endif`. So no row today is affected.

**Failure scenario.** The GHC pin is bumped and the new `primops.txt.pp`
guards a family with `#if WORD_SIZE_IN_BITS == 64`. `PIN.json`'s sha256 forces a
regeneration. The generator emits rows for both arms; the independent count
agrees; every gate is green; the table now declares primops that do not exist on
the 64-bit machine model INV-COMP-003 names, and a consumer built on it emits a
call to a non-existent op. This is the same class as P5-1, one construct over.

**Suggested fix.** Split the `#` branch: `die` on
`#\s*(if|ifdef|ifndef|else|elif|endif)` with a message saying the pin introduced
a conditional and the generator must learn `WORD_SIZE_IN_BITS`; keep the
`#define` skip. Add the README row.
**Tests.** (i) negative: a synthetic `#if`/`#else`/`#endif` source makes
`parse_primops` exit non-zero (this is the prior review's suggested test (ii),
still absent); (ii) positive: the four pinned `#define` lines still parse, i.e.
the 765 count is unchanged.

### P5D-2 — `can_fail_warning = ""` CONFLATES "ABSENT" WITH GHC'S `WarnIfEffectIsCanFail` DEFAULT, AND THE COUNTER IS UNLABELLED

- **Severity:** LOW
- **Confidence:** VERIFIED-BY-EXECUTION
- **Files:** `scripts/generate_primops.py:660`, `:691`; `primops/vendor/primops.txt.pp:140`; `primops/generated/doc-rows.md:6`; `primops/generated/table.meta.json:3`

The pin's `defaults` block sets the project-wide default explicitly:

```
defaults
   effect           = NoEffect -- See Note [Classifying primop effects] …
   can_fail_warning = WarnIfEffectIsCanFail
```

The generator inherits only `effect` from `defaults`
(`ParseState.defaults_effect`), so every row without an explicit
`can_fail_warning` gets `""`. Measured values in the table:
`{'', 'DoNotWarnCanFail', 'YesWarnCanFail'}` — `WarnIfEffectIsCanFail` never
appears, although it is the value GHC actually applies to those rows. This is
internally consistent (`""` = "the default"), but nothing records that reading,
so a consumer cannot distinguish "no warning" from "warn if CanFail".

Second, the counter conflates the two non-empty values.
`generate_primops.py:691` is `sum(1 for r in rows if r.can_fail_warning)`, so
`table.meta.json` `"can_fail_warning_count": 190` and
`doc-rows.md:6` `can_fail_warning: 190` are 189 `YesWarnCanFail` + 1
`DoNotWarnCanFail`, under a label that reads as "warns".

Third, P5-7's labelling residual is unchanged: `README.md:33` says
`target_defined.json` carries "11 edge rows" while `table.meta.json` reports
`target_defined_count: 12`. Both are true (11 D5 edges over 12 names, as the
prior review established) and nothing still says so.

**Suggested fix.** Emit `"WarnIfEffectIsCanFail"` for rows that inherit the
default (faithful to the pin, and it makes the field total), or document `""` in
`README.md`'s "Row fields". Rename the counter `can_fail_warning_set_count`, or
split it into `yes_warn_can_fail` / `do_not_warn_can_fail`. Label the meta
counter `target_defined_names`. **Test:** assert the distinct value set of
`can_fail_warning` equals the intended vocabulary, and assert the per-value
counts (189 / 1 today) rather than a single total.

### P5D-3 — THE JAVA COMPILER STUB'S `Row` WAS NOT EXTENDED WITH `can_fail_warning`

- **Severity:** LOW
- **Confidence:** CONFIRMED-BY-READING
- **File:** `primops/generated/compiler-stubs/RefusingPrimopTable.java`

`table.jsonl`, `table.tsv` and `doc-rows.md` all gained the column; the generated
Java `Row` did not. Every `m.put` still passes seven arguments:

```java
    m.put("IndexByteArrayOp_Char", new Row("IndexByteArrayOp_Char", "indexCharArray#", new String[] {"ByteArray#", "Int#"}, new String[] {"Char#"}, true, "CanFail", false));
```

So the one artefact a compiler consumer would read in-process carries the
`can_fail`/`effect_class` pair but not the warning flag — precisely the
distinction P5-5 existed to preserve. Harmless today (the stubs are refusing
skeletons and no gate compiles them), but the schema now differs between the
JSONL and the stub, and W0.8's `Spec` work is the consumer.

**Suggested fix.** Add the field to `Row` and the emitter; regenerate.
**Test:** assert the stub's `Row` component count equals the table's field count,
so the two schemas cannot drift again.

### P5D-4 — `<clinit>` IS AT 46% OF THE 64 KiB METHOD LIMIT WITH NO GUARD

- **Severity:** LOW (informational; measured, not speculated)
- **Confidence:** VERIFIED-BY-EXECUTION
- **File:** `primops/generated/compiler-stubs/RefusingPrimopTable.java:35-37`

The whole 765-entry map is built in one static initialiser
(`private static final Map<String, Row> BY_INTERNAL; static { Map<String, Row> m = new LinkedHashMap<>(); …`).
Measured with `javap -c`: the `<clinit>` bytecode reaches offset **30301**
against the JVM's 65535 `Code` limit — about 40 bytes per entry, so roughly 1600
entries is the ceiling. The README's own "not expanded" list names four things
that would add rows (vector expansion, `primtype`, `pseudoop`, future families).
Nothing in the generator or the gate notices the approach to the limit, and the
failure mode is a `javac` "code too large" at some future regeneration — which is
loud, but arrives in a generated file the author did not write. Worth a split
into `init0()/init1()` chunks, or a generator-side assertion, before the table
roughly doubles. (ADR 0011/0012 and wave-plan W0.3's F3 already treat
method-size refusal as a first-class concern, which is why this is worth saying
rather than leaving to chance.)

### P5D-5 — THE WAVE PLAN'S AND ROADMAP'S "585 ROWS" ARE NOW STALE, AND W0.5's "`Admission` AND `Primops` READ IT" IS STILL NOT DONE

- **Severity:** LOW (governance, not a branch defect)
- **Confidence:** CONFIRMED-BY-READING
- **Files:** `goal-prompts/GOVERNOR-2026-09-22-WAVE-PLAN.goal:219-224`; `docs/research/review-2026-09-21/09-roadmap-parallelism.md:397`; `primops/README.md:72-77`

The wave plan defines W0.5 as "generate **all 585 rows** from the pinned
`primops.txt.pp` … `Admission` and `Primops` read it." The delta correctly
supersedes the 585 figure with 765 — the plan's number was itself a
mis-measurement of the pin, and this branch is the thing that discovered it. The
branch did not edit the plan (right: `goal-prompts/` is the governor's, and
`goals/`, `state/`, `docs/adr/` are protected and untouched). The governor should
update the plan's 585 and the roadmap's F1 row so the figure is not later read as
a shortfall.

Separately, the plan's clause "`Admission` and `Primops` read it" remains
**unmet**, and the branch says so plainly (`README.md:72-77`: "`Admission` /
`Primops.java` are **not** rewritten in this work package"). That is the correct
call — `Primops.java`'s `Spec` is W0.8's single-owner file under ADR 0014 §7 — but
it means W0.5's acceptance text cannot be marked met as written. The governor
owns that reconciliation; it must be an explicit, separately committed plan
revision with rationale, not a silent reading.

### P5D-6 — ONE COMMIT CARRIES SIX CONCERNS PLUS THE REVIEW EVIDENCE

- **Severity:** LOW
- **Confidence:** CONFIRMED-BY-READING

`bb08f9a5` bundles: the AccessOps expansion (P5-1), the fail-closed parser
(P5-1), the `can_fail_warning` column (P5-5), the per-name skeleton granularity
(P5-6), the `PIN.json`/`README.md` scope rewrite (P5-7), the P5-3/P5-4 test
rewrites, and the committed review artefact. AGENTS.md asks for one architectural
concern per commit. Several of these are genuinely inseparable — the expansion
and the `can_fail_warning` column both rewrite `table.jsonl`, so splitting them
means committing a table that no regeneration reproduces. But the committed
review evidence and the skeleton-granularity change were separable. Recorded so
the governor can judge rather than discover it; not worth a rewrite now.

### P5D-7 — THE ALLOWLIST WAS WIDENED AGAIN, INTO `oracle/0000/evidence/`

- **Severity:** LOW
- **Confidence:** VERIFIED-BY-EXECUTION

The wave plan scopes W0.5 to "new `primops/`". P5-8 recorded the branch's
widening to `scripts/` and `tests/primops/`. The delta adds a third area:
`oracle/0000/evidence/2026-09-22-w0.5-independent-review/REVIEW.md`. It is
**not** a protected path — `oracle/*/expected` is protected and untouched
(INV-TEST-001 intact) — and writing review evidence under
`oracle/0000/evidence/` is the established convention (the tree already carries
1101 such `.md` files). No other WP owns it. Recorded for confirmation, not as an
objection.

### P5D-8 — TWO NEW ASSERTIONS ARE LOOSER THAN THE FACT THEY GUARD

- **Severity:** LOW
- **Confidence:** VERIFIED-BY-EXECUTION
- **File:** `tests/primops/test_primop_table.py:143-148`

```python
        warned = [r for r in rows if r["can_fail_warning"] == "YesWarnCanFail"]
        self.assertGreaterEqual(len(warned), 71)
```

The true value is **189**. The bound would still pass after losing 118 warnings —
including the whole AccessOps read/write contribution, which is the thing P5-1 and
P5-5 jointly added. The `71` looks like the source-side occurrence count from the
prior review, carried over unchanged. The neighbouring
`self.assertTrue(any(r["name"].startswith("indexWord8ArrayAs") …))` has the same
shape: it survives 1 of 14 unaligned index ops.

**Suggested fix.** Assert the exact counts (189 `YesWarnCanFail`, 1
`DoNotWarnCanFail`), and assert the 14 unaligned index names as a set rather than
`any`. `test_row_count_matches_independent_count` already does this right
(`assertEqual(independent, 765)`, `assertEqual(..., 90)`) — the two loose
assertions are the exception, not the rule.

---

## ALWAYS-CHECK results (delta)

| # | Check | Result | Evidence |
|---|---|---|---|
| a | Author **and** committer exactly `Moritz Angermann <moritz@zw3rk.com>`; no tool attribution | **PASS** | `A:Moritz Angermann <moritz@zw3rk.com>` / `C:` identical on the one commit; `git log --format='%B%n%an%n%cn'` grepped for `co-authored\|cursoragent\|generated by\|claude\|grok\|assistant\|llm` → no hits; `%(trailers)` empty |
| b | No touch of `MANIFEST.json`, `SHA256SUMS`, `goals/`, `state/`, `docs/adr/`, `docs/testing/*FREEZE*`, AC-STATUS, `oracle/*/expected`, thresholds, allowlists, `NORMATIVE_DOCS` | **PASS** | the 13 delta paths grepped against that pattern → none. `oracle/0000/evidence/…` is evidence, not `expected`; INV-TEST-001 intact |
| c | SPDX on every new `.java`/`.py`/`.hs`/`.sh`; SPDX comment on new `.md` if the convention holds | **PASS** | no new `.py`/`.java` (all modified files already carry it; the regenerated skeleton keeps `# SPDX-License-Identifier: Apache-2.0` at line 2). The one new `.md` is the review artefact and has **no** SPDX header — deliberate and correct: adding one would break the byte-identity that makes it evidence, and the convention permits it (880 of 1101 tracked `oracle/*/evidence/*.md` carry SPDX; the three sibling `…-independent-review/REVIEW.md` files from review-1334 also lack it). `tests.foundation.test_spdx_headers` passes |
| d | Every new test module run by a Makefile target reachable from `check`; no silent skip | **FAIL (unchanged)** | P5-2. `tests/primops/` and the generated skeleton are named by no target, on the branch and on `master`. Nothing skips green — they never run. The delta grew `tests/primops` from 5 to 9 tests, which widens the gap it does not cause |
| e | No test hooks in production classes; case counts are distinct behaviours, not loop-padded | **PASS** | no production file touched. The 342-name blanket `self.fail()` that made this PARTIAL at the base is gone: 522 distinct methods, one per primop, each naming its own op (P5-6 closed) |
| f | Commits small, coherent, buildable, one concern | **PARTIAL** | one commit, no merge, linear on `5e73923e`; `git diff --check` clean; generated Java compiles with `-Werror`; but six concerns in one commit (P5D-6). `validate`/`foundation-tests` red for stale manifest hashes only (P5-9) |
| g | `Goal-0005-Category:` trailer on commits touching `jvm/rts` or `jvm/compiler` | **N/A (PASS)** | no `jvm/` path in the delta |
| h | No absolute machine paths or secrets in committed evidence beyond the existing convention | **PASS** | the only `+` hits are inside the committed review artefact (`- **Worktree:** /Users/angerman/…`). That is within the established convention — 830 tracked files under `oracle/` already contain `/Users/angerman`, including all five review-1334 `REVIEW.md` files — and removing it would break byte-identity. No secret pattern (`ghp_`, `sk-`, private-key header) anywhere in the delta. Amusing self-reference: the artefact's own row (h) claims "no hits" across "all 18 added files", which was true of those 18 and is not true of the 19th, itself |
| i | WP stayed inside its allowlist and did no other WP's work | **PARTIAL** | did not touch `Makefile`, `Primops.java`, `Admission.java`, `Fiber.java`, `goals/`, `state/`, `docs/adr/`, `goal-prompts/`. Widened to `oracle/0000/evidence/` on top of the recorded `scripts/` + `tests/primops/` (P5D-7) |
| j | Committed independent review byte-identical to the scratch original | **PASS** | `diff oracle/0000/evidence/2026-09-22-w0.5-independent-review/REVIEW.md scratchpad/wave0-reviews/W0.5-REVIEW.md` → no output; both sha256 `5e5e853e867250d2df4a09f4865fe098ac20141398bc567676c6af700489599a` |

---

## Tests and commands run

All from the W0.5 worktree unless stated, `TMPDIR` in the session scratchpad
(outside every repository tree), each under a timeout. No Nix build, no GHC
build, no `make` target of any kind. `git status --porcelain` empty in both trees
after every step; `HEAD` = `bb08f9a5…` throughout.

| # | Command | Result |
|---|---|---|
| 1 | `python3 -m unittest discover -s tests/primops -t . -v` | **9 tests, OK** (was 5 at the base) |
| 2 | `python3 scripts/generate_primops.py --check-only --out …/g1`, then `…/g2` | 765 rows both runs, rc 0 |
| 3 | `diff -r g1 g2`; `diff -r g1 primops/generated` | **both empty** — byte-identical regeneration holds at 765 rows |
| 4 | `python3 scripts/check_primops.py` | rc 0 — `240 implemented names map exactly`, `byte-identical regeneration OK (8 artefacts)`, `PASS` |
| 5 | `javac --release 25 -Xlint:all -Werror -d …` on both generated stubs | rc 0, no warnings; 59541 / 19790-byte classes |
| 6 | `javap -p -c` + offset scan on `RefusingPrimopTable.<clinit>` | max bytecode offset **30301** of 65535 (P5D-4) |
| 7 | `python3 -m unittest tests.foundation.test_spdx_headers tests.goal0005.test_ac6_count tests.foundation.test_gate_covers_all_suites tests.foundation.test_java_test_classes_are_gated tests.foundation.test_documented_suite_counts` | **22 tests, OK** — including the tracked-Markdown arithmetic gate over the new `README.md` (`90 + 90 = 180`) and `doc-rows.md` |
| 8 | `python3 scripts/validate_handoff.py` | rc 1 — 18 `manifest missing file` + `manifest file_count mismatch` (P5-9, by design) |
| 9 | Reviewer script `p5d_indep.py` — reimplement `AccessOps.hs` from the `.hs` alone, compare all 180 against `table.jsonl` on 8 fields | `elementTypes=16`, `unaligned=14`, `byteArray=90`, `addr=90`, `total=180`; **0 missing, 0 field mismatches, 0 name collisions with the 585 explicit declarations** |
| 10 | Reviewer script `p5d_spot.py` — 12 spot rows + tree-wide leakage/`can_fail`/effect/category/internal-uniqueness scan | all 12 match `AccessOps.hs`; both repaired rows correct; 0 `access_ops` leaks, 0 brace leaks, 0 empty sigs, 0 duplicate internal names; counts as tabulated in CHECK 1 |
| 11 | Reviewer script `p5d_final.py` — multiset of non-AccessOps internals vs source `^primop` internals; pseudoop/primtype/vector/section census | **multiset equal: True** (585 rows); 180 access rows split `Byte Arrays` 90 / `Addr#` 90; 6 pseudoops absent as rows; 36 primtypes; 30 vector rows |
| 12 | Reviewer script `p5d_negative.py` — 8 malformed sources through `gen.parse_primops` | **7 abort rc=1** with named diagnostics; **1 no-abort**: `#if`/`#else` parses both arms (P5D-1) |
| 13 | Same unknown-token case against `git show 1f223213:scripts/generate_primops.py` | `parent: NO ABORT, parsed 1 rows -> ['fake#']` — **fail-first proven** for the new negative test |
| 14 | `git show 1f223213:primops/generated/table.jsonl` + field read | parent: 585 rows / 582 distinct, both corrupt rows present, no `indexCharArray#`, no `can_fail_warning` field — **fail-first proven** for the row-count and repaired-rep tests |
| 15 | `grep 'check_primops\|check-primops\|tests/primops\|tests\.primops\|generate_primops' Makefile nix/ flake.nix` (branch and `master`) | no reference — P5-2 open |
| 16 | `diff` + `shasum -a 256` of the committed review vs the scratch original | byte-identical, `5e5e853e…99a` |

Source-side counts re-measured on `primops/vendor/primops.txt.pp` at the tip:
585 `^primop`, 36 `^primtype`, 6 `^pseudoop`, 71 `can_fail_warning` occurrences
(69 `YesWarnCanFail`, 1 `DoNotWarnCanFail`, 1 `WarnIfEffectIsCanFail` in
`defaults`), 4 `^#` lines (all `#define`), **0** `#if`/`#ifdef`/`#ifndef`/
`#else`/`#elif`/`#endif`.

### Reviewer hygiene

I created no branch and no ref, and ran no suite that does. The prior reviewer's
disclosed stray ref `agent/grok/t-8d0638a8dd` is **gone** — `git rev-parse
--verify` fails; ten older `agent/grok/t-*` refs remain and predate both reviews.
Nothing to clean up from this review.
