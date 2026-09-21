<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.16 numeric family — CORPUS SLICE (gate evidence)

Tip frozen at READY (see REVIEW-QUEUE). Base tip `4c308e4d` (DO NOT INTEGRATE);
fix tip lands NU-1 + NU-3 only. Parent base `6e0b771c`.

## Scope (NU-3)

This tip is a **W1.16 CORPUS SLICE**, not closure of the numeric family:

- **0 of 49** family A/B/C rows lowered this slice (**A 9**, **B 34**, **C 6**).
- **No D5 edge** pinned (no division-by-zero / minBound-quot-−1 / shift≥64 /
  `double2Int#` NaN case or new `target_defined` row).
- Landed cases exercise already-lowered `+#`, `timesInt16#`, `quotRemWord#`,
  and (NU-1) `quotRemInt#` only.

Follow-ups (next slice): NU-2 mutant patches + replay target; D5 edges as
cases or target-defined rows; NU-4 JSTG claim; NU-5 per-capture `captured_at`.

## Corpus (RO land + follow-ups + NU-1)

Landed from `jvm-ghc-wt-w1-ro-corpora/conformance/numeric/` with RO-4
strengthenings and tool recapture (**-O0 and -O1**, `rts = threaded`,
`-threaded` on the oracle link line). NU-1 adds asymmetric quot/rem
fingerprints and `IntQuotRem`.

| Case | Shape | Expected | Discriminates |
|---|---|---|---|
| IntAddWrap | `+#` wrap at 64-bit | `-9223372036854775808` | trap / ignore-right / BigInteger |
| Int16Mul | `timesInt16#` overflow | `-5536` (`300*200`) | missing 16-bit narrow → `60000` |
| WordQuotRem | `quotRemWord#` high bit | `-6148914691236517206` (`4*q+r`) | signed `ldiv`/`lrem`; **result-swap** |
| IntQuotRem | `quotRemInt#` toward-zero | `-14` (`4*q+r`, (−17)/5) | result-lane swap → `-11` |

Operands/results depend on the entry `Int#` (args=`0`) with `NOINLINE`
helpers so STG cannot constant-fold the primops away (verified by mutant
-O1 RED and tool capture).

Census: **4 cases / 4 shapes**. Honest transcripts under
`conformance/numeric/*/transcripts/` (`rts=threaded`, tool `--capture`).

## Mutants (check-jvm RED)

Recorded under `mutants/` (scratch patches; Primops restored after each run):

| Mutant | Change | RED observation |
|---|---|---|
| `no-int16-narrow` | `timesInt16#` skips narrow | Int16Mul → `60000` |
| `signed-word-quotrem` | `quotRemWord#` uses `ldiv`/`lrem` | WordQuotRem (signed) DIFFERENT |
| `int-add-ignore-right` | `+#` pops right, keeps left | IntAddWrap → `9223372036854775807` |
| `quotrem-swap-results` | `quotRemWord#` / `quotRemInt#` store rem/quot swapped | WordQuotRem + IntQuotRem DIFFERENT (NU-1) |

`restore-green.log`: all levels `same` after restore (re-captured on fix tip).

## Loud refusal

`mutants/refuse-non-threaded.log`: `rts = "non-threaded"` → validate
**REFUSED** (`only ['threaded'] admitted`).

TrModule `Addr#` refusals print during `ghc_jvm` (non-fatal; entry runs) —
same class of loud refuse as W1.11.

## Target-defined

No new `primops/target_defined.json` rows. Existing D5 edges for
`quotRemWord#` / `quotWord#` / `remWord#` division-by-zero are **listed, not
tested** by this corpus (inventory / target_defined rows only; no pinning
case). Wrap and 16-bit narrowing are GHC-specified (not target-defined).

## Conformance-check wire

`Makefile` `conformance-check` includes `exception,numeric` for
validate / census / check-native / check-jvm.

## Out of tip (governor at integrate)

- No `primops/**` or `scripts/generate_primops.py` edits on this tip.
- Numeric lowering already on master (`sized` Int16 + `quotRemWord#` /
  `quotRemInt#` + `+#`).
- No RTS / ownership files.

## Gates (this worktree)

```text
--validate numeric → 4
--census numeric → cases=4 shapes=4
--check-native → 8/8 same
--check-jvm → 8/8 same
```

## Uncertainty

- TrModule Addr# refusals remain non-fatal noise on every ghc_jvm build.
- NU-2: mutant patches still not committed for replay (follow-up slice).
- `int-add-ignore-right` log on base tip was from a prior fingerprint; IntAddWrap
  RED remains the authoritative signal for that mutant.
