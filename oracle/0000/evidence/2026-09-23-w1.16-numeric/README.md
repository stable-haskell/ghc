<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.16 numeric family — gate evidence

Tip frozen at READY (see REVIEW-QUEUE). Base `6e0b771c`.

## Corpus (RO land + follow-ups)

Landed from `jvm-ghc-wt-w1-ro-corpora/conformance/numeric/` with RO-4
strengthenings and tool recapture (**-O0 and -O1**, `rts = threaded`,
`-threaded` on the oracle link line).

| Case | Shape | Expected | Discriminates |
|---|---|---|---|
| IntAddWrap | `+#` wrap at 64-bit | `-9223372036854775808` | trap / ignore-right / BigInteger |
| Int16Mul | `timesInt16#` overflow | `-5536` (`300*200`) | missing 16-bit narrow → `60000` |
| WordQuotRem | `quotRemWord#` high bit | `3074457345618258604` (`q+r`) | signed `ldiv`/`lrem` → negative sum |

Operands/results depend on the entry `Int#` (args=`0`) with `NOINLINE`
helpers so STG cannot constant-fold the primops away (verified in JSTG:
`timesInt16#`, `+#`, `quotRemWord#` present).

Census: **3 cases / 3 shapes**. Honest transcripts under
`conformance/numeric/*/transcripts/` (`rts=threaded`, tool `--capture`).

## Mutants (check-jvm RED)

Recorded under `mutants/` (scratch patches; Primops restored after each run):

| Mutant | Change | RED observation |
|---|---|---|
| `no-int16-narrow` | `timesInt16#` skips narrow | Int16Mul → `60000` |
| `signed-word-quotrem` | `quotRemWord#` uses `ldiv`/`lrem` | WordQuotRem → `-3074457345618258604` |
| `int-add-ignore-right` | `+#` pops right, keeps left | IntAddWrap → `9223372036854775807` |

`restore-green.log`: all 6 levels `same` after restore.

## Loud refusal

`mutants/refuse-non-threaded.log`: `rts = "non-threaded"` → validate
**REFUSED** (`only ['threaded'] admitted`).

TrModule `Addr#` refusals print during `ghc_jvm` (non-fatal; entry runs) —
same class of loud refuse as W1.11.

## Target-defined

No new `primops/target_defined.json` rows. Existing D5 edges already cover
`quotRemWord#` / `quotWord#` / `remWord#` division-by-zero. Wrap and 16-bit
narrowing are GHC-specified (not target-defined).

## Conformance-check wire

`Makefile` `conformance-check` includes `exception,numeric` for
validate / census / check-native / check-jvm.

## Out of tip (governor at integrate)

- No `primops/**` or `scripts/generate_primops.py` edits on this tip.
- Numeric lowering already on master (`sized` Int16 + `quotRemWord#` + `+#`).
- No RTS / ownership files.

## Gates (this worktree)

```text
--validate numeric → 3
--census numeric → cases=3 shapes=3
--check-native → 6/6 same
--check-jvm → 6/6 same
```

## Uncertainty

- TrModule Addr# refusals remain non-fatal noise on every ghc_jvm build.
- `int-add-ignore-right` log was captured before WordQuotRem fingerprint
  switched from `+#` to `plusWord#`; IntAddWrap RED is the authoritative signal.
