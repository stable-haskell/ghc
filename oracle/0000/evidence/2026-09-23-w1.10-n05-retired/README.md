<!-- SPDX-License-Identifier: Apache-2.0 -->
# N05Catch / N05Masking retired as Goal 0005 negatives

After W1.10 integrate (`raise#` / `catch#` / mask* / `getMaskingState#`
supported), these programs **link and run** (exit 0). They no longer refuse
with `primop … is not supported`, so they cannot remain §7.3 N05 negatives
without inventing a false refuse (INV-TEST-003).

## Positive conversion (W1.10-N05 / operator ACCEPTED 2026-09-23)

Sources below are archived **unchanged** and admitted as positive differentials
under `conformance/exception/`:

| Retired negative | Positive case | Role | Native stdout (`ARGS=7`) |
|---|---|---|---|
| `N05Catch/` | `conformance/exception/N05Catch` | now-admitted regression | `8` (`catch#` of non-throwing act → 1+n) |
| `N05Masking/` | `conformance/exception/N05Masking` | now-admitted regression | `7` (unmasked `getMaskingState#`+n ≡ n) |
| — | `conformance/exception/N05MaskingObserve` | **new** observing case | `9` (unmasked×10 + masked-interruptible + n) |

`N05Masking` alone prints only the argument when unmasked, so masking is not
visible in stdout; `N05MaskingObserve` is the separate observing companion
required by the operator decision. Both levels use honest native-GHC capture
transcripts; cases declare `observes = ["value"]` and are gated by
`--check-jvm`.

## N05Raise: remains negative; primary **CATEGORY N05 → N09**

Operator decision 2026-09-23 (question tool / verdict W1.10-N05): change
`oracle/0005/corpus/N05Raise/CATEGORY` from `N05` to `N09`. Directory name
unchanged. Not a positive; not a silent keep under the old refuse reason.

| | Before W1.10 | After W1.10 / this decision |
|---|---|---|
| Phase / status | link / 5 | link / 5 |
| Primary CATEGORY | N05 (unsupported primop) | **N09** (link/load: missing identity) |
| Diagnostic shape | unsupported primop (`raise# is not supported`) | missing `ghc-internal` symbol (`divZeroException…`) |
| Counts | — | **N05 5→4**, **N09 2→3** (both ≥ minima) |

Remaining **N05** counted: N05Atomic, N05Fork, N05MutVar, N05Weak.
**N09** counted: N09DropIdentity, N09OtherAbi, N05Raise.

## Scope notes (N5-2 / N5-3)

- **N05MaskingObserve** only reads unmasked and inside `maskAsyncExceptions#`;
  `CatchMask` (stdout fingerprint 210) covers all four masking states.
- **N05Catch** only shows a non-throwing action through `catch#`;
  `CatchThrowIO` and `CatchNested` cover the handler path.
