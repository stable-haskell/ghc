<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.10-r2 freeze / D6 / pin notes

## SPEC_ABI

`SPEC_ABI = ghc-jvm-spec-w1.10` with `SPEC_INVENTORY_DIGEST` re-pinned once in
the compiler commit after correcting mask* Spec rows to arity 2 / results 2
(`[LIFTED, VOID] → [VOID, LIFTED]`). Cross-check:
`CompilerAbiCheck.exceptionFamilyMatchesTable` fails if Spec drifts from the
saturated STG shape derived from `primops/generated/table.jsonl`.

## NORMATIVE pin (X10-3 / governor)

This WP does **not** re-pin
`tests/foundation/test_normative_documents_frozen.py` for
`docs/architecture/GOAL-0024-COMPILER-ABI-FREEZE.md`. If the freeze document
is amended on integrate, the governor updates that pin under A8-7.

## D6

See `D6-STATUS.md` in this directory: method-count/code checks live; pool
pre-check explicitly **not done**.

## Abi masking (X10-4)

`Abi.MASKED_UNINTERRUPTIBLE = 1`, `MASKED_INTERRUPTIBLE = 2` matching
`rts/Exception.cmm`. Corpus `CatchMask` expected fingerprint `210` =
unmasked/mask_/uninterruptibleMask_/restored under that encoding.
