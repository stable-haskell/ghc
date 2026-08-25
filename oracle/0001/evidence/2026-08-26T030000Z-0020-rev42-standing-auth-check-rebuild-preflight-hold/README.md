<!-- SPDX-License-Identifier: Apache-2.0 -->
# 030000Z — Rev42 standing-auth check-rebuild preflight hold

021500Z permitted **exactly one** supervised Goal 0020 standing-auth
`nix-build DRV --check` with Revision 42. This evidence records the
preflight that **refused to launch** that attempt.

## Preflight (FACT)

| Field | Value |
|-------|--------|
| HEAD | `3055597` |
| Helper | `8bfec1bb…` (Revision 42) |
| Rev42 drv | `/nix/store/jcw89klg9mpvn1zmaip55ln5kb2x6850-ghc-jvm-native-oracle-9.14.drv` |
| Rev42 out | `/nix/store/qr3aa9a41iaycbj4ggrjfsmjy00n1mad-ghc-jvm-native-oracle-9.14` |
| Rev42 out valid | **false** (path absent; `nix-store --check-validity` fails) |
| Wire-18 out `1jsdhs6s…` | still valid (Rev41 drv `4wma2186…`) |
| Build launched | **no** |
| `AUTHORIZED` created | **no** |
| Wire 20 | not started; `wire20_permitted` remains false |

`make doctor` passed. `make review-status`: **REVIEW REQUIRED** (50 commits
since `review-296`). Resources: 32 GiB RAM; ~1.4 TiB free. No nix/supervise
processes at preflight.

## Why hold (FACT + INFERENCE)

Per wire-19 `CHECK-SEMANTICS.md`, classic `nix-build DRV --check` requires
**already-valid** outputs, then rebuilds and compares (token
`checking outputs of '…drv'…`). Rev42 changed the live helper, so the
derivation and output path differ from wire 18/19. Without a valid
`qr3aa9a41…` realization, the permitted check-rebuild **cannot** perform the
required comparison. Launching `nix-build` here would be a **first
realization**, which is outside the 021500Z exact one-attempt check-rebuild
permission.

## Decision

**HOLD_NO_LAUNCH.** Preserve incomplete/empty evidence. Do not edit the fix.
Do not start wire 20. Request a fresh cleared-context review to authorize a
Rev42 **first realization** (then a separate check-rebuild), or otherwise
narrow the next permitted action.

## Files

- `preflight.json` — immutable command/environment and Nix validity facts
- `conclusion.json` — launch decision summary
