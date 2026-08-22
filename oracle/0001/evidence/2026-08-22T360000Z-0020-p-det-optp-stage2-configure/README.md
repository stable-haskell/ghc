<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-CONFIGURE

Bounded proposal (not wired). Semantic fix for Cabal configure-class
`modes=none leftover=0` + `$out` `-optP` fail-closed
`err=no-primary-source` after STAGE2-DIAG capture.

Design: **(a)** configure-class optP-only with **cwd-only shadow
transform** (NOT literal QUERY passthrough that leaves `$out` in hashed
strings; NOT empty-input byte-for-byte passthrough). See `proposal.md`.

Incomplete out preserved:
`/nix/store/izarymsgik0v7f5jgnkbvc7n04gy5ism-ghc-jvm-native-oracle-9.14`

DX1 untracked partial README on master preserved and merged here. Live
`nix/optp_out_stable.py` unchanged by this proposal. No `--rebuild`. No
E6/E7. Goal 0020 incomplete.

## Bundle

| File | Role |
|------|------|
| `proposed_optp_out_stable.py` | Rev 9 helper with `is_configure_optp_only_probe` |
| `proposal.md` | FACT / INFERENCE / MAP / MUST NOT |
| `hypothesis.json` | Falsifiable statement |
| `captured/wrap-probe-shape.txt` | 340000Z trusted shape lines |
| `SHA256SUMS` | Evidence dir hashes |

## Tests

`tests/provenance/test_optp_stage2_configure.py` — live fail-first on
hp2ps-like argv; proposed transform success; negative fail-closed cases;
QUERY unchanged vs live; lifecycle and ARGV_SHAPE guards.

## Status

Not wired. Awaiting isolated MAY. Live helper SHA-256
`3d09332cd7f36a873fc149d7ce7adf834bb8e18e06f10b7e83596df4ebdf249d`.
