<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-DIAG shape off (post-capture)

`ARGV_SHAPE_ON_ERROR` flipped back to `False` in live
`nix/optp_out_stable.py` after STAGE2-DIAG capture completed.

Trusted wrap-probe recovered `err=no-primary-source` (cite wire evidence
`oracle/0001/evidence/2026-08-22T340000Z-0020-p-det-optp-stage2-diag-wire/`).

## Hashes / flags

- Live helper SHA-256:
  `3d09332cd7f36a873fc149d7ce7adf834bb8e18e06f10b7e83596df4ebdf249d`
  (`ARGV_SHAPE_ON_ERROR=False`)
- Proposed STAGE2-DIAG evidence helper remains historical True artifact:
  `ed99618fc0b4649b2523b4f6392a72f595ce03f0c335f29fe078ad204b7a1aa8`
- Wrap `nix/cabal-e1-storedir-wrapper.py` unchanged (`28800b1e…`)
- `nix/native-ghc.nix` unchanged (`33b3e1f4…`)
- `QUERY_PASSTHROUGH_TOKENS` unchanged
- Lifecycle rev 7 behavior kept (`cleanup_shadow` still not in `main()`
  `finally`)

## Explicit non-goals

- No `--rebuild`
- E6 / E7 forbidden
- Goal 0020 incomplete; AC6 empty
- No semantic fix of configure `no-primary-source` wired here — next is a
  separate MAY for that proposal
