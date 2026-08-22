<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-BASE-INSTALL-ABI-HASH wire (630000Z)

620000Z MAY after annotated `review-196`. Copy proposal helper from
`610000Z/proposed_optp_out_stable.py` (SHA-256 `de900dd4…`) over
`nix/optp_out_stable.py` only. Capture env off.

Pre-wire helper: `prev_optp_out_stable.py` (`8c4fb4f1…`).

Supervise: `supervise_nix_build.py` (requires `AUTHORIZED`). Wall 14400s.
Out-link `.cache/native-ghc-p-det-optp-base-install-abi-hash`.

## First realization (PARTIAL / base install OK)

Supervised NEW-drv ~2494s, exit 1. hp2ps/unlit/base **Completed** (base install
fixed). Failed later at Cabal-syntax-3.17.0.0 `[Cabal-7125]`. Incomplete out
`m9cw7y7s…`. See `diagnosis.md`, `nix-build.log`.
