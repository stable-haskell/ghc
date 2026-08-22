<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-BASE semantic wire (520000Z MAY)

Copy proposal helper from
`oracle/0001/evidence/2026-08-22T510000Z-0020-p-det-optp-stage2-base-semantic/proposed_optp_out_stable.py`
(rev 11, SHA-256 `8c4fb4f12fa98b1359576fc93ad782436376ae9cf5786a1954d9753f91376f84`)
over `nix/optp_out_stable.py` only. `is_cabal_make_optp_probe` body unchanged.
Capture env off; enablement removed.

Supervise: `supervise_nix_build.py` (requires `AUTHORIZED`). Wall 14400s.
Out-link `.cache/native-ghc-p-det-optp-stage2-base-semantic`.

Pre-wire helper: `prev_optp_out_stable.py` (`40d54cf3…`).

Preserve incomplete outs: `fn83yaj`, `0c76rq9`, `m75zq7di`, `hr4ymp0`, `izarymsg`.
