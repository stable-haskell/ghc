<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-ACTUAL-CAPTURE live helper copy (review 400000Z MAY)

Copy capture helper from
`oracle/0001/evidence/2026-08-22T390000Z-0020-p-det-optp-stage2-actual-invocation-forensic/proposed_optp_out_stable.py`
(SHA-256 `9446361ef14993f42492b6dab1417aa0dc6d243e06c580c538a1a0e2fc985c99`)
over `nix/optp_out_stable.py` only. Previous live rev 9 preserved as
`prev_optp_out_stable.py` (`857208aa…`). Wrap and `native-ghc.nix` unchanged
(`28800b1e…`, `33b3e1f4…`). `ARGV_SHAPE_ON_ERROR` is False. Capture is
env-gated (`GHC_JVM_OPTP_CAPTURE=1`); default off.

Not Goal 0020 completion. Not E6/E7. No capture build started here.
`oracle/expected/0001/` stays absent. No push. No `--rebuild zw70mjmv`.

**FACT:** no existing derivation path propagates `GHC_JVM_OPTP_CAPTURE`; host
`nix build --impure` does not pass arbitrary env into builders. Separate
enablement proposal (`420000Z`) required before one supervised NEW-drv capture
build. Capture enablement must be removed before semantic/AC6 builds.

Preserve incomplete outs `m75zq7di`, `izarymsg`, DX1.
