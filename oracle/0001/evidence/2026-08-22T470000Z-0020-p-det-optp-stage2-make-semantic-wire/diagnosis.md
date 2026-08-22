<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-MAKE wire — diagnosis

## Wire (FACT)

- Live helper `nix/optp_out_stable.py` = proposal `40d54cf3…` (460000Z MAY).
- Pre-wire `prev_optp_out_stable.py` = `9446361e…`.
- `nix/native-ghc.nix` unchanged; capture enablement removed; `GHC_JVM_OPTP_CAPTURE` off.

## First realization

Pending supervised NEW-drv `nix build .#native-ghc --offline`.

Falsifier (hypothesis): hp2ps/unlit still fail with `OptPOutStableError` after wire.

Preserve incomplete outs `m75zq7di`, `hr4ymp0`, `izarymsg`, DX1.
