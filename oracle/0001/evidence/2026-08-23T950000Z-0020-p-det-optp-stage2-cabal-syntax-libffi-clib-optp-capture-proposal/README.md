<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP stage2 libffi-clib diagnostic capture proposal (950000Z)

940000Z wire abort: stage2 host `libffi-clib-3.5.2` logs `OptPOutStableError`
before stage2 host Cabal-syntax is reached. H2010 combined semantic falsifier
**unevaluated**.

Proposed capture-only helper `0b4fe54e…` layers `OptPLibffiTrace v1` on reviewed
combined semantic `d1cc1226…` plus existing v2/path/branch diagnostics.

Live `nix/optp_out_stable.py` (`de900dd4…`), `native-ghc.nix`, `flake.nix` unchanged.

Stop: MAY/MUST-NOT-WIRE diagnostic capture only.
