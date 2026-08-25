<!-- SPDX-License-Identifier: Apache-2.0 -->
# 131500Z — P-DET-OPTP-HSC2HS-ISRC-PKGROOT

Fail-first evidence for wire 13 `host:hsc2hs` GHC-82272 configure gate.

- `base_optp_out_stable.py` — helper at `ee91e9f` / wire 13 (`14c75b4d…`)
- Live fix — Revision 37 in `nix/optp_out_stable.py` (**production-falsified** wire 14)
- Tests — `tests/provenance/test_optp_stage2_hsc2hs_isrc_pkgroot_131500Z.py` (manufactured separate `-i` / `-no-hs-main` shape)

**Errata (161600Z):** diagnosis cwd/`-i` production claims superseded. Failure
FACT kept. See `diagnosis.md` errata + `…/161600Z-…-adversarial-review-hold/`.
