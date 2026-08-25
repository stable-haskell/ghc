<!-- SPDX-License-Identifier: Apache-2.0 -->
# 020000Z — P-DET-OPTP-OUT-INCLUDES-STABLE (Revision 42)

Bounded live helper fix for the 014500Z/015500Z Dummy flags-fp cause.

## Change

`nix/optp_out_stable.py` Revision 42 rewrites realization-`$out` Cabal `-I`
and `-outputdir/-odir/-hidir/-stubdir/-hiedir` into relative
`.p-det-optp-out-stable/…` paths (autogen materialized; outdir copy-back).
`no_out_optp` / hsc2hs Cc branches unchanged.

## Gates

- Failing-first suite: `tests/provenance/test_optp_stage2_out_includes_stable_020000Z.py`
- Dummy two-realization outs → equal flags FP + byte delivery to real trees
- `retry_permitted` / `wire20_permitted` remain false until adversarial review

## Hygiene

014500Z P1-02 closed earlier: driver regenerates path-subset/strict-one-var.
