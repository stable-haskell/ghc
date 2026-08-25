<!-- SPDX-License-Identifier: Apache-2.0 -->
# 174500Z — Revision 40 bare `-i` reset (wire-16 cause)

Smallest semantic fix for the verified wire-16 GHC-82272 cause.

## Change

`absolutize_non_optp_path_args`: bare `-i` is GHC import-path reset when alone
or followed by a dash-prefixed token (does not consume `-isrc/`). Attached
`-iPATH` unchanged. Separate `-i` DIR only when the next token is not
dash-prefixed. No discover heuristic change. Flake `optpHsc2hsDiagBuild=false`
for the semantic path.

## Helper

| Item | Value |
|------|--------|
| Live | `nix/optp_out_stable.py` |
| SHA-256 | `88f790350c9b4ee656cfcc3bf97adc563088035077338cbee89a6bfda5032c70` |
| Parent | `3001dbca` (wire-16 analysis) |

## Tests

`tests/provenance/test_optp_stage2_hsc2hs_wire16_bare_i_isrc_slash_170000Z.py`
(former `expectedFailure` now green; adjacent bare-reset / attached /
separate-value / ordering coverage).

## Next

Semantic wire 17 under standing auth (not diagnostic-only).
