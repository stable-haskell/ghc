<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-ABI-HASH proposal (not wired)

Add `--abi-hash` to the pure-query skip allowlist after 2c2ebfa8
source+probe proof. Set `ARGV_SHAPE_ON_ERROR = False`. See
`proposal.md`. Proposed helper SHA-256
`6740cc618f201df561c3562610b689f92e1545599d556384c6b85481a0f5e57a`.
Live helper is still argv-shape `a7549524`. Isolated **MAY** is
required before copying `proposed_optp_out_stable.py` over
`nix/optp_out_stable.py`. `--info` stays excluded. Not E6/E7.
