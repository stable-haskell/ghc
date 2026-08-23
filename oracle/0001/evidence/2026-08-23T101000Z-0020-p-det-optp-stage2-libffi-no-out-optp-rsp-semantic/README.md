<!-- SPDX-License-Identifier: Apache-2.0 -->
# Libffi no_out_optp rsp semantic proposal (101000Z)

Bounded no-build semantic from `100000Z` capture: Revision 24 routes empty-
`source_dirs` rsp rewrite through `cwd_local_rsp_relative_optp`; preserves
`approved_shadow_relative_optp` for H2010/Cabal `-optP` classes.

- `root-cause.md` — FACT mechanism
- `proposal.md` — scope and falsifiers
- `proposed_optp_out_stable.py` — `ef999da9` + Revision 24

Await `102000Z` adversarial review MAY before any wire or Nix build.
