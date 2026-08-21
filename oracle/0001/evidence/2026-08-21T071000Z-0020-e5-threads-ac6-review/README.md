<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated E5 P-DET-THREADS AC6 review

Fresh read-only adversarial review at HEAD `6e187c8a`. Isolation:
Goal 0020 active, Goal 0001 blocked, AC6 checkbox empty,
`oracle/expected/0001/` absent. `.cache/forensics` absent in this
worktree. No nix build, no E6/E7, no children.

**VERDICT: MUST NOT complete Goal 0020.** AC6 of drv `0qpldayc`
FAILED (I-063 / INV-TEST-003). Completing Goal 0020 or unblocking
Goal 0001 now would waive AC6. Wrap-script identity, nonce-free
`$out`, `THREADS=1`, Dummy ABI match, and first-realization success
are **not** AC6.

**E6 `P-DET-GHCVERSION-REL` MUST NOT proceed after this review** as a
live-recipe compiler experiment. `ghcVersionFile` is not in
`IfaceDynFlags`. Dummy flags fingerprints still differ after E5
(`ece2d2f5` vs `0b108357`); E6 cannot explain that. Skip the
predicted no-op full build. MUST NOT batch E7. MUST NOT post-process.

Failed drvs `7kfih24k`, `wbjzpip6`, farm `r92vgm4a`/`rxsnqlz7`, and
E5 `0qpldayc`/`9zx9g6p3` stay preserved.

MUST NOT complete 0020, unblock 0001, write `oracle/expected/0001`,
or treat wrap identity / Dummy ABI / first realization as AC6.
