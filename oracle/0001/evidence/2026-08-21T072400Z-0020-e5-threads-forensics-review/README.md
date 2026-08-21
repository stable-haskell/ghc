<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated E5 AC6 forensics review

Fresh read-only adversarial review at HEAD `a9fd0456`. Isolation:
Goal 0020 active, Goal 0001 blocked, AC6 checkbox empty,
`oracle/expected/0001/` absent. No nix build, no check-ghc execution,
no E6/E7, no children, no post-process.

**VERDICT: MUST NOT complete Goal 0020.** AC6 of drv `0qpldayc`
FAILED by exact file hash inequality (I-063 / INV-TEST-003).
`bin/ghc` `775adac5…` vs `6ec02fac…`, first `cmp` offset 1864;
`.hi` RelBin offset 13. Check-ghc execution is **not** required.
SIGKILL of a copied invalid-Nix-path compiler is an observed
limitation, **not** a root cause and **not** an AC6 explanation.

Completing Goal 0020 or unblocking Goal 0001 now would waive AC6.
Wrap identity, nonce-free `$out`, `THREADS=1`, Dummy ABI match,
first-realization success, LC_UUID difference, and copied-ghc
SIGKILL are **not** AC6.

**E6 `P-DET-GHCVERSION-REL` MUST NOT proceed after this review**
(confirm prior AC6 review). Predicted no-op: `ghcVersionFile` is
not in `IfaceDynFlags`. Dummy flags still differ (`ece2d2f5` vs
`0b108357`). MUST NOT batch E7. MUST NOT post-process.

Preserve `7kfih24k`, `wbjzpip6`, `r92vgm4a`/`rxsnqlz7`,
`0qpldayc`/`9zx9g6p3`.
