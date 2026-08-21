<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated E4 host-GHC farm AC6 review

Fresh read-only adversarial review at HEAD `c8dcff7`. Isolation:
Goal 0020 active, Goal 0001 blocked, `oracle/expected/0001/` absent.

**VERDICT: AC6 of drv `r92vgm4a` FAILED.** Completing Goal 0020 now
would waive AC6/I-063. Wrap-script identity, nonce-free `$out`, and
first-realization success are **not** AC6.

**E5 `P-DET-THREADS` MAY proceed after this review** as the next
live-recipe knob, and **only** as `THREADS=1` plus
`enableParallelBuilding = false`. New drv; two matching realizations
of **that** drv. MUST NOT batch E6–E7 or `cabal.project.common` `-j`.
Failed drvs `7kfih24k`, `wbjzpip6`, and `r92vgm4a`/`rxsnqlz7` stay
preserved.

MUST NOT complete 0020, unblock 0001, write `oracle/expected/0001`,
or post-process.
