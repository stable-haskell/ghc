<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated E2 builddir review (MUST NOT complete)

Fresh read-only adversarial review at HEAD `b5e0093`. Isolation:
Goal 0020 active, Goal 0001 blocked, `oracle/expected/0001/` absent.

**VERDICT: MUST NOT complete Goal 0020.** E2 path-class falsifiers on
drv `wl2yh41p` are **NOT HIT** (zero `nix-PID-NONCE` in
`Paths_Cabal.hi` / Parser.hs). That is **not** AC6. AC6 of this drv
fails (`27d9537c…` vs `9f2d2be8…`). E3 **MAY** proceed after this
review as the next sequential recipe experiment (`-optc-ffile-prefix-map`
only). MUST NOT post-build normalizer. MUST NOT batch E3 with E4–E7.
Preserve E1 falsification.
