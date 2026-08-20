<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated E1 store-dir review (MUST NOT complete)

Fresh read-only adversarial review at HEAD `9889b19`. Isolation:
Goal 0020 active, Goal 0001 blocked, `oracle/expected/0001/` absent.

**VERDICT: MUST NOT complete Goal 0020.** E1 as implemented is
**FALSIFIED**. `Paths_Cabal.hi` still bakes `_build/stage2/store`
nix-PID-NONCE. AC6 of drv `392yiy2v` fails (`0e260bbd…` vs
`9437544e…`). E2 **MAY** proceed after this review as the next
sequential recipe experiment (`--builddir` only). MUST NOT post-build
normalizer. MUST NOT batch E2 with E3–E7.
