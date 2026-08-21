<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated E3 c-filemap review (MUST NOT complete)

Fresh read-only adversarial review at HEAD `e86367f`. Isolation:
Goal 0020 active, Goal 0001 blocked, `oracle/expected/0001/` absent.

**VERDICT: MUST NOT complete Goal 0020.** E3 P-DET-C-FILEMAP plan
falsifier on drv `rr05gxqd` is **NOT HIT** (zero `nix-PID-NONCE` in
published `bin/ghc` `AutoApply.cmm.h` / other C suffixes). That is
**not** AC6. Unstripped debug RTS `/build/source/rts` is not AC6.
AC6 of this drv fails (`ebf89374…` vs `714d4ef0…`). E4 **MAY** proceed
after this review as the next sequential recipe experiment
(`-fobject-determinism` only). MUST NOT post-build normalizer.
MUST NOT batch E4 with E5–E7. Preserve E1/E2 falsification.
