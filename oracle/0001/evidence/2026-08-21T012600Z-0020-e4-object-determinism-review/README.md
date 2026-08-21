<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated E4 object-determinism review (MUST NOT complete)

Fresh read-only adversarial review at HEAD `7a215d4`. Isolation:
Goal 0020 active, Goal 0001 blocked, `oracle/expected/0001/` absent.

**VERDICT: MUST NOT complete Goal 0020.** E4 all-`build` injection of
`-fobject-determinism` on drv `7kfih24k` **failed at stage1**:
bootstrap GHC 9.8.4 `unrecognised flag: -fobject-determinism`.
Object falsifier not evaluated. AC6 of this drv was not run.
Completing now would waive AC6/I-063. A later GHC 9.14-scoped
`--with-compiler` remapping **MAY** proceed after this review
(new drv; two matching realizations of **that** drv). E5 **MUST
NOT** proceed until that mapping is executed and reviewed.
MUST NOT post-process. MUST NOT batch E5–E7. MUST NOT treat this
stage1 failure as AC6. Preserve E1–E3 evidence.
