<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated E5 `.hi` flags-hash root-cause review

Fresh read-only adversarial review at HEAD `d4675bc0e05e943599a8fba15d9a3489ac83b294`.
Isolation: Goal 0020 active, Goal 0001 blocked, AC6 checkbox empty,
`oracle/expected/0001/` absent. No nix build, no check-ghc execution,
no live-recipe edit, no children, no post-process.

**VERDICT: MUST NOT complete Goal 0020.** AC6 of drv `0qpldayc`
remains failed. `e6_may_proceed` false. `e7_may_proceed` false.
`goal_0001_may_unblock` false.

Q1 FACT: this slice did not edit the live recipe and did not run a
native-ghc build. Q2 FACT: shared-`-outputdir` GHC 9.14 dumps show
GHC-alone determinism and that E6/E7 do not change flags hashes.
Q3 FACT: prefix-norm of only `llniv2pm` vs `9zx9g6p3` does not
equalize Dummy/Id/Prelude flags. Q4 FACT: no live-recipe proposal;
justified because no hashed compile-time input is proven to differ
between the E5 trees. Q5 DECISION: E6/E7 MUST NOT proceed as
live-recipe compiler experiments (gate: cannot change every `.hi`
flags mismatch).

Check-ghc was not executed. Writer did not treat wrap identity,
`THREADS=1`, Dummy ABI match, or SIGKILL as AC6. No LLM authorship.
Preserve `7kfih24k`, `wbjzpip6`, `r92vgm4a`/`rxsnqlz7`,
`0qpldayc`/`9zx9g6p3`.
