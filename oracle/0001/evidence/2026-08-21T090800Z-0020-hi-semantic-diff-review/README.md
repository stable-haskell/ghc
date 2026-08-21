<!-- SPDX-License-Identifier: Apache-2.0 -->
# Isolated E5 `.hi` semantic-diff review

Fresh read-only adversarial review at HEAD
`1b37d6567a8c1a19275d4238ebf62e6bc2b9535a`. Isolation: Goal 0020
active, Goal 0001 blocked, AC6 checkbox empty,
`oracle/expected/0001/` absent. No nix build, no check-ghc execution,
no live-recipe edit, no children, no post-process.

**VERDICT: MUST NOT complete Goal 0020.** AC6 of drv `0qpldayc`
remains failed. `e6_may_proceed` false. `e7_may_proceed` false.
`goal_0020_may_complete` false. `goal_0001_may_unblock` false.

Q1 FACT: this slice did not edit the live recipe and did not run a
native-ghc derivation build. Q2 FACT: raw Dummy/Data.Maybe dumps show
ABI equal, src equal, flags unequal, interface hash unequal, and
"no detailed info". Q3 FACT: Data.Maybe usages contain
`60eb1fdc…` matching GHC.Internal.Data.Maybe ABI; Id usages contain
`36b3cbfa…` matching Compiler ABI; flags differ on those targets.
Q4 FACT: `stable-ghc-9.14` SHA `2c2ebfa8…` recorded before workflow
inspection; `ci.yml` branches `[stable-ghc-9.14, stable-master]`;
`ghc-9.14` quarantined. Q5 DECISION: confirm no live-recipe
proposal. ppr first DIFF is interface hash; causal first field is
flags fingerprint. Byte offset 13 is RelBin layout. IfaceDynFlags
is not in E5 `.hi`.

Check-ghc was not executed. No LLM authorship. Tests cover
+ Dummy flags, + usage ABI recurse, − ghc-9.14, − live recipe.
Preserve `7kfih24k`, `wbjzpip6`, `r92vgm4a`/`rxsnqlz7`,
`0qpldayc`/`9zx9g6p3`.
